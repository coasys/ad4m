"""Turn oxrocksdb's duplicate std::exception_ptr definitions into references.

V8's libc++ exception.obj defines those six symbols and also defines others
that this MSVC toolset's libcpmt does not provide (std::terminate,
exception_ptr(nullptr_t), operator==, __copy_exception_ptr). Removing the
member makes every V8 link fail, including the deno snapshot build script,
which does not link RocksDB.

The six symbols are the hard duplicates link.exe reported. They stay defined
in exception.obj, which is the only external definition. In backup_engine.o
they become static, so the linker does not treat them as a second public
definition. Their section numbers stay put: those sections are COMDATs, and
clearing the section number makes link.exe report LNK1143. The archive symbol
index stops advertising the public names. The edit does not change the size
of the archive.
"""

import glob
import os
import struct
import sys
import time

DUPLICATES = (
    "??0exception_ptr@std@@QEAA@XZ",
    "??0exception_ptr@std@@QEAA@AEBV01@@Z",
    "??4exception_ptr@std@@QEAAAEAV01@AEBV01@@Z",
    "??1exception_ptr@std@@QEAA@XZ",
    "??Bexception_ptr@std@@QEBA_NXZ",
    "?rethrow_exception@std@@YAXVexception_ptr@1@@Z",
)
WINNER = "obj/buildtools/third_party/libc++/libc++/exception.obj"
TARGETS = {name.encode("ascii") for name in DUPLICATES}


class HideError(Exception):
    pass


def emit(line):
    print(line)
    path = os.environ.get("LINK_LOG")
    if not path:
        return
    with open(path, "a", encoding="utf-8", newline="\n") as handle:
        handle.write(line + "\n")


def symbol_name(data, sym_off, strtab):
    raw = data[sym_off : sym_off + 8]
    if raw[:4] == b"\x00\x00\x00\x00":
        index = struct.unpack_from("<I", raw, 4)[0]
        end = data.find(b"\x00", strtab + index)
        if end < 0:
            raise HideError("symbol string is not terminated")
        return data[strtab + index : end].decode("ascii", "replace")
    return raw.rstrip(b"\x00").decode("ascii", "replace")


def coff_layout(data):
    if len(data) < 20:
        raise HideError("object is too small")
    sig1, sig2 = struct.unpack_from("<HH", data, 0)
    if sig1 == 0 and sig2 == 0xFFFF:
        if len(data) < 56:
            raise HideError("bigobj header is truncated")
        _nsec, symptr, nsym = struct.unpack_from("<III", data, 44)
        return symptr, nsym, 20, 12, 18, 19
    _machine, _nsec, _tds, symptr, nsym, _opt, _chars = struct.unpack_from("<HHIIIHH", data, 0)
    return symptr, nsym, 18, 12, 16, 17


def symbol_section(data, off, stride, sec_at):
    if stride == 18:
        return struct.unpack_from("<h", data, off + sec_at)[0]
    return struct.unpack_from("<i", data, off + sec_at)[0]


def duplicate_key(name):
    """Return the public symbol name, including after the in-place rename."""
    if name in DUPLICATES:
        return name
    if len(name) > 1 and name[0] == "_" and ("?" + name[1:]) in DUPLICATES:
        return "?" + name[1:]
    return None


def rename_symbol(data, sym_off, strtab):
    """Same-length rename so relocations, which use the symbol index, stay valid."""
    raw = data[sym_off : sym_off + 8]
    if raw[:4] != b"\x00\x00\x00\x00":
        raise HideError("duplicate symbol is not a long name")
    index = struct.unpack_from("<I", raw, 4)[0]
    at = strtab + index
    if at >= len(data) or data[at] != ord("?"):
        raise HideError("duplicate symbol name does not start with ?")
    data[at] = ord("_")


def hide_in_object(data):
    """Make the duplicate symbols private. Returns (changed, already, found, corrupt).

    The section number stays. Those sections are COMDATs, and clearing it makes
    link.exe report LNK1143. The public name is renamed in place and the
    storage class becomes static, so the name no longer matches V8's copy.
    A previous edit that set the section number to 0 cannot be repaired.
    """
    symptr, nsym, stride, sec_at, class_at, aux_at = coff_layout(data)
    if symptr <= 0 or nsym < 0 or symptr + nsym * stride > len(data):
        raise HideError(f"bad symbol table ptr={symptr} count={nsym} stride={stride}")
    strtab = symptr + nsym * stride
    rows = []
    index = 0
    while index < nsym:
        off = symptr + index * stride
        name = symbol_name(data, off, strtab)
        key = duplicate_key(name)
        naux = data[off + aux_at]
        if key is not None:
            rows.append(
                (
                    off,
                    name,
                    key,
                    data[off + class_at],
                    symbol_section(data, off, stride, sec_at),
                    naux,
                )
            )
        index += 1 + naux
    found = {row[2] for row in rows}
    if any(section == 0 for _off, _name, _key, _storage, section, _naux in rows):
        return [], [], found, True
    changed = []
    already = []
    for off, name, key, storage, _section, naux in rows:
        if naux != 0 or storage not in (2, 3):
            raise HideError(f"{key} is not a plain external (class={storage} aux={naux})")
        if storage == 3 and name[0] == "_":
            already.append(key)
            continue
        if storage != 2 or name not in DUPLICATES:
            raise HideError(f"{key} is in an unexpected state (class={storage} name={name})")
        data[off + class_at] = 3
        rename_symbol(data, off, strtab)
        changed.append(key)
    return changed, already, found, False


def c_string_count(region):
    """Count NUL-terminated strings. Trailing NUL padding is allowed."""
    count = 0
    pos = 0
    while pos < len(region) and region[pos] != 0:
        end = region.find(b"\x00", pos)
        if end < 0:
            return None
        count += 1
        pos = end + 1
    if any(byte != 0 for byte in region[pos:]):
        return None
    return count


def replace_index_strings(body, start):
    """Rename exact duplicate entries inside a linker symbol string table."""
    rewritten = 0
    pos = start
    while pos < len(body):
        end = body.find(b"\x00", pos)
        if end < 0:
            break
        token = bytes(body[pos:end])
        if token in TARGETS:
            body[pos] = ord("_")
            rewritten += 1
        pos = end + 1
    return rewritten


def patch_linker_member(body, kind):
    """Return (rewritten, recognized). `body` is a bytearray the caller writes back."""
    if kind == "/SYM64/":
        if len(body) < 8:
            return 0, False
        count = int.from_bytes(body[:8], "big")
        start = 8 + 8 * count
        if not (0 < count <= 5_000_000 and start <= len(body)):
            return 0, False
        if c_string_count(body[start:]) != count:
            return 0, False
        return replace_index_strings(body, start), True
    if len(body) < 8:
        return 0, False
    count_be = int.from_bytes(body[:4], "big")
    be_start = 4 + 4 * count_be
    if 0 < count_be <= 5_000_000 and be_start <= len(body):
        if c_string_count(body[be_start:]) == count_be:
            return replace_index_strings(body, be_start), True
    members = int.from_bytes(body[:4], "little")
    after_members = 4 + 4 * members
    if after_members + 4 > len(body) or not (0 < members <= 1_000_000):
        return 0, False
    count = int.from_bytes(body[after_members : after_members + 4], "little")
    start = after_members + 4 + 2 * count
    if not (0 < count <= 5_000_000 and start <= len(body)):
        return 0, False
    if c_string_count(body[start:]) != count:
        return 0, False
    return replace_index_strings(body, start), True


def iter_members(blob):
    if not blob.startswith(b"!<arch>\n"):
        raise HideError("not a COFF archive")
    longnames = b""
    offset = 8
    while offset + 60 <= len(blob):
        header = blob[offset : offset + 60]
        if header[58:60] != b"`\n":
            raise HideError(f"bad archive header at {offset}")
        raw_name = header[:16]
        size = int(header[48:58].decode("ascii").strip())
        body_at = offset + 60
        body_end = body_at + size
        if body_end > len(blob):
            raise HideError("archive member overruns the file")
        if raw_name.startswith(b"/SYM64/"):
            name = "/SYM64/"
        elif raw_name.startswith(b"//"):
            name = "//"
            longnames = bytes(blob[body_at:body_end])
        elif raw_name.startswith(b"/") and raw_name[1:2] in (b" ", b"\x00"):
            name = "/"
        elif raw_name.startswith(b"/"):
            index = int(raw_name[1:].split()[0])
            end = longnames.find(b"\x00", index)
            if end < 0:
                end = longnames.find(b"\n", index)
            if end < 0:
                end = len(longnames)
            name = longnames[index:end].decode("ascii", "replace").rstrip("\x00").rstrip("/")
        else:
            name = raw_name.decode("ascii", "replace").strip().rstrip("/")
        yield name, body_at, body_end
        offset = body_end + (size & 1)


def patch_rlib(path):
    blob = bytearray(open(path, "rb").read())
    members = list(iter_members(blob))
    objects = [item for item in members if item[0].replace("\\", "/").endswith("backup_engine.o")]
    if len(objects) != 1:
        names = [item[0] for item in members if item[0].endswith(".o")]
        raise HideError(f"{path} has {len(objects)} backup_engine.o members; nearby {names[:12]}")
    _name, body_at, body_end = objects[0]
    obj = bytearray(blob[body_at:body_end])
    changed, already, found, corrupt = hide_in_object(obj)
    if corrupt:
        # An edit that cannot be repaired. The cache key is clean (windows-executor-v2), so this
        # means the cache or the script is wrong: stop and say so.
        raise HideError(f"{path} holds an earlier edit that cannot be repaired (section number 0)")
    blob[body_at:body_end] = obj
    index_rewrites = 0
    for name, start, end in members:
        if name not in ("/", "/SYM64/"):
            continue
        piece = bytearray(blob[start:end])
        rewritten, recognized = patch_linker_member(piece, name)
        if not recognized:
            emit(f"  linker index not recognized ({name}, {end - start} bytes)")
            continue
        blob[start:end] = piece
        index_rewrites += rewritten
    missing = [name for name in DUPLICATES if name not in found]
    if not found:
        raise HideError(f"{path} backup_engine.o defines none of the duplicate symbols")
    temp = path + ".hide-tmp"
    with open(temp, "wb") as handle:
        handle.write(blob)
    for _attempt in range(10):
        try:
            os.replace(temp, path)
            break
        except PermissionError:
            time.sleep(0.5)
    else:
        raise HideError(f"could not replace {path}")
    emit(f"patched {path}")
    for name in changed:
        emit(f"  localized: {name}")
    for name in already:
        emit(f"  already hidden: {name}")
    for name in missing:
        emit(f"  not in this object: {name}")
    emit(f"  linker index entries rewritten: {index_rewrites}")
    emit(f"  which copy wins: V8 {WINNER} (only external definition)")
    return len(changed), len(already)


def rlibs(out_dir):
    if out_dir:
        pattern = os.path.join(out_dir, "liboxrocksdb_sys-*.rlib")
    else:
        root = os.environ.get("CARGO_TARGET_DIR", "target")
        profile = os.environ.get("PROFILE", "release")
        pattern = os.path.join(root, profile, "deps", "liboxrocksdb_sys-*.rlib")
    return sorted(glob.glob(pattern)), pattern


def main(argv):
    require = "--require" in argv
    out_dir = None
    if "--out-dir" in argv:
        at = argv.index("--out-dir")
        if at + 1 >= len(argv):
            raise HideError("--out-dir needs a directory")
        out_dir = argv[at + 1]
    paths, pattern = rlibs(out_dir)
    if not paths:
        if require:
            raise HideError(f"oxrocksdb-sys rlib was not in {pattern}")
        emit(f"no oxrocksdb rlib yet ({pattern})")
        return 0
    touched = 0
    for path in paths:
        changed, already = patch_rlib(path)
        touched += changed + already
    if require and touched == 0:
        raise HideError("backup_engine.o did not contain the duplicate symbols")
    return 0


def ar_header(name, size):
    raw = name.encode("ascii")
    if len(raw) > 16:
        raise HideError("fixture name does not fit an archive header")
    raw = raw.ljust(16)
    return raw + b"0" * 12 + b"0" * 6 + b"0" * 6 + b"644     " + f"{size:<10}".encode("ascii") + b"`\n"


def pack_member(name, payload):
    blob = ar_header(name, len(payload)) + payload
    if len(payload) & 1:
        blob += b"\n"
    return blob


def make_object(keep, victim):
    keep_b = keep.encode("ascii") + b"\x00"
    victim_b = victim.encode("ascii") + b"\x00"
    strings = keep_b + victim_b
    str_size = 4 + len(strings)
    sym_keep = struct.pack("<IIIhHBB", 0, 4, 0, 7, 0x20, 2, 0)
    sym_victim = struct.pack("<IIIhHBB", 0, 4 + len(keep_b), 100, 4, 0x20, 2, 0)
    header = struct.pack("<HHIIIHH", 0x8664, 1, 0, 20, 2, 0, 0)
    return bytearray(header + sym_keep + sym_victim + struct.pack("<I", str_size) + strings)


def self_test():
    keep = "?terminate@std@@YAXXZ"
    victim = DUPLICATES[0]
    obj = make_object(keep, victim)
    changed, already, found, corrupt = hide_in_object(obj)
    if corrupt or changed != [victim] or already or victim not in found or keep in found:
        raise SystemExit(f"object edit failed {changed} {already} {found} {corrupt}")
    _symptr, _nsym, stride, sec_at, class_at, _aux_at = coff_layout(obj)
    victim_off = 20 + stride
    victim_sec = struct.unpack_from("<h", obj, victim_off + sec_at)[0]
    keep_sec = struct.unpack_from("<h", obj, 20 + sec_at)[0]
    victim_class = obj[victim_off + class_at]
    if victim_sec != 4 or victim_class != 3 or keep_sec != 7:
        raise SystemExit(f"sections victim={victim_sec} class={victim_class} keep={keep_sec}")
    changed2, already2, _found2, corrupt2 = hide_in_object(obj)
    if corrupt2 or changed2 or already2 != [victim]:
        raise SystemExit(f"second edit failed {changed2} {already2} {corrupt2}")

    aux = make_object(keep, victim)
    aux[20 + stride + 17] = 1
    try:
        hide_in_object(aux)
    except HideError:
        pass
    else:
        raise SystemExit("aux symbol was accepted")

    big = bytearray(56 + 20 + 4 + len(keep.encode()) + 1 + len(victim.encode()) + 1)
    struct.pack_into("<HH", big, 0, 0, 0xFFFF)
    struct.pack_into("<H", big, 4, 2)
    struct.pack_into("<H", big, 6, 0x8664)
    struct.pack_into("<I", big, 48, 56)
    struct.pack_into("<I", big, 52, 1)
    struct.pack_into("<II", big, 56, 0, 4 + len(keep.encode()) + 1)
    struct.pack_into("<I", big, 64, 50)
    struct.pack_into("<i", big, 68, 4)
    struct.pack_into("<H", big, 72, 0x20)
    big[74] = 2
    big[75] = 0
    strings = keep.encode("ascii") + b"\x00" + victim.encode("ascii") + b"\x00"
    struct.pack_into("<I", big, 76, 4 + len(strings))
    big[80 : 80 + len(strings)] = strings
    changed_b, already_b, found_b, corrupt_b = hide_in_object(big)
    if corrupt_b or changed_b != [victim] or victim not in found_b:
        raise SystemExit(f"bigobj edit failed {changed_b} {found_b} {corrupt_b}")
    if struct.unpack_from("<i", big, 68)[0] != 4 or big[74] != 3:
        raise SystemExit("bigobj symbol was not localized")
    cleared = bytearray(obj)
    # The normal-object victim is the second symbol. Section 0 cannot be repaired.
    struct.pack_into("<h", cleared, 20 + 18 + 12, 0)
    _c, _a, _f, corrupt_c = hide_in_object(cleared)
    if not corrupt_c:
        raise SystemExit("cleared section was not treated as corrupt")

    victim_b = victim.encode("ascii")
    other = b"keep_symbol"
    be = struct.pack(">I", 2) + struct.pack(">II", 1, 1) + victim_b + b"\x00" + other + b"\x00"
    le = struct.pack("<II", 1, 100) + struct.pack("<I", 1) + struct.pack("<H", 1) + victim_b + b"\x00"
    archive = b"!<arch>\n" + pack_member("/", be) + pack_member("/", le) + pack_member("backup_engine.o/", bytes(make_object(keep, victim)))
    path = os.path.join(os.environ.get("TEMP", "/tmp"), "winb-hide-self.rlib")
    with open(path, "wb") as handle:
        handle.write(archive)
    patch_rlib(path)
    patched = open(path, "rb").read()
    plain = victim_b
    hidden = b"_" + victim_b[1:]
    if patched.count(plain) != 0 or patched.count(hidden) != 3:
        raise SystemExit(f"index rewrite counts plain={patched.count(plain)} hidden={patched.count(hidden)}")
    patch_rlib(path)
    os.remove(path)
    print("self-test ok")
    return 0


if __name__ == "__main__":
    try:
        if "--self-test" in sys.argv:
            sys.exit(self_test())
        sys.exit(main(sys.argv))
    except HideError as exc:
        print(f"ERROR: {exc}", file=sys.stderr)
        sys.exit(1)
