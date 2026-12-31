"""Copy the pinned V8 static lib and drop libc++'s exception.obj.

The downloaded gzip is checked against the sha256 pinned in this file and
in the workflow. lib.exe /REMOVE drops one member:

    obj/buildtools/third_party/libc++/libc++/exception.obj

seed_gen_exception.obj stays. The stripped lib is what RUSTY_V8_ARCHIVE
points at, so the link no longer needs /FORCE:MULTIPLE. The std::exception_ptr
copy that remains from the old clash is oxrocksdb-sys backup_engine.o.
"""

import gzip
import hashlib
import os
import re
import shutil
import subprocess
import sys
import urllib.request

EXPECTED_URL = (
    "https://github.com/coasys/rusty_v8/releases/download/v150.4.0/"
    "rusty_v8_simdutf_release_x86_64-pc-windows-msvc.lib.gz"
)
EXPECTED_SHA256 = "45c41fabdcb154e9760476908d498c2d3c2c7ca5e6e7ffed31d7a4e01b4519f3"
EXPECTED_MEMBER = "obj/buildtools/third_party/libc++/libc++/exception.obj"
MEMBER_LINE = re.compile(r".+\((.+\.obj)\)\s*$", re.IGNORECASE)


class StripError(Exception):
    pass


def norm(name):
    return name.replace("\\", "/")


def member_name(line):
    text = line.strip()
    if not text:
        return None
    wrapped = MEMBER_LINE.fullmatch(text)
    if wrapped:
        return wrapped.group(1)
    if text.lower().endswith(".obj"):
        return text
    return None


def members_from_list(text):
    found = []
    for line in text.splitlines():
        name = member_name(line)
        if name:
            found.append(name)
    return found


def select_exception(members):
    hits = [name for name in members if norm(name) == EXPECTED_MEMBER]
    if len(hits) != 1:
        alike = [name for name in members if "exception" in norm(name).lower()]
        raise StripError(
            f"expected exactly one {EXPECTED_MEMBER}, found {hits}; exception-like {alike}"
        )
    return hits[0]


def assert_removed(before, after):
    if any(norm(name) == EXPECTED_MEMBER for name in after):
        raise StripError("exception.obj is still in the stripped library")
    if not any(norm(name).endswith("seed_gen_exception.obj") for name in after):
        raise StripError("seed_gen_exception.obj is missing from the stripped library")
    if len(after) != len(before) - 1:
        raise StripError(f"member count {len(before)} -> {len(after)}, expected a drop of 1")


def download(url, dest):
    request = urllib.request.Request(url, headers={"User-Agent": "ad4m-windows-executor"})
    digest = hashlib.sha256()
    with urllib.request.urlopen(request, timeout=180) as response, open(dest, "wb") as out:
        while True:
            chunk = response.read(1024 * 1024)
            if not chunk:
                break
            digest.update(chunk)
            out.write(chunk)
    return digest.hexdigest()


def run_lib(lib, args):
    proc = subprocess.run([lib, *args], capture_output=True)
    text = (proc.stdout + proc.stderr).decode("latin-1", "replace")
    return proc.returncode, text


def list_members(lib, archive):
    code, text = run_lib(lib, ["/NOLOGO", "/LIST", archive])
    if code != 0:
        raise StripError(f"lib /LIST exited {code}\n{text}")
    return members_from_list(text), text


def remove_once(lib, source, dest, member, response_file):
    if os.path.exists(dest):
        os.remove(dest)
    if response_file:
        response = dest + ".rsp"
        with open(response, "w", encoding="ascii", newline="\n") as handle:
            handle.write("/NOLOGO\n")
            handle.write(f'/OUT:"{dest}"\n')
            handle.write(f"/REMOVE:{member}\n")
            handle.write(f'"{source}"\n')
        return run_lib(lib, [f"@{response}"])
    return run_lib(lib, ["/NOLOGO", f"/OUT:{dest}", f"/REMOVE:{member}", source])


def member_gone(lib, archive):
    members, text = list_members(lib, archive)
    gone = not any(norm(name) == EXPECTED_MEMBER for name in members)
    return gone, members, text


def remove_member(lib, source, dest, member):
    notes = []
    for response_file in (False, True):
        code, text = remove_once(lib, source, dest, member, response_file)
        how = "response file" if response_file else "direct /REMOVE"
        notes.append(f"{how} exited {code}\n{text}")
        if code == 0 and os.path.exists(dest):
            gone, _members, _listed = member_gone(lib, dest)
            if gone:
                return "\n".join(notes)
        notes.append(f"{how} left {EXPECTED_MEMBER} in the library")
    raise StripError("lib /REMOVE did not drop the member\n" + "\n".join(notes))


def require_env():
    url = os.environ.get("V8_LIB_URL", "")
    sha = os.environ.get("V8_LIB_SHA256", "")
    dest = os.environ.get("V8_STRIPPED_LIB", "")
    if url != EXPECTED_URL:
        raise StripError("V8_LIB_URL is not the pinned simdutf asset")
    if sha != EXPECTED_SHA256:
        raise StripError("V8_LIB_SHA256 is not the pinned asset hash")
    if not dest:
        raise StripError("V8_STRIPPED_LIB is not set")
    return dest


def stripped_is_usable(lib, path):
    if not os.path.isfile(path) or os.path.getsize(path) < 50_000_000:
        return False
    members, _text = list_members(lib, path)
    if any(norm(name) == EXPECTED_MEMBER for name in members):
        return False
    if not any(norm(name).endswith("seed_gen_exception.obj") for name in members):
        return False
    return True


def main():
    dest = require_env()
    lib = shutil.which("lib.exe") or shutil.which("lib")
    print(f"lib.exe={lib or '<missing>'}")
    if not lib:
        raise StripError("lib.exe is not on PATH")
    temp = os.environ.get("RUNNER_TEMP") or os.environ.get("TEMP")
    if not temp:
        raise StripError("RUNNER_TEMP is not set")
    gzip_path = os.path.join(temp, "rusty_v8_simdutf_release_x86_64-pc-windows-msvc.lib.gz")
    print(f"downloading {EXPECTED_URL}")
    actual = download(EXPECTED_URL, gzip_path)
    print(f"V8_LIB_SHA256 expected={EXPECTED_SHA256}")
    print(f"V8_LIB_SHA256 actual={actual}")
    if actual != EXPECTED_SHA256:
        raise StripError("downloaded V8 library hash does not match the pin")
    print(f"gzip bytes={os.path.getsize(gzip_path)}")

    os.makedirs(os.path.dirname(dest), exist_ok=True)
    if stripped_is_usable(lib, dest):
        print(f"stripped lib cache hit: {dest}")
    else:
        full = os.path.join(temp, "rusty_v8-full.lib")
        partial = dest + ".partial"
        print(f"decompressing to {full}")
        with gzip.open(gzip_path, "rb") as src, open(full, "wb") as out:
            shutil.copyfileobj(src, out, length=1024 * 1024)
        with open(full, "rb") as handle:
            magic = handle.read(8)
        if magic != b"!<arch>\n":
            raise StripError(f"decompressed library is not a COFF archive ({magic!r})")
        before, listing = list_members(lib, full)
        try:
            member = select_exception(before)
        except StripError:
            print("--- lib /LIST head ---")
            print("\n".join(listing.splitlines()[:40]))
            raise
        print(f"removing member: {member}")
        print(remove_member(lib, full, partial, member))
        after, _after_listing = list_members(lib, partial)
        assert_removed(before, after)
        os.replace(partial, dest)
        print(f"wrote {dest} members {len(before)} -> {len(after)}")

    print(f"RUSTY_V8_ARCHIVE={os.path.abspath(dest)}")
    print(f"removed {EXPECTED_MEMBER} from the V8 library")
    print(
        "the std::exception_ptr copy that remains from the old clash is "
        "oxrocksdb-sys backup_engine.o (the copy the /FORCE link kept). "
        "libcpmt is linked by rusty_v8's build.rs when crt-static is set."
    )
    return 0


def self_test():
    listing = "\n".join(
        [
            "C:\\work\\rusty_v8.lib",
            "obj/v8/v8_snapshot/snapshot.obj",
            "obj/third_party/abseil-cpp/absl/random/seed_gen_exception/seed_gen_exception.obj",
            EXPECTED_MEMBER,
            "lib.lib(obj/other/exception.obj)",
        ]
    )
    members = members_from_list(listing)
    chosen = select_exception(members)
    if chosen != EXPECTED_MEMBER:
        raise SystemExit(f"selected {chosen}")
    after = [name for name in members if norm(name) != EXPECTED_MEMBER]
    assert_removed(members, after)
    try:
        select_exception(["obj/other/exception.obj"])
    except StripError:
        pass
    else:
        raise SystemExit("a different exception.obj was accepted")
    print("self-test ok")
    return 0


if __name__ == "__main__":
    try:
        if len(sys.argv) == 2 and sys.argv[1] == "--self-test":
            sys.exit(self_test())
        sys.exit(main())
    except StripError as exc:
        print(f"ERROR: {exc}", file=sys.stderr)
        sys.exit(1)
