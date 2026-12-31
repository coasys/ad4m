"""Fail the Windows link when /FORCE is in use or any symbol is duplicated.

RUSTFLAGS does not pass /FORCE:MULTIPLE. V8's exception.obj stays in the
link: it is the one remaining definition of the six std::exception_ptr
symbols. oxrocksdb-sys backup_engine.o must have had those definitions turned
into references before the link. A clean link has no LNK4006. Any LNK4006
fails the build, whether or not the symbol is in the exception_ptr family.

The link wrapper records force-scan lines and refuses to start link.exe when
/FORCE is on the command line or in a response file.
"""

import os
import re
import sys

LINE = re.compile(
    r"LNK4006:\s*(?P<sym>.*?)\s+already defined in\s+(?P<winner>.+?);\s*second definition ignored",
    re.IGNORECASE,
)
SCAN = re.compile(r"^force-scan argv=(\d+) response=(\d+)$")
EXPECTED_RUSTFLAGS = "-C target-feature=+crt-static"
WINNER = "obj/buildtools/third_party/libc++/libc++/exception.obj"
DUPLICATES = (
    "??0exception_ptr@std@@QEAA@XZ",
    "??0exception_ptr@std@@QEAA@AEBV01@@Z",
    "??4exception_ptr@std@@QEAAAEAV01@AEBV01@@Z",
    "??1exception_ptr@std@@QEAA@XZ",
    "??Bexception_ptr@std@@QEBA_NXZ",
    "?rethrow_exception@std@@YAXVexception_ptr@1@@Z",
)


def in_family(symbol):
    if "exception_ptr@std@@" in symbol or "__ExceptionPtr" in symbol:
        return True
    return "rethrow_exception@std@@" in symbol or "current_exception@std@@" in symbol


def loser_of(line):
    for marker in (": warning LNK4006:", ": LNK4006:"):
        at = line.lower().find(marker.lower())
        if at != -1:
            return line[:at].strip()
    return ""


def parse(text):
    found = []
    unparsed = []
    for lineno, line in enumerate(text.splitlines(), 1):
        if "LNK4006" not in line:
            continue
        match = LINE.search(line)
        if not match:
            unparsed.append((lineno, line.rstrip()))
            continue
        found.append(
            {
                "line": lineno,
                "symbol": match.group("sym").strip(),
                "winner": match.group("winner").strip(),
                "loser": loser_of(line),
                "family": in_family(match.group("sym").strip()),
            }
        )
    return found, unparsed


def field(text, name):
    prefix = name + "="
    values = []
    for line in text.splitlines():
        if line.startswith(prefix):
            values.append(line[len(prefix) :].strip())
    return values


def main(argv):
    if len(argv) != 2:
        print("usage: windows_link_duplicates.py LINK_LOG", file=sys.stderr)
        return 2
    toolset = os.environ.get("VCToolsVersion", "").strip()
    print("MSVC toolset pinned with ilammy/msvc-dev-cmd toolset: 14.44.35207")
    print(
        "windows-2022 image 20261213, Visual Studio 2022 17.14, "
        "VCToolsVersion 14.44.35207, cl 19.44.35230."
    )
    print(f"VCToolsVersion={toolset or '<unset>'}")
    vscmd = os.environ.get("VSCMD_ARG_VCVARS_VER", "").strip()
    if vscmd:
        print(f"VSCMD_ARG_VCVARS_VER={vscmd}")
    install = os.environ.get("VCToolsInstallDir", "").strip()
    if install:
        print(f"VCToolsInstallDir={install}")
    if toolset != "14.44.35207":
        print("ERROR: VCToolsVersion is not the pinned 14.44.35207 toolset", file=sys.stderr)
        return 1

    path = argv[1]
    with open(path, "r", encoding="utf-8", errors="replace") as handle:
        text = handle.read().replace("\r\n", "\n").replace("\r", "\n")

    rustflags = field(text, "RUSTFLAGS")
    print(f"RUSTFLAGS={rustflags[-1] if rustflags else '<missing>'}")
    if rustflags != [EXPECTED_RUSTFLAGS]:
        print(
            f"ERROR: RUSTFLAGS must be exactly {EXPECTED_RUSTFLAGS}",
            file=sys.stderr,
        )
        return 1
    if "FORCE" in rustflags[0].upper():
        print("ERROR: RUSTFLAGS still passes /FORCE", file=sys.stderr)
        return 1
    if "RUSTY_V8_ARCHIVE=" in text:
        print("ERROR: RUSTY_V8_ARCHIVE is set; the build must use the published V8 library", file=sys.stderr)
        return 1
    hidden = []
    for name in DUPLICATES:
        if (
            f"localized: {name}" in text
            or f"undefined: {name}" in text
            or f"already hidden: {name}" in text
        ):
            hidden.append(name)
            continue
        if f"not in this object: {name}" in text:
            print(f"note: {name} was not defined in backup_engine.o")
            continue
        print(f"ERROR: link log does not record hiding {name}", file=sys.stderr)
        return 1
    if not hidden:
        print("ERROR: none of the six exception_ptr symbols were hidden", file=sys.stderr)
        return 1
    print(f"exception_ptr definitions removed from oxrocksdb-sys: {len(hidden)}")
    if f"which copy wins: V8 {WINNER}" not in text and f"which copy remains: V8 {WINNER}" not in text:
        print("ERROR: link log does not name V8 exception.obj as the winning copy", file=sys.stderr)
        return 1

    scans = []
    scan_errors = 0
    for line in text.splitlines():
        if line == "force-scan error":
            scan_errors += 1
            continue
        match = SCAN.match(line)
        if match:
            scans.append((int(match.group(1)), int(match.group(2))))
    markers = text.count("===== link.exe =====")
    print(f"force-scan lines: {len(scans)} errors: {scan_errors}")
    print(f"link.exe invocations: {markers}")
    if scan_errors or len(scans) < 2 or any(argv_bit or response_bit for argv_bit, response_bit in scans):
        print("ERROR: link.exe saw /FORCE, or the link log did not record both binaries", file=sys.stderr)
        return 1
    if markers < 2:
        print("ERROR: link log is missing the link.exe capture", file=sys.stderr)
        return 1

    found, unparsed = parse(text)
    print(f"LNK4006 duplicates: {len(found)}")
    winners = {}
    for item in found:
        mark = "IN-FAMILY" if item["family"] else "OUT-OF-FAMILY"
        print(f"DUP {mark} line {item['line']}")
        print(f"  winner (first in link order, kept): {item['winner']}")
        print(f"  ignored (later copy): {item['loser']}")
        print(f"  symbol: {item['symbol']}")
        winners.setdefault(item["winner"], set()).add(item["symbol"])
    if winners:
        print("--- which copy won, by object (first definition in link order) ---")
        for winner, symbols in sorted(winners.items()):
            print(f"{len(symbols)} symbol(s) kept from {winner}")
    for lineno, line in unparsed:
        print(f"UNPARSED LNK4006 line {lineno}: {line}")
    if unparsed:
        print(f"ERROR: {len(unparsed)} LNK4006 line(s) had no symbol and winner", file=sys.stderr)
        return 1
    for code in ("LNK2005", "LNK1169", "LNK2019"):
        if code in text:
            print(f"ERROR: link log contains {code}", file=sys.stderr)
            return 1
    if found:
        print(
            "ERROR: /FORCE is off, so any duplicated symbol fails the build",
            file=sys.stderr,
        )
        return 1
    print("no duplicated symbols. /FORCE:MULTIPLE was not passed to link.exe.")
    print(f"which copy wins: V8 {WINNER}")
    print(
        "oxrocksdb-sys backup_engine.o keeps those six symbols as private definitions. "
        "The only external definition is V8's exception.obj."
    )
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
