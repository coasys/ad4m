"""Fail the Windows link when a duplicated symbol is outside std::exception_ptr.

link.exe with /FORCE:MULTIPLE warns LNK4006 for each duplicate. The object
named after "already defined in" is the first copy in link order: the linker
keeps that one and ignores the later copy (the object named before the warning).

A symbol is in the family when it is std::exception_ptr, an
__ExceptionPtr helper, or std::rethrow_exception / std::current_exception
(the functions in the same header). MSVC writes a repeated `std` as a
backref, so std::rethrow_exception(std::exception_ptr) is
`?rethrow_exception@std@@YAXVexception_ptr@1@@Z` and does not contain the
literal `exception_ptr@std@@`. Anything else fails the run.
"""

import os
import re
import sys

LINE = re.compile(
    r"LNK4006:\s*(?P<sym>.*?)\s+already defined in\s+(?P<winner>.+?);\s*second definition ignored",
    re.IGNORECASE,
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
            }
        )
    return found, unparsed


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
        text = handle.read()
    found, unparsed = parse(text)
    print(f"LNK4006 duplicates: {len(found)}")
    winners = {}
    bad = []
    for item in found:
        ok = in_family(item["symbol"])
        mark = "OK" if ok else "BAD"
        print(f"DUP {mark} line {item['line']}")
        print(f"  winner (first in link order, kept): {item['winner']}")
        print(f"  ignored (later copy): {item['loser']}")
        print(f"  symbol: {item['symbol']}")
        winners.setdefault(item["winner"], set()).add(item["symbol"])
        if not ok:
            bad.append(item)
    print("--- which copy won, by object (first definition in link order) ---")
    if not winners:
        print("(none)")
    for winner, symbols in sorted(winners.items()):
        print(f"{len(symbols)} symbol(s) kept from {winner}")
    for lineno, line in unparsed:
        print(f"UNPARSED LNK4006 line {lineno}: {line}")
    if unparsed:
        print(
            f"ERROR: {len(unparsed)} LNK4006 line(s) had no symbol and winner",
            file=sys.stderr,
        )
        return 1
    if not found:
        print(
            "ERROR: link log lists no LNK4006 duplicates, so the check cannot see what /FORCE kept",
            file=sys.stderr,
        )
        return 1
    if bad:
        print(
            f"ERROR: {len(bad)} duplicated symbol(s) outside the std::exception_ptr family",
            file=sys.stderr,
        )
        return 1
    print("every duplicated symbol is in the std::exception_ptr family")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
