#!/usr/bin/env python3
"""Compare baseline-subtracted exclusive Ir at each Callgrind source position."""

import argparse
import re
import subprocess
from collections import Counter
from pathlib import Path


def read_profile(path, symbols=None):
    counts = Counter()
    obj = file = current_file = function = "???"
    arc = False
    with path.open() as stream:
        for line in stream:
            key, _, value = line.rstrip().partition("=")
            if key == "ob":
                obj = Path(value).name
            elif key in {"fl", "fe"}:
                file = current_file = value
            elif key == "fi":
                current_file = value
            elif key == "fn":
                function = value
                current_file = file
            elif key == "calls":
                arc = True
            elif not value and line[:1].isdigit():
                position, ir = line.split()
                if not arc:
                    address = function.split("'", 1)[0]
                    location = (symbols or {}).get(address)
                    if location and obj == "???":
                        fn, source, lineno = location
                        counts["nelisp", source, fn, lineno] += int(ir)
                    else:
                        counts[obj, current_file, function, int(position)] += int(ir)
                arc = False
    return counts


def native_symbols(binary, root):
    """Recover names and Lisp generator locations for the standalone ELF."""
    names = {}
    for line in subprocess.check_output(["nm", "-n", str(binary)], text=True).splitlines():
        fields = line.split()
        if len(fields) == 3 and fields[1].lower() == "t":
            address, _, name = fields
            names["0x" + address] = name
    sources = {}
    definition = re.compile(r"\((?:defun|defmacro) ([^\s()]+)")
    for directory in ("scripts", "lisp", "src", "packages", "vendor/emacs-lisp"):
        for path in (root / directory).rglob("*.el"):
            for number, line in enumerate(path.read_text(errors="replace").splitlines(), 1):
                for match in definition.finditer(line):
                    sources.setdefault(match[1], (str(path.relative_to(root)), number))
    row_table = "lisp/nelisp-fxir-native-data.el"
    for number, line in enumerate((root / row_table).read_text().splitlines(), 1):
        row = re.match(r"\s*\(([^\s()]+) (\d+) \d+ \(", line)
        if row:
            sources[f"nc_{row[2]}"] = sources.get(row[1], (row_table, number))
    return {address: (name, *sources.get(name, ("???", 0)))
            for address, name in names.items()}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("row", choices=["cdv", "cdr", "cdf", "cdl"])
    parser.add_argument("count", type=int)
    parser.add_argument("--nelisp-binary", type=Path)
    parser.add_argument("--source-root", type=Path,
                        default=Path(__file__).resolve().parents[2],
                        help="NeLisp checkout used to build the profiled binary")
    args = parser.parse_args()
    symbols = (native_symbols(args.nelisp_binary, args.source_root)
               if args.nelisp_binary else None)

    def profile(engine, count):
        return read_profile(args.directory / f"{engine}-{args.row}-{count}",
                            symbols if engine == "nelisp" else None)

    gnu_start, gnu_end = profile("gnu", 0), profile("gnu", args.count)
    nl_start, nl_end = profile("nelisp", 0), profile("nelisp", args.count)
    print("delta_Ir\tnelisp_Ir\tgnu_Ir\tobject\tfunction\tsource")
    rows = []
    for key in gnu_start.keys() | gnu_end.keys() | nl_start.keys() | nl_end.keys():
        nl = nl_end[key] - nl_start[key]
        gnu = gnu_end[key] - gnu_start[key]
        if nl > gnu:
            rows.append((nl - gnu, nl, gnu, key))
    for delta, nl, gnu, (obj, file, function, line) in sorted(rows, reverse=True):
        print(f"{delta}\t{nl}\t{gnu}\t{obj}\t{function}\t{file}:{line}")


if __name__ == "__main__":
    main()
