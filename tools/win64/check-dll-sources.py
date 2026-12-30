#!/usr/bin/env python3
"""Check that every shipped DLL package has its pinned source package.

Usage: check-dll-sources.py [--tables DIR] [SOURCES]

Every package of gnutls-dlls.tsv needs a row in gnutls-sources.tsv with the
same version, a size and a SHA-256.  SOURCES, a directory or a tar file, must
also hold each source package with that size and hash.  --tables names another
directory for the two tables.  Exit 0 complete, 1 with one line per problem.
"""
from hashlib import file_digest
from pathlib import Path
from sys import argv
import re
import tarfile


def table(path):
    return [line.split("\t") for line in path.read_text(encoding="utf-8").splitlines()
            if line and not line.startswith("#")]


def pins(tables):
    """Return the (file, size, sha256) pins and the problems of the tables."""
    sources = {row[0]: row for row in table(tables / "gnutls-sources.tsv")}
    wanted, problems = [], []
    for package, version, *_ in table(tables / "gnutls-dlls.tsv"):
        row = sources.get(package)
        if row is None or len(row) != 8:
            problems.append(f"{package}: no source entry")
        elif row[5] != version:
            problems.append(f"{package}: DLL version {version}, source version {row[5]}")
        elif not (row[6].isdigit() and re.fullmatch("[0-9a-f]{64}", row[7])):
            problems.append(f"{package}: bad size or SHA-256")
        else:
            wanted.append((f"mingw-w64-{row[1]}-{version}.src.tar.zst", int(row[6]), row[7]))
    return wanted, problems


def differs(stream, size, expected_size, sha):
    return size != expected_size or file_digest(stream, "sha256").hexdigest() != sha


def check_files(wanted, sources):
    problems = []
    if sources.is_dir():
        for name, size, sha in wanted:
            path = sources / name
            if not path.is_file():
                problems.append(f"{name}: missing")
                continue
            with path.open("rb") as stream:
                if differs(stream, path.stat().st_size, size, sha):
                    problems.append(f"{name}: size or SHA-256 differs")
        return problems
    # Members are only read, never extracted.
    with tarfile.open(sources, "r:") as archive:
        members = {Path(m.name).name: m for m in archive.getmembers() if m.isfile()}
        for name, size, sha in wanted:
            if name not in members:
                problems.append(f"{name}: missing")
            elif differs(archive.extractfile(members[name]), members[name].size, size, sha):
                problems.append(f"{name}: size or SHA-256 differs")
    return problems


def main():
    args = argv[1:]
    tables = Path(__file__).resolve().parent
    if args[:1] == ["--tables"] and len(args) > 1:
        tables, args = Path(args[1]), args[2:]
    if len(args) > 1:
        raise SystemExit(__doc__)
    wanted, problems = pins(tables)
    if args:
        problems += check_files(wanted, Path(args[0]))
    for problem in problems:
        print(f"DLL source: {problem}")
    if problems:
        raise SystemExit(1)
    print(f"DLL sources complete: {len(wanted)} packages")


if __name__ == "__main__":
    main()
