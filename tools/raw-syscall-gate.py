#!/usr/bin/env python3
"""Name every raw system call number that a non-Linux target can reach.

The runtime speaks the Linux x86-64 numbers.  On macOS they are calls of
libSystem (lisp/nelisp-darwin-libsystem.el); Windows translates none of them.
This gate reads the Lisp and native sources and says, for each file and number,
what macOS does with it:

  libsystem FUNCTION  the layer translates the call
  enosys              the layer knows that macOS lacks it; the caller copes
  linux-only          listed with a reason in tools/raw-syscall-linux-only.txt

A number or a path below /proc that is none of these fails the gate, and so
does a row of the list that no source needs any more.

  python3 tools/raw-syscall-gate.py [--list]
"""
import collections
import re
import subprocess
import sys

LAYER = "lisp/nelisp-darwin-libsystem.el"
ALLOW = "tools/raw-syscall-linux-only.txt"
# The layer and its tables are the translation; the row data is generated.
SKIP = {LAYER, "lisp/nelisp-darwin-abi.el", "lisp/nelisp-fxir-native-data.el"}

CALL = re.compile(
    r"\((syscall-direct|syscall-direct-store-x1|nelisp--syscall|"
    r"nelisp--syscall-path|nelisp--syscall-path-int|nelisp--syscall-path2)"
    r"\s+(#x[0-9a-fA-F]+|[0-9]+|\(|[A-Za-z][A-Za-z0-9_-]*)")
PATH = re.compile(r'"(/proc/[^"]*|/proc|/sys/[^"]*|/dev/shm[^"]*)"')
# Paths that the layer's readlink answers itself.
TRANSLATED_PATHS = ("/proc/self/exe", "/proc/self/cwd", "/proc/self/fd/%d",
                    "/proc/self/fd/")


def table(text, name):
    start = text.index("(defconst " + name)
    end = text.index('"', start)
    return text[start:end]


def layer_tables():
    with open(LAYER) as stream:
        text = stream.read()
    calls = {}
    for name in ("nelisp-darwin-libsystem--plain-calls",
                 "nelisp-darwin-libsystem--calls"):
        for number, function in re.findall(r"\((\d+) ([A-Za-z_0-9]+) \d",
                                           table(text, name)):
            calls[int(number)] = function
        for number in re.findall(r"\((\d+) nil \d", table(text, name)):
            calls[int(number)] = "lseek"
    absent = {int(n) for n in re.findall(
        r"\((\d+) \. ", table(text, "nelisp-darwin-libsystem-absent"))}
    return calls, absent


def strip_comments(text):
    return "\n".join("" if line.lstrip().startswith(";") else line
                     for line in text.split("\n"))


def constants(texts):
    """Return the numbers that the sources give to names."""
    values = collections.defaultdict(set)
    for text in texts.values():
        for name, value in re.findall(
                r"\((?:defconst|defvar|setq)\s+([a-zA-Z0-9_-]+)\s+([0-9]+)[\s)]",
                text):
            values[name].add(value)
    return {name: v.pop() for name, v in values.items() if len(v) == 1}


def sources():
    files = subprocess.run(
        ["git", "ls-files", "--", "lisp/*.el", "packages/*.el",
         "scripts/*.el"],
        capture_output=True, text=True, check=True).stdout.split()
    texts = {}
    for name in files:
        if name in SKIP or "/test/" in name or name.endswith("-test.el"):
            continue
        with open(name, errors="replace") as stream:
            texts[name] = strip_comments(stream.read())
    return texts


def sites():
    texts = sources()
    values = constants(texts)
    found = collections.Counter()
    for name, text in texts.items():
        for match in CALL.finditer(text):
            argument = match.group(2)
            if argument[0].isdigit() or argument.startswith("#x"):
                key = str(int(argument.replace("#x", "0x"), 0))
            else:
                key = values.get(argument, "dynamic")
            found[(name, key)] += 1
        for match in PATH.finditer(text):
            found[(name, match.group(1))] += 1
    return found


def allowed():
    rows = {}
    with open(ALLOW) as stream:
        for line in stream:
            line = line.strip()
            if not line or line.startswith("#"):
                continue
            name, keys, reason = [part.strip() for part in line.split("|", 2)]
            for key in keys.split():
                rows[(name, key)] = reason
    return rows


def main():
    calls, absent = layer_tables()
    rows = allowed()
    used = set()
    bad = []
    lines = []
    counts = collections.Counter()
    for (name, key), count in sorted(sites().items()):
        if (name, key) in rows:
            used.add((name, key))
            verdict = "linux-only: " + rows[(name, key)]
            counts["linux-only"] += count
        elif key.isdigit() and int(key) in calls:
            verdict = "libsystem " + calls[int(key)]
            counts["libsystem"] += count
        elif key.isdigit() and int(key) in absent:
            verdict = "enosys"
            counts["enosys"] += count
        elif key in TRANSLATED_PATHS:
            verdict = "libsystem readlink"
            counts["libsystem"] += count
        else:
            verdict = "UNHANDLED"
            bad.append(f"{name}: {key} (x{count}) reaches macOS untranslated")
        lines.append(f"{name}\t{key}\tx{count}\t{verdict}")
    for name, key in sorted(set(rows) - used):
        bad.append(f"{ALLOW}: no {key} in {name}; delete the row")
    if "--list" in sys.argv[1:]:
        print("\n".join(lines))
    print("raw-syscall-gate: " + ", ".join(
        f"{counts[k]} {k}" for k in ("libsystem", "enosys", "linux-only"))
          + f", {len(bad)} unhandled; Windows translates none")
    for message in bad:
        print("  " + message)
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
