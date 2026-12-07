#!/usr/bin/env python3
"""Generate a standalone load-path fixture and compile its .elc subset."""
import argparse
import json
import os
from pathlib import Path
import re
import subprocess


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("--emacs", required=True, help="GNU Emacs 31.1 executable")
    args = parser.parse_args()
    destination = args.directory.resolve()
    vendor = Path(__file__).resolve().parents[3] / "vendor/emacs-lisp"
    libraries = sorted({
        source.stem for source in vendor.rglob("*.el")
        if re.fullmatch(r"[a-z][a-z0-9-]+", source.stem)
    })
    # Spread the names over the vendor tree. All fixture bodies are synthetic.
    names = [libraries[index * len(libraries) // 150] for index in range(150)]
    directories = []
    records = []
    compiled = []
    for index, name in enumerate(names):
        package = destination / "elpa" / f"{name}-1.0"
        directory = package / "lisp" if index % 5 == 0 else package
        directories.append(package)
        if directory != package:
            directories.append(directory)
        directory.mkdir(parents=True, exist_ok=True)
        source = directory / f"{name}.el"
        feature = f"lff-fixture-{name}"
        source.write_text(
            f";;; -*- lexical-binding: t; -*-\n(provide '{feature})\n",
            encoding="utf-8",
        )
        if index % 3 != 0:
            compiled.append(str(source))
        explicit = (directory / name).relative_to(destination) if index % 5 == 0 else None
        records.append((name, feature, explicit))

    environment = dict(os.environ, LC_ALL="C")
    subprocess.run(
        [args.emacs, "-Q", "--batch", "-f", "batch-byte-compile", *compiled],
        env=environment, check=True,
    )
    # Use relative paths so an already-built fixture can be relocated.
    quote = json.dumps
    with (destination / "layout.el").open("w", encoding="utf-8") as manifest:
        print("((", file=manifest)
        for directory in directories:
            print(quote(str(directory.relative_to(destination))), file=manifest)
        print(") (", file=manifest)
        for index in range(len(records)):
            name, feature, explicit = records[(index * 67) % len(records)]
            path = quote(str(explicit)) if explicit else "nil"
            print(f"({quote(name)} {feature} {path})", file=manifest)
        print("))", file=manifest)


if __name__ == "__main__":
    main()
