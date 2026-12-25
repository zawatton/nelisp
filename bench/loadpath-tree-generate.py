#!/usr/bin/env python3
"""Create the synthetic load-path fixture in a fresh directory."""
import argparse
from pathlib import Path


def generate(parent):
    fixture = parent.resolve() / ".emacsd-fixture"
    fixture.mkdir(parents=True)
    for root_number in range(4):
        root = fixture / "elpa" / f"root-{root_number}"
        root.mkdir(parents=True)
        for package_number in range(100):
            suffix = "-café" if package_number == 99 else ""
            package = root / f"pkg-{package_number:03d}{suffix}"
            package.mkdir()
            for leaf_number in range(9):
                leaf = package / f"lib-{leaf_number}"
                leaf.mkdir()
                for file_number in range(10):
                    (leaf / f"file-{file_number}.el").write_text(
                        ";; Synthetic package file.\n", encoding="utf-8"
                    )
            if package_number % 17 == 0:
                (package / "subdirs.el").write_text(
                    '(normal-top-level-add-to-load-path \'("lib-0"))\n',
                    encoding="utf-8",
                )
                (package / "lib-8" / ".nosearch").touch()
                (package / ".git").mkdir()
                (package / ".cache").mkdir()
        (root / "alias").symlink_to("pkg-000/lib-0", target_is_directory=True)
        (root / "dangling").symlink_to("absent", target_is_directory=True)
    (fixture / "elpa" / "root-3" / "pkg-098" / "lib-8" / "x.el").write_text(
        "(provide 'x)\n", encoding="utf-8"
    )
    return fixture


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("parent", type=Path)
    print(generate(parser.parse_args().parent))


if __name__ == "__main__":
    main()
