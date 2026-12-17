#!/usr/bin/env python3
"""Validate a complete pinned Ir control and emit its comparison table."""

import argparse
import hashlib
import json
from pathlib import Path
import re
import sys


def digest(path):
    h = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def validate(baseline, control, base, manifest_path, pin_root, shared_root=None, ddskk_root=None):
    expected = [line.split("\t") for line in baseline.read_text().splitlines()
                if line and not line.startswith("#")]
    raw = control.read_bytes()
    rows = [line.split("\t") for line in raw.decode().splitlines()
            if line and not line.startswith("#")]
    if not expected or len(rows) != len(expected):
        raise ValueError("control must contain the complete baseline row set")
    normalized = []
    seen = set()
    for wanted, row in zip(expected, rows):
        if len(wanted) not in (3, 4) or len(row) != 8:
            raise ValueError("malformed baseline or control row")
        name, count, old = wanted[:3]
        if not name or name in seen or row[1:4] != wanted[:3]:
            raise ValueError("control order, iterations, or recorded baseline changed")
        seen.add(name)
        repeat, n, per, seconds, a, b = map(
            int, (row[0], row[2], row[4], row[5], row[6], row[7]))
        if (repeat != 1 or n <= 0 or int(old) <= 0 or per <= 0
                or seconds < 0 or a < 0 or b <= a or per != (b - a) // n):
            raise ValueError(f"invalid positive counters for {name}")
        normalized.append("\t".join([name, count, str(per), *wanted[3:]]))

    manifest = json.loads(manifest_path.read_text())
    if not isinstance(manifest, dict):
        raise ValueError("control manifest must be an object")
    artifacts = manifest.get("pin_artifacts", {})
    if not isinstance(artifacts, dict):
        raise ValueError("pin_artifacts must be an object")
    if (manifest.get("base") != base
            or not re.fullmatch(r"[0-9a-f]{40}", base)
            or not {"target/nelisp", "build/nemacs-runtime.dump"} <= artifacts.keys()):
        raise ValueError("control manifest does not name this base and its runtime")
    pin_root = pin_root.resolve()
    sidecars = {str(path.relative_to(pin_root))
                for path in pin_root.rglob("*.elc") if path.is_file()}
    if not sidecars or not sidecars <= artifacts.keys():
        raise ValueError("control manifest omits the pin's bytecode sidecars")
    if "gelc" in seen and not any(name.endswith("/nelisp-gui-pango.elc")
                                   for name in sidecars):
        raise ValueError("gelc requires the pinned GUI Pango sidecar")
    for name, expected_hash in artifacts.items():
        path = Path(name)
        if (path.is_absolute() or ".." in path.parts
                or not re.fullmatch(r"[0-9a-f]{64}", expected_hash)
                or not (pin_root / path).resolve().is_relative_to(pin_root)
                or digest(pin_root / path) != expected_hash):
            raise ValueError(f"pinned control artifact changed: {name}")
    # The pin's cold image can autoload GNU libraries from the shared tree.
    # Authenticating only its embedded sidecars misses changes to those inputs.
    shared_count = 0
    if shared_root is not None:
        shared_root = shared_root.resolve()
        shared = manifest.get("shared_artifacts")
        required = {str(p.relative_to(shared_root))
                    for p in (shared_root / "vendor/emacs-lisp").rglob("*.elc")
                    if p.is_file()}
        if seen & {"skn", "skjs"}:
            if ddskk_root is None or not ddskk_root.is_dir():
                raise ValueError("control requires its compiled DDSKK fixture")
            ddskk_root = ddskk_root.resolve()
            if not ddskk_root.is_relative_to(shared_root):
                raise ValueError("DDSKK fixture is outside the shared root")
            required.update(str(p.relative_to(shared_root)) for p in ddskk_root.rglob("*")
                            if p.is_file() and p.suffix in {".el", ".elc"})
            if not (ddskk_root / "skk.elc").is_file():
                raise ValueError("DDSKK fixture bytecode is missing")
        if not required or not isinstance(shared, dict) or not required <= shared.keys():
            raise ValueError("control omits shared GNU/fixture inputs")
        for name, expected_hash in shared.items():
            path = Path(name)
            if (path.is_absolute() or ".." in path.parts
                    or not re.fullmatch(r"[0-9a-f]{64}", expected_hash)
                    or not (shared_root / path).resolve().is_relative_to(shared_root)
                    or digest(shared_root / path) != expected_hash):
                raise ValueError(f"shared control artifact changed: {name}")
        shared_count = len(shared)
    metadata = dict(checked=len(rows), shared_files=shared_count, base=base,
                    control_sha256=hashlib.sha256(raw).hexdigest(),
                    manifest_sha256=digest(manifest_path),
                    binary_sha256=artifacts["target/nelisp"],
                    dump_sha256=artifacts["build/nemacs-runtime.dump"])
    return normalized, metadata


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("baseline", "control", "manifest", "pin-root", "out"):
        parser.add_argument("--" + name, required=True, type=Path)
    parser.add_argument("--base", required=True)
    parser.add_argument("--shared-root", type=Path)
    parser.add_argument("--ddskk-root", type=Path)
    args = parser.parse_args()
    try:
        rows, metadata = validate(args.baseline, args.control, args.base,
                                  args.manifest, args.pin_root, args.shared_root, args.ddskk_root)
        args.out.write_text("\n".join(rows) + "\n")
    except (OSError, ValueError, TypeError, KeyError) as error:
        print(f"ir control: FAIL {error}", file=sys.stderr)
        return 2
    print(json.dumps(metadata, sort_keys=True))
    return 0


if __name__ == "__main__":
    sys.exit(main())
