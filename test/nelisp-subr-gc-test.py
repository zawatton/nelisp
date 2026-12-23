#!/usr/bin/env python3
"""Exercise kind-20 view roots in an unstripped Linux standalone reader."""

import argparse
import os
from pathlib import Path
import resource
import subprocess
import tempfile


SYMBOLS = {
    "nl_arena_base",
    "nl_compact_insert",
    "nl_compact_move_step",
    "nl_compact_rw_legacy_slot",
    "nl_compact_table_init",
    "nl_gc_collect_from_recorded_roots",
    "nl_gc_stats",
    "nl_root_pin_begin_v2",
    "nl_root_pin_end_v2",
    "nl_root_pin_reserve_v2",
}
ROOT = Path(__file__).resolve().parents[1]


def run(binary, case, image, addresses):
    environment = dict(os.environ, **addresses, NELISP_NO_RUNTIME_DUMP="1",
                       SUBROBJ1_CASE=case)
    if image is not None:
        environment["SUBROBJ1_IMAGE"] = str(image)
    command = [str(binary)]
    if case == "restore":
        command.extend(["--cold-load-from", str(image)])
    command.extend(["--load", str(ROOT / "test/nelisp-subr-gc-driver.el")])
    result = subprocess.run(command, cwd=ROOT, env=environment,
                            capture_output=True, text=True, timeout=240)
    if result.returncode or "SUBROBJ1-COLLECTOR-PASS" not in result.stdout.splitlines():
        raise SystemExit(f"{case}: exit {result.returncode}\n{result.stdout}{result.stderr}")
    print(f"{case}: PASS", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary", type=Path)
    parser.add_argument("--case", choices=("collect", "compact", "round-trip"))
    args = parser.parse_args()
    binary = args.binary.resolve()
    soft, hard = resource.getrlimit(resource.RLIMIT_AS)
    limit = 8388608 * 1024
    resource.setrlimit(resource.RLIMIT_AS,
                       (limit if soft == resource.RLIM_INFINITY else min(soft, limit), hard))
    addresses = {}
    for line in subprocess.check_output(["nm", str(binary)], text=True).splitlines():
        fields = line.split()
        if len(fields) == 3 and fields[2] in SYMBOLS:
            addresses[fields[2]] = str(int(fields[0], 16))
    if missing := SYMBOLS - addresses.keys():
        raise SystemExit(f"Required native symbols are missing: {', '.join(sorted(missing))}")

    for case in ("collect", "compact"):
        if args.case in (None, case):
            run(binary, case, None, addresses)
    if args.case in (None, "round-trip"):
        output = ROOT / "target"
        output.mkdir(exist_ok=True)
        with tempfile.TemporaryDirectory(prefix="subr-gc-", dir=output) as directory:
            image = Path(directory) / "runtime.dump"
            run(binary, "dump", image, addresses)
            if not image.is_file() or not image.stat().st_size:
                raise SystemExit("No runtime image was written")
            run(binary, "restore", image, addresses)


if __name__ == "__main__":
    main()
