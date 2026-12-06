#!/usr/bin/env python3
"""Measure r58 value-path Ir with Callgrind and GNU-produced bytecode.

Pass the built standalone binary, GNU Emacs, and a fresh output directory.
Keep the raw profiles for attribution. See Doc 252 for interpretation.
"""
import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess

OPERATIONS = {
    "control": ("i", "(1- n)"),
    "call": ("(funcall vr-target i)", "(1- n)"),
    "arithmetic": ("(+ i 17)", "(+ n 16)"),
    "cons": ("(cons i nil)", "(list (1- n))"),
    "observe": ("(vr-read-special)", "37"),
    "specbind": ("(let ((vr-special i)) (vr-read-special))", "(1- n)"),
    "variable": ("vr-special", "37"),
}
HELPERS = re.compile(
    r"^(nl_(val_(load|clone_into|clone_legacy)|vci_.*|sci_.*|sexp_clone_into|"
    r"abi_word_to_rc|word_canon(_view)?|sym_view_into)|"
    r"wf_bytecode_w_view_into|wf_write_int_w)$"
)
COLLECTORS = {"nl_gc_collect_recorded_mark_sweep_body", "bf_garbage_collect_snapshot_w"}


def symbols(binary):
    result = {}
    for line in subprocess.check_output(["nm", "-n", binary], text=True).splitlines():
        fields = line.split()
        if len(fields) == 3 and fields[1] in ("t", "T"):
            result[int(fields[0], 16)] = fields[2]
    return result


def profile(path, names, boundary):
    ir = None
    own = {}
    function = ""
    edge = False
    lines = path.read_text().splitlines()
    if f"desc: Trigger: --dump-after={boundary}" not in lines:
        raise ValueError(f"missing sample boundary in {path}")
    for line in lines:
        if line.startswith("summary: "):
            ir = int(line.split()[1])
        elif line.startswith("fn="):
            function = line[3:]
            address = re.match(r"^0x([0-9a-f]+)", function)
            if address:
                function = names.get(int(address[1], 16), function)
            if function in COLLECTORS:
                raise ValueError(f"collection ran during a measured interval: {path}")
        elif line.startswith("calls="):
            edge = True
        elif re.match(r"^[*+\-0-9]", line):
            if not edge and HELPERS.fullmatch(function):
                own[function] = own.get(function, 0) + int(line.split()[-1])
            edge = False
    if ir is None or ir <= 0:
        raise ValueError(f"missing Ir in {path}")
    return ir, own


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary", type=lambda path: Path(path).resolve())
    parser.add_argument("gnu", type=lambda path: Path(path).resolve())
    parser.add_argument("out", type=lambda path: Path(path).resolve())
    parser.add_argument("--iterations", type=int, default=2000)
    parser.add_argument("--valgrind", default="valgrind")
    args = parser.parse_args()
    if args.iterations < 2:
        parser.error("--iterations must be at least 2")
    args.out.mkdir(parents=True)
    env = {key: os.environ[key] for key in ("PATH", "VALGRIND_LIB") if key in os.environ}
    for key in ("HOME", "XDG_CACHE_HOME", "XDG_CONFIG_HOME", "TMPDIR"):
        directory = args.out / key.lower()
        directory.mkdir()
        env[key] = str(directory)
    env.update(LC_ALL="C", NELISP_FX_DISABLE="1")
    names = symbols(args.binary)
    marker = next(f"0x{addr:016x}" for addr, name in names.items() if name == "bf_arena_stats_w")
    source = args.out / "functions.el"
    source.write_text(
        ";;; -*- lexical-binding: t -*-\n"
        "(defvar vr-target #'identity)\n(defvar vr-special 37)\n"
        "(defun vr-read-special () vr-special)\n"
        + "".join(
            f"(defun vr-{op} (n) (let ((i 0) result) "
            f"(while (< i n) (setq result {expr}) (setq i (1+ i))) result))\n"
            for op, (expr, _) in OPERATIONS.items()
        )
    )
    compiler = Path(__file__).with_name("prim-callfloor-check.py")
    compiled = args.out / "compiled.el"
    # Use the established bytecode serializer in a process with the probe environment.
    subprocess.run(
        ["python3", "-B", "-c",
         "import runpy,sys; d=runpy.run_path(sys.argv[1]); "
         "d['compile_forms'](*map(d['Path'], sys.argv[2:]))",
         str(compiler), str(source), str(compiled), str(args.gnu)],
        env=env, check=True,
    )
    artifacts = [args.binary, args.gnu, source, compiled]
    for suffix in (".cold", ".artifact.cold", ".native-startup.el"):
        companion = Path(str(args.binary) + suffix)
        if companion.exists():
            artifacts.append(companion)
    (args.out / "identity.json").write_text(json.dumps({
        "iterations": args.iterations,
        "sha256": {str(p): hashlib.sha256(p.read_bytes()).hexdigest() for p in artifacts},
        "valgrind": subprocess.check_output([args.valgrind, "--version"], env=env, text=True).strip(),
    }, indent=2) + "\n")
    rows = []
    for mode, program in (("tree", source), ("bytecode", compiled)):
        driver = args.out / f"{mode}.el"
        driver.write_text(
            ";;; -*- lexical-binding: t -*-\n"
            f"(load {json.dumps(str(program))} nil t)\n"
            f"(unless (eq (byte-code-function-p (symbol-function 'vr-call)) "
            f"{'t' if mode == 'bytecode' else 'nil'}) (error \"Wrong function representation\"))\n"
            "(setq gc-cons-threshold 1000000000)\n(garbage-collect)\n(nelisp--arena-stats)\n"
            + "".join(
                f"(let ((n {args.iterations})) "
                f"(unless (equal (vr-{op} n) {expected}) (error \"Failed {op}\")))\n"
                f"(princ \"VR {op}\\n\")\n(nelisp--arena-stats)\n"
                for op, (_, expected) in OPERATIONS.items()
            )
            + "(kill-emacs 0)\n"
        )
        stem = args.out / f"{mode}.cg"
        command = [
            args.valgrind, "--tool=callgrind", "--error-exitcode=97",
            "--compress-strings=no", "--compress-pos=no", f"--dump-after={marker}",
            f"--callgrind-out-file={stem}", str(args.binary), "--load", str(driver),
        ]
        (args.out / f"{mode}.command.json").write_text(json.dumps(command) + "\n")
        with (args.out / f"{mode}.out").open("w") as out, (args.out / f"{mode}.err").open("w") as err:
            subprocess.run(command, env=env, stdout=out, stderr=err, check=True, timeout=300)
        actual = (args.out / f"{mode}.out").read_text().splitlines()
        if [line for line in actual if line.startswith("VR ")] != [f"VR {op}" for op in OPERATIONS]:
            raise ValueError(f"wrong completion markers for {mode}: {actual}")
        stderr = (args.out / f"{mode}.err").read_text().splitlines()
        if any(line and not line.startswith("==") for line in stderr):
            raise ValueError(f"unexpected runtime stderr in {mode}")
        if len(list(args.out.glob(f"{mode}.cg.*"))) != len(OPERATIONS) + 1:
            raise ValueError(f"wrong number of sample boundaries for {mode}")
        controls = {}
        for i, op in enumerate(OPERATIONS, 2):
            raw = Path(f"{stem}.{i}")
            ir, helper = profile(raw, names, marker)
            if op in ("control", "observe"):
                controls[op] = ir, sum(helper.values())
            control = "observe" if op == "specbind" else "control"
            control_ir, control_helper = controls[control]
            rows.append([mode, op, ir, (ir - control_ir) / args.iterations,
                         (sum(helper.values()) - control_helper) / args.iterations,
                         json.dumps(helper, sort_keys=True)])
    with (args.out / "ir.tsv").open("w", newline="") as output:
        writer = csv.writer(output, delimiter="\t", lineterminator="\n")
        writer.writerow(["mode", "op", "gross_ir", "delta_ir_per_op",
                         "helper_self_delta_ir_per_op", "helper_self_raw"])
        writer.writerows(rows)


if __name__ == "__main__":
    main()
