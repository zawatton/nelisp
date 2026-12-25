#!/usr/bin/env bash
# Measure the file-attributes instruction count with an in-process no-op control.
set -euo pipefail
repo=$(pwd)
gnu=$(realpath "$1")
bin=$(realpath "$2")
dump=$(realpath "$3")
vg=$(realpath "$4")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
touch "$work/witness"
cat > "$work/ops.el" <<'EL'
;;; -*- lexical-binding: t; -*-
(defun census-ir-loop (op file)
  (let ((i 0) result)
    (while (< i 1000)
      (setq result (funcall op file))
      (setq i (1+ i)))
    result))
(defun census-ir-noop (_file) nil)
EL
HOME="$work" "$gnu" -Q --batch -f batch-byte-compile "$work/ops.el"
cat > "$work/setup.el" <<'EL'
(nemacs-runtime-dump-reinit)
(load (getenv "FS2_IR_OPS") nil t t)
(setq default-directory (getenv "FS2_IR_HOME"))
EL
cat > "$work/intervals.el" <<'EL'
(let ((file (getenv "FS2_IR_FIXTURE")))
  (unless (file-attributes file) (error "Missing generated fixture"))
  (dolist (op '(census-ir-noop file-attributes census-ir-noop file-attributes))
    (garbage-collect)
    (pcf-ir-request 0)
    (census-ir-loop op file)
    (pcf-ir-request 1)))
EL
HOME="$work" XDG_CONFIG_HOME="$work" XDG_CACHE_HOME="$work" LC_ALL=C.UTF-8 \
NELISP_HOME="$repo" PCF_SETUP="$work/setup.el" PCF_INTERVALS="$work/intervals.el" \
FS2_IR_OPS="$work/ops.elc" FS2_IR_HOME="$work/" FS2_IR_FIXTURE="$work/witness" \
"$vg" --tool=callgrind --callgrind-out-file="$work/cg" \
  "$bin" --cold-load-from "$dump" --load "$repo/tools/ai/word-heap-frames-ir-probe.el"
python3 - "$work" <<'PY'
from pathlib import Path
import re
import sys

samples = {}
for path in Path(sys.argv[1]).glob("cg.*"):
    data = path.read_text()
    if "Client Request: PCF-END\n" in data:
        part = int(re.search(r"^part: (\d+)$", data, re.M)[1])
        samples[part] = int(re.search(r"^summary: (\d+)$", data, re.M)[1])
assert len(samples) == 4, samples
values = [samples[part] for part in sorted(samples)]
print("control_Ir\tfile_attributes_Ir\tdifference_Ir_per_call")
for control, attributes in zip(values[::2], values[1::2]):
    print(f"{control}\t{attributes}\t{(attributes - control) / 1000:.3f}")
PY
