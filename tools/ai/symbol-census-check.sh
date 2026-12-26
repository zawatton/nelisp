#!/usr/bin/env bash
set -euo pipefail
repo=$(cd -- "$(dirname -- "$0")/../.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
(
  cd /tmp
  LC_ALL=C.UTF-8 TZ=UTC emacs -Q --batch \
    --eval "(setq ai-symbol-census--startup-last-coding-system-used (default-value 'last-coding-system-used) ai-symbol-census--startup-display-table (default-value 'standard-display-table))" \
    -l "$repo/tools/ai/symbol-census.el"
) > "$tmp/gnu.jsonl"
(
  cd /tmp
  LC_ALL=C.UTF-8 TZ=UTC "$repo/target/nelisp" -Q --batch \
    --eval "(setq ai-symbol-census--startup-last-coding-system-used (default-value 'last-coding-system-used))" \
    -l "$repo/tools/ai/symbol-census-load-current.el" \
    --eval "(setq ai-symbol-census--startup-display-table (default-value 'standard-display-table))" \
    -l "$repo/tools/ai/symbol-census.el"
) > "$tmp/runtime.jsonl"
python3 "$repo/tools/ai/symbol-census-compare.py" \
  --gnu "$tmp/gnu.jsonl" --runtime "$tmp/runtime.jsonl" \
  --ignore "$repo/tools/ai/symbol-census.ignore" --root "$repo"
