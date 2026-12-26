#!/usr/bin/env bash
set -euo pipefail
repo=$(cd -- "$(dirname -- "$0")/../.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
(
  cd /tmp
  LC_ALL=C.UTF-8 TZ=UTC emacs -Q --batch -l "$repo/tools/ai/symbol-census.el"
) > "$tmp/gnu.jsonl"
(
  cd /tmp
  LC_ALL=C.UTF-8 TZ=UTC "$repo/target/nelisp" -Q --batch -l "$repo/packages/emacs-lib-core/src/emacs-c-vars-gnu.el" -l "$repo/tools/ai/symbol-census.el"
) > "$tmp/runtime.jsonl"
python3 "$repo/tools/ai/symbol-census-compare.py" \
  --gnu "$tmp/gnu.jsonl" --runtime "$tmp/runtime.jsonl" \
  --ignore "$repo/tools/ai/symbol-census.ignore" --root "$repo"
