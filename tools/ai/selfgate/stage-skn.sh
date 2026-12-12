#!/bin/bash
# Prepare SELFGATE_DDSKK once before running lane-selfgate.sh.
# Input is usr/share/ddskk from Debian ddskk 17.1+0.20221030-2.
set -eu
export TREE_BENCH_DDSKK_CHECKOUT=$(realpath "${1:?path to DDSKK sources}")
export TREE_BENCH_DDSKK=$(realpath -m "${SELFGATE_DDSKK:?set an unused destination directory}")
emacs=${SELFGATE_EMACS:-emacs-31.1}
export HOME=$(mktemp -d)
trap 'rm -rf "$HOME"' EXIT
"$emacs" -Q --batch -l "$(dirname "$0")/../tree-eval/stage-ddskk.el" \
  --eval '(progn
            (require (quote loaddefs-gen))
            (let ((dir (getenv "TREE_BENCH_DDSKK")))
              (loaddefs-generate dir (expand-file-name "skk-autoloads.el" dir))))'
"$emacs" -Q --batch -L "$TREE_BENCH_DDSKK" -l skk-autoloads \
  -f batch-byte-compile "$TREE_BENCH_DDSKK"/*.el
