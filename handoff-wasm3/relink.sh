#!/bin/bash
# Byte-compile the emitter, reload it in the daemon `wasm' and link to $1.
# The daemon must hold the collected IR (see HANDOFF.md).
cd "$(dirname "$0")/.." || exit 1
R=$PWD
T=${WASM_TMP:-/tmp/wasm3}; mkdir -p "$T"; export T
emacs -Q --batch -L lisp -L src --eval '(setq byte-compile-dest-file-function (lambda (_) (expand-file-name "nelisp-wasm-unit.elc" (getenv "T"))))' -f batch-byte-compile lisp/nelisp-wasm-unit.el
emacsclient -s wasm --eval "(progn (load \"$T/nelisp-wasm-unit.elc\") (load \"$R/scripts/nelisp-wasm-build.el\") (load \"$R/handoff-wasm3/reop.el\") (condition-case e (nelisp-wasm-build-link \"$1\" t) (error (list 'ERR e))))"
