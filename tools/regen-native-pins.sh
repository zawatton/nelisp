#!/usr/bin/env bash
# Refresh every generated record that hashes the native loader or compiler.
# Run after a change to lisp/nelisp-aot-compiler.el, lisp/nelisp-native-load.el,
# lisp/nelisp-runtime-reload-abi.el or a file that the stencil generator lists.
# The order matters: the first step edits the loader that the others hash.
set -euo pipefail
cd "$(dirname "$0")/.."
run() { "${EMACS:-emacs}" -Q --batch -L lisp -L src -l "$@"; }
run scripts/nelisp-native-load-codegen-regen.el
run scripts/nelisp-native-funcall-startup-regenerate.el
# --accept-abi still refuses when one fragment byte differs.
run scripts/nelisp-native-template-generate.el --accept-abi
run scripts/nelisp-native-template-generate.el --target windows-x86_64
run scripts/nelisp-native-template-generate.el --check
run scripts/nelisp-native-template-generate.el --target windows-x86_64 --check
echo "[regen-native-pins] done"
