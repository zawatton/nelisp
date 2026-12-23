#!/usr/bin/env bash
# Provision the reusable Linux application runtimes using an existing toolchain.
set -eu
ulimit -v 8388608
emacs=$1
output=${2:-target/nelisp-app-runtime}
mkdir -p "$(dirname "$output")"
tmp=$(mktemp -d "$(dirname "$output")/.app-runtime.XXXXXX")
trap 'rm -rf "$tmp"' EXIT
candidate="$(cd "$tmp" && pwd)/nelisp-app-runtime"
NELISP_STANDALONE_TARGET=linux-x86_64 \
  NELISP_STANDALONE_READER_OUTPUT="$candidate" NELISP_PROJECT_OUTPUT="$candidate" \
  "$emacs" -Q --batch -L lisp -L src -L scripts \
  --eval '(setq load-prefer-newer t)' -l nelisp-project-build -f nelisp-project-build-runtime
strip --strip-all --keep-symbol=_start -o "$candidate-release" "$candidate"
for suffix in "" -release; do
  sha256sum < "$candidate$suffix" | cut -d' ' -f1 > "$candidate$suffix.sha256"
  mv "$candidate$suffix" "$output$suffix"
  mv "$candidate$suffix.sha256" "$output$suffix.sha256"
done
