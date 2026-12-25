#!/usr/bin/env bash
# Provision the reusable Linux application runtimes using an existing toolchain.
set -eu
ulimit -v 8388608
emacs=$1
target=${3:-linux-x86_64}
case "$target" in
  linux-x86_64) extension= ;;
  windows-x86_64) extension=.exe ;;
  *) echo "Unsupported application runtime target: $target" >&2; exit 2 ;;
esac
output=${2:-target/nelisp-app-runtime$extension}
mkdir -p "$(dirname "$output")"
tmp=$(mktemp -d "$(dirname "$output")/.app-runtime.XXXXXX")
trap 'rm -rf "$tmp"' EXIT
candidate="$(cd "$tmp" && pwd)/nelisp-app-runtime"
NELISP_STANDALONE_TARGET="$target" \
  NELISP_STANDALONE_READER_OUTPUT="$candidate" NELISP_PROJECT_OUTPUT="$candidate" \
  "$emacs" -Q --batch -L lisp -L src -L scripts \
  --eval '(setq load-prefer-newer t)' -l tools/nelisp-project-runtime.el -f nelisp-project-build-runtime
if [ "$target" = linux-x86_64 ]; then
  strip --strip-all --keep-symbol=_start -o "$candidate-release" "$candidate"
else
  # The PE writer already emits an image without a COFF symbol table.
  chmod 755 "$candidate"
  cp -p "$candidate" "$candidate-release"
fi
for suffix in "" -release; do
  name="${output%$extension}$suffix$extension"
  sha256sum < "$candidate$suffix" | cut -d' ' -f1 > "$candidate$suffix.sha256"
  mv "$candidate$suffix" "$name"
  mv "$candidate$suffix.sha256" "$name.sha256"
done
