#!/bin/bash
# Exercise the reader and artifact compiler with a fresh home and no dump.
set -eu
export NELISP_NO_RUNTIME_DUMP=1

root=$1
binary=$2
work=$(mktemp -d "${TMPDIR:-/tmp}/bare-boot.XXXXXX")
trap 'rm -rf "$work"' EXIT

run() (
  cd "$1/cwd"
  export HOME="$1/home" TMPDIR="$1/tmp"
  export XDG_CACHE_HOME="$HOME/.cache" XDG_CONFIG_HOME="$HOME/.config"
  export XDG_DATA_HOME="$HOME/.local/share"
  unset NELISP_HOME
  shift
  timeout --kill-after=5 180s "$binary" "$@" </dev/null
)

status=0
row=$work/cl-subseq
mkdir -p "$row"/{home,tmp,cwd}
if run "$row" --eval '(progn (prin1 (cl-subseq "abc" 1)) (terpri)
                             (when (featurep (quote help-mode))
                               (error "cl-subseq loaded help-mode"))
                             (kill-emacs 0))' >"$row/out" 2>"$row/err" &&
   printf '"bc"\n' | cmp -s - "$row/out"; then
  echo 'PASS bare-cl-subseq'
else
  echo 'FAIL bare-cl-subseq'
  cat "$row/out" "$row/err"
  status=1
fi

for kind in nelc neln; do
  row=$work/$kind
  mkdir -p "$row"/{home,tmp,cwd}
  cp "$root/packages/nl-ffi/src/nl-ffi-memory.el" "$row/cwd/"
  if run "$row" compile-elisp-artifacts --kind "$kind" nl-ffi-memory.el >"$row/out" 2>"$row/err" &&
     grep -Fxq "compiled=1 failed=0 kind=$kind" "$row/out" &&
     test -s "$row/cwd/nl-ffi-memory.el.$kind"; then
    echo "PASS bare-compile-$kind"
  else
    echo "FAIL bare-compile-$kind"
    cat "$row/out" "$row/err"
    status=1
  fi
done
exit "$status"
