#!/usr/bin/env bash
# Set EMACS, NELISP_BIN and NELISP_DUMP to select the two builds.
# Optional arguments are calls per sample and a single benchmark row.
# MODELINE_ENGINE=gnu or nelisp runs only that runtime.
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
emacs=${EMACS:-emacs-31.1}
nelisp=${NELISP_BIN:-$root/target/nelisp-dynamic}
dump=${NELISP_DUMP:-$root/build/nemacs-runtime.dump}
n=${1:-2000}
row=${2:-nil}
engine=${MODELINE_ENGINE:-both}
case $engine in gnu|nelisp|both) ;; *) exit 2 ;; esac
[[ $n =~ ^[1-9][0-9]*$ && $row =~ ^[a-z][a-z0-9-]*$ ]]
home=$(mktemp -d)
trap 'rm -r -- "$home"' EXIT

for size in 10 80; do
  for zone in unset set; do
    vars=("HOME=$home" "TMPDIR=$home" PATH=/usr/bin:/bin LC_ALL=C.UTF-8 TERM=dumb
          "NELISP_HOME=$root" "NELISP_GNU_LISP=$root/vendor/emacs-lisp")
    if [[ $zone == set ]]; then vars+=(TZ=JST-9); fi
    while (( ${#vars[@]} < size - 1 )); do
      vars+=("MODELINE_PAD_${#vars[@]}=padding")
    done
    vars+=(MODELINE_PRIMS_PRESENT=value)
    if [[ $engine != nelisp ]]; then
      printf '\nGNU Emacs (%d, TZ %s)\n' "$size" "$zone"
      env -i "${vars[@]}" "$emacs" -Q --batch -l "$root/bench/modeline-prims.el" \
        --eval "(modeline-prims-run $n '$row)" </dev/null
    fi
    if [[ $engine != gnu ]]; then
      printf '\nNeLisp (%d, TZ %s)\n' "$size" "$zone"
      env -i "${vars[@]}" "$nelisp" --cold-load-from "$dump" \
        --eval "(progn (nemacs-runtime-dump-reinit)
                       (load \"$root/bench/modeline-prims.el\" nil t t)
                       (modeline-prims-run $n '$row)
                       (kill-emacs 0))" </dev/null
    fi
  done
done
