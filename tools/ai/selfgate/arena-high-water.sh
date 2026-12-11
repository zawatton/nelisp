#!/bin/bash
# Run the arena high-water row on a baked NeLisp runtime.

set -euo pipefail
if [[ $# != 2 ]]; then
  echo "usage: $0 NELISP DUMP" >&2
  exit 2
fi
nelisp=$(realpath -e "$1") || exit 2
dump=$(realpath -e "$2") || exit 2
fixture=$(realpath "$(dirname "$0")/arena-churn.el")
work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
cd "$work"
mkdir home xdg
if ! env LC_ALL=C HOME="$work/home" XDG_CONFIG_HOME="$work/xdg" ARENA_CHURN_FIXTURE="$fixture" \
    taskset -c "${SELFGATE_CPUS:-0}" timeout 600 "$nelisp" --cold-load-from "$dump" --eval \
      '(progn (nemacs-runtime-dump-reinit) (load (getenv "ARENA_CHURN_FIXTURE") nil t t) (selfgate-arena-churn-run) (kill-emacs 0))' \
    </dev/null > out 2> err; then
  cat out err >&2
  exit 2
fi
row=$(sed -n '/^ARENA-HIGH-WATER /p' out)
pattern='^ARENA-HIGH-WATER waves=40 used-bytes=([1-9][0-9]*) post-gc-used-bytes=([1-9][0-9]*) live-after-gc-bytes=[1-9][0-9]* automatic-gcs=[0-9]+$'
if [[ ! $row =~ $pattern ]] || (( BASH_REMATCH[1] < BASH_REMATCH[2] )); then
  cat out err >&2
  echo "ARENA-HIGH-WATER did not report a complete sample" >&2
  exit 2
fi
printf '%s\n' "$row"
