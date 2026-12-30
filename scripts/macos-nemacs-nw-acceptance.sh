#!/bin/sh
# The acceptance stage of the terminal editor: start `bin/nemacs-nw -Q FILE'
# in a pseudo terminal, type, save and quit; check the file, the exit status
# and the terminal settings.  Runs on macOS and on Linux.
#
#   sh scripts/macos-nemacs-nw-acceptance.sh [-o LOG] [READER]
#
# READER defaults to target/nelisp-macos.  The editor starts from a runtime
# dump made by READER itself:
#   NEMACS_NW_DUMP=FILE    use this dump
#   otherwise              bake one from NEMACS_NW_BUNDLE (default
#                          build/nemacs-bootstrap.el, made by
#                          `make -f mk/emacs-lib.mk build/nemacs-bootstrap.el')
# NEMACS_NW_TIMEOUT is the limit in seconds for the start (default 180),
# NEMACS_NW_BAKE_TIMEOUT that of each stage of a bake (default 900s).
# Needs python3 (3.8 or later).
set -u

log=
if [ "${1:-}" = "-o" ]; then log=$2; shift 2; fi
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
reader=${1:-$root/target/nelisp-macos}
[ -n "$log" ] || log=$PWD/nemacs-nw-acceptance.log
: > "$log" || { echo "cannot write $log" >&2; exit 2; }
case $reader in /*) ;; *) reader=$PWD/$reader ;; esac

say() { echo "$*" | tee -a "$log"; }
fail() {
  say "FAIL: nemacs -nw: $*"
  say "GATE-COUNT checked=1 findings=1"
  exit 1
}

work=$(mktemp -d "${TMPDIR:-/tmp}/nemacs-nw.XXXXXX") || exit 2
trap 'rm -rf "$work"' EXIT

[ -x "$reader" ] || fail "there is no executable reader at $reader"
python=${PYTHON:-python3}
"$python" -c 'import pty, sys; sys.exit(sys.version_info < (3, 8))' >> "$log" 2>&1 ||
  fail "$python 3.8 or later is needed"

# The launcher says `env bash'; on a Mac that must be the bash 3.2 of the
# system, whatever else is installed.
mkdir "$work/bin" && ln -s /bin/bash "$work/bin/bash" || exit 2
PATH=$work/bin:$PATH
export PATH
/bin/bash --version 2>/dev/null | head -n 1 >> "$log"

dump=${NEMACS_NW_DUMP:-}
if [ -z "$dump" ]; then
  bundle=${NEMACS_NW_BUNDLE:-$root/build/nemacs-bootstrap.el}
  [ -r "$bundle" ] || fail "no NEMACS_NW_DUMP and no bootstrap bundle at $bundle"
  dump=$work/nemacs-terminal-runtime.dump
  say "baking the terminal runtime dump with $reader"
  (cd "$root" && ulimit -s hard 2>/dev/null
   cd "$root" &&
   "$python" tools/dev/nemacs-runtime-dump.py --terminal --home "$root" \
     --binary "$reader" --bundle "$bundle" --output "$dump" \
     --preload scripts/nemacs-runtime-process-preload.el \
               scripts/nemacs-runtime-frame-tab-preload.el \
               scripts/nemacs-runtime-image-preload.el \
     --reinit scripts/nemacs-runtime-dump-reinit.el \
     --cache "$work/dump-cache" --cache-bytes 2147483648 \
     --timeout "${NEMACS_NW_BAKE_TIMEOUT:-900s}") >> "$log" 2>&1 ||
    { tail -n 20 "$log"; fail "the bake of the runtime dump failed"; }
fi
[ -r "$dump" ] || fail "the runtime dump is not readable: $dump"
case $dump in /*) ;; *) dump=$PWD/$dump ;; esac

status=0
NEMACS_NELISP=$reader NEMACS_RUNTIME_DUMP=$dump NEMACS_DISABLE_COLD_CACHE=1 \
  "$python" "$root/scripts/macos-nemacs-nw-pty.py" --work "$work/session" \
  --timeout "${NEMACS_NW_TIMEOUT:-180}" -- "$root/bin/nemacs-nw" -Q \
  > "$work/out" 2>&1 || status=1
cat "$work/out" | tee -a "$log"
if [ "$status" -eq 0 ]; then
  say "GATE-COUNT checked=1 findings=0"
else
  say "GATE-COUNT checked=1 findings=1"
fi
exit "$status"
