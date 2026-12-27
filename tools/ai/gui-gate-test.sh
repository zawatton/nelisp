#!/bin/bash
# Self-test of gui-gate.sh with stub programs.  Usage: gui-gate-test.sh
here=$(cd "$(dirname "$0")" && pwd); d=$(mktemp -d) || exit 2; fail=0
check() { # NAME WANTED-STATUS COMMAND...
  local name=$1 want=$2; shift 2
  "$@" > "$d/$name.log" 2>&1; local got=$?
  [ $got -eq $want ] || { fail=1; echo "not ok $name: want $want got $got"; cat "$d/$name.log"; return; }
  echo "ok $name ($got) $(grep -a -m1 FAIL "$d/$name.log")"
}
g=$here/gui-gate.sh
check normal 0 "$g" -m INIT-DONE "$d/out" -- sh -c 'xdpyinfo >/dev/null && echo INIT-DONE > "$1"' x "$d/out"
check no-display 97 env XVFB=/bin/false "$g" -m INIT-DONE "$d/out" -- true
check early-end 3 "$g" -m INIT-DONE "$d/out" -- sh -c 'echo INIT-DONE > "$1"; exit 7' x "$d/out"
check no-init-done 4 "$g" -m INIT-DONE "$d/out" -- sh -c 'echo started > "$1"' x "$d/out"
echo INIT-DONE > "$d/out"
check stale-mark 4 "$g" -m INIT-DONE "$d/out" -- true
check timeout 3 "$g" -t 1 -m INIT-DONE "$d/out" -- sleep 20
rm -rf -- "$d"
exit $fail
