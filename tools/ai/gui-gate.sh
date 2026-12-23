#!/bin/bash
# gui-gate.sh [-t SECONDS] [-m MARK FILE]... -- CMD...
# Run CMD under a private Xvfb and fail loudly.  Exit status:
#   0  CMD exited 0 and every MARK is in its FILE
#   2  usage
#   3  CMD ended early (non-zero status, signal or timeout)
#   4  a MARK is not in its FILE
#   97 no X display could be started
# A display number is used only when neither its socket nor its lock file
# exists, so sockets of other servers are never removed.  Every FILE is
# removed before the run so that a stale mark cannot pass.
# XVFB overrides the server program; XVFB_FIRST/XVFB_LAST the number range.
usage() { echo "usage: gui-gate.sh [-t SECONDS] [-m MARK FILE]... -- CMD..." >&2; exit 2; }
limit=600; marks=(); files=()
while [ $# -gt 0 ]; do
  case $1 in
    -t) [ $# -ge 2 ] || usage; limit=$2; shift 2;;
    -m) [ $# -ge 3 ] || usage; marks+=("$2"); files+=("$3"); shift 3;;
    --) shift; break;;
    *) usage;;
  esac
done
[ $# -gt 0 ] || usage
xpid= ; cpid=
cleanup() {
  [ -n "$cpid" ] && kill "$cpid" 2>/dev/null
  [ -n "$xpid" ] && { kill "$xpid" 2>/dev/null; wait "$xpid" 2>/dev/null; }
}
trap cleanup EXIT
trap 'exit 130' INT TERM

dn= ; tries=0
for n in $(seq "${XVFB_FIRST:-100}" "${XVFB_LAST:-9999}"); do
  [ -e /tmp/.X11-unix/X$n ] || [ -e /tmp/.X$n-lock ] && continue
  "${XVFB:-Xvfb}" :$n -screen 0 1280x900x24 -nolisten tcp </dev/null >/dev/null 2>&1 & xpid=$!
  for _ in $(seq 100); do
    kill -0 $xpid 2>/dev/null || break
    [ -e /tmp/.X11-unix/X$n ] && DISPLAY=:$n xdpyinfo >/dev/null 2>&1 && { dn=$n; break; }
    sleep 0.1
  done
  [ -n "$dn" ] && kill -0 $xpid 2>/dev/null && break
  kill $xpid 2>/dev/null; wait $xpid 2>/dev/null; xpid= ; dn=
  tries=$((tries+1)); [ $tries -ge 3 ] && break
done
[ -n "$dn" ] || { echo "gui-gate: FAIL no X display could be started (tried $tries)" >&2; exit 97; }

for f in "${files[@]}"; do rm -f -- "$f"; done
DISPLAY=:$dn timeout -k 5 "$limit" "$@" </dev/null & cpid=$!
wait $cpid; rc=$?; cpid=
[ $rc -eq 0 ] || { echo "gui-gate: FAIL tested program ended early (status $rc; 124 is the ${limit}s limit)" >&2; bad=3; }
for i in "${!marks[@]}"; do
  grep -qaF -- "${marks[$i]}" "${files[$i]}" 2>/dev/null ||
    { echo "gui-gate: FAIL ${marks[$i]} is not in ${files[$i]}" >&2; bad=${bad:-4}; }
done
exit ${bad:-0}
