#!/bin/bash
# gui-owner-gate.sh TREE LABEL: one owner-config GUI run in a read-only,
# network-less sandbox on a private display; one line of result, non-zero
# on any failure.
# OWNER_GATE_DIR  fixture directory holding ht3disi.sh and hooktest/nl
# OWNER_GATE_OUT  where logs and screenshots are copied
# CPUS, OWNER_GATE_LIMIT (seconds) are optional.
[ $# -eq 2 ] || { echo "usage: gui-owner-gate.sh TREE LABEL" >&2; exit 2; }
P=${OWNER_GATE_DIR:?set OWNER_GATE_DIR}; J=${OWNER_GATE_OUT:?set OWNER_GATE_OUT}
T=$P/hooktest/nl; here=$(cd "$(dirname "$0")" && pwd)
tree=$(cd "$1" && pwd) || exit 2
mkdir -p "$J" || exit 2
ro=(); [ -d "$HOME/.emacs.d" ] && ro=(--ro-bind "$HOME/.emacs.d" "$HOME/.emacs.d")
ulimit -v 8388608 || exit 2
"$here/gui-gate.sh" -t "${OWNER_GATE_LIMIT:-200}" \
  -m INIT-DONE "$T/drv.txt" -m "STEP2 done" "$T/rebuild.log" -- \
  taskset -c "${CPUS:-29,30}" \
  bwrap --ro-bind / / --dev /dev --ro-bind "$P" "$P" --bind "$T" "$T" \
  --proc /proc --tmpfs /tmp --bind /tmp/.X11-unix /tmp/.X11-unix "${ro[@]}" \
  --unshare-net -- "$P/ht3disi.sh" "$tree/bin/nemacs" "$T" > "$J/b$2.log" 2>&1
rc=$?
[ $rc -eq 0 ] || { echo "$2: FAIL (status $rc) $(grep -a '^gui-gate:' "$J/b$2.log" | tr '\n' ' ')"; exit $rc; }
cp "$T/rebuild.log" "$J/rebuild$2.log" && cp "$T/shot-bis.png" "$J/shot$2.png" ||
  { echo "$2: FAIL result files are missing"; exit 4; }
echo "$2: $(grep -aE 'STEP (up|insert)|STEP2 insert' "$J/rebuild$2.log" | tr '\n' ' ') first=$(grep -a -m1 'redisplay-redisplay-window' "$J/rebuild$2.log" | awk '{print $3}')"
