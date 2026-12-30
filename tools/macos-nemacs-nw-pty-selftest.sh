#!/bin/sh
# scripts/macos-nemacs-nw-pty.py must pass a correct editor and fail each
# broken one.  The editors here are small stand-ins, so no runtime is needed.
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
python=${PYTHON:-python3}
work=$(mktemp -d "${TMPDIR:-/tmp}/nw-pty-selftest.XXXXXX") || exit 2
trap 'rm -rf "$work"' EXIT
cat > "$work/editor.py" <<'EOP'
import os, sys, termios, tty
fault, path = sys.argv[1], sys.argv[-1]
saved = termios.tcgetattr(0)
if fault != "cooked":
    tty.setraw(0)
text = open(path, "rb").read()
os.write(1, b"\x1b[H" + text.replace(b"\n", b"\r\n"))
if fault == "crash":
    sys.exit(3)
typed, previous = b"", b""
while True:
    key = os.read(0, 1)
    if previous == b"\x18" and key == b"\x13":
        if fault != "nosave":
            open(path, "wb").write(typed + text)
    elif previous == b"\x18" and key == b"\x03":
        break
    elif key != b"\x18":
        typed += b"\n" if key == b"\r" else key
    previous = key
if fault != "norestore":
    termios.tcsetattr(0, termios.TCSADRAIN, saved)
sys.exit(1 if fault == "status" else 0)
EOP
checked=0
failed=0
try() {                         # try WANTED-STATUS FAULT
  got=0
  "$python" "$root/scripts/macos-nemacs-nw-pty.py" --work "$work/$2" --timeout 10 \
    -- "$python" "$work/editor.py" "$2" > "$work/out" 2>&1 || got=1
  checked=$((checked + 1))
  if [ "$got" -ne "$1" ]; then
    echo "FAIL: $2: status $got, expected $1"
    head -n 5 "$work/out"
    failed=$((failed + 1))
  fi
}
try 0 none
try 1 cooked
try 1 nosave
try 1 norestore
try 1 status
try 1 crash
echo "GATE-COUNT checked=$checked findings=$failed"
[ "$failed" -eq 0 ]
