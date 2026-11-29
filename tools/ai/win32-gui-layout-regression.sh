#!/usr/bin/env bash
# Verify body text and mode-line paint survive redraws in both split leaves.
# Usage: SCRIPT WINEPREFIX EVIDENCE_DIR
set -euo pipefail
ulimit -v 8388608

if [[ $# -lt 2 || $# -gt 3 ]]; then
  echo "usage: $0 WINEPREFIX EVIDENCE_DIR [--with-display]" >&2
  exit 2
fi
prefix=$(cd "$1" && pwd)
evidence=$(mkdir -p "$2" && cd "$2" && pwd)
if [[ ${3:-} != --with-display ]]; then
  exec timeout 180 xvfb-run -a -s '-screen 0 1400x1000x24 -dpi 96' \
    "$0" "$prefix" "$evidence" --with-display
fi

wine=${WINE:-wine}
input_helper='C:/smoke-tools/win32-gui-input.exe'
export WINEPREFIX="$prefix" WINEARCH=win64 WINEDEBUG=${WINEDEBUG:--all}
export WINEDLLOVERRIDES='winemenubuilder.exe=d'
export NELISP_WIN32_GLYPH_LOG=1
cd "$WINEPREFIX/drive_c"
for _ in {1..9}; do
  printf 'LEFT LEFT LEFT LEFT LEFT LEFT\n'
done >split-left.txt
for _ in {1..9}; do
  printf 'RIGHT RIGHT RIGHT RIGHT RIGHT\n'
done >split-right.txt

"$wine" cmd /c 'C:\NeLisp\bin\nemacs-win32.cmd -Q C:\split-left.txt' \
  >"$evidence/gui.log" 2>&1 &
pid=$!
cleanup() {
  if kill -0 "$pid" 2>/dev/null; then
    wineserver -k >/dev/null 2>&1 || :
  fi
}
trap cleanup EXIT

window=
for _ in {1..320}; do
  window=$(xdotool search --onlyvisible --name '^NeLisp \(Win32\)$' 2>/dev/null | head -1 || :)
  if [[ -n "$window" ]] && grep -Fq 'WIN32-GUI-READY|backend=win32|shared-loop=t' "$evidence/gui.log"; then break; fi
  kill -0 "$pid"
  sleep .2
done
test -n "$window"
grep -Fq 'WIN32-GUI-READY|backend=win32|shared-loop=t' "$evidence/gui.log"
xdotool windowfocus --sync "$window"
"$wine" "$input_helper" --resize 800 660
sleep .5
xdotool key --delay 150 ctrl+x 3
sleep .5
xdotool key --delay 150 ctrl+x o
sleep .5
xdotool key --delay 150 ctrl+x ctrl+f
sleep .5
xdotool key ctrl+a ctrl+k
xdotool type --clearmodifiers --delay 18 'C:/split-right.txt'
xdotool key Return
for _ in {1..80}; do
  if grep -Eq 'WIN32-GUI-FIND-FILE-RESULT.*split-right.txt' "$evidence/gui.log"; then break; fi
  sleep .15
done
grep -Eq 'WIN32-GUI-FIND-FILE-RESULT.*split-right.txt' "$evidence/gui.log"
sleep .35
import -window "$window" "$evidence/right-selected.png"
left_switch='WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=other-window|buffer="split-left.txt"|'
before_left_switch=$(grep -F -c "$left_switch" "$evidence/gui.log" || :)
xdotool key --delay 150 ctrl+x o
for _ in {1..80}; do
  after_left_switch=$(grep -F -c "$left_switch" "$evidence/gui.log" || :)
  if (( after_left_switch > before_left_switch )); then break; fi
  sleep .15
done
(( after_left_switch > before_left_switch ))
import -window "$window" "$evidence/left-selected.png"
xdotool key --delay 150 ctrl+x ctrl+c
wait "$pid"
grep -Fq 'WIN32-GUI-CLOSED|error=nil' "$evidence/gui.log"

python3 - "$evidence" <<'PY' >"$evidence/receipt.txt"
import pathlib
import subprocess
import sys

directory = pathlib.Path(sys.argv[1])
passes = True
for selected in ("right", "left"):
    image = str(directory / f"{selected}-selected.png")
    width, height = map(int, subprocess.check_output(
        ["identify", "-format", "%w %h", image]
    ).split())
    frame = subprocess.check_output(
        ["convert", image, "-alpha", "off", "-colorspace", "sRGB", "-depth", "8", "rgb:-"]
    )
    assert len(frame) == width * height * 3
    center = width // 2

    def pixel(x, y):
        offset = (y * width + x) * 3
        return frame[offset:offset + 3]

    ink = [
        sum(max(pixel(x, y)) < 100 for y in range(84, 160) for x in columns)
        for columns in (range(18, 250), range(center + 12, center + 240))
    ]
    horizontal = [range(18, center - 18), range(center + 18, width - 18)]
    mode_rows = []
    for y in range(height - 100, height - 10):
        if all(
            sum(
                red == green == blue and 150 <= red <= 240
                for red, green, blue in (pixel(x, y) for x in columns)
            ) > len(columns) // 2
            for columns in horizontal
        ):
            mode_rows.append(y)
    mode_ink = [
        sum(max(pixel(x, y)) < 105 for y in mode_rows for x in columns)
        for columns in horizontal
    ]
    print(
        f"{selected}_selected left_body_ink={ink[0]} right_body_ink={ink[1]} "
        f"mode_rows={len(mode_rows)} left_mode_ink={mode_ink[0]} "
        f"right_mode_ink={mode_ink[1]}"
    )
    passes &= min(ink) >= 120 and len(mode_rows) >= 6 and min(mode_ink) >= 20
if not passes:
    sys.exit("One or more split body or mode-line regions lost its text")
print("WIN32_GUI_BOTH_SPLIT_BODIES_AND_MODE_LINES_PAINTED")
PY
cat "$evidence/receipt.txt"
