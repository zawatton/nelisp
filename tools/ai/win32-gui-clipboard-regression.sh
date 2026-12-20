#!/usr/bin/env bash
# Prove both Win32 clipboard directions with an independent Wine peer.
# Usage: tools/ai/win32-gui-clipboard-regression.sh [OUTPUT_DIR] [STOCK_RUN_DIR]
# Set MINGW_CC to the Win64 MinGW-w64 compiler and WINE to the Wine executable.
set -euo pipefail
ulimit -v 8388608

root=$(git rev-parse --show-toplevel)
out=${1:-"$root/target/win32-gui-clipboard"}
stock_run=${2:-}
mkdir -p "$out"
out=$(cd "$out" && pwd)
cc=${MINGW_CC:-x86_64-w64-mingw32-gcc}
wine=${WINE:-wine}
for tool in "$cc" "$wine" xvfb-run wineserver git; do
  command -v "$tool" >/dev/null || { echo "missing dependency: $tool" >&2; exit 2; }
done
if [[ -n "$stock_run" ]]; then
  for tool in xdotool python3; do
    command -v "$tool" >/dev/null || { echo "missing dependency: $tool" >&2; exit 2; }
  done
fi
prefix="$out/wine-prefix"
if [[ -n "$stock_run" ]]; then
  stock_run=$(cd "$stock_run" && pwd)
  prefix="$stock_run/wine-prefix"
fi
dist="$prefix/drive_c/clipboard"
mkdir -p "$dist"
export WINEPREFIX="$prefix" WINEARCH=win64 WINEDEBUG=${WINEDEBUG:--all} LC_ALL=C.UTF-8
cleanup() {
  rc=$?
  if (( rc != 0 )); then wineserver -k >/dev/null 2>&1 || true; fi
}
trap cleanup EXIT

helper="$dist/win32-gui-clipboard-peer.exe"
current_dll="$dist/current-bridge.dll"
old_dll="$dist/pre-clipboard-bridge.dll"
"$cc" -municode -std=c11 -O2 -Wall -Wextra -Werror \
  tools/ai/win32-gui-clipboard-peer.c -o "$helper" -luser32 -lgdi32
"$cc" -std=c11 -O2 -Wall -Wextra -Werror -shared \
  packages/nelisp-gui-win32/src/nelisp-gui-win32.c \
  -o "$current_dll" -luser32 -lgdi32
git show HEAD:packages/nelisp-gui-win32/src/nelisp-gui-win32.c >"$out/pre-clipboard.c"
"$cc" -std=c11 -O2 -Wall -Wextra -Werror -shared \
  "$out/pre-clipboard.c" -o "$old_dll" -luser32 -lgdi32
sha256sum packages/nelisp-gui-win32/src/nelisp-gui-win32.c \
  packages/nelisp-gui-win32/src/nelisp-gui-win32.el \
  tools/ai/win32-gui-clipboard-peer.c tools/ai/win32-gui-input.c \
  tools/ai/win32-gui-clipboard-regression.sh >"$out/source.sha256"

log="$out/result.log"
rm -f "$log"
xvfb-run -a bash -euo pipefail -c '
  helper=$1
  current=$2
  old=$3
  log=$4
  root=$6
  cc=$7
  wineboot -u >/dev/null 2>&1
  wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --set-peer >>"$log"
  status=0
  wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --bridge-get "C:\\clipboard\\pre-clipboard-bridge.dll" >>"$log" 2>&1 || status=$?
  [[ $status == 11 ]] || { echo "OLD_CONTROL_UNEXPECTED_STATUS=$status" >>"$log"; exit 10; }
  echo "CLIPBOARD_OLD_BRIDGE_RED|missing-export-status=11" >>"$log"
  wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --bridge-failure-probe "C:\\clipboard\\current-bridge.dll" >>"$log"
  wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --set-peer >>"$log"
  wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --bridge-get "C:\\clipboard\\current-bridge.dll" >>"$log"
  wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --bridge-set "C:\\clipboard\\current-bridge.dll" >>"$log"
  wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --check-bridge >>"$log"
  wineserver -w
  tr -d "\\r" <"$log" | grep -Fxq CLIPBOARD_PEER_SET_PASS
  tr -d "\\r" <"$log" | grep -Fqx "CLIPBOARD_OLD_BRIDGE_RED|missing-export-status=11"
  tr -d "\\r" <"$log" | grep -Fxq CLIPBOARD_EMPTY_READ_NEGATIVE_PASS
  tr -d "\\r" <"$log" | grep -Fxq CLIPBOARD_LOCKED_READ_NEGATIVE_PASS
  tr -d "\\r" <"$log" | grep -Fxq CLIPBOARD_BRIDGE_GET_PASS
  tr -d "\\r" <"$log" | grep -Fxq CLIPBOARD_BRIDGE_SET_PASS
  tr -d "\\r" <"$log" | grep -Fxq CLIPBOARD_PEER_CHECK_BRIDGE_PASS
  printf "%s\\n" "WIN32_GUI_CLIPBOARD_PEER_PASS" >>"$log"
  if [[ -n "$5" ]]; then
    stock_run=$5
    fixture="$stock_run/wine-prefix/drive_c/clipboard/clipboard-fixture.txt"
    launcher_dir="$stock_run/wine-prefix/drive_c/clipboard/bin"
    source_dir="$stock_run/wine-prefix/drive_c/clipboard/src"
    input_helper="$stock_run/wine-prefix/drive_c/smoke-tools/win32-gui-input.exe"
    mkdir -p "$launcher_dir" "$source_dir"
    test -s "$stock_run/wine-prefix/drive_c/NeLisp/bin/nelisp.exe"
    test -s "$stock_run/wine-prefix/drive_c/NeLisp/bin/nemacs-win32.dump"
    cp bin/nemacs-win32.cmd "$launcher_dir/"
    python3 - "$root/bin/nemacs-win32-start.el" \
      "$launcher_dir/nemacs-win32-start.el" "$source_dir/nelisp-gui-win32.el" <<PY
from pathlib import Path
import sys
source, startup, frontend = map(Path, sys.argv[1:])
startup_text = source.read_text(encoding="utf-8")
needle = "  (require " + chr(39) + "nemacs-main)"
startup_text = startup_text.replace(
    needle,
    "  (load-file \"C:/clipboard/src/nelisp-gui-win32.el\")\n" + needle,
    1,
)
if startup_text == source.read_text(encoding="utf-8"):
    raise SystemExit("could not insert the clipboard frontend source load")
startup.write_text(startup_text, encoding="utf-8")
frontend.write_bytes(Path("packages/nelisp-gui-win32/src/nelisp-gui-win32.el").read_bytes())
PY
    "$cc" -municode -std=c11 -O2 -Wall -Wextra -Werror \
      tools/ai/win32-gui-input.c -o "$input_helper" -luser32 -lgdi32
    cat >"$stock_run/wine-prefix/drive_c/clipboard/run.cmd" <<EOF
@echo off
set "NEMACS_NELISP=C:\\NeLisp\\bin\\nelisp.exe"
set "NEMACS_RUNTIME_IMAGE=C:\\NeLisp\\bin\\nemacs-win32.dump"
set "NELISP_HOME=C:\\NeLisp"
set "NELISP_WIN32_GUI_DLL=C:\\clipboard\\current-bridge.dll"
set "NEMACS_USER_EMACS_DIRECTORY=C:\\clipboard\\user"
set "NELISP_WIN32_GLYPH_LOG=1"
call "C:\\clipboard\\bin\\nemacs-win32.cmd" -Q "C:\\clipboard\\clipboard-fixture.txt"
exit /b %ERRORLEVEL%
EOF
    python3 - "$fixture" <<"PY"
from pathlib import Path
import sys
Path(sys.argv[1]).write_text("copy line one\r\n日本語🙂\r\ncopy line three", encoding="utf-8", newline="")
PY
    wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --set-peer >>"$log"
    wine cmd /c "C:\\clipboard\\run.cmd" >"$stock_run/clipboard-gui.log" 2>&1 &
    gui_pid=$!
    for _ in $(seq 1 500); do
      window=$(xdotool search --onlyvisible --name "^NeLisp \\(Win32\\)$" 2>/dev/null | head -1 || true)
      if [[ -n "$window" ]] && grep -Fq "WIN32-GUI-READY|backend=win32|shared-loop=t" "$stock_run/clipboard-gui.log"; then break; fi
      if ! kill -0 "$gui_pid" 2>/dev/null; then wait "$gui_pid" || true; exit 20; fi
      sleep .2
    done
    [[ -n "$window" ]] || exit 21
    xdotool windowfocus --sync "$window"
    wine "C:\\smoke-tools\\win32-gui-input.exe" --clipboard-prepare-copy
    for _ in $(seq 1 100); do
      grep -Fq "WIN32-GUI-POLL|code=120|event=120|" "$stock_run/clipboard-gui.log" && break
      sleep .1
    done
    grep -Fq "WIN32-GUI-POLL|code=120|event=120|" "$stock_run/clipboard-gui.log"
    xdotool type --clearmodifiers --delay 18 "mark-whole-buffer"
    xdotool key Return
    for _ in $(seq 1 100); do
      grep -Fq "last-command=nemacs-main-execute-extended-command" "$stock_run/clipboard-gui.log" && break
      sleep .1
    done
    grep -Fq "last-command=nemacs-main-execute-extended-command" "$stock_run/clipboard-gui.log"
    wine "C:\\smoke-tools\\win32-gui-input.exe" --clipboard-copy
    for _ in $(seq 1 100); do
      grep -Fq "last-command=kill-ring-save" "$stock_run/clipboard-gui.log" && break
      sleep .1
    done
    grep -Fq "last-command=kill-ring-save" "$stock_run/clipboard-gui.log"
    grep -Fq "last-command=kill-ring-save" "$stock_run/clipboard-gui.log"
    wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --dump >>"$log"
    wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --check-app >>"$log"
    wine "C:\\clipboard\\win32-gui-clipboard-peer.exe" --set-peer >>"$log"
    wine "C:\\smoke-tools\\win32-gui-input.exe" --clipboard-yank
    sleep .5
    wine "C:\\smoke-tools\\win32-gui-input.exe" --clipboard-save
    for _ in $(seq 1 100); do
      grep -Fq "last-command=nelisp-gui-win32--save-buffer-command" "$stock_run/clipboard-gui.log" && break
      sleep .1
    done
    grep -Fq "last-command=yank" "$stock_run/clipboard-gui.log"
    grep -Fq "last-command=nelisp-gui-win32--save-buffer-command" "$stock_run/clipboard-gui.log"
    python3 - "$fixture" <<"PY"
from pathlib import Path
import sys
# Saving keeps the CRLF line ends and adds a final one, as GNU Emacs does.
expected = "peer line one\r\n日本語🙂\r\npeer line threecopy line one\r\n日本語🙂\r\ncopy line three\r\n".encode()
actual = Path(sys.argv[1]).read_bytes()
if actual != expected:
    raise SystemExit(f"GUI copy/yank saved bytes differ: {actual!r}")
PY
    wine "C:\\smoke-tools\\win32-gui-input.exe" --clipboard-quit
    wait "$gui_pid"
    grep -Fq "WIN32-GUI-CLOSED|error=nil" "$stock_run/clipboard-gui.log"
    echo "WIN32_GUI_CLIPBOARD_GUI_PASS" >>"$log"
  fi
' _ "$helper" "$current_dll" "$old_dll" "$log" "$stock_run" "$root" "$cc"
cat "$log"
echo "WIN32 GUI CLIPBOARD PASS ($out)"
