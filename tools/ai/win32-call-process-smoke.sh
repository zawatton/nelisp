#!/usr/bin/env bash
# Usage: bash tools/ai/win32-call-process-smoke.sh PATH/TO/nelisp.exe
set -euo pipefail
ulimit -v 8388608
exec </dev/null

exe=${1:?pass the path to a Windows nelisp.exe}
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
export TMPDIR="$root/.lane-tmp"
mkdir -p "$TMPDIR"
run=$(mktemp -d "$TMPDIR/winproc.XXXXXXXX")
export WINEPREFIX="$run/wine" WINEDEBUG=${WINEDEBUG:--all}
export WINEDLLOVERRIDES=${WINEDLLOVERRIDES:-mscoree,mshtml=}
# Initialise the private prefix before populating drive_c.
timeout -k 5s 300s xvfb-run -a "${WINE:-wine}boot" -u >"$run/wineboot.log" 2>&1 || { cat "$run/wineboot.log" >&2; exit 1; }
drive="$WINEPREFIX/drive_c"
# Wine-only stand-in for Windows winsqlite3.dll, which the PE imports.
if [[ -n ${NELISP_TEST_SQLITE_DLL:-} ]]; then
  cp "$NELISP_TEST_SQLITE_DLL" "$drive/windows/system32/winsqlite3.dll"
fi
mkdir -p "$drive/Winproc Temp"
# Copy only the executable to exercise source boot without a companion image.
cp "$exe" "$drive/nelisp.exe"
cp "$root/tools/ai/win32-call-process-smoke.el" "$drive/probe.el"
printf '%s\r\n' '@echo off' 'set "TMPDIR="' 'set "TMP="' \
  'set "TEMP=C:\Winproc Temp"' 'C:\nelisp.exe --load C:\probe.el > C:\probe.out 2>&1' 'type C:\probe.out' >"$drive/probe.cmd"

if timeout -k 5s 240s xvfb-run -a "${WINE:-wine}" cmd.exe /d /c 'C:\probe.cmd' >"$run/probe.log" 2>&1; then
  cat "$run/probe.log"
else
  cat "$run/probe.log" >&2
  exit 1
fi
grep -q '^WIN32-CALL-PROCESS-PASS' "$run/probe.log"
