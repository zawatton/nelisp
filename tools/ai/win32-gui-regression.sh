#!/usr/bin/env bash
# Build and exercise the stock Win64 GUI distribution in a private Wine prefix.
# Run through Notes/bin/heavy-run.sh. Usage: SCRIPT [OUTPUT_BASE]
# Dependencies: GNU Emacs 31.1, MinGW-w64 GCC, Wine, Xvfb, xdotool, Python 3.
# Override executable names with EMACS, MINGW_CC, WINE, WINEPATH_BIN, PYTHON.
# NELISP_TEST_SQLITE_DLL optionally supplies Wine's private test-only DLL.
set -euo pipefail
ulimit -v 8388608

root=$(git rev-parse --show-toplevel)
base=${1:-"$root/target/win32-gui-regression"}
mkdir -p "$base"
base=$(cd "$base" && pwd)
out=$(mktemp -d "$base/run.XXXXXXXX")
emacs=${EMACS:-emacs}
cc=${MINGW_CC:-x86_64-w64-mingw32-gcc}
wine=${WINE:-wine}
winepath=${WINEPATH_BIN:-winepath}
python=${PYTHON:-python3}
for tool in "$emacs" "$cc" "$wine" "$winepath" xvfb-run xdotool "$python" wineserver; do
  command -v "$tool" >/dev/null || { echo "missing dependency: $tool" >&2; exit 2; }
done
export WINEPREFIX="$out/wine-prefix"
export WINEARCH=win64 WINEDEBUG=${WINEDEBUG:--all} LC_ALL=C WINE="$wine"
mkdir -p "$WINEPREFIX" "$WINEPREFIX/drive_c/NeLisp/bin" \
  "$WINEPREFIX/drive_c/smoke-tools" "$out/tmp" "$out/xdg-cache"
dist="$WINEPREFIX/drive_c/NeLisp"
tools="$WINEPREFIX/drive_c/smoke-tools"
xvfb-run -a wineboot -u >/dev/null 2>&1
log="$out/build.log"
fail() { echo "WIN32-GUI FAIL: $*" | tee -a "$out/result.log" >&2; exit 1; }
cleanup() {
  rc=$?
  if (( rc != 0 )); then WINEPREFIX="$WINEPREFIX" wineserver -k >/dev/null 2>&1 || true; fi
}
trap cleanup EXIT

# Build the standalone PE from the current checkout (not a stale ignored target).
(
  cd "$root"
  ulimit -v 8388608
  TMPDIR="$out/tmp" XDG_CACHE_HOME="$out/xdg-cache" \
    NELISP_STANDALONE_TARGET=windows-x86_64 \
    NELISP_STANDALONE_NATIVE_COMPILER_COLD=0 NELISP_STANDALONE_COLD_IMAGE=0 \
    NELISP_STANDALONE_READER_OUTPUT="$dist/bin/nelisp.exe" \
    "$emacs" --batch -Q -L lisp -L src -L scripts \
      --eval '(setq load-prefer-newer t)' \
      -l nelisp-standalone-build -f nelisp-standalone-build-reader
) >"$log" 2>&1 || fail "standalone Win64 reader build (see $log)"
test -s "$dist/bin/nelisp.exe" || fail "missing PE"

# Build the ordinary stock bootstrap bundle; this deliberately excludes user packages.
# A filtered vendor source tree prevents ignored, preseeded .elc files from
# influencing a clean or dirty checkout. Only tracked source assets are copied.
mkdir -p "$out/vendor-build"
"$python" - "$root" "$out/vendor-build" <<'PY'
import pathlib, subprocess, sys
root, dest = map(pathlib.Path, sys.argv[1:])
names = subprocess.check_output(
    ["git", "-C", str(root), "ls-files", "-z", "vendor/emacs-lisp",
     "vendor/staged-emacs-lisp", "vendor/emacs-etc"], text=False
).decode().split("\0")
for name in filter(None, names):
    src = root / name
    if src.is_file() and src.suffix not in {".elc", ".dll"}:
        target = dest / pathlib.Path(name).relative_to("vendor")
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(src.read_bytes())
PY
(
  cd "$root"
  ulimit -v 8388608
  make -s -f mk/emacs-lib.mk build-nelisp-bootstrap NELISP_ROOT=. \
    NEMACS_BOOTSTRAP_BUNDLE="$out/nemacs-bootstrap.el" \
    NEMACS_BOOTSTRAP_REPL="$out/nemacs-bootstrap.repl" \
    NELISP_BOOTSTRAP_VENDOR_DIR="$out/vendor-build" \
    EMACS="$emacs --batch"
) >>"$log" 2>&1 || fail "stock bootstrap build (see $log)"
cp "$out/nemacs-bootstrap.el" "$out/nemacs-bootstrap.repl" "$dist/"
cp bin/nemacs-win32.cmd bin/nemacs-win32-start.el "$dist/bin/"
mkdir -p "$dist/scripts" "$dist/vendor/emacs-etc"
cp scripts/nemacs-win32-image.el scripts/nemacs-runtime-*-preload.el \
   scripts/nemacs-runtime-dump-reinit.el "$dist/scripts/"
"$python" - "$root" "$dist" <<'PY'
import pathlib, subprocess, sys
root, dest = map(pathlib.Path, sys.argv[1:])
names = subprocess.check_output(
    ["git", "-C", str(root), "ls-files", "-z", "lisp", "packages", "src"],
    text=False,
).decode().split("\0")
for name in filter(None, names):
    src = root / name
    if src.is_file() and src.suffix not in {".elc", ".dll"}:
        target = dest / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(src.read_bytes())
PY
for part in emacs-lisp staged-emacs-lisp emacs-etc; do
  test ! -d "$out/vendor-build/$part" || cp -a "$out/vendor-build/$part" "$dist/vendor/"
done
# The native bootstrap explicitly preloads this library as bytecode. Compile
# it only in the isolated vendor tree, never in the checkout.
(
  cd "$root"
  ulimit -v 8388608
  "$emacs" --batch -Q -L "$out/vendor-build/emacs-lisp" \
    -f batch-byte-compile "$out/vendor-build/emacs-lisp/progmodes/cc-fonts.el"
) >>"$log" 2>&1 || fail "isolated cc-fonts bytecode build (see $log)"
cp "$out/vendor-build/emacs-lisp/progmodes/cc-fonts.elc" \
   "$dist/vendor/emacs-lisp/progmodes/"

# Compile the bridge and input injector as Win64 DLL/EXE.
"$cc" -std=c11 -O2 -Wall -Wextra -Werror -shared \
  packages/nelisp-gui-win32/src/nelisp-gui-win32.c \
  -o "$dist/bin/nelisp-win32-gui.dll" -luser32 -lgdi32 >>"$log" 2>&1 || fail "GUI DLL compile"
"$cc" -municode -std=c11 -O2 -Wall -Wextra -Werror \
  tools/ai/win32-gui-input.c -o "$tools/win32-gui-input.exe" \
  -luser32 >>"$log" 2>&1 || fail "input helper compile"

# SQLite is only an optional Wine runtime dependency for this test. Keep it in
# Wine's private system directory, outside the generated application bundle.
if [[ -n ${NELISP_TEST_SQLITE_DLL:-} ]]; then
  test -f "$NELISP_TEST_SQLITE_DLL" || fail "NELISP_TEST_SQLITE_DLL does not exist"
  cp "$NELISP_TEST_SQLITE_DLL" "$WINEPREFIX/drive_c/windows/system32/winsqlite3.dll"
fi

winpath() { "$winepath" -w "$1" | tr -d '\r'; }
zpath() { printf 'Z:%s\n' "$1" | sed 's,/,\\,g'; }
export NELISP_HOME="$(zpath "$dist")"
export NEMACS_WIN32_BOOTSTRAP="$(zpath "$dist/nemacs-bootstrap.el")"
export NEMACS_WIN32_DUMP_OUT="$(zpath "$dist/bin/nemacs-win32.dump")"
(
  cd "$root"
  ulimit -v 8388608
  timeout 1800 xvfb-run -a "$wine" "$dist/bin/nelisp.exe" --load \
    "$(zpath "$dist/scripts/nemacs-win32-image.el")"
) >>"$log" 2>&1 || fail "stock GUI image bake (see $log)"
test -s "$dist/bin/nemacs-win32.dump" || fail "missing stock runtime image"
WINEPREFIX="$WINEPREFIX" wineserver -k 2>/dev/null || :
WINEPREFIX="$WINEPREFIX" wineserver -w
rm -f "$WINEPREFIX/dosdevices/z:"

# Launch the shipped command file unchanged under a visible virtual display.
unset NEMACS_NELISP NEMACS_RUNTIME_IMAGE NELISP_HOME NELISP_WIN32_GUI_DLL \
  NEMACS_USER_EMACS_DIRECTORY NEMACS_WIN32_NO_INIT
testfile="$WINEPREFIX/drive_c/gui-regression.txt"
printf 'seed\n' >"$testfile"
rm -f "$out/gui.log" "$out/result.log"
export NEMACS_TEST_FILE_WIN="$(winpath "$testfile")"
export NEMACS_INPUT_HELPER="$(winpath "$tools/win32-gui-input.exe")"
run_cmd="$WINEPREFIX/drive_c/run.cmd"
cat >"$run_cmd" <<EOF
@echo off
"C:\NeLisp\bin\nemacs-win32.cmd" -Q
exit /b %ERRORLEVEL%
EOF
export NEMACS_RUN_CMD="C:\\run.cmd"
(
  cd "$WINEPREFIX/drive_c"
  ulimit -v 8388608
  timeout 180 xvfb-run -a bash -euo pipefail -c '
    "$WINE" cmd /c "$NEMACS_RUN_CMD" >"$1" 2>&1 &
    pid=$!
    for _ in $(seq 1 1000); do
      window=$(xdotool search --onlyvisible --name "^NeLisp \\(Win32\\)$" 2>/dev/null | head -1 || true)
      if [[ -n "$window" ]] && grep -Fq "WIN32-GUI-READY|backend=win32|shared-loop=t" "$1"; then break; fi
      if ! kill -0 "$pid" 2>/dev/null; then
        wait "$pid" || true
        echo "GUI launcher exited before window readiness" >>"$1"
        exit 11
      fi
      sleep .2
    done
    if [[ -z "$window" ]] || ! grep -Fq "WIN32-GUI-READY|backend=win32|shared-loop=t" "$1"; then
      kill "$pid" 2>/dev/null || true
      exit 10
    fi
    xdotool windowfocus --sync "$window"
    # Open the fixture through the actual C-x C-f command.
    xdotool key ctrl+x ctrl+f; sleep .3
    xdotool type --clearmodifiers --delay 12 "$NEMACS_TEST_FILE_WIN"
    xdotool key Return; sleep .5
    # Verify physical Alt+x dispatch before editing: this caught the former
    # bug that inserted literal text instead of running the selected command.
    xdotool key --clearmodifiers alt+x; sleep .3
    xdotool type --clearmodifiers --delay 35 "end-of-buffer"; xdotool key Return; sleep .4
    xdotool type --clearmodifiers --delay 20 "native-gui-save: "
    "$WINE" "$NEMACS_INPUT_HELPER" 65e5 1f642; sleep .3
    xdotool key ctrl+x ctrl+s; sleep .7
    xdotool key ctrl+x ctrl+c; wait "$pid"
    grep -Fq "WIN32-GUI-CLOSED|error=nil" "$1"
  ' _ "$out/gui.log"
) || fail "visible GUI open/edit/save/quit workflow (see $out/gui.log)"
test -f "$testfile" || fail "GUI did not save the opened file"
test ! -e "$WINEPREFIX/dosdevices/z:" || fail "Wine restored the host Z: mapping during GUI regression"
"$python" - "$testfile" <<'PY' || fail "saved bytes differ"
import pathlib, sys
actual = pathlib.Path(sys.argv[1]).read_bytes()
expected = b"seed\nnative-gui-save: " + "日🙂".encode("utf-8")
if actual != expected:
    print(f"saved bytes mismatch: {actual!r}", file=sys.stderr)
    raise SystemExit(1)
PY
echo "WIN32-GUI PASS build stock-image launcher C-x C-f Alt+x Unicode save quit ($out)" | tee "$out/result.log"
