#!/usr/bin/env bash
# Build and exercise the stock Win64 GUI distribution in a private Wine prefix.
# Run through Notes/bin/heavy-run.sh. Usage: SCRIPT [OUTPUT_BASE]
# Dependencies: GNU Emacs 31.1, MinGW-w64 GCC, Wine, Xvfb, xdotool, Python 3.
# Override executable names with EMACS, MINGW_CC, WINE, PYTHON.
# NELISP_TEST_SQLITE_DLL optionally supplies Wine's private test-only DLL.
# NELISP_WIN64_HOST_BIN names a Linux NeLisp built from the same sources; the
# bootstrap build runs it to find provider functions (default: target/nelisp).
# NELISP_WIN32_REUSE_RUN reuses a previous run's stock PE/vendor bundle while
# rebaking the current tracked Lisp sources and GUI image for a faster loop.
set -euo pipefail
ulimit -v 8388608

root=$(git rev-parse --show-toplevel)
base=${1:-"$root/target/win32-gui-regression"}
mkdir -p "$base"
base=$(cd "$base" && pwd)
reuse=${NELISP_WIN32_REUSE_RUN:-}
if [[ -n "$reuse" ]]; then
  test -d "$reuse" || { echo "reuse run directory not found: $reuse" >&2; exit 2; }
  out=$(cd "$reuse" && pwd)
else
  out=$(mktemp -d "$base/run.XXXXXXXX")
fi
emacs=${EMACS:-emacs}
cc=${MINGW_CC:-x86_64-w64-mingw32-gcc}
wine=${WINE:-wine}
python=${PYTHON:-python3}
export PYTHON="$python"
hostbin=${NELISP_WIN64_HOST_BIN:-"$root/target/nelisp"}
if [[ -z "$reuse" && ! -x "$hostbin" ]]; then
  echo "missing host NeLisp: build target/nelisp or set NELISP_WIN64_HOST_BIN" >&2; exit 2
fi
for tool in "$emacs" "$cc" "$wine" xvfb-run xdotool import "$python" wineserver; do
  command -v "$tool" >/dev/null || { echo "missing dependency: $tool" >&2; exit 2; }
done
export WINEPREFIX="$out/wine-prefix"
export WINEARCH=win64 WINEDEBUG=${WINEDEBUG:--all} LC_ALL=C WINE="$wine"
mkdir -p "$WINEPREFIX" "$WINEPREFIX/drive_c/NeLisp/bin" \
  "$WINEPREFIX/drive_c/smoke-tools" "$out/tmp" "$out/xdg-cache"
dist="$WINEPREFIX/drive_c/NeLisp"
tools="$WINEPREFIX/drive_c/smoke-tools"
xvfb-run -a wineboot -u >/dev/null 2>&1
log="$out/$(if [[ -n "$reuse" ]]; then printf reuse-; fi)build.log"
fail() { echo "WIN32-GUI FAIL: $*" | tee -a "$out/result.log" >&2; exit 1; }
cleanup() {
  rc=$?
  if (( rc != 0 )); then WINEPREFIX="$WINEPREFIX" wineserver -k >/dev/null 2>&1 || true; fi
}
trap cleanup EXIT

if [[ -z "$reuse" ]]; then
  # Build the standalone PE from the current checkout (not a stale ignored target).
  (
    cd "$root"
    ulimit -v 8388608
    TMPDIR="$out/tmp" XDG_CACHE_HOME="$out/xdg-cache" \
      NELISP_STANDALONE_TARGET=windows-x86_64 \
      NELISP_STANDALONE_NATIVE_COMPILER_COLD=0 NELISP_STANDALONE_COLD_IMAGE=0 \
      NELISP_STANDALONE_UNIT_CACHE_DIR="$out/unit-cache" \
      NELISP_STANDALONE_READER_OUTPUT="$dist/bin/nelisp.exe" \
      "$emacs" --batch -Q -L lisp -L src -L scripts \
        --eval '(setq load-prefer-newer t)' \
        -l nelisp-standalone-build -f nelisp-standalone-build-reader
  ) >"$log" 2>&1 || fail "standalone Win64 reader build (see $log)"
  test -s "$dist/bin/nelisp.exe" || fail "missing PE"

  # Build the stock bootstrap from tracked vendor sources only.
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
      NELISP_BIN="$hostbin" \
      NEMACS_BOOTSTRAP_BUNDLE="$out/nemacs-bootstrap.el" \
      NEMACS_BOOTSTRAP_REPL="$out/nemacs-bootstrap.repl" \
      NELISP_BOOTSTRAP_VENDOR_DIR="$out/vendor-build" \
      EMACS="$emacs --batch"
  ) >>"$log" 2>&1 || fail "stock bootstrap build (see $log)"
  cp "$out/nemacs-bootstrap.el" "$out/nemacs-bootstrap.repl" "$dist/"
else
  test -s "$dist/bin/nelisp.exe" || fail "reuse run has no stock PE"
  test -s "$dist/nemacs-bootstrap.el" || fail "reuse run has no stock bootstrap"
  test -s "$dist/vendor/emacs-lisp/progmodes/cc-fonts.elc" || fail "reuse run has no vendor bytecode"
fi

# Copy current launcher, preload, and tracked Lisp sources into the isolated bundle.
cp bin/nemacs-win32.cmd bin/nemacs-win32-start.el "$dist/bin/"
mkdir -p "$dist/scripts" "$dist/vendor/emacs-etc"
cp scripts/nemacs-win32-image.el scripts/nemacs-runtime-*-preload.el \
   scripts/nemacs-runtime-dump-reinit.el "$dist/scripts/"
"$python" - "$root" "$dist" <<'PY'
import pathlib, subprocess, sys
root, dest = map(pathlib.Path, sys.argv[1:])
names = subprocess.check_output(
    ["git", "-C", str(root), "ls-files", "-z", "lisp", "packages", "src",
     "standalone-compat"],
    text=False,
).decode().split("\0")
for name in filter(None, names):
    src = root / name
    if src.is_file() and src.suffix not in {".elc", ".dll"}:
        target = dest / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(src.read_bytes())
PY
if [[ -z "$reuse" ]]; then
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
fi

# Compile the bridge and input injector as Win64 DLL/EXE.
if [[ ${NELISP_WIN32_REUSE_GUI_DLL:-0} != 1 ]]; then
  "$cc" -std=c11 -O2 -Wall -Wextra -Werror -shared \
    packages/nelisp-gui-win32/src/nelisp-gui-win32.c \
    -o "$dist/bin/nelisp-win32-gui.dll" -luser32 -lgdi32 >>"$log" 2>&1 || fail "GUI DLL compile"
fi
"$cc" -municode -std=c11 -O2 -Wall -Wextra -Werror \
  tools/ai/win32-gui-input.c -o "$tools/win32-gui-input.exe" \
  -luser32 -lgdi32 >>"$log" 2>&1 || fail "input helper compile"

# SQLite is only an optional Wine runtime dependency for this test. Keep it in
# Wine's private system directory, outside the generated application bundle.
if [[ -n ${NELISP_TEST_SQLITE_DLL:-} ]]; then
  test -f "$NELISP_TEST_SQLITE_DLL" || fail "NELISP_TEST_SQLITE_DLL does not exist"
  cp "$NELISP_TEST_SQLITE_DLL" "$WINEPREFIX/drive_c/windows/system32/winsqlite3.dll"
fi

zpath() { printf 'Z:%s\n' "$1" | sed 's,/,\\,g'; }
export NELISP_HOME="$(zpath "$dist")"
export NEMACS_WIN32_BOOTSTRAP="$(zpath "$dist/nemacs-bootstrap.el")"
export NEMACS_WIN32_DUMP_OUT="$(zpath "$dist/bin/nemacs-win32.dump")"
if [[ -n "$reuse" && ! -e "$WINEPREFIX/dosdevices/z:" ]]; then
  ln -s / "$WINEPREFIX/dosdevices/z:"
fi
if [[ ${NELISP_WIN32_REUSE_IMAGE:-0} == 1 ]]; then
  if [[ ! -s "$dist/bin/nemacs-win32.dump" && -s "$out/nemacs-win32.dump.saved" ]]; then
    cp "$out/nemacs-win32.dump.saved" "$dist/bin/nemacs-win32.dump"
  fi
  test -s "$dist/bin/nemacs-win32.dump" || fail "reuse image has no stock runtime dump"
else
  rm -f "$dist/bin/nemacs-win32.dump"
  (
    cd "$root"
    ulimit -v 8388608
    timeout 1800 xvfb-run -a "$wine" "$dist/bin/nelisp.exe" --load \
      "$(zpath "$dist/scripts/nemacs-win32-image.el")"
  ) >>"$log" 2>&1 || fail "stock GUI image bake (see $log)"
  test -s "$dist/bin/nemacs-win32.dump" || fail "missing stock runtime image"
  cp "$dist/bin/nemacs-win32.dump" "$out/nemacs-win32.dump.saved"
  WINEPREFIX="$WINEPREFIX" wineserver -k 2>/dev/null || :
  WINEPREFIX="$WINEPREFIX" wineserver -w
fi
# Dump the quick-start image beside the PE, so that a plain `nelisp.exe' does
# not evaluate the prelude at every start.  It relocates itself at load, and
# the PE rejects an image that another build dumped.
rm -f "$dist/bin/nelisp.exe.cold"
(
  cd "$root"
  ulimit -v 8388608
  NELISP_STANDALONE_TARGET=windows-x86_64 NELISP_STANDALONE_COLD_RUNNER=wine \
    NELISP_STANDALONE_NATIVE_COMPILER_COLD=0 NELISP_STANDALONE_COLD_IMAGE=1 \
    timeout 1800 "$emacs" --batch -Q -L lisp -L src -L scripts \
      --eval '(setq load-prefer-newer t)' -l nelisp-standalone-build \
      --eval '(nelisp-standalone--build-cold-image (pop command-line-args-left))' \
      "$dist/bin/nelisp.exe"
) >>"$log" 2>&1 || fail "cold image dump (see $log)"
test -s "$dist/bin/nelisp.exe.cold" || fail "missing cold image (see $log)"
rm -f "$dist/bin/nelisp.exe.cold.digest"
loaded=$(timeout 600 "$wine" "$dist/bin/nelisp.exe" \
  --cold-load-from "$(zpath "$dist/bin/nelisp.exe.cold")" --eval '(+ 40 2)' \
  2>>"$log" | tr -d '\r')
test "$loaded" = 42 || fail "cold image does not load (see $log)"
WINEPREFIX="$WINEPREFIX" wineserver -k 2>/dev/null || :
WINEPREFIX="$WINEPREFIX" wineserver -w

rm -f "$WINEPREFIX/dosdevices/z:"

# Launch the shipped command file unchanged under a visible virtual display.
unset NEMACS_NELISP NEMACS_RUNTIME_IMAGE NELISP_HOME NELISP_WIN32_GUI_DLL \
  NEMACS_USER_EMACS_DIRECTORY NEMACS_WIN32_NO_INIT
testdir="$WINEPREFIX/drive_c/base"
testfile="$testdir/gui-regression.el"
menufile="$testdir/gui-regression-menu.el"
toolbarfile="$testdir/gui-regression-toolbar.el"
savefile="$WINEPREFIX/drive_c/gui-regression-save.el"
pathfile="$WINEPREFIX/drive_c/bar.el"
mkdir -p "$testdir"
cat >"$testfile" <<'ELISP'
;; changed- ;; Xdisp syntax-color probe
(defun hello-world ()
  (message "Hello, world! 日本語"))

(hello-world)
ELISP
cat >"$pathfile" <<'ELISP'
(message "path-shadow")
ELISP
cp "$testfile" "$savefile"
cp "$testfile" "$menufile"
cat >"$toolbarfile" <<'ELISP'
(message "physical toolbar Open")
ELISP
if [[ ${NELISP_WIN32_TOOLBAR_STYLE_TEST:-0} == 1 ]]; then
  printf '(message "toolbar oracle")\n' >"$testdir/probe.el"
  printf '(message "toolbar oracle")\n' >"$out/toolbar-style-original.el"
  cat >"$testdir/toolbar-legacy-test.el" <<'ELISP'
(let ((map (make-sparse-keymap)))
  (emacs-keymap-define-key map [legacy-open] '("Legacy Open" . ignore))
  (emacs-keymap-define-key map [hidden-item]
                           '(menu-item "Hidden Item" ignore :visible nil))
  (let* ((items (cadr (nelisp-gui-win32--toolbar-items map)))
         (ok (and (= (length items) 1)
                  (equal (car (car items)) "Legacy Open")
                  (equal (nth 1 (car items)) [tool-bar legacy-open]))))
    (princ (format "WIN32-GUI-TOOLBAR-LEGACY|ok=%S|\n" ok))))
ELISP
  export NEMACS_WIN32_FILE='C:/base/probe.el'
fi
"$python" - "$testfile" "$out/menu-save-expected" <<'PY'
import pathlib, sys
source, output = map(pathlib.Path, sys.argv[1:])
output.write_bytes(source.read_bytes() + b"native-menu-save: " + "日\n".encode("utf-8"))
PY
rm -f "$out/gui.log" "$out/result.log"
mkdir -p "$out/visual"
export NEMACS_TEST_FILE_WIN='C:/gui-regression-save.el'
if [[ ${NELISP_WIN32_TOOLBAR_STYLE_TEST:-0} == 1 ]]; then
  export NEMACS_WIN32_FILE='C:/base/probe.el'
  startup_file='C:\base\probe.el'
else
  export NEMACS_WIN32_FILE='C:/base/gui-regression.el'
  startup_file='C:\base\gui-regression.el'
fi
export NEMACS_INPUT_HELPER='C:\smoke-tools\win32-gui-input.exe'
export NELISP_WIN32_GLYPH_LOG=1
run_cmd="$WINEPREFIX/drive_c/run.cmd"
cat >"$run_cmd" <<EOF
@echo off
  "C:\NeLisp\bin\nemacs-win32.cmd" -Q "$startup_file"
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
    # The launcher opens the initial Lisp file directly so syntax painting can
    # be inspected independently of the minibuffer command path.
    sleep 1
    import -window "$window" "$2/visual/initial.png"
    if [[ ${NELISP_WIN32_TOOLBAR_STYLE_TEST:-0} == 1 ]]; then
      "$WINE" "$NEMACS_INPUT_HELPER" --resize 673 640
      dpi=$("$WINE" "$NEMACS_INPUT_HELPER" --dpi)
      grep -Eq "(^|[^0-9])96[[:space:]]+96([^0-9]|$)" <<<"$dpi" || { printf "unexpected DPI: %s\n" "$dpi"; exit 30; }
      sleep .5
      import -window "$window" "$2/visual/toolbar-style-default.png"
      xdotool key Alt+x; sleep .2
      xdotool type --clearmodifiers --delay 18 "eval-expression"
      xdotool key Return; sleep .2
      xdotool type --clearmodifiers --delay 8 "(load-file \"C:/base/toolbar-legacy-test.el\")"
      xdotool key Return
      for _ in $(seq 1 100); do
        grep -Fq "WIN32-GUI-TOOLBAR-LEGACY|ok=t|" "$1" && break
        sleep .1
      done
      grep -Fq "WIN32-GUI-TOOLBAR-LEGACY|ok=t|" "$1" || exit 43
      grep -Fq "|event=save-buffer|enabled=nil|icon=(24 24)|rect=(" "$1" || exit 31
      grep -Fq "|event=cut|enabled=nil|icon=(24 24)|rect=(" "$1" || exit 32
      grep -Fq "|event=copy|enabled=nil|icon=(24 24)|rect=(" "$1" || exit 33
      grep -Fq "|event=paste|enabled=nil|icon=(24 24)|rect=(" "$1" || exit 34
      disabled_save_id=$("$PYTHON" - "$1" <<PY
import pathlib, re, sys
for line in pathlib.Path(sys.argv[1]).read_text(errors="replace").splitlines():
    if "WIN32-GUI-TOOLBAR-ITEM|" in line and "|event=save-buffer|enabled=nil|" in line:
        print(re.search(r"id=(\d+)", line).group(1))
        break
else:
    raise SystemExit("disabled Save identity missing")
PY
      )
      # Edit the clean oracle buffer, wait for its enabled-state toolbar rebuild,
      # then physically click Save using the rebuilt native rectangle.
      xdotool key Alt+x; sleep .2
      xdotool type --clearmodifiers --delay 18 "end-of-buffer"
      xdotool key Return; sleep .2
      xdotool type --clearmodifiers --delay 18 ";;style"
      for _ in $(seq 1 100); do
        grep -Fq "|event=save-buffer|enabled=t|icon=(24 24)|rect=(" "$1" && break
        sleep .1
      done
      read -r style_id style_x style_y style_w style_h < <(
        "$PYTHON" - "$1" <<PY
import pathlib, re, sys
for line in pathlib.Path(sys.argv[1]).read_text(errors="replace").splitlines():
    if "WIN32-GUI-TOOLBAR-ITEM|" not in line or "|event=save-buffer|enabled=t|" not in line:
        continue
    match = re.search(r"id=(\d+)\|.*\|rect=(\([^|]+\))\|", line)
    if match:
        x, y, width, height = map(int, re.findall(r"-?\d+", match.group(2)))
        print(match.group(1), x, y, width, height)
        break
else:
    raise SystemExit("rebuilt enabled Save item missing")
PY
      )
      [[ "$style_id" == "$disabled_save_id" ]] || exit 36
      "$WINE" "$NEMACS_INPUT_HELPER" --click-client \
        "$((style_x + style_w / 2))" "$((style_y + style_h / 2))"
      for _ in $(seq 1 100); do
        grep -Fq "WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=save-buffer|buffer=\"probe.el\"|file=\"C:/base/probe.el\"|" "$1" && break
        sleep .1
      done
      grep -Fq "WIN32-GUI-TOOLBAR-SELECT|id=$style_id|sequence=[tool-bar save-buffer]" "$1" || exit 35
      grep -Fq "WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=save-buffer|buffer=\"probe.el\"|file=\"C:/base/probe.el\"|" "$1" || exit 37
      "$PYTHON" - "$2/toolbar-style-original.el" "$WINEPREFIX/drive_c/base/probe.el" <<PY
import pathlib, sys
expected = pathlib.Path(sys.argv[1]).read_bytes() + b";;style\n"
actual = pathlib.Path(sys.argv[2]).read_bytes()
if actual != expected:
    raise SystemExit(f"physical rebuilt Save mismatch: expected={expected!r} actual={actual!r}")
PY
      import -window "$window" "$2/visual/toolbar-style-after-save.png"
      toolbar_band_hash() {
        convert "$1" -crop 673x36+0+19 -depth 8 rgb:- | sha256sum | cut -d" " -f1
      }
      xdotool key Alt+x; sleep .2
      xdotool type --clearmodifiers --delay 18 "eval-expression"
      xdotool key Return; sleep .2
      xdotool type --clearmodifiers --delay 12 "(setq tool-bar-style (quote text))"
      xdotool key Return
      for _ in $(seq 1 100); do
        grep -Fq "WIN32-GUI-TOOLBAR-STYLE|style=text|" "$1" && break
        sleep .1
      done
      grep -Fq "WIN32-GUI-TOOLBAR-STYLE|style=text|" "$1" || exit 38
      "$WINE" "$NEMACS_INPUT_HELPER" --redraw
      for _ in $(seq 1 100); do
        grep -Fq "|event=open-file|enabled=t|icon=nil|rect=(" "$1" && break
        sleep .1
      done
      grep -Fq "|event=open-file|enabled=t|icon=nil|rect=(" "$1" || exit 38
      previous_hash=$(toolbar_band_hash "$2/visual/toolbar-style-default.png")
      text_painted=0
      for _ in $(seq 1 100); do
        import -window "$window" "$2/visual/toolbar-style-text-poll.png"
        current_hash=$(toolbar_band_hash "$2/visual/toolbar-style-text-poll.png")
        if [[ "$current_hash" != "$previous_hash" ]]; then
          mv "$2/visual/toolbar-style-text-poll.png" "$2/visual/toolbar-style-explicit-text.png"
          text_painted=1
          break
        fi
        sleep .1
      done
      [[ "$text_painted" == 1 ]] || exit 40
      xdotool key Alt+x; sleep .2
      xdotool type --clearmodifiers --delay 18 "eval-expression"
      xdotool key Return; sleep .2
      xdotool type --clearmodifiers --delay 12 "(setq tool-bar-style (quote both))"
      xdotool key Return
      for _ in $(seq 1 100); do
        grep -Fq "WIN32-GUI-TOOLBAR-STYLE|style=both|" "$1" && break
        sleep .1
      done
      grep -Fq "WIN32-GUI-TOOLBAR-STYLE|style=both|" "$1" || exit 44
      "$WINE" "$NEMACS_INPUT_HELPER" --redraw
      for _ in $(seq 1 100); do
        if "$PYTHON" - "$1" <<PY
import pathlib, re, sys
for line in pathlib.Path(sys.argv[1]).read_text(errors="replace").splitlines():
    if "WIN32-GUI-TOOLBAR-ITEM|" not in line or "|event=open-file|enabled=t|icon=(24 24)|rect=(" not in line:
        continue
    rect = re.search(r"rect=\(([^)]+)\)", line)
    if rect and int(rect.group(1).split()[2]) > 36:
        raise SystemExit(0)
raise SystemExit(1)
PY
        then break; fi
        sleep .1
      done
      "$WINE" "$NEMACS_INPUT_HELPER" --redraw
      text_hash=$(toolbar_band_hash "$2/visual/toolbar-style-explicit-text.png")
      both_painted=0
      for _ in $(seq 1 100); do
        import -window "$window" "$2/visual/toolbar-style-both-poll.png"
        current_hash=$(toolbar_band_hash "$2/visual/toolbar-style-both-poll.png")
        if [[ "$current_hash" != "$text_hash" ]]; then
          mv "$2/visual/toolbar-style-both-poll.png" "$2/visual/toolbar-style-both.png"
          both_painted=1
          break
        fi
        sleep .1
      done
      [[ "$both_painted" == 1 ]] || exit 41
      grep -Fq "|event=open-file|enabled=t|icon=(24 24)|rect=(" "$1" || exit 42
      "$PYTHON" - "$1" <<PY
import pathlib, re, sys
checked = 0
for line in pathlib.Path(sys.argv[1]).read_text(errors="replace").splitlines():
    if "WIN32-GUI-TOOLBAR-ITEM|" not in line or "layout=" not in line:
        continue
    icon = re.search(r"icon=\((\d+) (\d+)\)", line)
    layout = re.search(r"layout=\(([^)]+)\)", line)
    if not icon or not layout:
        continue
    values = list(map(int, layout.group(1).split()))
    icon_x, icon_width, label_x = values[4], int(icon.group(1)), values[6]
    if icon_x < 0 or label_x < 0:
        continue
    if icon_x + icon_width > label_x:
        raise SystemExit(f"mixed toolbar icon enters label space: {line}")
    checked += 1
if checked < 2:
    raise SystemExit(f"expected mixed layout checks for icon actions, got {checked}")
PY
      echo "WIN32-GUI-TOOLBAR-BOTH-SCREENSHOT|path=visual/toolbar-style-both.png|paint=t|"
      xdotool key ctrl+x ctrl+c
      wait "$pid"
      grep -Fq "WIN32-GUI-CLOSED|error=nil" "$1" || exit 39
      echo "WIN32-GUI TOOLBAR STYLE PASS (673x640 client, 96x96 DPI, physical rebuilt Save id=$style_id, text/both repaint, legacy keymap)" | tee -a "$2/result.log"
      exit 0
    fi
    # Click the real GDI Open button derived from the active GNU tool-bar-map.
    for _ in $(seq 1 100); do
      grep -Fq "WIN32-GUI-TOOLBAR-ITEM|" "$1" && grep -Fq "|event=open-file|" "$1" && break
      sleep .1
    done
    grep -Fq "|event=open-file|" "$1" || exit 19
    grep -Fq "|event=open-file|enabled=t|icon=(24 24)|rect=(" "$1" || exit 23
    read -r toolbar_id toolbar_x toolbar_y toolbar_w toolbar_h < <(
      "$PYTHON" - "$1" <<PY
import pathlib, re, sys
for line in pathlib.Path(sys.argv[1]).read_text(errors="replace").splitlines():
    if "WIN32-GUI-TOOLBAR-ITEM|" not in line or "|event=open-file|" not in line:
        continue
    item = re.search(r"id=(\d+)\|.*\|rect=(\([^|]+\))\|", line)
    if not item:
        raise SystemExit("bad toolbar item record")
    x, y, width, height = map(int, re.findall(r"-?\d+", item.group(2)))
    print(item.group(1), x, y, width, height)
    break
else:
    raise SystemExit("native Open toolbar rectangle missing")
PY
    )
    "$WINE" "$NEMACS_INPUT_HELPER" --click-client \
      "$((toolbar_x + toolbar_w / 2))" "$((toolbar_y + toolbar_h / 2))"
    sleep .3
    import -window "$window" "$2/visual/toolbar-open-prompt.png"
    xdotool type --clearmodifiers --delay 18 "gui-regression-toolbar.el"
    xdotool key Return
    for _ in $(seq 1 100); do
      grep -Fq "WIN32-GUI-TOOLBAR-SELECT|id=" "$1" && grep -Fq "buffer=\"gui-regression-toolbar.el\"|file=\"C:/base/gui-regression-toolbar.el\"|" "$1" && break
      sleep .1
    done
    grep -Fq "|event=open-file|enabled=t|icon=(24 24)|rect=(" "$1" || exit 20
    grep -Fq "WIN32-GUI-TOOLBAR-SELECT|id=" "$1" || exit 21
    grep -Fq "buffer=\"gui-regression-toolbar.el\"|file=\"C:/base/gui-regression-toolbar.el\"|" "$1" || exit 22
    sleep .5
    import -window "$window" "$2/visual/toolbar-open-visited.png"
    # Keep Win32 F10 menu navigation available while Alt remains Meta.
    xdotool key F10; sleep .2
    import -window "$window" "$2/visual/menu-f10-open.png"
    xdotool key Escape; sleep .2
    # Exercise the native HMENU and shared GNU File menu command path.
    xdotool mousemove --window "$window" 18 8 click 1
    sleep .3
    import -window "$window" "$2/visual/menu-file-open.png"
    xdotool key Down Down Return
    sleep .2
    xdotool type --clearmodifiers --delay 18 "gui-regression-menu.el"
    xdotool key Return
    for _ in $(seq 1 100); do
      grep -Fq "WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=menu-find-file-existing|buffer=\"gui-regression-menu.el\"|file=\"C:/base/gui-regression-menu.el\"|size=110|mode=emacs-lisp-mode|" "$1" && break
      sleep .1
    done
    grep -Fq "WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=menu-find-file-existing|buffer=\"gui-regression-menu.el\"|file=\"C:/base/gui-regression-menu.el\"|size=110|mode=emacs-lisp-mode|" "$1" || exit 17
    import -window "$window" "$2/visual/after-menu-open.png"
    # GNU resolves the later embedded drive root and // suffix recursively, then
    # anchors /bar.el to the current C: volume as c:/bar.el.
    xdotool key ctrl+x ctrl+f; sleep .3
    xdotool key ctrl+a ctrl+k
    xdotool type --clearmodifiers --delay 12 "C:/base/D:/foo//bar.el"
    xdotool key Return
    for _ in $(seq 1 100); do
      grep -Fq "WIN32-GUI-FIND-FILE-RESULT|file=\"c:/bar.el\"|buffer=\"bar.el\"|size=24|mode=emacs-lisp-mode|contents=" "$1" && grep -F "WIN32-GUI-GLYPH-PAINT" "$1" | grep -F "buffer=\"bar.el\"|" >/dev/null && break
      sleep .1
    done
    grep -Fq "WIN32-GUI-FIND-FILE-RESULT|file=\"c:/bar.el\"|buffer=\"bar.el\"|size=24|mode=emacs-lisp-mode|contents=" "$1" || exit 18
    grep -F "WIN32-GUI-GLYPH-PAINT" "$1" | grep -F "buffer=\"bar.el\"|" >/dev/null || exit 19
    import -window "$window" "$2/visual/after-canonical-drive-root-find-file.png"
    # Exercise find-file through the C-x C-f key sequence.
    xdotool key ctrl+x ctrl+f; sleep .3
    xdotool type --clearmodifiers --delay 12 "$NEMACS_TEST_FILE_WIN"
    xdotool key Return; sleep .7
    import -window "$window" "$2/visual/after-absolute-find-file.png"
    # Exercise GNU standard Alt+x command dispatch for end-of-buffer.
    xdotool key --clearmodifiers alt+x; sleep .2
    xdotool type --clearmodifiers --delay 25 "end-of-buffer"
    xdotool key Return; sleep .3
    xdotool type --clearmodifiers --delay 20 "native-menu-save: "
    for _ in $(seq 1 100); do
      grep -Eq "WIN32-GUI-EDIT-STATE.*gui-regression-save\.el.*native-menu-save: " "$1" && break
      sleep .1
    done
    grep -Eq "WIN32-GUI-EDIT-STATE.*gui-regression-save\.el.*native-menu-save: " "$1" || exit 15
    "$WINE" "$NEMACS_INPUT_HELPER" 65e5; sleep .3
    xdotool mousemove --window "$window" 18 8 click 1
    sleep .3
    import -window "$window" "$2/visual/menu-file-save.png"
    xdotool key Down Down Down Down Down Down Down Down Return
    for _ in $(seq 1 80); do
      if cmp -s "$2/menu-save-expected" "$WINEPREFIX/drive_c/gui-regression-save.el" && grep -Fq "WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=save-buffer|buffer=\"gui-regression-save.el\"|file=\"C:/gui-regression-save.el\"|size=130|mode=emacs-lisp-mode|" "$1"; then break; fi
      sleep .1
    done
    cmp "$2/menu-save-expected" "$WINEPREFIX/drive_c/gui-regression-save.el" || exit 16
    grep -Fq "WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=save-buffer|buffer=\"gui-regression-save.el\"|file=\"C:/gui-regression-save.el\"|size=130|mode=emacs-lisp-mode|" "$1" || exit 16
    if [[ ${NELISP_WIN32_MENU_FIFO_ONLY:-0} == 1 ]]; then
      xdotool key ctrl+x ctrl+c; wait "$pid"
      grep -Fq "WIN32-GUI-CLOSED|error=nil" "$1"
      exit 0
    fi
    xdotool type --clearmodifiers --delay 20 "native-gui-save: "
    for _ in $(seq 1 100); do
      grep -Fq "WIN32-GUI-EDIT-STATE|buffer=\"gui-regression-save.el\"|size=147|point=147|" "$1" && break
      sleep .1
    done
    grep -Fq "WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=self-insert-command|buffer=\"gui-regression-save.el\"|file=\"C:/gui-regression-save.el\"|size=147|mode=emacs-lisp-mode|" "$1" || exit 12
    grep -Fq "WIN32-GUI-EDIT-STATE|buffer=\"gui-regression-save.el\"|size=147|point=147|" "$1" || exit 12
    "$WINE" "$NEMACS_INPUT_HELPER" 65e5 1f642; sleep .3
    xdotool key ctrl+x ctrl+s; sleep .7
    # Use the private Win32 helper so SetWindowPos delivers WM_SIZE to the
    # HWND; xdotool windowsize only changes the Wine outer X window.
    "$WINE" "$NEMACS_INPUT_HELPER" --resize 1100 800; sleep .8
    import -window "$window" "$2/visual/resized.png"
    xdotool key ctrl+x ctrl+c; wait "$pid"
    grep -Fq "WIN32-GUI-CLOSED|error=nil" "$1"
  ' _ "$out/gui.log" "$out"
) || fail "visible GUI open/edit/save/quit workflow (see $out/gui.log)"
if [[ ${NELISP_WIN32_TOOLBAR_STYLE_TEST:-0} == 1 ]]; then
  test ! -e "$WINEPREFIX/dosdevices/z:" || fail "Wine restored the host Z: mapping during toolbar style test"
  echo "WIN32-GUI PASS default toolbar image style, disabled actions, rebuilt physical Save ($out)" | tee "$out/result.log"
  exit 0
fi
test -f "$savefile" || fail "GUI did not save the opened file"
test ! -e "$WINEPREFIX/dosdevices/z:" || fail "Wine restored the host Z: mapping during GUI regression"
"$python" - "$out/gui.log" <<'PY' || fail "C-x C-f exact c:/bar.el buffer content differs"
import pathlib, sys
text = pathlib.Path(sys.argv[1]).read_text(errors="replace")
expected = ('WIN32-GUI-FIND-FILE-RESULT|file="c:/bar.el"|buffer="bar.el"|size=24|'
            'mode=emacs-lisp-mode|contents=' + r'"(message \"path-shadow\")' + '\n"|\n')
if expected not in text:
    raise SystemExit("exact c:/bar.el visit record not found")
PY
if [[ ${NELISP_WIN32_MENU_FIFO_ONLY:-0} == 1 ]]; then
  cmp "$out/menu-save-expected" "$savefile" || fail "physical menu Save bytes differ"
  grep -Fq 'WIN32-GUI-MENU-SELECT|id=' "$out/gui.log" || fail "native menu selection did not reenter the shared command loop"
  grep -Fq 'WIN32-GUI-MENU-SYNC|enabled=t|top-level=' "$out/gui.log" || fail "GNU menu-bar keymaps were not installed as a native HMENU"
  grep -Fq '"Emacs-Lisp"' "$out/gui.log" || fail "mode-local Emacs Lisp menu was not included"
  grep -Fq '|font-lock=t|mode=emacs-lisp-mode|buffer="gui-regression.el"|' "$out/gui.log" || fail "initial Emacs Lisp fixture was not fontified"
  grep -Fq 'WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=menu-find-file-existing|buffer="gui-regression-menu.el"|file="C:/base/gui-regression-menu.el"|size=110|mode=emacs-lisp-mode|' "$out/gui.log" || fail "File Open did not visit the exact Emacs Lisp fixture"
  grep -Fq 'WIN32-GUI-DISPATCH-STEP|prefix=[]|last-command=save-buffer|buffer="gui-regression-save.el"|file="C:/gui-regression-save.el"|size=130|mode=emacs-lisp-mode|' "$out/gui.log" || fail "File Save did not save the edited file through GNU save-buffer"
  grep -Fq 'WIN32-GUI-FIND-FILE-RESULT|file="c:/bar.el"|buffer="bar.el"|size=24|mode=emacs-lisp-mode|contents=' "$out/gui.log" || fail "C-x C-f did not resolve the nested // shadow path to c:/bar.el"
  grep -F 'WIN32-GUI-GLYPH-PAINT' "$out/gui.log" | grep -F 'buffer="bar.el"|' >/dev/null || fail "the canonical c:/bar.el buffer was not painted"
  grep -Eq '^WIN32-GUI-DISPATCH-STEP\|prefix=\[\]\|last-command=[^|]*nemacs-main-execute-extended-command[^|]*\|buffer="gui-regression-save\.el"\|' "$out/gui.log" || fail "Alt+x did not dispatch GNU extended command"
  printf '%s\n' 'WIN32-GUI-MENU-FIFO-PASS|open=C:/base/gui-regression-menu.el|mode=emacs-lisp-mode|save=C:/gui-regression-save.el|bytes=138|alt-x=t|before-c-x-save=t|' >>"$out/gui.log"
  echo "WIN32-GUI PASS physical File Open and Save, Alt+x, edit, quit ($out)" | tee "$out/result.log"
  exit 0
fi
"$python" - "$savefile" <<'PY' || fail "saved bytes differ"
import pathlib, sys
actual = pathlib.Path(sys.argv[1]).read_bytes()
expected = (b";; changed- ;; Xdisp syntax-color probe\n"
            b"(defun hello-world ()\n"
            b"  (message \"Hello, world! \xe6\x97\xa5\xe6\x9c\xac\xe8\xaa\x9e\"))\n\n"
            b"(hello-world)\nnative-menu-save: " + "日".encode("utf-8")
            + b"native-gui-save: " + "日🙂\n".encode("utf-8"))
if actual != expected:
    print(f"saved bytes mismatch: {actual!r}", file=sys.stderr)
    raise SystemExit(1)
PY
grep -Eq 'WIN32-GUI-GLYPH-PAINT.*colored=[1-9][0-9]*' "$out/gui.log" || fail "GNU font-lock produced no colored glyphs"
grep -Fq 'WIN32-GUI-MENU-SYNC|enabled=t|top-level=' "$out/gui.log" || fail "GNU menu-bar keymaps were not installed as a native HMENU"
grep -Fq 'WIN32-GUI-MENU-SELECT|id=' "$out/gui.log" || fail "native menu selection did not reenter the shared command loop"
grep -Fq 'sequence=[menu-bar file save-buffer]' "$out/gui.log" || fail "native File menu did not dispatch GNU save-buffer"
grep -Fq '"Emacs-Lisp"' "$out/gui.log" || fail "mode-local Emacs Lisp menu was not included"
grep -Fq '|font-lock=t|mode=emacs-lisp-mode|buffer="gui-regression.el"|' "$out/gui.log" || fail "initial Emacs Lisp buffer did not use GNU fontification"
grep -Fq '|font-lock=t|mode=emacs-lisp-mode|buffer="gui-regression-save.el"|' "$out/gui.log" || fail "C-x C-f did not select genuine Emacs Lisp fontification"
grep -Eq '^WIN32-GUI-DISPATCH-STEP\|prefix=\[\]\|last-command=[^|]*nemacs-main-execute-extended-command[^|]*\|buffer="gui-regression-save\.el"\|' "$out/gui.log" || fail "Alt+x did not dispatch GNU extended command on the opened Emacs Lisp buffer"
grep -Fq 'WIN32-GUI-EDIT-STATE|buffer="gui-regression-save.el"|size=110|point=111|tail=""|' "$out/gui.log" || fail "Alt+x end-of-buffer did not move point to the end"
grep -Fq 'WIN32-GUI-FIND-FILE-RESULT|file="C:/gui-regression-save.el"|buffer="gui-regression-save.el"|size=110|mode=emacs-lisp-mode|' "$out/gui.log" || fail "GNU file visit did not resolve the expected path and source content"
grep -Fq 'WIN32-GUI-FIND-FILE-RESULT|file="c:/bar.el"|buffer="bar.el"|size=24|mode=emacs-lisp-mode|contents=' "$out/gui.log" || fail "C-x C-f did not resolve the nested // shadow path to c:/bar.el"
grep -F 'WIN32-GUI-GLYPH-PAINT' "$out/gui.log" | grep -F 'buffer="bar.el"|' >/dev/null || fail "the canonical c:/bar.el buffer was not painted"
grep -Fq 'WIN32-GUI-WIRE-SELFTEST|bytes=(0 127 128 129 200 255)|length=6|string-bytes=6|word=FFC88100|word-bytes=4|' "$out/gui.log" || fail "Win64 raw byte preflight failed (see $out/gui.log)"
grep -Fq 'WIN32-GUI-GEOMETRY|native=(1100 800 ' "$out/gui.log" || fail "Win32 HWND resize did not reach shared geometry (see $out/gui.log)"
"$python" - "$out/gui.log" <<'PY' || fail "Win32 resize did not grow shared redisplay beyond 80x24"
import pathlib, re, sys
text = pathlib.Path(sys.argv[1]).read_text(errors="replace")
sizes = [(int(w), int(h)) for w, h in re.findall(r"window=(\d+)x(\d+)\|", text)]
if (not sizes or not any(width > 80 and height > 24 for width, height in sizes)
        or (len(sizes) > 1 and not any(width > sizes[0][0] or height > sizes[0][1]
                                       for width, height in sizes[1:]))):
    print(f"shared redisplay sizes did not track the resize beyond 80x24: {sizes}", file=sys.stderr)
    raise SystemExit(1)
PY
"$root/tools/ai/win32-gui-layout-regression.sh" "$WINEPREFIX" \
  "$out/layout-split" || fail "split body and mode-line paint regression (see $out/layout-split)"
echo "WIN32-GUI PASS build stock-image launcher C-x C-f Alt+x end-of-buffer Unicode save quit ($out)" | tee "$out/result.log"
