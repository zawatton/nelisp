#!/usr/bin/env bash
# Build a portable NeLisp Win64 GUI ZIP from this checkout, including its
# uncommitted edits.  See docs/win64-package.md.
#
# Usage: tools/win64/build-win64-zip.sh OUTPUT.zip
#
# Steps:
#   1. tools/ai/win32-gui-regression.sh builds a fresh nelisp.exe (PE), the
#      Win32 GUI DLL and the stock runtime image from this tree in a private
#      Wine prefix, then runs the stock open/edit/save/split/quit smoke.
#   2. tools/win64/fetch-dll-sources.sh writes OUTPUT-dll-sources.tar, the
#      sources of the shipped DLLs; publish it with the ZIP.  Its downloads are
#      cached in WORK/dll-sources-cache.
#   3. tools/win64/package-win64.py checks that run against this checkout and
#      writes OUTPUT.zip with BUILD-INFO.txt recording the source revision.
#
# Environment:
#   NELISP_WIN64_WORK       work directory for build runs
#                           (default: target/win64-zip-build in this checkout)
#   NELISP_TEST_SQLITE_DLL  Wine-only winsqlite3.dll for the smoke test.  It is
#                           copied into the Wine prefix only, never into the ZIP.
#   EMACS, MINGW_CC, WINE, PYTHON  tool overrides (see win32-gui-regression.sh)
# Dependencies: GNU Emacs 31.1, MinGW-w64 GCC, Wine, Xvfb, xdotool, ImageMagick,
# Python 3.  Takes roughly 20-40 minutes.
set -euo pipefail

if (( $# != 1 )); then
  sed -n '2,25p' "$0" >&2
  exit 2
fi
output=$1
case "$output" in *.zip) ;; *) echo "OUTPUT must end in .zip: $output" >&2; exit 2;; esac
mkdir -p "$(dirname "$output")"
output=$(cd "$(dirname "$output")" && pwd)/$(basename "$output")
if [[ -e "$output" ]]; then echo "refusing to overwrite $output" >&2; exit 2; fi
sources_name=$(basename "${output%.zip}")-dll-sources.tar
if [[ -e "${output%.zip}-dll-sources.tar" ]]; then
  echo "refusing to overwrite ${output%.zip}-dll-sources.tar" >&2; exit 2
fi

root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
python=${PYTHON:-python3}
work=${NELISP_WIN64_WORK:-"$root/target/win64-zip-build"}
mkdir -p "$work"
work=$(cd "$work" && pwd)
if [[ -n "${NELISP_TEST_SQLITE_DLL:-}" ]]; then
  test -f "$NELISP_TEST_SQLITE_DLL" || { echo "NELISP_TEST_SQLITE_DLL not found" >&2; exit 2; }
  case "$(cd "$(dirname "$NELISP_TEST_SQLITE_DLL")" && pwd)/" in
    "$root"/*) echo "keep NELISP_TEST_SQLITE_DLL outside the source tree" >&2; exit 2;;
  esac
fi

echo "== source $(git rev-parse HEAD)$(test -z "$(git status --porcelain)" || echo ' (with local edits)')"
# Before the long build, so that a missing source fails early.
echo "== DLL sources $sources_name"
rm -f "$work/$sources_name"
bash tools/win64/fetch-dll-sources.sh "$work/$sources_name" "$work/dll-sources-cache"
before=$(ls -1d "$work"/run.* 2>/dev/null | sort || true)
echo "== build and stock smoke: tools/ai/win32-gui-regression.sh $work"
bash tools/ai/win32-gui-regression.sh "$work"
run=$(comm -13 <(printf '%s\n' "$before") <(ls -1d "$work"/run.* | sort) | tail -1)
test -n "$run" || { echo "no new build run under $work" >&2; exit 1; }
echo "== package $run"
rm -rf "$work/gnutls-dlls"
bash tools/win64/fetch-gnutls-dlls.sh "$work/gnutls-dlls"
"$python" tools/win64/package-win64.py "$run" "$output" "$work/gnutls-dlls" "$work/$sources_name"
