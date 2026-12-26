#!/usr/bin/env bash
# net-wine-loopback.sh LINUX-RUNTIME WINDOWS-EXE
#
# Run test/standalone-net-loopback-check.el on a Linux runtime and, under
# wine, on the Windows one, and compare what they print.  Exit 0 when both
# finished and agree, 77 when wine is missing.
#
#   WINEPREFIX               [a new directory, removed at the end]
#   NELISP_TEST_SQLITE_DLL   a stand-in for the winsqlite3.dll that Windows
#                            has and wine lacks; the PE imports it
#
# wine gets a small environment: wine64 9.0 aborts on a very large one.
set -u
root=$(cd "$(dirname "$0")/.." && pwd) || exit 2
linux=$(realpath "$1") && windows=$(realpath "$2") || exit 2
wine=$(command -v wine64 || ls /usr/lib/wine/wine64 2>/dev/null || command -v wine)
[ -n "$wine" ] || { echo "SKIP: no wine" >&2; exit 77; }
work=$(mktemp -d) || exit 2
trap 'rm -rf "$work"' EXIT
prefix=${WINEPREFIX:-$work/prefix}
cd "$root" || exit 2
run() { env -i HOME="$work" PATH="$PATH" NELISP_ROOT=. "$@"; }
if [ -n "${NELISP_TEST_SQLITE_DLL:-}" ]; then
  mkdir -p "$prefix"
  run WINEDEBUG=-all WINEPREFIX="$prefix" timeout 100 "$wine" wineboot -i || exit 2
  cp "$NELISP_TEST_SQLITE_DLL" \
     "$prefix/drive_c/windows/system32/winsqlite3.dll" || exit 2
fi
check=test/standalone-net-loopback-check.el
run timeout 100 "$linux" --load $check > "$work/linux" 2> "$work/linux.err"
echo "linux rc=$?"
run WINEDEBUG=-all WINEPREFIX="$prefix" timeout 100 "$wine" "$windows" \
    --load $check > "$work/windows.raw" 2> "$work/windows.err"
echo "windows rc=$?"
tr -d '\r' < "$work/windows.raw" > "$work/windows"
for side in linux windows; do
  grep -q '^done$' "$work/$side" ||
    { echo "FAIL: $side did not finish"; tail -5 "$work/$side.err"; exit 1; }
done
diff "$work/linux" "$work/windows" || { echo "FAIL: they differ"; exit 1; }
cat "$work/linux"
echo "PASS: $(grep -c ': ' "$work/linux") rows"
