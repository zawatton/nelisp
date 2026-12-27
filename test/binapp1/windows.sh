#!/usr/bin/env bash
# Build the applications for Windows with the Linux runtime alone, compare
# them with GNU Emacs under Wine and read their icon and version there.
# NELISP_WINDOWS_BIN names nelisp.exe and NELISP_WINDOWS_IMAGE its editor image.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
windows=${NELISP_WINDOWS_BIN:-$root/target/nelisp.exe}
if [ ! -f "$windows" ] || ! command -v wine > /dev/null; then
    echo "Windows applications not run (no $windows or no Wine)"
    exit 0
fi
work=$(mktemp -d "${TMPDIR:-/tmp}/binapp1-win.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
. "$here/common.sh"
runtime=$(realpath "${NELISP_BIN:-$root/target/nelisp}")
options=(--target=windows-x86_64 --runtime="$(realpath "$windows")"
         ${NELISP_WINDOWS_IMAGE:+--image=$(realpath "$NELISP_WINDOWS_IMAGE")})
mkdir tools
for tool in sh dirname; do ln -s "$(command -v $tool)" tools/$tool; done
prepare_sources
# Wine gets a clean environment: some CI variables abort its first start.
wine_prefix=${WINEPREFIX:-$HOME/.wine}
run_wine() {
    env -i PATH="$PATH" HOME="$HOME" LC_ALL=C.UTF-8 WINEDEBUG=-all WINEPREFIX="$wine_prefix" \
        timeout 120 wine "$@"
}

make_application "${options[@]}" wordlist/wordlist-app.el wordlist.exe > /dev/null
make_application "${options[@]}" planner/planner-app.el planner.exe > /dev/null
mkdir again
make_application "${options[@]}" planner/planner-app.el again/planner.exe > /dev/null
cmp again/planner.exe planner.exe
rm -r again
ok "two programs written on Linux, reproducible"

python3 -I - <<'PY'
from pathlib import Path
from struct import unpack_from
data = Path('planner.exe').read_bytes()
pe, = unpack_from('<I', data, 60)
count, = unpack_from('<H', data, pe + 6)
section_alignment, file_alignment = unpack_from('<II', data, pe + 24 + 32)
image_size, header_size = unpack_from('<II', data, pe + 24 + 56)
assert pe + 264 + 40 * count <= header_size
next_rva, names = 0, []
for index in range(count):
    at = pe + 264 + 40 * index
    size, rva, raw_size, raw = unpack_from('<4I', data, at + 8)
    names.append(data[at:at + 8].rstrip(b'\0'))
    assert rva >= next_rva and rva % section_alignment == 0
    assert raw_size == 0 or (raw % file_alignment == 0 and raw >= header_size)
    next_rva = rva + max(size, 1)
assert names[-1] == b'.rsrc', names
assert (next_rva + section_alignment - 1) // section_alignment * section_alignment == image_size
PY
cc=${MINGW_CC:-x86_64-w64-mingw32-gcc}
if command -v "$cc" > /dev/null; then
    "$cc" -Wall -Werror -O1 "$here/resources.c" -lversion -lshell32 -luser32 -o resources.exe
    run_wine resources.exe
    ok "Windows reads the icon and the version of the program"
else
    echo "Icon and version not read (MinGW GCC unavailable)"
fi

run_program() { (cd elsewhere && run_wine "$@"); }
zpath() { printf 'Z:%s' "$1" | tr / '\\'; }
TEXT="$(zpath "$work/text.txt")" SECOND="$(zpath "$work/second file.txt")" OUTPUT=report.txt
# GNU Emacs on Linux opens the same files under their Linux names.
run_gnu() {
    local words=() word
    for word; do
        case $word in Z:*) word=$(printf '%s' "${word#Z:}" | tr '\\' /);; esac
        words+=("$word")
    done
    (cd elsewhere && "${EMACS:-emacs}" -Q --batch -l "$here/gnu-run.el" -- "${words[@]}")
}
mv planner/lisp planner/lisp-away
compare_all "$work/wordlist.exe" "$work/planner.exe"

run_program() { run_wine "$@"; }
damage wordlist.exe
ok "damaged programs are refused with status 1"

echo "PASS windows applications: $passed groups"
