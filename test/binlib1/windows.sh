#!/usr/bin/env bash
# Check Win64 archive and DLL ABI, and unwind an actual access violation.
set -euo pipefail
ulimit -v 8388608
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
export BINLIB1_FIXTURES="$here"
work=$(mktemp -d "${TMPDIR:-/tmp}/binlib1-win.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
cc=${MINGW_CC:-x86_64-w64-mingw32-gcc}
objdump=${OBJDUMP:-objdump}
build() {
    "${EMACS:-emacs}" -Q --batch -L "$root/lisp" -L "$root/src" -l "$here/build.el" --eval "$1"
}
reject() {
    if "$@" > negative.log 2>&1; then
        echo "Unexpected success: $*" >&2
        exit 1
    fi
}

build "(binlib1-build-relocatable 'windows-x86_64 'object \"obj/arith.obj\")"
build "(binlib1-build-relocatable 'windows-x86_64 'static \"lib/arith.lib\")"
"$objdump" -hr obj/arith.obj > coff-info
grep -q '\.pdata' coff-info
grep -q '\.xdata' coff-info
grep -q 'IMAGE_REL_AMD64_ADDR32NB.*\.xdata' coff-info
grep -q 'IMAGE_REL_AMD64_ADDR64.*word' coff-info
nm -s lib/arith.lib > archive-info
grep -q '^binlib_sum in arith.obj' archive-info
reject grep -q '^add-words in ' archive-info
printf 'damaged\n' > damaged.obj
reject "$objdump" -h damaged.obj

if command -v x86_64-w64-mingw32-dlltool >/dev/null || command -v dlltool >/dev/null; then
    build '(binlib1-build-dll "dll/arith.dll")'
    "$objdump" -p dll/arith.dll > dll-info
    grep -q 'Exception Directory .*\.pdata' dll-info
    grep -q 'Dump of .xdata' dll-info
    grep -q 'DLL Name: KERNEL32.dll' dll-info
    grep -q 'GetCurrentProcessId' dll-info
    nm -s dll/arith.dll.lib > import-info
    grep -q '__imp_evaluate' import-info
else
    echo "Windows DLL and import library not run (MinGW dlltool unavailable)"
fi

if ! command -v "$cc" >/dev/null || ! command -v wine >/dev/null; then
    echo "Windows C consumers not run (MinGW GCC or Wine unavailable)"
    exit 0
fi
flags=(-Wall -Werror -O0 -nostdlib -fno-stack-protector -Wl,-e,start)
"$cc" "${flags[@]}" -Iobj "$here/consumer.c" obj/arith.obj -lkernel32 -o object.exe
"$cc" "${flags[@]}" -Ilib "$here/consumer.c" lib/arith.lib -lkernel32 -o archive.exe
timeout 90 wine object.exe
timeout 90 wine archive.exe
reject "$cc" "${flags[@]}" -Iobj "$here/consumer.c" damaged.obj -lkernel32 -o damaged.exe
if [[ ! -f dll/arith.dll.lib ]]; then
    exit 0
fi
"$cc" "${flags[@]}" -Idll "$here/seh.c" dll/arith.dll.lib -lkernel32 -lntdll -o dll/consumer.exe
(cd dll && timeout 90 wine consumer.exe)
mkdir broken
cp dll/consumer.exe broken/
python3 - <<'PY'
from pathlib import Path
from struct import unpack_from
image = bytearray(Path('dll/arith.dll').read_bytes())
pe, = unpack_from('<I', image, 0x3c)
entry = pe + 24 + 112 + 3 * 8
assert any(image[entry:entry + 8])
image[entry:entry + 8] = bytes(8)
Path('broken/arith.dll').write_bytes(image)
PY
set +e
(cd broken && timeout 90 wine consumer.exe)
status=$?
set -e
test "$status" = 14
echo "PASS Windows object, static and import archives, DLL imports, SEH and negative controls"
