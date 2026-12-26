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
# Wine gets a clean environment: some CI variables abort its first start.
run_wine() {
    env -i PATH="$PATH" HOME="$work/home" WINEDEBUG=-all timeout 90 wine "$@"
}
mkdir home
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

build '(binlib1-build-dll "dll/arith.dll")'
"$objdump" -p dll/arith.dll > dll-info
grep -q 'Exception Directory .*\.pdata' dll-info
grep -q 'Dump of .xdata' dll-info
grep -q 'DLL Name: KERNEL32.dll' dll-info
grep -q 'GetCurrentProcessId' dll-info
grep -q 'DllCharacteristics.*00000160' dll-info
for flag in HIGH_ENTROPY_VA DYNAMIC_BASE NX_COMPAT; do grep -q "$flag" dll-info; done
grep -q 'reloc.*DIR64' dll-info
# The name table is sorted while ordinals keep the declared order.
grep -A1 '\[ *2\] answer$' dll-info | grep -q '\[ *0\] evaluate$'
nm -s dll/arith.dll.lib > import-info
grep -q '__imp_evaluate' import-info
printf 'LIBRARY "arith.dll"\nEXPORTS\n    "evaluate"\n    "fault"\n    "answer"\n' |
    cmp - dll/arith.def
# A second build in another directory gives the same bytes.
build '(binlib1-build-dll "again/arith.dll")'
build "(binlib1-build-relocatable 'windows-x86_64 'static \"again/arith.lib\")"
for file in arith.dll arith.dll.lib arith.def; do cmp "dll/$file" "again/$file"; done
cmp lib/arith.lib again/arith.lib
# When LLVM is present, its librarian must produce the same members as ours
# (only the export hints, which it leaves at zero, and file modes differ).
if command -v llvm-lib >/dev/null; then
    llvm-lib /def:dll/arith.def /machine:x64 /out:llvm.lib
    python3 - <<'PY'
from pathlib import Path


def members(path):
    data, offset, result = Path(path).read_bytes(), 8, []
    while offset < len(data):
        size = int(data[offset + 48:offset + 58])
        body = bytearray(data[offset + 60:offset + 60 + size])
        if body[:4] == b'\0\0\xff\xff':
            body[16:18] = b'\0\0'
        result.append((data[offset:offset + 16], bytes(body)))
        offset += 60 + size + size % 2
    return result


assert members('llvm.lib') == members('dll/arith.dll.lib')
PY
else
    echo "Comparison with llvm-lib not run (LLVM unavailable)"
fi

if ! command -v "$cc" >/dev/null || ! command -v wine >/dev/null; then
    echo "Windows C consumers not run (MinGW GCC or Wine unavailable)"
    exit 0
fi
flags=(-Wall -Werror -O0 -nostdlib -fno-stack-protector -Wl,-e,start)
"$cc" "${flags[@]}" -Iobj "$here/consumer.c" obj/arith.obj -lkernel32 -o object.exe
"$cc" "${flags[@]}" -Ilib "$here/consumer.c" lib/arith.lib -lkernel32 -o archive.exe
run_wine object.exe
run_wine archive.exe
reject "$cc" "${flags[@]}" -Iobj "$here/consumer.c" damaged.obj -lkernel32 -o damaged.exe
"$cc" "${flags[@]}" -Idll "$here/seh.c" dll/arith.dll.lib -lkernel32 -lntdll -o dll/consumer.exe
(cd dll && run_wine consumer.exe)
"$cc" "${flags[@]}" "$here/rebase.c" -lkernel32 -o dll/rebase.exe
(cd dll && run_wine rebase.exe)
if command -v lld-link >/dev/null; then
    sdk=$(dirname "$("$cc" -print-file-name=libkernel32.a)")
    "$cc" -O0 -Iobj -c "$here/consumer.c" -o consumer.obj
    lld-link /nologo /nodefaultlib /entry:start /subsystem:console /out:lld.exe \
        consumer.obj lib/arith.lib "$sdk/libkernel32.a"
    run_wine lld.exe
    "$cc" -O0 -Idll -c "$here/seh.c" -o seh.obj
    lld-link /nologo /nodefaultlib /entry:start /subsystem:console /out:dll/lld.exe \
        seh.obj dll/arith.dll.lib "$sdk/libkernel32.a" "$sdk/libntdll.a"
    (cd dll && run_wine lld.exe)
else
    echo "lld-link consumers not run (LLD unavailable)"
fi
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
image = bytearray(Path('dll/arith.dll').read_bytes())
entry = pe + 24 + 112 + 5 * 8
assert any(image[entry:entry + 8])
image[entry:entry + 8] = bytes(8)
Path('unfixed').mkdir()
Path('unfixed/arith.dll').write_bytes(image)
PY
set +e
(cd broken && run_wine consumer.exe)
status=$?
set -e
test "$status" = 14
cp dll/rebase.exe unfixed/
reject bash -c "$(declare -f run_wine); work='$work'; cd unfixed; run_wine rebase.exe"
echo "PASS Windows object, static and import archives, DLL imports, SEH and negative controls"
