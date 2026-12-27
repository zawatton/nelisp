#!/usr/bin/env bash
# Build a library for Windows with the NeLisp runtime alone, then use it from C.
# MinGW, binutils and Wine only check the result.
set -euo pipefail
ulimit -v 8388608
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
work=$(mktemp -d "${TMPDIR:-/tmp}/binlib1-winmake.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
trap 'echo "FAIL line $LINENO" >&2' ERR
cc=${MINGW_CC:-x86_64-w64-mingw32-gcc}
runtime=$(realpath "${NELISP_BIN:-$root/target/nelisp}")
mkdir tools home
for tool in sh dirname; do ln -s "$(command -v $tool)" tools/$tool; done
make_library() {
    env -i PATH="$work/tools" HOME="$work" NELISP_BIN="$runtime" \
        "$root/bin/nelisp" --make-library --target=windows-x86_64 "$@"
}
run_wine() { env -i PATH="$PATH" HOME="$work/home" WINEDEBUG=-all timeout 90 wine "$@"; }

cp "$here/vec.el" "$here/vec-lib.el" .
make_library vec-lib.el out > written
printf 'out/%s\n' lib/vec.obj lib/vec.lib include/vec.h lib/pkgconfig/vec.pc \
    bin/vec.dll lib/vec.dll.lib lib/vec.def | diff - written
test "$(find out -type f | wc -l)" = 7

# Another directory and GNU Emacs give the same bytes.
mkdir -p "other place"
cp vec.el vec-lib.el "other place"
(cd "other place" && make_library vec-lib.el out) > /dev/null
diff -r out "other place/out"
"${EMACS:-emacs}" -Q --batch -L "$root/lisp" -L "$root/src" -l nelisp-library-make \
    --eval "(nelisp-library-make-write \"vec-lib.el\" \"host\" 'windows-x86_64)"
diff -r host out

# The interface is that of the Linux library, and the wrong DLL is refused.
env -i PATH="$work/tools" HOME="$work" NELISP_BIN="$runtime" \
    "$root/bin/nelisp" --make-library vec-lib.el linux > /dev/null
cmp out/include/vec.h linux/include/vec.h
cp -r out before
sed 's/dll" sqrt/dll" sqrtx/' vec-lib.el > bad.el
status=0; make_library bad.el out > stdout 2> stderr || status=$?
test $status = 1
grep -q 'Undeclared shared library imports: ("sqrt")' stderr || { cat stderr; exit 1; }
diff -r before out

# Files, not pipes: grep -q may close a pipe early, which pipefail reports.
nm -s out/lib/vec.lib > index
grep -q '^sum_bytes in vec.obj' index
objdump -p out/bin/vec.dll > dll
grep -q 'DLL Name: msvcrt.dll' dll
grep -Eq '\] sum_bytes$' dll
if ! command -v "$cc" >/dev/null || ! command -v wine >/dev/null; then
    echo "Windows C consumers not run (MinGW GCC or Wine unavailable)"
    exit 0
fi
export PKG_CONFIG_PATH="$work/out/lib/pkgconfig"
"$cc" -Wall -Werror $(pkg-config --cflags vec) "$here/vec-client.c" \
    $(pkg-config --libs vec) -o out/bin/shared.exe
"$cc" -Wall -Werror -Iout/include "$here/vec-client.c" out/lib/vec.lib -o static.exe
"$cc" -Wall -Werror -Iout/include "$here/vec-client.c" out/lib/vec.obj -o object.exe
objdump -p out/bin/shared.exe > shared
grep -q 'DLL Name: vec.dll' shared
objdump -p static.exe > static
if grep -q 'DLL Name: vec.dll' static; then exit 1; fi
(cd out/bin && run_wine shared.exe)
run_wine static.exe
run_wine object.exe
# The version resource of the DLL, as the Windows version API reads it.
cat > version.c <<'C'
#include <windows.h>
#include <stdio.h>
#include <string.h>
int main(void) {
    char data[4096], *text; UINT size;
    if (!GetFileVersionInfoA("vec.dll", 0, sizeof data, data) ||
        !VerQueryValueA(data, "\\StringFileInfo\\040904B0\\FileDescription", (void **)&text, &size))
        return 1;
    return strcmp(text, "Vector functions") != 0;
}
C
"$cc" version.c -lversion -o out/bin/version.exe
(cd out/bin && run_wine version.exe)
echo "PASS Windows object, static library, DLL and import library from --make-library"
