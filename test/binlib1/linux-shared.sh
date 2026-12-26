#!/usr/bin/env bash
# Exercise ELF loading, ordinary linking, relocations and loader hooks.
set -euo pipefail
ulimit -v 8388608
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
work=$(mktemp -d "${TMPDIR:-/tmp}/binlib1-dyn.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
export LD_LIBRARY_PATH="$work${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
cc=${CC:-gcc}
build() {
    "${EMACS:-emacs}" -Q --batch -L "$root/lisp" -L "$root/src" -l "$here/build.el" --eval "$1"
}
reject() {
    if "$@" > negative.log 2>&1; then
        echo "Unexpected success: $*" >&2
        exit 1
    fi
}
"$cc" -Wall -Werror -shared -fPIC "$here/events.c" -Wl,-soname,libevents.so.1 -o libevents.so.1
cp "$here/linux-shared.el" source.el
sed 's/(40 0 0 0 0 0 0 0)/(41 0 0 0 0 0 0 0)/' source.el > second.el
build "(binlib1-build-shared 'linux-x86_64 \"source.el\" '((\"./libevents.so.1\" host_add record_event)) \"libarith.so\")"
build "(binlib1-build-shared 'linux-x86_64 \"second.el\" '((\"./libevents.so.1\" host_add record_event)) \"libsecond.so\")"
readelf -hdWr libarith.so > elf-info
grep -q 'DYN (Shared object file)' elf-info
grep -q '(SONAME).*\[libarith.so\]' elf-info
grep -q '(NEEDED).*\[libevents.so.1\]' elf-info
grep -q '(GNU_HASH)' elf-info
grep -q '(INIT)' elf-info
grep -q '(FINI)' elf-info
grep -q 'R_X86_64_RELATIVE' elf-info
grep -q 'R_X86_64_GLOB_DAT.*host_add' elf-info
reject grep -q TEXTREL elf-info
nm -D --defined-only --format=posix libarith.so > exports
test "$(cut -d' ' -f1 exports)" = evaluate@@ARITH_1

"$cc" -Wall -Werror "$here/dlopen.c" -L. -l:libevents.so.1 -ldl -o dlopen-client
./dlopen-client ./libarith.so ./libsecond.so
"$cc" -Wall -Werror -I. "$here/elf-link.c" -L. -larith -l:libevents.so.1 -o linked-client
./linked-client
printf 'damaged\n' > damaged.so
reject ./dlopen-client ./damaged.so ./libsecond.so
reject build "(binlib1-build-shared 'linux-x86_64 \"source.el\" '((\"./libevents.so.1\" host_add)) \"bad.so\")"
grep -q 'Undeclared shared library imports' negative.log
test ! -e bad.so
echo "PASS Linux shared normal link, two dlopen bases, imports, lifecycle and negative controls"
