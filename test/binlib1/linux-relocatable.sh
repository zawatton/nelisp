#!/usr/bin/env bash
# Verify the Linux object and static archive with real GCC consumers.
set -euo pipefail
ulimit -v 8388608
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
export BINLIB1_FIXTURES="$here"
work=$(mktemp -d "${TMPDIR:-/tmp}/binlib1-rel.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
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
build "(binlib1-build-relocatable 'linux-x86_64 'object \"arith.o\")"
build "(binlib1-build-relocatable 'linux-x86_64 'static \"libarith.a\")"

"$cc" -Wall -Werror -I. -c "$here/consumer.c" -o consumer.o
"$cc" consumer.o arith.o -o object-client
./object-client
"$cc" consumer.o libarith.a -o archive-client
./archive-client
"$cc" -fPIE -static-pie -I. "$here/consumer.c" libarith.a -o static-pie-client
./static-pie-client
readelf -hW static-pie-client > static-pie-header
grep -q 'DYN.*Position-Independent Executable' static-pie-header

readelf -hWr arith.o > object-info
grep -q 'REL (Relocatable file)' object-info
grep -q 'R_X86_64_PLT32.*host_add' object-info
nm -s libarith.a > symbols
grep -q '^binlib_sum in arith.o' symbols
reject grep -q '^add-words in ' symbols
readelf -SW arith.o > sections
grep -q '\.note\.GNU-stack' sections
reject "$cc" consumer.o arith.o arith.o -o duplicate
sed 's/int64_t host_add(/int64_t different_host_name(/' "$here/consumer.c" > unresolved.c
reject "$cc" -I. unresolved.c libarith.a -o undefined
printf 'damaged\n' > bad.a
reject "$cc" consumer.o bad.a -o bad-archive
printf 'damaged\n' > bad.o
reject readelf -h bad.o
echo "PASS Linux object, indexed archive, static PIE, and negative controls"
