#!/usr/bin/env bash
# Build two different applications for Linux with the NeLisp runtime alone and
# compare them with GNU Emacs, which runs the same embedded files.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
work=$(mktemp -d "${TMPDIR:-/tmp}/binapp1.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
. "$here/common.sh"
runtime=$(realpath "${NELISP_BIN:-$root/target/nelisp}")
options=(${NELISP_IMAGE:+--image=$(realpath "$NELISP_IMAGE")})
mkdir tools
for tool in sh dirname; do ln -s "$(command -v $tool)" tools/$tool; done
prepare_sources

make_application "${options[@]}" wordlist/wordlist-app.el wordlist.bin > written
make_application "${options[@]}" planner/planner-app.el planner.bin >> written
printf '%s\n' "$work/wordlist.bin" "$work/planner.bin" | diff - written
ok "two programs written without GNU Emacs, GCC, binutils or Python"

mkdir again
cp -r planner again/copy
(cd again && make_application "${options[@]}" copy/planner-app.el > /dev/null)
cmp again/planner planner.bin
"${EMACS:-emacs}" -Q --batch -L "$root/lisp" -L "$root/src" -l nelisp-application-make \
    --eval "(nelisp-application-make-write \"wordlist/wordlist-app.el\" 'linux-x86_64 \"host.bin\"
             \"$runtime\" ${NELISP_IMAGE:+\"$(realpath "$NELISP_IMAGE")\"})"
cmp host.bin wordlist.bin
rm -r again host.bin
if grep -qF "$work" planner.bin; then fail "a build path is in the program"; fi
ok "equal bytes from another directory and from GNU Emacs"

# The programs run without their sources.
mv wordlist wordlist-away
mv planner/lisp planner/lisp-away
run_program() { (cd elsewhere && env -i HOME=/nonexistent LC_ALL=C.UTF-8 "$@"); }
TEXT=$work/text.txt SECOND="$work/second file.txt" OUTPUT=report.txt
compare_all "$work/wordlist.bin" "$work/planner.bin"
mv planner/lisp-away planner/lisp

if command -v strace > /dev/null; then
    (cd elsewhere && strace -f -e trace=file -o ../trace "$work/planner.bin" show house > /dev/null)
    if grep -E "\"($root|$work/planner/|/tmp/(emacs|application))" trace; then
        fail "the program opens files outside itself"
    fi
    grep -E '"[^"]+"' trace | grep -v ENOENT | grep -c open > /dev/null
    ok "strace: no file of the checkout, no unpacked file"
else
    echo "strace not run (unavailable)"
fi

# Other ways to be started.
ln -s "$work/planner.bin" linked
test "$(./linked list | tail -1)" = house
test "$(PATH="$work:$PATH" planner.bin list | tail -1)" = house
(exec -a renamed ./planner.bin list) > renamed
grep -qx house renamed
seq 4 | xargs -P4 -I{} sh -c './planner.bin show house > parallel.{}'
for copy in 1 2 3 4; do cmp parallel.$copy parallel.1; done
cp planner.bin moving
./moving show house > before
rm moving
ok "symbolic link, PATH, another name and parallel runs"

run_program() { "$@"; }
damage wordlist.bin
ok "damaged programs are refused with status 1"

refuse() { # STATUS PATTERN ARGUMENT...
    local expected=$1 pattern=$2 status=0
    shift 2
    make_application "$@" > stdout 2> stderr || status=$?
    test $status = "$expected" || fail "status $status instead of $expected for $*: $(cat stderr)"
    grep -Eq -- "$pattern" stderr || fail "$*: $(cat stderr)"
    test ! -s stdout
    cmp before planner.bin
    test -z "$(find . -name '.nelisp-library*')"
}
cp planner.bin before
spec() { sed "$1" planner/planner-app.el > planner/bad.el; }
refuse 2 '^Usage:'
refuse 2 '^Usage:' planner/planner-app.el planner.bin extra
refuse 2 '^Usage:' --unknown planner/planner-app.el
refuse 1 'Unsupported application target' --target=macos planner/planner-app.el planner.bin
refuse 1 'nosuch' planner/nosuch.el planner.bin
refuse 1 'No runtime' --runtime="$work/nosuch" planner/planner-app.el planner.bin
refuse 1 'is not a runtime' --runtime=text.txt planner/planner-app.el planner.bin
refuse 1 'already contains an application' --runtime=wordlist.bin planner/planner-app.el planner.bin
refuse 1 'is not an image' --image=text.txt planner/planner-app.el planner.bin
spec 's/:version/:verson/';                refuse 1 'Unknown library property: :verson' planner/bad.el planner.bin
spec 's/2.0.7/2.0b/';                      refuse 1 'numbers separated by dots' planner/bad.el planner.bin
spec 's/:entry planner-main/:entry "x"/';  refuse 1 ':entry must name a function' planner/bad.el planner.bin
spec 's/("lisp")/("nothing")/';            refuse 1 'No such file or directory' planner/bad.el planner.bin
spec 's/"nelisp-json"/"no-library"/';      refuse 1 'Library not found: no-library' planner/bad.el planner.bin
spec 's,packages/plan-text,packages/none,'; refuse 1 'Package directory not found' planner/bad.el planner.bin
ok "wrong use of the command is refused and keeps the earlier program"

echo "PASS linux applications: $passed groups"
