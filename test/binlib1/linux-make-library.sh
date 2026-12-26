#!/usr/bin/env bash
# Build a library with the NeLisp runtime alone, then use it from C and Python.
# GCC, binutils and Python only check the result.
set -euo pipefail
ulimit -v 8388608
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
work=$(mktemp -d "${TMPDIR:-/tmp}/binlib1-make.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
cc=${CC:-gcc}
passed=0
ok() { passed=$((passed + 1)); echo "ok $passed - $1"; }
fail() { echo "FAIL $1" >&2; exit 1; }
trap 'echo "FAIL line $LINENO" >&2' ERR
has() { grep -Eq -- "$2" "$1" || fail "$1 lacks $2"; }
lacks() { if grep -Eq -- "$2" "$1"; then fail "$1 contains $2"; fi; }

# A search path with only what the shell wrapper needs.
mkdir tools
for tool in sh dirname; do ln -s "$(command -v $tool)" tools/$tool; done
runtime=$(realpath "${NELISP_BIN:-$root/target/nelisp}")
make_library() { env -i PATH="$work/tools" HOME="$work" NELISP_BIN="$runtime" "$root/bin/nelisp" --make-library "$@"; }

cp "$here/vec.el" "$here/vec-lib.el" .
make_library vec-lib.el out > written
test "$(wc -l < written)" = 7
while read -r file; do test -e "$file"; done < written
ok "all files written without GNU Emacs, GCC, binutils or Python"

# Reproducibility: another directory, a second run over old files, GNU Emacs.
mkdir -p "other place"
cp vec.el vec-lib.el "other place"
(cd "other place" && make_library vec-lib.el) > /dev/null
make_library vec-lib.el out > /dev/null
(cd "other place" && diff -r lib ../out/lib && diff -r include ../out/include)
"${EMACS:-emacs}" -Q --batch -L "$root/lisp" -L "$root/src" -l nelisp-library-make \
    --eval '(nelisp-library-make-write "vec-lib.el" "host")'
diff -r host out
NELISP_NO_RUNTIME_DUMP=1 NELISP_BIN="$runtime" "$root/bin/nelisp" --make-library vec-lib.el bare > /dev/null
diff -r bare out
! grep -rqF "$work" out
ok "equal bytes from two directories, two runs, GNU Emacs and the bare runtime"

(cd out/lib && ar rcsD ../../gnu.a vec.o)
cmp gnu.a out/lib/libvec.a
nm -s out/lib/libvec.a > index
has index '^sum_bytes in vec.o'
lacks index '^sum-bytes in '
ok "archive equals the one of GNU ar"

readelf -W -a out/lib/vec.o > object
has object 'REL \(Relocatable file\)'
has object 'note\.GNU-stack +PROGBITS +0+ [0-9a-f]+ 0+ 00 +0 '
has object 'FUNC +LOCAL .* sum-bytes$'
has object 'FUNC +GLOBAL .* sum_bytes$'
readelf -W -a out/lib/libvec.so > shared 2> warnings
test ! -s warnings
has shared 'DYN \(Shared object file\)'
has shared '\(SONAME\).*\[libvec\.so\.1\]'
has shared '\(NEEDED\).*\[libm\.so\.6\]'
has shared '\(GNU_HASH\)'
has shared 'FLAGS\).*BIND_NOW'
has shared 'GNU_RELRO +0x'
has shared 'GNU_STACK .* RW +0x'
lacks shared 'LOAD .* RWE '
lacks shared 'TEXTREL|sum-bytes|eh_frame'
has shared 'Name: VEC_1$'
has shared 'Name: GLIBC_2.2.5 '
nm -D --defined-only out/lib/libvec.so | awk '{print $3}' | sort > exports
printf '%s@@VEC_1\n' answer fill_bytes half root scale sum_bytes via_callback | sort | diff - exports
env LD_BIND_NOW=1 ldd -r out/lib/libvec.so > loaded 2>&1
has loaded 'libm\.so\.6 => /'
lacks loaded 'undefined|not found'
ok "readelf, nm and ldd accept the object and the shared library"

"$cc" -Wall -Werror -Iout/include -c "$here/vec-client.c" -o client.o
"$cc" client.o -l:libvec.a -Lout/lib -lm -o static-client
./static-client
ldd static-client > static-ldd
lacks static-ldd libvec
"$cc" -static client.o out/lib/libvec.a -lm -o full-static-client
./full-static-client
"$cc" client.o out/lib/vec.o -lm -o object-client 2> warnings
test ! -s warnings
./object-client
ok "C program runs with the archive, fully static and with the object"

export PKG_CONFIG_PATH="$work/out/lib/pkgconfig"
test "$(pkg-config --modversion vec)" = 1.2.3
test "$(pkg-config --static --libs vec | grep -c -- '-lm')" = 1
"$cc" -Wall -Werror $(pkg-config --cflags vec) "$here/vec-client.c" $(pkg-config --libs vec) -o shared-client
LD_LIBRARY_PATH=out/lib ./shared-client
LD_LIBRARY_PATH=out/lib ldd shared-client > shared-ldd
has shared-ldd 'libvec\.so\.1 => out/lib/libvec\.so\.1'
if "$cc" client.o -Lout/lib -lvec -Wl,--defsym=x=sum-bytes -o hidden 2> /dev/null; then fail "internal symbol linked"; fi
ok "C program runs with the shared library through pkg-config"

# Two products export the same name: each caller reaches its own library.
for product in one two; do
    mkdir $product
    value=1; test $product = one || value=2
    echo "(defun which () $value)" > $product/which.el
    echo "(:name \"$product\" :version \"3.0\" :sources (\"which.el\")
           :exports ((:name which :args () :return i64)))" > $product/spec.el
    make_library $product/spec.el $product > /dev/null
    printf '#include "%s.h"\nint64_t from_%s(void) { return which(); }\n' $product $product > $product/use.c
    "$cc" -shared -fPIC -I$product/include $product/use.c -L$product/lib -l$product \
          -Wl,-rpath,"$work/$product/lib" -o libuse$product.so
done
cat > both.c <<'C'
#include <stdint.h>
int64_t from_one(void), from_two(void);
int main(void) { return from_one() == 1 && from_two() == 2 ? 0 : 1; }
C
"$cc" both.c -L. -luseone -lusetwo -Wl,-rpath,"$work" -o both
./both
ok "two libraries with one export name work in one process"

python3 - <<'PY' > names.el
n = 60
for i in range(n):
    print(f"(defun name-{i} () {i * 7})")
open("names-lib.el", "w").write('(:name "names" :version "0.1" :sources ("names.el") :exports (' +
    " ".join(f"(:name entry_{i} :function name-{i} :args () :return i64)" for i in range(n)) + "))")
PY
make_library names-lib.el names > /dev/null
# A function that no library has: immediate binding reports it at load time.
echo '(defun f () (extern-call no_such_function))' > absent.el
echo '(:name "absent" :version "1" :sources ("absent.el") :exports ((:name f :args () :return i64))
      :imports (("libm.so.6" no_such_function)))' > absent-lib.el
make_library absent-lib.el absent > /dev/null
# (A file cut inside a mapped segment is a SIGBUS in the loader for any library.)
head -c 60 out/lib/libvec.so > truncated.so
python3 "$here/vec-ctypes.py"
ok "Python ctypes: calls, two libraries, 60 hashed names, errors for wrong use"

# The documented consequence of having no unwind tables.
cat > throw.cc <<'CPP'
#include <cstdlib>
#include <exception>
#include "vec.h"
extern "C" int64_t thrower(int64_t) { throw 1; }
int main() {
    std::set_terminate([] { std::_Exit(42); });
    try { via_callback(reinterpret_cast<void *>(thrower), 0); } catch (int) { return 1; }
    return 2;
}
CPP
"${CXX:-g++}" -Iout/include throw.cc out/lib/libvec.a -lm -o throw
status=0; ./throw || status=$?
test $status = 42
ok "an exception through the library ends in std::terminate"

# Wrong use of the command: a message, a status and no change of the output.
cp -r out before
refuse() { # STATUS PATTERN SPEC-FILE [ARGUMENT...]
    local expected=$1 pattern=$2 status=0
    shift 2
    make_library "$@" > stdout 2> stderr || status=$?
    test $status = "$expected" || fail "status $status instead of $expected for $*: $(cat stderr)"
    has stderr "$pattern"
    test ! -s stdout
    diff -r before out
    test -z "$(find out -name '.nelisp-library*')"
}
refuse 2 '^Usage:'
refuse 2 '^Usage:' vec-lib.el out extra
refuse 2 '^Usage:' --unknown
refuse 2 '^Usage:' --target=macos vec-lib.el out
refuse 2 '^Usage:' --target=windows-x86_64
refuse 1 'nosuch\.el' nosuch.el out
edit() { sed "$1" vec-lib.el > bad.el; }
edit 's/:version "1.2.3"/:version "1.2-beta"/';   refuse 1 'numbers separated by dots' bad.el out
edit 's/:version/:verson/';                       refuse 1 'Unknown library property: :verson' bad.el out
edit 's/:function sum-bytes/:function absent/';   refuse 1 'unknown function: absent' bad.el out
edit 's/:company/:compny/;s/:version-info/:version-inf/'; refuse 1 'Unknown library property: :version-inf' bad.el out
edit 's/(pointer u64)/(pointer)/';                refuse 1 'Invalid C signature for sum_bytes' bad.el out
edit 's/:args (double) :return double/:args (double) :return float/'
                                                  refuse 1 'Invalid C signature' bad.el out
edit 's/sqrt/sqrtx/';                             refuse 1 'Undeclared shared library imports: \("sqrt"\)' bad.el out
edit 's/:name answer :args () :return i64/:name answer :args () :return double/'
                                                  refuse 1 'answer returns a machine word' bad.el out
edit 's/:name answer/:name int/';                 refuse 1 'Invalid C identifier' bad.el out
edit 's/:name "vec"/:name "a b"/';                refuse 1 'Invalid library :name' bad.el out
(cat vec-lib.el; echo '(:name "x")') > bad.el;    refuse 1 'Expected one property list' bad.el out
echo '(:name "vec"' > bad.el;                     refuse 1 'End of file' bad.el out
echo '(defun nelisp-library-init () 0)' > hook.el
edit 's/("vec.el")/("vec.el" "hook.el")/';        refuse 1 'no effect in a static archive' bad.el out
edit 's,"libm.so.6",".//truncated.so",';          refuse 1 'range|shared library' bad.el out
ok "wrong use of the command is refused and keeps the earlier files"

echo "PASS linux-make-library: $passed groups"
