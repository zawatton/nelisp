#!/bin/sh
# Build the test libraries and run the clients.
# Needs target/nelisp-lib (docs/embedding.org), Emacs, gcc and python3.
set -e
root=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
runtime=${NELISP_LIBRARY_RUNTIME:-$root/target/nelisp-lib}
make_library () {
    "${EMACS:-emacs}" -Q --batch -L "$root/lisp" -L "$root/src" -l nelisp-embed \
        --eval "(nelisp-embed-make \"$root/test/$1\" \"$work/$2\" \"$runtime\" \"$3\")" >/dev/null
}
make_library embed-lib.spec one "$runtime.cold"
make_library embed-lib2.spec two "$runtime.cold"
make_library embed-lib.spec other "$runtime.artifact.cold"
cd "$work"
gcc -Wall -Ione/include "$root/test/embed-client.c" -o client -Lone/lib -lemb -lpthread -Wl,-rpath,"$work/one/lib"
./client > client.out
diff client.out "$root/test/embed-lib.gnu"
gcc -Wall -Ione/include "$root/test/embed-client.c" -o client-static one/lib/libemb.a -lpthread -ldl
./client-static | diff - "$root/test/embed-lib.gnu"
g++ -Wall -fsyntax-only -Ione/include -x c++ "$root/test/embed-client.c"
gcc -Wall -Ione/include "$root/test/embed-load.c" -o load -ldl
./load one/lib/libemb.so two/lib/libemb2.so other/lib/libemb.so
python3 -I "$root/test/embed-ctypes.py" one/lib/libemb.so
