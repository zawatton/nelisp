#!/bin/sh
# Run signed Mach-O files from scripts/nelisp-macho-image-acceptance.el on an
# Apple silicon Mac.  They were signed by NeLisp; nothing is signed here.
#
#   emacs --batch -Q -L lisp -L src -L scripts \
#     -l nelisp-macho-image-acceptance -f nelisp-macho-image-acceptance-emit
#   sh scripts/macho-image-acceptance.sh
set -eu
dir="${1:-dist/macho-image-acceptance}"
if [ "$(uname -s)/$(uname -m)" != "Darwin/arm64" ]; then
  echo "GATE-SKIP macho image acceptance requires an arm64 Mac (got $(uname -s)/$(uname -m))"
  exit 0
fi
checked=0
failed=0
expect() { # NAME WANTED-STATUS COMMAND...
  name=$1 want=$2
  shift 2
  got=0
  "$@" || got=$?
  checked=$((checked + 1))
  if [ "$got" -eq "$want" ]; then echo "PASS: $name"; else
    echo "FAIL: $name: status $got, expected $want" >&2
    failed=$((failed + 1))
  fi
}
for file in exit42 imports uses-dylib libtwice.dylib; do
  expect "signature of $file" 0 codesign --verify --verbose "$dir/$file"
done
expect "exit42 runs" 42 "$dir/exit42"
expect "imports runs" 42 "$dir/imports"
expect "uses-dylib runs" 42 "$dir/uses-dylib"
# The system linker and dyld accept the dylib, and dyld relocates its pointer.
cat > "$dir/main.c" <<'EOC'
#include <dlfcn.h>
extern long twice(long);
extern long (*twice_pointer)(long);
int main(void) {
  void *self = dlopen("@executable_path/libtwice.dylib", RTLD_NOW);
  return self && dlsym(self, "twice") == (void *)twice
    && twice_pointer(-4) == 8 ? 0 : 1;
}
EOC
expect "clang links the dylib" 0 clang -o "$dir/c-uses-dylib" "$dir/main.c" "$dir/libtwice.dylib"
expect "C calls the dylib" 0 "$dir/c-uses-dylib"
echo "GATE-COUNT checked=$checked findings=$failed"
[ "$failed" -eq 0 ]
