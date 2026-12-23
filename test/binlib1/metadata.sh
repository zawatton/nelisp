#!/usr/bin/env bash
# Consume the generated header in C++ and link through pkg-config.
set -euo pipefail
ulimit -v 8388608
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
export BINLIB1_FIXTURES="$here"
work=$(mktemp -d "${TMPDIR:-/tmp}/binlib1-pc.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
"${EMACS:-emacs}" -Q --batch -L "$root/lisp" -L "$root/src" -l "$here/build.el" \
    --eval "(binlib1-build-relocatable 'linux-x86_64 'object \"space in path/arith.o\")"
export PKG_CONFIG_PATH="$work/space in path"
test "$(pkg-config --modversion arith)" = 1.2.3

cat > consumer.cc <<'CPP'
#include "arith.h"
#include "arith.h"

extern "C" int64_t host_add(int64_t a) { return a + 2; }
int main() { return binlib_sum(40, 2) == 42 && call_host(40) == 42 ? 0 : 1; }
CPP
python3 - <<'PY'
import os
import shlex
import subprocess

flags = shlex.split(subprocess.check_output(
    ['pkg-config', '--cflags', '--libs', 'arith'], text=True))
subprocess.run([os.environ.get('CXX', 'g++'), '-Wall', '-Werror',
                'consumer.cc', *flags, '-o', 'consumer'], check=True)
subprocess.run(['./consumer'], check=True)
PY

sed '/extern "C" {/d; /^}$/d' 'space in path/arith.h' > arith.h
if "${CXX:-g++}" -I. consumer.cc 'space in path/arith.o' -o mangled > negative.log 2>&1; then
    echo 'A damaged header without C linkage unexpectedly linked' >&2
    exit 1
fi
grep -q 'undefined reference' negative.log
echo "PASS generated C++ header, relocatable pkg-config metadata and negative linkage control"
