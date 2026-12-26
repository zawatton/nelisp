#!/bin/bash
# build.sh TAG: snapshot the tree, build, bake, result in /tmp/TAG
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
B=/home/user/nb; mkdir -p $B
(cd /home/user/nelisp && git ls-files -co --exclude-standard | while read -r f; do [ -e "$f" ] && echo "$f"; done | tar -T - -cf - | tar -xf - -C $B)
[ -d $B/target ] || cp -a /home/user/nelisp/target /home/user/nelisp/build $B/
[ -e $B/.git ] || (cd $B && git init -q)
cd $B; mkdir -p /tmp/$1
s=$(date +%s)
make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1 > /tmp/$1/build.log 2>&1 || { echo "BUILD FAILED"; tail -5 /tmp/$1/build.log; exit 1; }
echo "built $(( $(date +%s)-s ))s"
cp target/nelisp-dynamic target/nelisp; cp target/nelisp-dynamic.cold target/nelisp.cold; cp target/nelisp-dynamic.cold.digest target/nelisp.cold.digest
make -f mk/emacs-lib.mk build/nemacs-runtime.dump NELISP_BIN=target/nelisp > /tmp/$1/bake.log 2>&1 || { echo "BAKE FAILED"; tail -5 /tmp/$1/bake.log; exit 1; }
cp target/nelisp build/nemacs-runtime.dump /tmp/$1/
echo "baked $(( $(date +%s)-s ))s"
