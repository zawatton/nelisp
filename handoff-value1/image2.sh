#!/bin/bash
# image2.sh TREE : same checks as image.sh, in parallel groups
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608; cd $1; export HOME=$(mktemp -d) NELISP_BIN=$1/target/nelisp; O=$(mktemp -d)
(for v in walk dump-copy dump-table image-root load-relocate; do echo "verify $v: $(timeout 60 ./target/nelisp --eval "(nelisp--arena-$v-verify)" 2>&1 | tail -1 | cut -c1-150)"; done) > $O/1 &
(for v in load-split boot-load mark-reach swizzle; do echo "verify $v: $(timeout 60 ./target/nelisp --eval "(nelisp--arena-$v-verify)" 2>&1 | tail -4 | tr '\n' ' '| cut -c1-150)"; done; echo "security-smoke: $(timeout 200 bash test/standalone-cold-image-security-smoke.sh 2>&1 | tail -1 | cut -c1-200)") > $O/2 &
(for f in standalone-weak-symbol-mark-check standalone-symbol-eager-object-check standalone-condition-case-root-check gc-port-cons-vector-check gc-port-make-string-check standalone-argv-precise-root-check standalone-symbol-precise-root-check; do echo "$f: $(timeout 100 ./target/nelisp --load test/$f.el 2>&1 | tail -1 | cut -c1-150)"; done
echo "move: $(timeout 100 ./target/nelisp --load /tmp/move11.el 2>&1 | grep -o 'MOVE.*')") > $O/3 & wait; cat $O/?
