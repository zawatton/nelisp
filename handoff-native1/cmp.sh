#!/bin/bash
# cmp.sh FILE : compare GNU and runtime with changed sources
S=/home/user/nelisp/packages/emacs-lib-core/src
/tmp/w/gnu.sh $1 >/tmp/w/g.out 2>&1
/tmp/w/run.sh $1 ${SRC:-$S/emacs-cc-coding-3.el $S/emacs-cc-coding-4.el $S/emacs-cc-coding-5.el $S/emacs-cc-coding-6.el} >/tmp/w/r.out 2>&1
echo "$(wc -l < /tmp/w/g.out) gnu rows, $(wc -l < /tmp/w/r.out) runtime rows, $(diff -a /tmp/w/g.out /tmp/w/r.out | grep -ac '^<') differ"
paste -d"\n" <(tr "\t" " " </tmp/w/g.out) <(tr "\t" " " </tmp/w/r.out) | awk 'NR%2{a=$0;next} a!=$0{print "G " a; print "R " $0}' | cut -c1-${C:-260} | head -${L:-24}
