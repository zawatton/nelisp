#!/bin/bash
# cmp.sh FILE : compare GNU and runtime with changed sources
S=/home/user/nelisp/packages/emacs-lib-core/src
/tmp/w/gnu.sh $1 >/tmp/w/d4.g 2>&1
/tmp/w/run.sh $1 ${SRC:-$S/emacs-cc-coding-3.el $S/emacs-cc-coding-4.el $S/emacs-cc-coding-5.el $S/emacs-cc-coding-6.el} >/tmp/w/d4.r 2>&1
echo "$(wc -l < /tmp/w/d4.g) gnu rows, $(wc -l < /tmp/w/d4.r) runtime rows, $(diff -a /tmp/w/d4.g /tmp/w/d4.r | grep -ac '^<') differ"
paste -d"\n" <(tr "\t" " " </tmp/w/d4.g) <(tr "\t" " " </tmp/w/d4.r) | awk 'NR%2{a=$0;next} a!=$0{print "G " a; print "R " $0}' | cut -c1-${C:-260} | head -${L:-24}
