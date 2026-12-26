#!/bin/bash
# cx.sh FILE...: compare several trial files at once, own outputs
S=/home/user/nelisp/packages/emacs-lib-core/src
SRC=${SRC-"$S/emacs-cc-coding-1.el $S/emacs-cc-coding-2.el $S/emacs-cc-coding-3.el $S/emacs-cc-coding-4.el $S/emacs-cc-coding-5.el $S/emacs-cc-coding-6.el $S/files-standalone-buffer.el"}
one(){ n=$(basename $1 .el); (/tmp/w/gnu.sh $1 >/tmp/w/$n.g 2>&1)& (/tmp/w/run.sh $1 $SRC >/tmp/w/$n.r 2>&1); wait
echo "$n: $(wc -l </tmp/w/$n.g) gnu, $(wc -l </tmp/w/$n.r) runtime, $(diff -a /tmp/w/$n.g /tmp/w/$n.r | grep -ac '^<') differ"
diff -a /tmp/w/$n.g /tmp/w/$n.r | grep -a '^[<>]' | sort -k2 -s | cut -c1-${C:-240} | head -${L:-30}; }
export -f one; export SRC S C L
printf '%s\n' "$@" | xargs -P4 -n1 bash -c 'one $0 > /tmp/w/$(basename $0 .el).cx'
for f in "$@"; do cat /tmp/w/$(basename $f .el).cx; done
