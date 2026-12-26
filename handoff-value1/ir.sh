#!/bin/bash
# ir.sh TREE OUT JOBS [ROWS]: callgrind Ir of each row, resumable, JOBS at once on own CPUs
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs SELFGATE_IR_BACKEND=callgrind MEASURE_IR_ALLOW_MISSING=1 MEASURE_IR_TREE=$1 OUT=$2
ulimit -v 8388608; mkdir -p $OUT /tmp/irw
one(){ r=$2; [ -s $OUT/$r ] && exit 0; f=/tmp/irw/$r; rm -rf $f
 SELFGATE_CPUS=$1 MEASURE_IR_WORK_DIR=$f timeout 600 /home/user/nelisp/tools/ai/selfgate/measure-ir.sh 1 $r > $OUT/$r.log 2>&1
 awk -F'\t' -v r=$r '$2==r' $OUT/$r.log > $OUT/$r; }
export -f one
tr ' ' '\n' < ${4:-/tmp/rows.txt} | grep . | awk -v j=$3 '{print (NR%j), $1}' | xargs -P $3 -L 1 bash -c 'one "$@"' _
