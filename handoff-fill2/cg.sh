#!/bin/bash
# cg.sh nl|gnu FILE.el LO HI -> per-call Ir; keeps profiles NAME.WHO.N.cg
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
R=/home/user/nelisp; D=/tmp/claude-0/s/034577748738/scratchpad; w=$1; f=$(realpath $2); b=$(basename $f .el)
BIN=${BIN:-$R/target/nelisp}; DUMP=${DUMP:-$R/build/nemacs-runtime.dump}
run(){ local o=$D/$b.$w.$1.cg
 if [ $w = gnu ]; then BENCH_N=$1 valgrind --tool=callgrind --callgrind-out-file=$o emacs --batch -Q -l $f >$o.out 2>$o.err
 else BENCH_N=$1 valgrind --tool=callgrind --callgrind-out-file=$o $BIN --cold-load-from $DUMP --eval "(progn (nemacs-runtime-dump-reinit) (load \"$f\" nil t t) (kill-emacs 0))" >$o.out 2>$o.err; fi
 sed -n 's/.*Collected *: *//p' $o.err; }
a=$(run $3); c=$(run $4); echo "$b $w lo=$a hi=$c per-call=$(( (c-a)/($4-$3) )) out=$(tail -1 $D/$b.$w.$4.cg.out)"
