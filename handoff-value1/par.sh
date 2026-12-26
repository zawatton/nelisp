#!/bin/bash
# par.sh TREE OUT SHARD/N : comparison rows of one shard against TREE's runtime
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
cd $1; mkdir -p $2; i=${3%/*}; n=${3#*/}
rows=$(cat /tmp/par-rows.txt | awk -v i=$i -v n=$n 'NR%n==i{printf "--row %s ",$1}')
python3 tools/ai/selfgate/run-par-dump-rows.py --tag s$i --root . --tests-root /home/user/nelisp --binary target/nelisp --dump build/nemacs-runtime.dump $rows --evidence $2/s$i > $2/s$i.log 2>&1; echo "PAR-EXIT $?" >> $2/s$i.log
