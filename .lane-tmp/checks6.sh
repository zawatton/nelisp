#!/bin/bash
# builtin-call and redefinition checks: modes 0, 1, 2 must agree. usage: checks6.sh BIN [N] [MODES]
cd $LANE; export HOME=$LANE/.lane-tmp/home; ulimit -v 8388608; V=$1
for c in cb-err cb-throw cb-quit cb-gc cb-mapcar cb-sort cb-maphash cb-apply cb-dyn cf-redef cf-self; do
  a=$(MODE=0 CASE=$c N=${2:-20000} taskset -c ${MCPU:-16} timeout 300 $V --load .lane-tmp/run6.el 2>&1 | grep -v "^$" | head -5 | cut -c1-300)
  for m in ${3:-1 2}; do
    b=$(MODE=$m CASE=$c N=${2:-20000} taskset -c ${MCPU:-16} timeout 300 $V --load .lane-tmp/run6.el 2>&1 | grep -v "^$" | head -5 | cut -c1-300)
    [ "$a" == "$b" ] && echo "SAME m$m $c: $(echo "$a" | tr '\n' ' ' | cut -c1-90)" || { echo "DIFF m$m $c"; echo " present: $a"; echo " fast: $b"; }
  done
done
