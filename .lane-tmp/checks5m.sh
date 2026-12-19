#!/bin/bash
# R3 checks: same output in mode 0 (present loop) and mode 1 (fast loop). usage: checks5.sh BIN [N]
cd $LANE; export HOME=$LANE/.lane-tmp/home; ulimit -v 8388608; V=$1
for c in ca1 ca2 ca3 co1 cr1 cr2 cr3 cg1 cwrong cvb cvgc cverr cvthrow cvquit crec crec2 crecv crecerr; do
  a=$(MODE=0 CASE=$c N=${2:-20000} taskset -c ${MCPU:-16} timeout 600 $V --load .lane-tmp/run5m.el 2>&1 | grep -v "^$" | head -5 | cut -c1-300)
  b=$(MODE=${M2:-1} CASE=$c N=${2:-20000} taskset -c ${MCPU:-16} timeout 600 $V --load .lane-tmp/run5m.el 2>&1 | grep -v "^$" | head -5 | cut -c1-300)
  [ "$a" == "$b" ] && echo "SAME $c: $(echo "$a" | tr '\n' ' ' | cut -c1-110)" || { echo "DIFF $c"; echo " present: $a"; echo " fast: $b"; }
done
