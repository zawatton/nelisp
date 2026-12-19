#!/bin/bash
# meas.sh BIN CASE [MODE]  -> per-trip instructions = (I(2N)-I(N))/N, N=100000 vs 200000
cd $LANE; S=$LANE/../..; ulimit -v 8388608
i() { MEAS=1 CASE=$2 N=$3 MODE=$4 taskset -c ${MCPU:-16} setarch -R $S/pmc/pmcrun2 $1 --load .lane-tmp/run.el 2>&1 | grep -o 'instr=[0-9]*' | cut -d= -f2; }
a=$(i $1 $2 100000 $3); b=$(i $1 $2 200000 $3)
echo "$1 $2 mode=${3:-0} I100k=$a I200k=$b per-trip=$(( (b-a)/100000 ))"
