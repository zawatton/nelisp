cd $LANE; S=$LANE/../..; ulimit -v 8388608
i() { MEAS=1 CASE=$1 N=$2 taskset -c 16 setarch -R $S/pmc/pmcrun2 emacs-31.1 --batch -Q -l .lane-tmp/run.el 2>&1 | grep -o 'instr=[0-9]*' | cut -d= -f2; }
a=$(i $1 100000); b=$(i $1 200000); echo "GNU31.1 $1 per-trip=$(( (b-a)/100000 ))"
