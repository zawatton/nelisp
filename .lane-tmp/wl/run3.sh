cd $LANE; export HOME=$LANE/.lane-tmp/home; ulimit -v 8388608
cpu=$1; shift
for spec in "$@"; do w=${spec%:*}; m=${spec#*:}
  WL_MODE=$m timeout 1500 taskset -c $cpu .lane-tmp/bin/cnt3- --cold-load-from .lane-tmp/tmp/cnt3.dump --load .lane-tmp/wl/${w}3.el > .lane-tmp/tmp/wl3-$w-m$m.out 2>&1
done
