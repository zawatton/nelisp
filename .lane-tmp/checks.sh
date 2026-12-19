cd $LANE; export HOME=$LANE/.lane-tmp/home; ulimit -v 8388608; V=$1
for c in c1 c2 c3 c4 cerr cthrow cquit; do
  a=$(MODE=0 CASE=$c N=${2:-100000} taskset -c 16 timeout 600 $V --load .lane-tmp/run2.el 2>&1 | grep -v "^$" | head -20)
  b=$(MODE=1 CASE=$c N=${2:-100000} taskset -c 16 timeout 600 $V --load .lane-tmp/run2.el 2>&1 | grep -v "^$" | head -20)
  [ "$a" == "$b" ] && echo "SAME $c: $(echo "$a" | tr '\n' ' ' | cut -c1-160)" || { echo "DIFF $c"; echo "present: $a"; echo "proto: $b"; }
done
