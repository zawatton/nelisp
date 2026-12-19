cd $LANE; export HOME=$LANE/.lane-tmp/home; ulimit -v 8388608; V=$1
for c in c1 c2 c3 c4 cerr cthrow cquit; do
  a=$(MODE=0 CASE=$c N=${2:-100000} taskset -c ${MCPU:-16} timeout 600 $V --load .lane-tmp/run2m.el 2>&1 | grep -v "^$" | head -20)
  b=$(MODE=${M2:-1} CASE=$c N=${2:-100000} taskset -c ${MCPU:-16} timeout 600 $V --load .lane-tmp/run2m.el 2>&1 | grep -v "^$" | head -20)
  [ "$a" == "$b" ] && echo "SAME $c: $(echo "$a" | tr '\n' ' ' | cut -c1-160)" || { echo "DIFF $c"; echo "present: $a"; echo "proto: $b"; }
done
# group B edge cases (nil, wrong type, fixnum overflow, out of range, multibyte string): same results in both modes
for c in e-car e-cdr e-consp e-stringp e-symbolp e-add1 e-sub1 e-eq e-eqlsign e-lss e-gtr e-leq e-geq e-plus e-diff e-min e-max e-nth e-nthcdr e-memq e-aref; do
  a=$(MODE=0 CASE=$c N=${3:-300} taskset -c ${MCPU:-16} timeout 600 $V --load .lane-tmp/run4m.el 2>&1 | md5sum | cut -c1-12)
  b=$(MODE=${M2:-1} CASE=$c N=${3:-300} taskset -c ${MCPU:-16} timeout 600 $V --load .lane-tmp/run4m.el 2>&1 | md5sum | cut -c1-12)
  [ "$a" == "$b" ] && echo "SAME $c $a" || echo "DIFF $c present=$a proto=$b"
done
