b=$1; cd /home/user/nelisp; ulimit -v 8388608
timeout 280 emacs --batch -Q -L lisp -L src -L scripts -L test $(ls -d packages/*/src | sed 's/^/-L /') -l ert -l test/$b.el -f ert-run-tests-batch-and-exit > /tmp/hm-$b.log 2>&1
r=$?; echo "$r $b failed=$(grep -c '^   FAILED .*/' /tmp/hm-$b.log) base:$(cat /tmp/ert-base/$b.rc 2>/dev/null | head -c3) $(grep -a -A1 'condition:' /tmp/hm-$b.log | grep '^    ' | sort | uniq -c | sort -rn | head -2 | tr '\n' ' ' | cut -c1-120)"
