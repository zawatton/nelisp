# compare failing test names new vs base for failing files
cd /tmp; grep -hv "^0 " /tmp/ert-new/*.rc | awk '{print "test/"$2".el"}' > /tmp/ert-fail
while read f; do b=$(basename $f .el); [ -s /tmp/ert-base/$b.rc ] || echo $f; done < /tmp/ert-fail > /tmp/ert-todo
/tmp/ert.sh /home/user/base /tmp/ert-base ${1:-2} /tmp/ert-todo
while read f; do b=$(basename $f .el); d=$(diff <(grep -aE "^   FAILED " ert-base/$b.log | awk '{print $NF?$3:$3}'|sort) <(grep -aE "^   FAILED " ert-new/$b.log | awk '{print $3}'|sort)); [ -n "$d" ] && echo "$b: $d"; done < ert-fail; echo compared $(wc -l < ert-fail)
