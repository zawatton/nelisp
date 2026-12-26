cd /home/user/nelisp; for r in "$@"; do echo "=== $r"; diff <(cat test/par-$r.gnu) /tmp/ev/$r/$r/par-$r.out | cut -c1-${W:-900} | head -${N:-30}; tail -5 /tmp/ev/$r/$r/par-$r.err | cut -c1-300; done
