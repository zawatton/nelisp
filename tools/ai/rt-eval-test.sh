#!/bin/bash
# Test of rt-eval.sh with stand-in runtimes: the binary that accepts the dump is chosen, and a run that is killed shows
# what it printed before.
set -uo pipefail
here=$(cd "$(dirname "$0")" && pwd)
t=$(mktemp -d)
trap 'find "$t" -delete' EXIT
mkdir -p "$t/tools/ai" "$t/target" "$t/build"
cp "$here/rt-eval.sh" "$t/tools/ai/"
touch "$t/build/nemacs-runtime.dump"
# The first binary rejects the dump, as the runtime does: a message and exit 0.
printf '#!/bin/sh\necho "nelisp: could not load dump file" >&2\n' > "$t/target/nelisp"
cat > "$t/target/nelisp-dynamic" <<'S'
#!/bin/bash
case $* in *'(load "'*) printf 'from the form\n\0011 42\nhalf a line'; exec sleep 30 ;; esac
S
chmod +x "$t/target/nelisp" "$t/target/nelisp-dynamic"
got=$("$t/tools/ai/rt-eval.sh" -t 2 '(answer)' '(loop)' 2>&1)
rc=$?
want='from the form
(answer) => 42
half a line
runtime: killed after 2s'
bad=$("$t/tools/ai/rt-eval.sh" -b "$t/target/nelisp" '(x)' 2>&1)
badrc=$?
if [ "$got" = "$want" ] && [ $rc = 124 ] && [ $badrc = 2 ] && [[ $bad == *'does not accept'* ]]; then
  echo "rt-eval-test: PASS"; exit 0
fi
echo "rt-eval-test: FAIL (exit $rc, $badrc)"; printf '%s\n%s\n' "$got" "$bad"; exit 1
