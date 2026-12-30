#!/bin/sh
# tools/macos-shell-lint.sh must refuse each construct and accept the portable
# spellings.
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
work=$(mktemp -d "${TMPDIR:-/tmp}/macos-lint.XXXXXX") || exit 2
trap 'rm -rf "$work"' EXIT
failed=0
checked=0

try() {                         # try WANTED-STATUS LINE
  printf '%s\n' "$2" > "$work/probe.sh"
  got=0
  sh "$root/tools/macos-shell-lint.sh" "$work/probe.sh" > "$work/out" 2>&1 || got=1
  checked=$((checked + 1))
  if [ "$got" -ne "$1" ]; then
    echo "FAIL: status $got, expected $1: $2"
    failed=$((failed + 1))
  fi
}

try 1 'declare -A table'
try 1 'local -n ref=$1'
try 1 'mapfile -t lines < file'
try 1 'echo "${name,,}"'
try 1 'echo "${name^^}"'
try 1 'make |& tee log'
try 1 'echo x &>> log'
try 1 'case x in x) ;;& esac'
try 1 'wait -n'
try 1 'echo "${EPOCHREALTIME}"'
try 1 'x="$(cat <<END'
try 1 'run "${args[@]}"'
try 1 'sha256sum file'
try 1 'x=$(nproc)'
try 1 'timeout 10 make'
try 1 'readlink -f "$0"'
try 1 'stat -Lc%s file'
try 1 'sed -i s/a/b/ file'
try 1 'sed -E -i.bak s/a/b/ file'
try 1 'date -d yesterday'
try 1 'start=$(date +%s%N)'
try 1 'cat /proc/loadavg'
try 1 'grep -P x file'
try 1 'tmp=$(mktemp "/tmp/a.XXXXXX.el")'

try 0 'declare -a list'
try 0 'run ${args[@]+"${args[@]}"}'
try 0 'shasum -a 256 file'
try 0 'readlink "$0"'
try 0 'stat -f %z file'
try 0 'sed -e s/a/b/ file'
try 0 'tmp=$(mktemp "${TMPDIR:-/tmp}/a.XXXXXX")'
try 0 'date -u +%Y'
try 0 'echo "${EPOCHREALTIME:-}"'
try 0 '# sha256sum in a comment'
try 0 'sha256sum file  # macos-ok: probed'

# A file which cannot be read is a finding, and the real scripts pass.
checked=$((checked + 2))
if sh "$root/tools/macos-shell-lint.sh" "$work/absent" > /dev/null 2>&1; then
  echo "FAIL: an absent file passes"; failed=$((failed + 1))
fi
if ! sh "$root/tools/macos-shell-lint.sh"; then
  echo "FAIL: the scripts of the tree do not pass"; failed=$((failed + 1))
fi

echo "GATE-COUNT checked=$checked findings=$failed"
[ "$failed" -eq 0 ]
