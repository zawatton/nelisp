#!/usr/bin/env bash
# Exercise the production runner's backend dispatch without a runtime build.
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p .lane-tmp
work=$(mktemp -d "$PWD/.lane-tmp/counter-routing.XXXXXX")
trap 'rm -rf "$work"' EXIT
ulimit -v 8388608
# Extract definitions only; do not execute fixture preparation or measurements.
eval "$(sed -n '/^ir_once() {$/,/^}$/p' tools/ai/selfgate/measure-ir.sh)"
ir_tools="$PWD/tools/ai/selfgate"
harness=$PWD
cpus=4
build_child_env() { CHILD_ENV=(child_env); }
child_env() { while [[ $1 == *=* ]]; do shift; done; "$@"; }
source() { :; }
selfgate_pmc_prepare() { :; }
taskset() { shift 2; "$@"; }
timeout() { shift; "$@"; }
setarch() { echo 'instr=200 rc=0'; echo IR-ROW-COMPLETE; }
valgrind() { echo 'I   refs: 100'; echo IR-ROW-COMPLETE; }
for backend in pmc callgrind; do
 result=$(SELFGATE_IR_BACKEND=$backend ir_once pf-insert 2000 verified)
 [ "$result" = 100 ] || { echo "FAIL pf-insert routed $backend to unstable counter ($result)"; exit 1; }
done
# Other ordinary rows must retain the explicitly selected PMC backend.
[ "$(SELFGATE_IR_BACKEND=pmc ir_once pf-eol 2000 verified)" = 200 ]
echo 'PASS pf-insert deterministic counter, other PMC rows preserved'
