#!/bin/bash
# abi.sh TREE BINARY DUMP : run the ABI tests with the argument each one needs
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
cd $1; mkdir -p target/tmp; B=$2; D=$3
one(){ n=$1; shift; r=$(timeout 200 python3 test/abi-$n-test.py "$@" 2>&1); rc=$?; echo "$n rc=$rc | $(echo "$r" | grep -v '^$' | tail -1 | cut -c1-220)"; }
export -f one
{ for n in apply-word char-table-word definer-word fx-result-word reader-control-word reader-word slot-producer-census; do echo "$n $D"; done
  for n in cell-word char-table-image char-table-legacy decl-tail-word env-finish evaluator-entry-word ffi-word n4-finish n4-reference reader-pool value-clone vm-integer-word; do echo "$n $B"; done
  echo "lambda-object $B $D"; for n in ir inline-census partition-output; do echo "$n"; done; } | xargs -P 3 -L 1 bash -c 'one "$@"' _
