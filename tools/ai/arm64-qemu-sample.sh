#!/usr/bin/env bash
# arm64-qemu-sample.sh [--build] [ROW...]
#
# Run a sample of comparison rows on the Linux AArch64 reader, under
# qemu-aarch64 on another host, and compare with what GNU Emacs prints
# (test/ROW.gnu).  The rows need no runtime dump.  Also runs the thread
# checks, which have no GNU output: each prints its own PASS line.
#
#   --build                build target/nelisp-aarch64 first
#   NELISP_ARM64_BIN       reader to test (default target/nelisp-aarch64)
#   NELISP_STANDALONE_COLD_RUNNER  qemu to use
#   NELISP_ARM64_TIMEOUT   seconds per row (default 300)
#
# Without qemu on a non-AArch64 host this SKIPS, loudly, and exits 0.
set -u
cd "$(dirname "$0")/../.." || exit 2
export LANG=C.UTF-8 LC_ALL=C.UTF-8 TZ=UTC

build=0
if [ "${1:-}" = --build ]; then build=1; shift; fi

runner=()
case "$(uname -m)" in
  aarch64|arm64) ;;
  *)
    name=${NELISP_STANDALONE_COLD_RUNNER:-}
    if [ -n "$name" ]; then found=$(command -v "$name")
    else found=$(command -v qemu-aarch64-static || command -v qemu-aarch64); fi
    if [ -z "$found" ]; then
      echo "arm64-qemu-sample: GATE-SKIP: no qemu-aarch64 on this host, NOTHING WAS TESTED (install qemu-user-static)"
      exit 0
    fi
    runner=("$found") ;;
esac

bin=${NELISP_ARM64_BIN:-target/nelisp-aarch64}
if [ "$build" = 1 ]; then
  "${MAKE:-make}" standalone-reader NELISP_STANDALONE_TARGET=linux-aarch64 || exit 1
fi
if [ ! -x "$bin" ]; then
  echo "arm64-qemu-sample: FAIL: $bin is not built (--build, or make standalone-reader NELISP_STANDALONE_TARGET=linux-aarch64)"
  exit 1
fi

rows=("$@")
if [ ${#rows[@]} -eq 0 ]; then
  rows=(par-hashsort1 par-hash-sort-random par-hash-sort-callbacks par-maphash-walk
        par-equal-hash-value-keys par-bytecode-call-return par-bytecode-closure-prepared
        par-bytecode-buffer-scope par-bytecode-fast-operands par-bytecode-loop-arith-local
        par-catch-throw-exit par-closure-native par-regexp-cache par-regexp-native-dispatch
        par-regexp-multibyte-search par-regexp-match-data-reuse)
fi

tmp=$(mktemp -d) || exit 2
trap 'rm -rf "$tmp"' EXIT
checked=0
findings=0
run () { timeout -k5 "${NELISP_ARM64_TIMEOUT:-300}" "${runner[@]}" "$bin" "$@" </dev/null; }
report () {
  checked=$((checked + 1))
  if [ "$2" = 0 ]; then echo "ok   $1"
  else findings=$((findings + 1)); echo "FAIL $1"; fi
}

for row in "${rows[@]}"; do
  run --eval "(progn (load \"$PWD/test/$row.el\" nil t t t) (terpri) (princ \"NEMLSPAR-END\\n\") (kill-emacs 0))" \
      > "$tmp/out" 2> "$tmp/err"
  rc=$?
  # Lines before the end mark, without trailing empty ones.  Through files:
  # some rows print NUL bytes, which a shell variable would drop.
  sed -n '/^NEMLSPAR-END$/q;p' "$tmp/out" | sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' > "$tmp/body"
  if [ $rc -eq 0 ] && cmp -s "$tmp/body" "test/$row.gnu"; then
    report "$row" 0
  else
    report "$row (exit $rc)" 1
    diff "$tmp/body" "test/$row.gnu" | head -10
    head -5 "$tmp/err"
  fi
done

if [ $# -eq 0 ]; then
  for check in standalone-abi-worker-parked-calls-check standalone-abi-worker-parked-roots-check \
               standalone-abi-intern-thread-check standalone-recursion-limit-worker-check \
               nelisp-catch-worker-regression; do
    run --load "test/$check.el" > "$tmp/out" 2>&1
    rc=$?
    if [ $rc -eq 0 ] && grep -qE 'PASS|failures=0' "$tmp/out"; then report "$check" 0
    else report "$check (exit $rc)" 1; tail -5 "$tmp/out"; fi
  done
fi

echo "GATE-COUNT checked=$checked findings=$findings"
[ "$findings" = 0 ]
