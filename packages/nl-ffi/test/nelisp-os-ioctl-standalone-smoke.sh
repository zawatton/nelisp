#!/bin/sh
# Tests of nelisp-os-ioctl, with a negative control.  Linux x86-64.
# NELISP_BIN selects the runtime (default target/nelisp).
set -eu

repo_root=$(CDPATH= cd -- "$(dirname -- "$0")/../../.." && pwd)
cd "$repo_root"
bin=${NELISP_BIN:-target/nelisp}
smoke=packages/nl-ffi/test/nelisp-os-ioctl-standalone-smoke.el
ulimit -v 8388608
mkdir -p target
log=$(mktemp "$repo_root/target/nelisp-os-ioctl.XXXXXX")
trap 'rm -f "$log" "$log.strace" "$log.u64.el" "$log.ioctl.el"' EXIT

# The 64-bit store replaced by the primitive which it avoids.
cat >"$log.u64.el" <<'LISP'
(defun nelisp-os-buffer-set-u64 (buffer offset value)
  (ptr-write-u64 (nelisp-os--at buffer offset 8) 0 value)
  value)
LISP
# The call losing bit 31 of the request.
cat >"$log.ioctl.el" <<'LISP'
;; -*- lexical-binding: t; -*-
(let ((real (symbol-function 'nelisp-os-ioctl)))
  (defalias 'nelisp-os-ioctl
    (lambda (fd request buffer)
      (funcall real fd (logand request #x7fffffff) buffer))))
LISP

run() { NELISP_OS_IOCTL_SABOTAGE=$1 "$bin" --load "$smoke" >"$log" 2>&1; }

if ! run "" || ! grep -q 'NELISP-OS-IOCTL pass=[0-9]* fail=0' "$log"; then
  cat "$log" >&2
  echo "FAIL: nelisp-os-ioctl smoke" >&2
  exit 1
fi
grep -E 'SKIP|NELISP-OS-IOCTL pass' "$log"

run "$log.u64.el" || :
if ! grep -q 'FAIL u64-patterns' "$log"; then
  cat "$log" >&2
  echo "FAIL: negative control did not fail" >&2
  exit 1
fi
echo "negative control: fails as it must ($(grep -c '^FAIL' "$log") tests)"

run "$log.ioctl.el" || :
if ! grep -q 'FAIL request-above-2^31' "$log"; then
  cat "$log" >&2
  echo "FAIL: broken ioctl was not noticed" >&2
  exit 1
fi
echo "negative control: broken ioctl fails ($(grep -c '^FAIL' "$log") tests)"

if command -v strace >/dev/null 2>&1; then
  NELISP_OS_IOCTL_SABOTAGE= strace -f -qq -e trace=ioctl -e abbrev=none -X raw \
    -o "$log.strace" "$bin" --load "$smoke" >"$log" 2>&1
  if ! grep -q 'ioctl(-1, 0xdeadbeef' "$log.strace"; then
    echo "FAIL: strace did not see request 0xdeadbeef unchanged" >&2
    exit 1
  fi
  echo "strace: request 0xdeadbeef arrived unchanged"
else
  echo "SKIP: strace not installed"
fi
