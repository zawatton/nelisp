#!/usr/bin/env bash
# Move the installed tree in a private mount namespace, hide its old root,
# and exercise the lazy generated redisplay .elc under strace.
set -euo pipefail
ulimit -v 8388608
repo=$(cd -- "$(dirname -- "$0")/../.." && pwd)
root=$(realpath "${1:-$repo}")
mkdir -p "$repo/.lane-tmp"
out=${2:-$(mktemp -d "$repo/.lane-tmp/package-relocation.XXXXXX")}
mkdir -p "$out"
out=$(realpath "$out")
moved="$root/.lane-tmp/package relocated 日本語"
mkdir -p "$out/home" "$out/tmp"
form=$(cat <<'EL'
(progn
 (nemacs-runtime-dump-reinit)
 (let ((root (file-name-directory (directory-file-name invocation-directory))))
  (unless (and (file-name-absolute-p nelisp-bootstrap-bytecode-directory)
               (string-prefix-p root nelisp-bootstrap-bytecode-directory))
   (error "Foreign bootstrap bytecode directory: %S" nelisp-bootstrap-bytecode-directory))
  (dolist (path load-path)
   (when (and (stringp path) (string-match "/packages/emacs-lib-core/src" path)
              (not (string-prefix-p root path)))
    (error "Foreign load-path: %S" path)))
  (nelisp--load-vendor-bytecode
   (expand-file-name "packages/emacs-lib-core/src/emacs-redisplay.elc"
                     nelisp-bootstrap-bytecode-directory)))
 (princ "PACKAGE-RELOCATION-PASS\n")
 (kill-emacs 0))
EL
)
strace -f -qq -xx -s 4096 -e trace=openat,open -e status=successful \
  -o "$out/opens.trace" \
  bwrap --ro-bind / / --dev-bind /dev /dev --proc /proc \
  --tmpfs "$root" --ro-bind "$root" "$moved" --bind "$out" "$out" --chdir / \
  --setenv NELISP_HOME "$moved" --setenv HOME "$out/home" --setenv TMPDIR "$out/tmp" \
  taskset -c "${RELOCATION_CPUS:-4}" timeout --kill-after=2s 60 \
  "$moved/target/nelisp" --cold-load-from "$moved/build/nemacs-runtime.dump" \
  --eval "$form" > "$out/stdout" 2> "$out/stderr"
grep -qx 'PACKAGE-RELOCATION-PASS' "$out/stdout"
test ! -s "$out/stderr"
python3 - "$moved" "$out/opens.trace" <<'PY'
import ast
import re
import sys
from pathlib import Path

root = sys.argv[1].rstrip('/') + '/'
foreign = set()
opened = set()
for line in Path(sys.argv[2]).read_text().splitlines():
    match = re.search(r'"(?:\\.|[^"\\])*"', line)
    if not match:
        continue
    path = ast.literal_eval(match[0]).encode('latin1').decode('utf-8', 'surrogateescape')
    if path.endswith(('.el', '.elc', '.dump', '.cold')):
        opened.add(path)
        if not path.startswith(root):
            foreign.add(path)
if foreign:
    raise SystemExit('Foreign Lisp opens: ' + repr(sorted(foreign)))
if not any(path.endswith('/emacs-redisplay.elc') for path in opened):
    raise SystemExit('Lazy redisplay bytecode was not opened')
print(f'PACKAGE-RELOCATION-PASS foreign-opens=0 lisp-files={len(opened)}')
PY
