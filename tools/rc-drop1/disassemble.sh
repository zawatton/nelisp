#!/usr/bin/env bash
# Emit and inspect the refcount helpers from the AOT object manifest.
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
audit_dir=$(mktemp -d)
trap 'rm -rf "$audit_dir"' EXIT
export RC_DROP1_OBJECT_DIR="$audit_dir"

"${EMACS:-emacs}" -Q --batch -L lisp -L src -L scripts -l scripts/compile-elisp-objects.el \
  --eval '
(let ((units (quote (nelisp-cc-nlstr-drop nelisp-cc-nlboolvector-drop
                     nelisp-cc-rc-inc nelisp-cc-rc-dec
                     nelisp-cc-rc-strong-count nelisp-cc-nlstr-clone
                     nelisp-cc-nlboolvector-clone
                     nelisp-cc-nlconsbox-alloc nelisp-cc-nlconsbox-clone))))
  (dolist (unit units)
    (let* ((entry (or (assq unit compile-elisp-objects-manifest)
                      (error "Missing object manifest entry %S" unit)))
           (output (expand-file-name (plist-get (cdr entry) :output)
                                     (getenv "RC_DROP1_OBJECT_DIR"))))
      (require unit)
      (nelisp-aot-compile-to-object
       (symbol-value (plist-get (cdr entry) :source-var))
       output :arch (quote x86_64) :format (quote elf)))))'

objdump -dr -Mintel "$audit_dir"/*.o
