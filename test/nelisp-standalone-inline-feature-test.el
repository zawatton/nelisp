;;; nelisp-standalone-inline-feature-test.el --- Linked feature imports -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(load "nelisp-standalone-inline-import-test" nil t)
(require 'nelisp-cc-env-lookup-function)
(require 'nelisp-standalone-build)

(ert-deftest nelisp-inline-feature/function-cell-status-provider ()
  (let* ((nelisp-standalone--manifest
          '(("lookup-fn.o" nelisp-cc-env-lookup-function nelisp-cc-env-lookup-function--source)))
         (deps (cdr (assoc "combiner-cons-mxcache.o" nelisp-standalone--unit-inline-dependencies)))
         (nelisp-standalone--unit-inline-dependencies
          `(("combiner-cons-mxcache.o" ,@(cl-remove-if-not (lambda (x) (equal x "lookup-fn.o")) deps))))
         (process-environment (cons "NELISP_INLINE=4" process-environment))
         (source '(seq (defun caller (m u n o) (nelisp_env_lookup_function_raw_s m u n o))))
         (imports (nelisp-standalone--unit-inline-imports "combiner-cons-mxcache.o"))
         (expanded (nelisp-standalone--inline-source source imports)))
    (should (= (length imports) 1))
    (should-not (equal source expanded))
    (should-not (string-match-p "(nelisp_env_lookup_function_raw_s " (prin1-to-string expanded)))
    (should (string-match-p "ptr-write-u64" (prin1-to-string expanded)))
    (should (equal source (nelisp-standalone--inline-source source nil)))))

(ert-deftest nelisp-inline-feature/rejects-unlinked-or-nonsource-donor ()
  (dolist (entry '(nil ("donor.o" :raw bytes) ("donor.o" :start nil) ("donor.o" :driver nil)))
    (let ((nelisp-standalone--manifest (and entry (list entry)))
          (nelisp-standalone--unit-inline-dependencies '(("caller.o" "donor.o"))))
      (should-error (nelisp-standalone--unit-inline-imports "caller.o")))))
