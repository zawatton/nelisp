;;; native-kit-recompute.el --- Reconstruct startup source without linking -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Run from a captured source checkout with its pinned build identity and
;; NK_RECOMPUTE_OUTPUT set to a private prefix. This never links or dumps.
(require 'nelisp-standalone-build)
(unless (and (getenv "NK_RECOMPUTE_OUTPUT")
             (equal (getenv "NELISP_REPRODUCIBLE_BUILD") "1")
             (getenv "NELISP_VERSION") (getenv "NELISP_SOURCE_REVISION"))
  (error "Recomputation needs explicit output and reproducible identity"))
(let ((nelisp-standalone--build-version
       (nelisp-build-version nelisp-standalone--repo-root))
      (nelisp-standalone--build-source-revision
       (nelisp-build-source-revision nelisp-standalone--repo-root))
      (nelisp-standalone--native-startup-lazy t)
      (nelisp-standalone--core-bytecode-build-cache (make-hash-table :test #'equal)))
  (let ((write-file (symbol-function 'write-region))
        (companion (concat (nelisp-standalone--output-path t) ".native-startup.el")))
    ;; Redirect only the write. Source generation must still see the real
    ;; output path, since paths themselves may be part of embedded evidence.
    (catch 'nk-recompute-complete
      (cl-letf (((symbol-function 'write-region)
                 (lambda (start end filename &rest args)
                   (if (equal (expand-file-name filename) (expand-file-name companion))
                       (progn
                         (apply write-file start end
                                (concat (getenv "NK_RECOMPUTE_OUTPUT") ".native-startup.el") args)
                         ;; The requested source is complete. Avoid compiling
                         ;; the unrelated driver or constructing its literals.
                         (throw 'nk-recompute-complete t))
                     (apply write-file start end filename args)))))
        (nelisp-standalone--builtin-arities)
        (nelisp-standalone--validate-reader-registrations)
        ;; Protocol evidence consumes selected source-keyed helper units.
        ;; Stop at its output write, before driver generation, link or dump.
        (nelisp-standalone--reader-units))
      (error "Startup source was not generated"))))
