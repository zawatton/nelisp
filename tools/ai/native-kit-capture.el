;;; native-kit-capture.el --- Reproducible native migration evidence -*- lexical-binding: t; -*-
;; Run under the lane's memory/CPU guard, from the repository root:
;; NELISP_REPRODUCIBLE_BUILD=1 NELISP_SOURCE_REVISION=BASE NELISP_VERSION=FIXED
;; NK_EVIDENCE=target/EVIDENCE emacs -Q --batch -L lisp -L src -L scripts
;;   -l tools/ai/native-kit-capture.el
;; Compare forms.el, nelisp and nelisp.cold with the preceding accepted build.
;; This records every requested cached-unit input, including cache hits, in
;; insertion order.  It does not claim source census equals linked coverage.
;; A later move must not prune the source-keyed units needed to reconstruct
;; an earlier candidate's startup evidence. This changes retention only.
(setenv "NELISP_STANDALONE_UNIT_CACHE_NOPRUNE" "1")
(require 'cl-lib)
(require 'nelisp-standalone-build)
(defvar nk-capture--forms nil)
(defun nk-capture--record (name source &rest _)
  "Record NAME and the exact serialized SOURCE hash before cache lookup."
  (let ((print-length nil) (print-level nil)
        (print-escape-nonascii t) (print-circle t))
    (push (cons name (secure-hash 'sha256 (prin1-to-string source)))
          nk-capture--forms)))
(unless (and (equal (getenv "NELISP_REPRODUCIBLE_BUILD") "1")
             (getenv "NELISP_SOURCE_REVISION") (getenv "NELISP_VERSION")
             (getenv "NK_EVIDENCE"))
  (error "Explicit reproducible identity and NK_EVIDENCE are required"))
(advice-add 'nelisp-standalone--cached-unit :before #'nk-capture--record)
;; Require a freshly generated dump even when binary bytes have not changed.
(advice-add 'nelisp-standalone--cold-skip-key :override (lambda (_) nil))
(let ((directory (file-name-as-directory (expand-file-name (getenv "NK_EVIDENCE")))))
  (make-directory directory t)
  (unwind-protect
      (progn
        (nelisp-standalone-build-reader)
        (with-temp-file (expand-file-name "arena.el" directory)
          (let ((print-length nil) (print-level nil) (print-escape-nonascii t)
                (print-circle t))
            (prin1 nelisp-standalone--arena-source (current-buffer))))
        (with-temp-file (expand-file-name "forms.el" directory)
          (let ((print-length nil) (print-level nil))
            (prin1 (nreverse nk-capture--forms) (current-buffer))))
        (dolist (name '("nelisp" "nelisp.cold" "nelisp.native-startup.el"))
          (let ((source (expand-file-name (concat "target/" name))))
            (unless (> (file-attribute-size (file-attributes source)) 0)
              (error "Missing build output: %s" source))
            (copy-file source (expand-file-name name directory) t)))
        (with-temp-buffer
          (unless (eql 0 (call-process
                          "python3" nil (current-buffer) nil
                          (expand-file-name "tools/ai/native-kit-executable.py"
                                            nelisp-standalone--repo-root)
                          "--write-receipt" directory "--source-root"
                          nelisp-standalone--repo-root))
            (error "Source-derived executable receipt failed: %s" (buffer-string)))))
    (advice-remove 'nelisp-standalone--cached-unit #'nk-capture--record)))
