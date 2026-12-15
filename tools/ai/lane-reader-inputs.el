;;; lane-reader-inputs.el --- reader input observation for lane builds -*- lexical-binding: t; -*-
;; Loaded before the builder only when NELISP_LANE_READER_INPUTS is set.
;; The driver rejects compiler changes before consulting this observation.
(require 'cl-lib)
(require 'json)
(defvar lane-reader-inputs--paths (make-hash-table :test 'equal))
(defvar lane-reader-inputs--identity-only nil)
(defconst lane-reader-inputs--root (file-name-as-directory (expand-file-name default-directory)))

(defun lane-reader-inputs--note (file)
  (when (and (stringp file) (not lane-reader-inputs--identity-only))
    (let ((path (expand-file-name file)))
      (when (and (string-prefix-p lane-reader-inputs--root path) (file-regular-p path))
        (puthash (file-relative-name path lane-reader-inputs--root) t lane-reader-inputs--paths)))))

(defun lane-reader-inputs--read (original file &rest arguments)
  (lane-reader-inputs--note file)
  (apply original file arguments))

(defun lane-reader-inputs--source-identity (original &rest arguments)
  ;; This function hashes every top-level Lisp file to stamp a broad compiler
  ;; identity. Its return value contains no runtime definitions. Compiler
  ;; edits are separately rejected, so a bake-only iteration may retain the
  ;; seed reader's identity. The final full build refreshes it.
  (let ((lane-reader-inputs--identity-only t))
    (apply original arguments)))

(defun lane-reader-inputs--write ()
  (dolist (entry load-history)
    (lane-reader-inputs--note (car entry))
    ;; load-prefer-newer can select source on the next build, so also record
    ;; the source corresponding to any loaded compiler bytecode.
    (when (and (stringp (car entry)) (string-suffix-p ".elc" (car entry)))
      (lane-reader-inputs--note (substring (car entry) 0 -1))))
  (let ((paths nil) (lane-reader-inputs--identity-only t)
        (output (getenv "NELISP_LANE_READER_INPUTS")))
    (maphash (lambda (path _) (push path paths)) lane-reader-inputs--paths)
    (with-temp-file output
      (insert (json-encode (vconcat (sort paths #'string<))) "\n"))))

(advice-add 'insert-file-contents :around #'lane-reader-inputs--read)
(advice-add 'insert-file-contents-literally :around #'lane-reader-inputs--read)
(advice-add 'nelisp-standalone--native-cache-source-identity :around #'lane-reader-inputs--source-identity)
(add-hook 'kill-emacs-hook #'lane-reader-inputs--write)
;; The cold-image skip key also hashes every Lisp tree. With the default
;; cold image the child only registers the already embedded prelude; it does
;; not evaluate these hashed providers. Compiler cold variants are refused.
(advice-add 'nelisp-standalone--bake-input-digest :around #'lane-reader-inputs--source-identity)
