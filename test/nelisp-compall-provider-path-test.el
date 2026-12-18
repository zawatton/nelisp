;;; -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(defvar compall-gen--image-load-history nil)
(with-temp-buffer
  (insert-file-contents
   (or (getenv "COMPALL_TEST_SOURCE")
       (expand-file-name "../tools/ai/compall-gen.el"
                         (file-name-directory (or load-file-name buffer-file-name)))))
  (goto-char (point-min))
  (re-search-forward "^(defun compall-gen--provider-forms ")
  (goto-char (match-beginning 0))
  (eval (read (current-buffer)) t))

(ert-deftest compall-provider-path-bootstrap-mirror ()
  (let* ((source (expand-file-name "vendor/staged-emacs-lisp/minibuffer.el"))
         (form '(defun example (x) x))
         (entries (list (cons source form))))
    (cl-letf (((symbol-function 'symbol-file)
               (lambda (&rest _)
                 (expand-file-name
                  "build/nemacs-bootstrap.el.bytecode/vendor/staged-emacs-lisp/minibuffer.elc"))))
      (should-not (compall-gen--provider-forms 'example entries))
      (should (equal (compall-gen--provider-forms 'example entries t) (list form))))))

(ert-deftest compall-provider-path-keeps-owner-boundary ()
  (let* ((source (expand-file-name "vendor/staged-emacs-lisp/minibuffer.el"))
         (form '(defun example (x) x))
         (entries (list (cons source form))))
    (cl-letf (((symbol-function 'symbol-file)
               (lambda (&rest _) "/unrelated/vendor/staged-emacs-lisp/minibuffer.elc")))
      (should-not (compall-gen--provider-forms 'example entries)))
    (cl-letf (((symbol-function 'symbol-file) (lambda (&rest _) nil)))
      (should-not (compall-gen--provider-forms 'example entries)))
    (cl-letf (((symbol-function 'symbol-file)
               (lambda (&rest _)
                 "/unrelated/build/foreign.bytecode/vendor/staged-emacs-lisp/minibuffer.elc")))
      (should-not (compall-gen--provider-forms 'example entries t)))
    (cl-letf (((symbol-function 'symbol-file)
               (lambda (&rest _) (concat source "c"))))
      (should (equal (compall-gen--provider-forms 'example entries) (list form))))))

;; Exercise the real source census: bytecode providers outside the old short
;; package allowlist must be available to the ordinary native compiler.
(with-temp-buffer
  (insert-file-contents
   (expand-file-name "../tools/ai/compall-gen.el"
                     (file-name-directory (or load-file-name buffer-file-name))))
  (dolist (name '(compall-gen--read-forms compall-gen--defuns
                  compall-gen--embedded compall-gen--embedded-flush
                  compall-gen--sources))
    (goto-char (point-min))
    (re-search-forward (concat "^(defun " (symbol-name name) " "))
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)))

(ert-deftest compall-source-census-includes-directory-providers ()
  (let* ((sources (compall-gen--sources t))
         (file (expand-file-name "packages/emacs-lib-core/src/emacs-cc-dired-1.el")))
    (dolist (name '(emacs-cc-dired-1--read-batch
                    emacs-cc-dired-1--visit-directory
                    emacs-cc-dired-1--regexps-p))
      (should (assoc file (gethash name sources))))))
