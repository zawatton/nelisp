;;; nelisp-compall-alias-test.el --- Harvest alias providers -*- lexical-binding: t; -*-
(require 'ert)

;; Load the adapter alone: the rest of the generator is an executable driver.
(with-temp-buffer
  (insert-file-contents
   (expand-file-name "../tools/ai/compall-gen.el"
                     (file-name-directory (or load-file-name buffer-file-name))))
  (goto-char (point-min))
  (re-search-forward "^(defun compall-gen--fn ")
  (goto-char (match-beginning 0))
  (eval (read (current-buffer)) t))

(ert-deftest nelisp-compall/alias-provider ()
  (let ((provider (lambda (x) (+ x 1))))
    (unwind-protect
        (progn
          (fset 'nelisp-compall-test--provider provider)
          (fset 'nelisp-compall-test--alias 'nelisp-compall-test--provider)
          (should (eq (compall-gen--fn 'nelisp-compall-test--alias) provider))
          (should (eq (compall-gen--fn provider) provider)))
      (fmakunbound 'nelisp-compall-test--provider)
      (fmakunbound 'nelisp-compall-test--alias))))

(ert-deftest nelisp-compall/missing-provider-is-not-a-closure ()
  (should-not (fboundp 'nelisp-compall-test--missing))
  (should-not (compall-gen--fn 'nelisp-compall-test--missing)))

(provide 'nelisp-compall-alias-test)
