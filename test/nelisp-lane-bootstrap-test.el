;;; nelisp-lane-bootstrap-test.el --- early bake dependency -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'build-nelisp-bootstrap)

(ert-deftest lane-bootstrap-declares-hook-before-buffer-provider ()
  (let ((nelisp-bootstrap--bytecode-directory nil))
    (cl-letf (((symbol-function 'nelisp-bootstrap--logical-name)
               (lambda (_) "src/emacs-buffer-builtins.el"))
              ((symbol-function 'nelisp-bootstrap--vendor-byte-code-file)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-bootstrap--insert-source-bundle-member)
               (lambda (&rest _) (insert "(setq lane-test-hook first-change-hook)\n"))))
      (with-temp-buffer
        (nelisp-bootstrap--insert-bundle-member "buffer-provider.el")
        (goto-char (point-min))
        (let ((declaration (read (current-buffer)))
              (first-change-hook '(keep-existing-hook)))
          (should (equal (nth 1 declaration) '(boundp 'first-change-hook)))
          (eval declaration t)
          (should (equal first-change-hook '(keep-existing-hook)))
          (should (equal (read (current-buffer)) '(setq lane-test-hook first-change-hook))))))))

(ert-deftest lane-bootstrap-rejects-truncated-canonical-provider ()
  (let ((file (make-temp-file "lane-hook-provider-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(if (boundp 'first-change-hook) nil (defvar first-change-hook nil))\n"
                    ";; A valid declaration must not hide a truncated next form.\n("))
          (cl-letf (((symbol-function 'nelisp-bootstrap--package-file)
                     (lambda (_) file)))
            (should-error (nelisp-bootstrap--early-buffer-variable-forms)
                          :type 'end-of-file)))
      (delete-file file))))
