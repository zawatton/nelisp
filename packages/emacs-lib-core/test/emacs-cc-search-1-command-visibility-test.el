;;; emacs-cc-search-1-command-visibility-test.el --- CC line command wrappers -*- lexical-binding: t; -*-

(require 'ert)
(require 'emacs-cc-search-1)

(defvar emacs-buffer-builtins--indirect-made)
(defvar emacs-buffer--indirect-base-by-name)

(ert-deftest emacs-cc-search-1-public-line-wrappers-preserve-command-copies-and-motion ()
  (let* ((functions '(forward-line line-beginning-position line-end-position
                      beginning-of-line end-of-line))
         (saved-functions (mapcar (lambda (symbol)
                                    (cons symbol (symbol-function symbol)))
                                  functions))
         (saved-captures
          (mapcar (lambda (symbol) (cons symbol (symbol-value symbol)))
                  '(emacs-cc-search-1--original-forward-line-function
                    emacs-cc-search-1--original-beginning-of-line-function
                    emacs-cc-search-1--original-end-of-line-function)))
         (saved-marker (get 'forward-line 'emacs-cc-search-1--newline-wrapped))
         (emacs-buffer-builtins--indirect-made nil)
         (emacs-buffer--indirect-base-by-name (make-hash-table :test 'eq))
         (copy-bol 'emacs-cc-search-1-test-beginning-of-line-copy)
         (copy-eol 'emacs-cc-search-1-test-end-of-line-copy))
    (unwind-protect
        (progn
          (when saved-marker
            (put 'forward-line 'emacs-cc-search-1--newline-wrapped nil))
          (emacs-cc-search-1--install-newline-line-motion-wrappers)
          (should (commandp 'beginning-of-line))
          (should (commandp 'end-of-line))
          (should-not (commandp 'emacs-cc-search-1--beginning-of-line))
          (should-not (commandp 'emacs-cc-search-1--end-of-line))
          (fset copy-bol (symbol-function 'beginning-of-line))
          (fset copy-eol (symbol-function 'end-of-line))
          (should (commandp copy-bol))
          (should (commandp copy-eol))
          (should (equal (interactive-form copy-bol) '(interactive "^p")))
          (should (equal (interactive-form copy-eol) '(interactive "^p")))
          (with-temp-buffer
            (insert "first\nsecond\nthird")
            (goto-char 2)
            (beginning-of-line 2)
            (should (= (point) 7))
            (goto-char 2)
            (end-of-line 2)
            (should (= (point) 13))
            (goto-char 2)
            (let ((current-prefix-arg 2))
              (call-interactively 'beginning-of-line))
            (should (= (point) 7))
            (goto-char 2)
            (let ((current-prefix-arg 2))
              (call-interactively 'end-of-line))
            (should (= (point) 13))))
      (dolist (entry saved-functions)
        (fset (car entry) (cdr entry)))
      (dolist (entry saved-captures)
        (set (car entry) (cdr entry)))
      (put 'forward-line 'emacs-cc-search-1--newline-wrapped saved-marker)
      (when (fboundp copy-bol) (fmakunbound copy-bol))
      (when (fboundp copy-eol) (fmakunbound copy-eol)))))

(provide 'emacs-cc-search-1-command-visibility-test)
;;; emacs-cc-search-1-command-visibility-test.el ends here
