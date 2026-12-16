;;; nelisp-internal-command-visibility-test.el --- Internal command audit -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-coding)
(require 'emacs-cc-search-1)
(require 'emacs-comint)
(require 'emacs-compile)
(require 'emacs-edit-builtins)
(require 'emacs-help)
(require 'emacs-help-gui)
(require 'emacs-ielm)
(require 'emacs-imenu)
(require 'emacs-man)
(require 'emacs-mode)
(require 'emacs-replace)
(require 'emacs-redisplay)
(require 'emacs-shell)
(require 'emacs-textmodes-stub)
(require 'emacs-undo)
(require 'emacs-vc)
(require 'emacs-xref)
(require 'nemacs-main)

(ert-deftest nelisp-internal-command-visibility-test/gnu-noncommands-stay-hidden ()
  (dolist (name '(nelisp-coding-jis-tables-rebuild
                  emacs-cc-search-1--beginning-of-line
                  emacs-cc-search-1--end-of-line
                  emacs-cc-search-1--original-end-of-line
                  emacs-cc-search-1--original-forward-line
                  emacs-comint-mode emacs-comint-next-input
                  emacs-comint-previous-input emacs-comint-send-input
                  emacs-compile-next-error emacs-compile-previous-error
                  emacs-compile-recompile emacs-edit-next-line
                  emacs-edit-previous-line emacs-help-go-back
                  emacs-help-go-forward
                  emacs-help-gui-apropos-command-prompt-command
                  emacs-help-gui-apropos-documentation-prompt-command
                  emacs-help-gui-describe-function-prompt-command
                  emacs-help-gui-describe-variable-prompt-command
                  emacs-help-quit-window emacs-help-revert-buffer
                  emacs-ielm emacs-ielm-clear-buffer
                  emacs-ielm-input-handler emacs-ielm-mode
                  emacs-ielm-next-input emacs-ielm-previous-input
                  emacs-imenu emacs-man emacs-man-mode
                  emacs-mode-emacs-lisp-mode emacs-mode-fundamental-mode
                  emacs-mode-lisp-interaction-mode emacs-mode-text-mode
                  emacs-occur emacs-query-replace emacs-query-replace-regexp
                  emacs-redisplay-display-line-numbers-mode
                  emacs-shell emacs-shell-mode emacs-shell-send-input
                  emacs-textmodes-count-matches emacs-undo-undo
                  emacs-vc-annotate emacs-vc-diff emacs-vc-dir
                  emacs-vc-print-log emacs-vc-revision-diff
                  emacs-xref-find-definitions emacs-xref-pop-marker-stack
                  nemacs-main-describe-key-interactive
                  nemacs-main-dired-interactive
                  nemacs-main-execute-extended-command
                  nemacs-main-find-file-interactive
                  nemacs-main-info-file-interactive
                  nemacs-main-info-interactive
                  nemacs-main-info-next-interactive
                  nemacs-main-info-prev-interactive
                  nemacs-main-info-up-interactive nemacs-main-kill
                  nemacs-main-kill-buffer-interactive
                  nemacs-main-list-buffers-interactive
                  nemacs-main-query-replace-interactive
                  nemacs-main-save-buffer-interactive
                  nemacs-main-shell-command-interactive
                  nemacs-main-switch-to-buffer-interactive))
    (should (fboundp name))
    (should-not (interactive-form name))
    (should-not (commandp name))))

(ert-deftest nelisp-internal-command-visibility-test/public-command-copies-stay-commands ()
  (dolist (name '(fundamental-mode text-mode emacs-lisp-mode
                  lisp-interaction-mode undo count-matches
                  display-line-numbers-mode next-line previous-line))
    (should (commandp name))
    (let ((copy (make-symbol "compdiff1-public-command-copy")))
      (fset copy (symbol-function name))
      (should (commandp copy)))))

(ert-deftest nelisp-internal-command-visibility-test/public-wrapper-lambdas-keep-interactive-spec-on-copies ()
  (let* ((names '(count-matches fundamental-mode emacs-lisp-mode undo))
         (saved (mapcar (lambda (name)
                          (cons name (symbol-function name)))
                        names))
         (copies (mapcar (lambda (name)
                           (cons name (make-symbol
                                       (format "compdiff1-%s-copy" name))))
                         names)))
    (unwind-protect
        (progn
          (dolist (name names) (fmakunbound name))
          (load (locate-library "emacs-textmodes-stub") nil 'nomessage)
          (load (locate-library "emacs-mode-builtins") nil 'nomessage)
          (load (locate-library "emacs-undo-builtins") nil 'nomessage)
          (dolist (entry copies)
            (let ((name (car entry)) (copy (cdr entry)))
              (should (commandp name))
              (should (interactive-form name))
              (fset copy (symbol-function name))
              (should (commandp copy))
              (should (equal (interactive-form copy)
                             (interactive-form name)))))
          (dolist (helper '(emacs-textmodes-count-matches
                            emacs-mode-fundamental-mode
                            emacs-mode-emacs-lisp-mode emacs-undo-undo))
            (should-not (interactive-form helper))
            (should-not (commandp helper))))
      (dolist (entry saved)
        (fset (car entry) (cdr entry)))
      (dolist (entry copies)
        (when (fboundp (cdr entry)) (fmakunbound (cdr entry)))))))

(provide 'nelisp-internal-command-visibility-test)
;;; nelisp-internal-command-visibility-test.el ends here
