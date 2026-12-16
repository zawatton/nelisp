;;; par-command-internal-surface.el --- Hide internal interactive helpers -*- lexical-binding: t; -*-

(prin1 (list 'internal-command-helpers
             (commandp 'nemacs-main-describe-key-interactive)
             (commandp 'emacs-help-gui-describe-function-prompt-command)
             (commandp 'emacs-ielm-mode)
             (commandp 'emacs-shell)
             (commandp 'emacs-edit-next-line)))
(terpri)

;; Preserve the captured primitive's bounded optional argument convention.
(when (fboundp 'emacs-cc-search-1--original-end-of-line)
  (unless (equal (func-arity (symbol-function 'emacs-cc-search-1--original-end-of-line))
                 '(0 . 1))
    (error "Captured line provider gained a rest-argument allocation path")))
(when (fboundp 'emacs-cc-search-1--original-end-of-line)
  (unless (and (commandp 'end-of-line)
               (not (commandp 'emacs-cc-search-1--original-end-of-line)))
    (error "Captured line provider changed public command visibility")))

;; Hiding the private M-x adapter must preserve direct TUI prefix dispatch.
(when (fboundp 'nemacs-main-execute-extended-command)
  (let ((emacs-command-loop--prefix-arg '(4))
        (prefix-arg '(4))
        captured)
    (cl-letf (((symbol-function 'emacs-command-loop-run-extended-command)
               (lambda (&rest _)
                 (setq captured (list nemacs-main--mx-prefix-arg
                                      emacs-command-loop--prefix-arg
                                      prefix-arg)))))
      (nemacs-main-execute-extended-command))
    (unless (equal captured '((4) nil nil))
      (error "Private M-x adapter lost its pending prefix: %S" captured))))
