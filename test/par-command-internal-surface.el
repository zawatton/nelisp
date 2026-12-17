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

(when (and (fboundp 'emacs-init--noninteractive-function)
           (boundp 'emacs-cc-search-1--original-end-of-line-function))
  (let* ((original emacs-cc-search-1--original-end-of-line-function)
         (private (emacs-init--noninteractive-function original)))
    (unless (and (subrp private) (not (commandp private))
                 (eq private (emacs-init--noninteractive-function original))
                 (eq (nelisp--lisp-primitive-name original)
                     (nelisp--lisp-primitive-name private))
                 (equal (func-arity original) (func-arity private)))
      (error "Private primitive lost its native entry or arity"))
    (with-temp-buffer
      (insert "abc\ndef\n") (goto-char 1) (funcall private)
      (unless (= (point) 4) (error "Private primitive changed line motion")))))

;; compdiff1's keymap callback passes the prefix explicitly to its private adapter.
(when (fboundp 'nemacs-main-execute-extended-command)
  (let ((emacs-command-loop--prefix-arg nil)
        (prefix-arg nil)
        captured)
    (cl-letf (((symbol-function 'emacs-command-loop-run-extended-command)
               (lambda (&rest _)
                 (setq captured (list nemacs-main--mx-prefix-arg
                                      emacs-command-loop--prefix-arg
                                      prefix-arg)))))
      (nemacs-main-execute-extended-command '(4)))
    (unless (equal captured '((4) nil nil))
      (error "Private M-x adapter lost its pending prefix: %S" captured))))

;; Noninteractive copies retain the execution representation and lexical cells.
(when (fboundp 'emacs-init--standalone-runtime-p)
  (unless (fboundp 'emacs-init--noninteractive-function)
    (error "Missing tier-preserving private callable constructor"))
  (let* ((original (byte-compile '(lambda (x) "Private probe." (interactive "p") (+ x 1))))
         (private (emacs-init--noninteractive-function original)))
    (unless (and (byte-code-function-p private)
                 (commandp original) (not (commandp private))
                 (eq (aref original 2) (aref private 2))
                 (equal (func-arity original) (func-arity private))
                 (= (funcall private 41) 42))
      (error "Private bytecode changed its code, arguments, or command identity")))
  (let ((counter 0))
    (let* ((original (lambda (n) (interactive "p") (setq counter (+ counter n))))
           (private (emacs-init--noninteractive-function original)))
      (unless (and (commandp original) (not (commandp private))
                   (equal (func-arity original) (func-arity private))
                   (= (funcall original 1) 1) (= (funcall private 2) 3)
                   (= (funcall original 4) 7) (= counter 7))
        (error "Private callable lost its lexical capture cells")))))
