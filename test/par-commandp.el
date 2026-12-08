;;; par-commandp.el --- GNU command recognition -*- lexical-binding: t; -*-

(dolist (entry '((par-commandp-lambda . (lambda nil 'before (interactive)))
                 (par-commandp-quoted-closure . (closure nil nil (interactive)))
                 (par-commandp-macro . (macro lambda nil (interactive)))
                 (par-commandp-keymap . (keymap))
                 (par-commandp-string . "abc")
                 (par-commandp-vector . [a b c])
                 (par-commandp-interactive-autoload . (autoload "par-commandp-missing" nil t))
                 (par-commandp-mode-autoload . (autoload "par-commandp-missing" nil (text-mode) keymap))
                 (par-commandp-plain-autoload . (autoload "par-commandp-missing" nil nil))
                 (par-commandp-alias . forward-char)))
  (fset (car entry) (cdr entry)))

(fset 'par-commandp-bytecode (make-byte-code 0 "\300\207" [nil] 1 nil nil))
(fset 'par-commandp-plain-bytecode (make-byte-code 0 "\300\207" [nil] 1))
(fset 'par-commandp-interpreted (eval '(function (lambda () "Doc." (interactive))) t))

;; A fixed enumeration avoids dependencies on features loaded by startup.
(let ((symbols '(car describe-function forward-char par-commandp-lambda
                 par-commandp-quoted-closure par-commandp-macro
                 par-commandp-keymap par-commandp-string par-commandp-vector
                 par-commandp-interactive-autoload par-commandp-mode-autoload
                 par-commandp-plain-autoload par-commandp-alias
                 par-commandp-bytecode par-commandp-plain-bytecode
                 par-commandp-interpreted par-commandp-void))
      (commands 0)
      (interactive-functions 0))
  (dolist (symbol symbols)
    (when (commandp symbol) (setq commands (1+ commands)))
    (when (commandp symbol t) (setq interactive-functions (1+ interactive-functions))))
  (prin1 (list 'counts commands interactive-functions))
  (terpri)
  (prin1 (list 'by-symbol (mapcar #'commandp symbols)))
  (terpri))

(prin1 (list 'objects
             (commandp (symbol-function 'forward-char))
             (commandp (symbol-function 'car))
             (commandp (make-keymap))
             (commandp (make-bool-vector 2 nil))
             (commandp nil)))
(terpri)

(fset 'par-commandp-property 'car)
(put 'par-commandp-property 'interactive-form '(interactive))
(prin1 (list 'property (condition-case err (commandp 'par-commandp-property)
                         (error (car err)))
             (interactive-form 'par-commandp-property)))
(terpri)

(fset 'par-commandp-advised (lambda () (interactive) 'result))
(advice-add 'par-commandp-advised :around (lambda (original) (funcall original)))
(prin1 (list 'oclosure (commandp 'par-commandp-advised)
             (commandp (symbol-function 'par-commandp-advised))))
(terpri)

(let ((original (symbol-function 'delete-region)))
  (unwind-protect
      (progn
        (fset 'par-commandp-saved-subr original)
        (fset 'delete-region #'car)
        (prin1 (list 'rebound-subr (commandp 'delete-region)
                     (commandp original)
                     (commandp 'par-commandp-saved-subr)))
        (terpri))
    (fset 'delete-region original)))

(let ((commands '(delete-process lower-frame raise-frame)))
  (prin1 (list 'command-objects
               (mapcar (lambda (symbol) (commandp (symbol-function symbol) t))
                       commands)))
  (terpri))
