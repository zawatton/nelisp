;;; par-ops1-getenv.el --- getenv environment semantics -*- lexical-binding: t; -*-

(defun par-ops1-getenv--runtime () (getenv "OPS1_GETENV"))

;; Dynamic bindings are read at call time and leave the prior environment intact.
(let ((process-environment (copy-sequence process-environment)))
  (setenv "OPS1_GETENV" "sentinel")
  (let ((inside (let ((process-environment '("OPS1_GETENV=inner")))
                  (getenv "OPS1_GETENV"))))
    (prin1 (list 'dynamic-binding inside (getenv "OPS1_GETENV")))
    (terpri))
  (prin1 (list 'dynamic-restored (equal (getenv "OPS1_GETENV") "sentinel")))
  (terpri))

;; setenv overwrites the first value; nil removes its first matching slot.
(let ((process-environment '("OPS1_GETENV=first" "OPS1_GETENV=second")))
  (setenv "OPS1_GETENV" "changed")
  (prin1 (list 'setenv-overwrite (getenv "OPS1_GETENV") process-environment))
  (terpri)
  (setenv "OPS1_GETENV" nil)
  (prin1 (list 'setenv-unset (getenv "OPS1_GETENV") process-environment))
  (terpri))

;; A first bare entry masks a later value; the first matching value wins otherwise.
(prin1 (list 'first-match
             (let ((process-environment '("OPS1_GETENV" "OPS1_GETENV=later")))
               (getenv "OPS1_GETENV"))
             (let ((process-environment '("OPS1_GETENV=first" "OPS1_GETENV=second")))
               (getenv "OPS1_GETENV"))))
(terpri)

;; DISPLAY may fall back to initial-environment when process-environment omits it.
(let ((process-environment '("OPS1_OTHER=x"))
      (initial-environment '("DISPLAY=:ops1")))
  (prin1 (list 'display-fallback (getenv "DISPLAY")))
  (terpri))

;; GNU keeps process-environment buffer-local; a sibling buffer sees its own value.
(let ((one (generate-new-buffer " *ops1-getenv-one*"))
      (two (generate-new-buffer " *ops1-getenv-two*")))
  (unwind-protect
      (progn
        (with-current-buffer one
          (setq-local process-environment '("OPS1_GETENV=one")))
        (with-current-buffer two
          (setq-local process-environment '("OPS1_GETENV=two")))
        (prin1 (list 'buffer-local
                     (with-current-buffer one (getenv "OPS1_GETENV"))
                     (with-current-buffer two (getenv "OPS1_GETENV"))))
        (terpri))
    (kill-buffer one)
    (kill-buffer two)))

;; Runtime callers see redefinition; a saved function is the negative control.
(let ((original (symbol-function 'getenv))
      (process-environment '("OPS1_GETENV=original")))
  (unwind-protect
      (progn
        (fset 'getenv (lambda (_variable &optional _frame) "redefined"))
        (prin1 (list 'redefinition (par-ops1-getenv--runtime)
                     (funcall original "OPS1_GETENV")))
        (terpri))
    (fset 'getenv original)))
(let ((process-environment nil))
  (prin1 (list 'restored-function (null (getenv "OPS1_GETENV"))))
  (terpri))
