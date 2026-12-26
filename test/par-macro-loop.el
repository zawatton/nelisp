;;; -*- lexical-binding: t -*-
;; keyboard macros: input-pending-p ignores them, an error in a recursive
;; edit ends the macro and is reported, eval-buffer uses load-read-function.
(let (seen)
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (local-set-key "a" (lambda () (interactive) (push (input-pending-p) seen)))
    (execute-kbd-macro "aaa"))
  (prin1 (nreverse seen)) (terpri))
(let (errors)
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (let ((map (make-sparse-keymap)))
      (define-key map "r" (lambda () (interactive) (recursive-edit) (push 'out errors)))
      (define-key map "e" (lambda () (interactive) (error "boom")))
      (use-local-map map))
    (let ((command-error-function (lambda (data &rest _)
                                    (push (list data executing-kbd-macro) errors)
                                    (throw 'par-done nil))))
      (catch 'par-done (execute-kbd-macro "ree"))))
  (prin1 (nreverse errors)) (terpri))
(with-temp-buffer
  (insert ";; -*- lexical-binding: t -*-\n(setq par-macro-loop-value 1)")
  (let ((load-read-function (lambda (stream) (list 'setq 'par-macro-loop-value (list 'quote (read stream))))))
    (eval-buffer))
  (prin1 (symbol-value 'par-macro-loop-value)) (terpri))
