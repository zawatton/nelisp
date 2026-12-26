;;; -*- lexical-binding: t -*-
;; Each macro run ends with an empty key sequence.
(with-temp-buffer
  (set-window-buffer (selected-window) (current-buffer))
  (let ((map (make-sparse-keymap)) seen)
    (define-key map "r" (lambda () (interactive) (recursive-edit)))
    (define-key map "a" (lambda () (interactive) (push (this-single-command-keys) seen)))
    (define-key map "x" (lambda () (interactive) (exit-recursive-edit)))
    (use-local-map map)
    (push (this-single-command-keys) seen)
    (execute-kbd-macro "a")
    (push (this-single-command-keys) seen)
    (execute-kbd-macro "raxa")
    (push (this-single-command-keys) seen)
    (prin1 (nreverse seen)) (terpri)))
