;;; ir-dynamic-eval-highlight-row.el --- Dynamic eval callee cost -*- lexical-binding: t; -*-
;; Only the highlight call is dynamic code. Callees must use their own mode.
(require 'minibuffer)
(defvar selfgate-dynamic-highlight-strings
  (let (strings)
    (dotimes (i 500) (push (format "file-%03d-beta.txt" i) strings))
    strings))
(defun selfgate-dynamic-eval-highlight (n)
  (dotimes (_ n)
    (setq selfgate-sink
          (eval '(completion-pcm--hilit-commonality
                  '("fi" point) selfgate-dynamic-highlight-strings) nil)))
  (when (and (> n 0) (/= (length selfgate-sink) 500))
    (error "Dynamic highlight candidates lost"))
  (princ "IR-ROW-COMPLETE\n"))
