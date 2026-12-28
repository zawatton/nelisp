;;; par-cxman2-execute-kbd-macro.el --- Keyboard macro parity -*- lexical-binding: t; -*-
(defun cxman2-macro-run (macro &optional count loopfunc)
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (buffer-enable-undo)
    (execute-kbd-macro macro count loopfunc)
    (buffer-substring-no-properties (point-min) (point-max))))
(prin1 (list 'once (cxman2-macro-run "ab"))) (terpri)
(prin1 (list 'repeat (cxman2-macro-run "xy" 3))) (terpri)
(prin1 (list 'empty (cxman2-macro-run "z" 0 (lambda () nil)))) (terpri)
(condition-case err
    (cxman2-macro-run 7)
  (error (prin1 (list 'wrong (car err) (cdr err))) (terpri)))
