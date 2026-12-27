;;; par-pbuf-kbd-macro.el --- buffer editing parity -*- lexical-binding: nil; -*-

(defmacro row (name &rest body)
  `(progn (prin1 ,name) (princ " ") (prin1 (condition-case e (progn ,@body) (error (cons 'ERR e)) (quit '(quit)))) (terpri)))
(defmacro tb (text pt &rest body)
  `(with-temp-buffer (insert ,text) (goto-char ,pt) ,@body))
(defun st () (list (buffer-substring-no-properties (point-min) (point-max)) (point)))

;; The command loop of keyboard macros: undo boundaries and `repeat'.
(defmacro wb (&rest body)
  `(with-temp-buffer (switch-to-buffer (current-buffer)) (buffer-enable-undo) ,@body))
(row 'undo (wb (execute-kbd-macro (kbd "abc C-/")) (st)))
(row 'undo2 (wb (insert "start ") (undo-boundary)
               (execute-kbd-macro (kbd "abc RET def C-x u C-x u")) (st)))
(row 'undo-kill (let (kill-ring) (wb (insert "one two three") (goto-char 1) (undo-boundary)
                                    (execute-kbd-macro (kbd "M-d M-d C-/")) (st))))
(row 'undo-repeated (wb (execute-kbd-macro (kbd "a RET b RET c")) (execute-kbd-macro (kbd "C-/")) (st)))
(row 'repeat (wb (execute-kbd-macro (kbd "a C-x z z")) (st)))
(row 'repeat-kill (wb (insert "abcdef") (goto-char 1) (execute-kbd-macro (kbd "C-d C-x z z")) (st)))
(row 'repeat-prefix (wb (execute-kbd-macro (kbd "C-u 3 b C-x z")) (st)))
(row 'prefix (wb (execute-kbd-macro (kbd "C-u 5 x M-- C-u 2 C-b C-u - 3 y")) (st)))
(row 'count (wb (execute-kbd-macro "ab" 3) (st)))
(row 'loop (wb (let ((n 0)) (execute-kbd-macro "x" 0 (lambda () (setq n (1+ n)) (< n 4)))) (st)))
