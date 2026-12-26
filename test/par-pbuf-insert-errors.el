;;; par-pbuf-insert-errors.el --- buffer editing parity -*- lexical-binding: nil; -*-

(defmacro row (name &rest body)
  `(progn (prin1 ,name) (princ " ") (prin1 (condition-case e (progn ,@body) (error (cons 'ERR e)) (quit '(quit)))) (terpri)))
(defmacro tb (text pt &rest body)
  `(with-temp-buffer (insert ,text) (goto-char ,pt) ,@body))
(defun st () (list (buffer-substring-no-properties (point-min) (point-max)) (point)))

;; Bad arguments of the insertion commands, and their edges.
(dolist (c '(?a ?é -1 4194304 nil "a"))
  (dolist (n '(nil 0 1 3 -2 1.5 "2"))
    (when (or (not (integerp c)) (characterp c) (not n))
      (row (list 'insert-char c n) (tb "ab" 2 (insert-char c n) (st))))
    (unless (and (characterp c) (not n))
      (when (and (integerp c) (not (characterp c)))
        (row (list 'insert-char-bad c n) (tb "ab" 2 (insert-char c n) (st)))))))
(dolist (b '(nil 65 200 256 -1 1.5 "a"))
  (dolist (n '(nil 0 2 -1 1.5))
    (row (list 'insert-byte b n)
      (tb "ab" 2 (insert-byte b n) (list (length (buffer-string)) (char-after 2) (point))))))
(dolist (n '(0 1 3 -1))
  (row (list 'newline n) (tb "ab" 2 (newline n) (st)))
  (row (list 'open-line n) (tb "ab" 2 (open-line n) (st))))
(row 'hooked-bad
  (tb "ab" 2
    (add-hook 'after-change-functions 'ignore nil t)
    (list (condition-case e (insert "x" 4194304 "y") (error e))
          (condition-case e (insert "z" -1) (error e))
          (st))))
(row 'translate-string
  (tb "abc" 1 (list (translate-region 1 4 (let ((v (make-string 128 0)))
                                            (dotimes (i 128) (aset v i (upcase i))) v))
                    (st))))
(dolist (val (list ?Z [?x ?y ?z] [] "xyz" nil 'sym))
  (row (list 'translate-table val)
    (tb "abcabc" 3
      (let ((ct (make-char-table 'translation-table)))
        (aset ct ?b val)
        (list (translate-region 1 7 ct) (st))))))
(row 'quoted-insert
  (tb "ab" 2 (let ((unread-command-events (list ?z))) (quoted-insert 2)) (st)))
(row 'quoted-insert-octal
  (tb "ab" 2 (let ((unread-command-events (list ?1 ?0 ?1 ?\r))) (quoted-insert 1)) (st)))
(row 'local-function-key-map
  (list (keymapp local-function-key-map)
        (eq (keymap-parent local-function-key-map) function-key-map)))
