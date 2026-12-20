;;; par-file-unencodable.el --- saving text the coding system lacks -*- lexical-binding: t; -*-
;; GNU batch saves it as UTF-8; only `coding-system-for-write' replaces characters.
(let ((f (make-temp-file "par-uns")))
 (dolist (c '(cp932 iso-8859-1 us-ascii euc-jp)) (dolist (how '(write save forw))
  (ignore-errors (delete-file f))
  (princ (format "%S %S -> %S bytes %S\n" c how (with-temp-buffer (insert "漢é😀\n") (condition-case e (progn (pcase how ('write (setq buffer-file-coding-system c) (write-region nil nil f nil 'q)) ('save (setq buffer-file-name f buffer-file-coding-system c) (let ((make-backup-files nil)) (basic-save-buffer)) ) ('forw (let ((coding-system-for-write c)) (write-region nil nil f nil 'q)))) (list 'ok last-coding-system-used (and (local-variable-p 'buffer-file-coding-system) buffer-file-coding-system))) (error e)))
    (and (file-exists-p f) (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally f) (buffer-string))))))))
