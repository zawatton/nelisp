;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (fmakunbound 'eval-after-load)
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                       (file-name-directory load-file-name)))
    (re-search-forward "^(progn[ \t\n]+(fset 'provide")
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)))
(defvar cxcmd1-after-load-result nil)
(provide 'cxcmd1-after-load-feature)
(eval-after-load 'cxcmd1-after-load-feature
  (lambda () (setq cxcmd1-after-load-result t)))
(princ (format "ran=%S\n" cxcmd1-after-load-result))
