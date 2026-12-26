;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (fmakunbound 'eval-after-load)
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                       (file-name-directory load-file-name)))
    (re-search-forward "^(unless (boundp 'after-load-alist)")
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)
    (eval (read (current-buffer)) t)))
(defvar cxcmd1-after-load-result nil)
(provide 'cxcmd1-after-load-feature)
(eval-after-load 'cxcmd1-after-load-feature
  '(setq cxcmd1-after-load-result t))
(princ (format "ran=%S\n" cxcmd1-after-load-result))
