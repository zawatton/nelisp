;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                                (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward "(defmacro save-match-data" nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (unless form (error "save-match-data definition not found"))
    (fmakunbound 'save-match-data)
    (eval form t)))
(set-match-data nil)
(save-match-data
  (string-match "\\(a\\)" "a"))
(princ (format "MATCH %S\n" (match-data t)))
