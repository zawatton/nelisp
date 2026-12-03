;;; org-case-fold-search.el --- Org-style search workloads -*- lexical-binding: t; -*-

(require 'org)

(dolist (row (list (list 'archive-fold "^\\*+ .*:ARCHIVE:" t)
                   (list 'drawer org-drawer-regexp t)
                   (list 'archive "^\\*+ .*:ARCHIVE:" nil)))
  (with-temp-buffer
    (dotimes (i 2000)
      (insert "* heading " (number-to-string i) " :work:\n")
      (dotimes (_ 6)
        (insert "日本語の本文テキストです some body text line\n")))
    (insert ":PROPERTIES:\n:ID: x\n:END:\n")
    (let ((case-fold-search (nth 2 row)))
      (dotimes (_ 3)
        (goto-char (point-min))
        (let* ((start (float-time))
               (result (re-search-forward (nth 1 row) nil t)))
          (prin1 (list (car row) result (* 1000 (- (float-time) start))))
          (terpri))))))
