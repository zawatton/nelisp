;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "alpha beta\n")
  (goto-char (point-min))
  (let ((rc (call-process-region (point-min) (point-max) "cat" nil t nil)))
    (princ (format "text=%S rc=%S\n"
                   (buffer-substring-no-properties (point-min) (point-max))
                   rc))))
