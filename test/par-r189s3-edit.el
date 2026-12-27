;;; par-r189s3-edit.el --- edits through the text entries, marker table emptied -*- lexical-binding: t; -*-

(defun par-r189s3-state (tag)
  (princ (format "%s %S pt=%d iv=%S\n" tag
                 (buffer-substring-no-properties (point-min) (point-max))
                 (point) (object-intervals (current-buffer)))))

;; A marker that was made and unset leaves the buffer's marker table empty.
(with-temp-buffer
  (insert (propertize "abcdefgh" 'fontified t))
  (set-marker (copy-marker 3) nil)
  (goto-char (point-max))
  (delete-char -1)
  (delete-region 2 3)
  (par-r189s3-state "empty-table")
  (let ((m (copy-marker 5)))
    (delete-region 2 4)
    (princ (format "marker=%d\n" (marker-position m)))
    (set-marker m nil))
  (delete-char -1)
  (par-r189s3-state "emptied-again"))

(with-temp-buffer
  (insert (propertize "keyword" 'face 'bold) " name")
  (put-text-property 2 5 'face 'italic)
  (put-text-property 2 5 'face 'italic)
  (put-text-property 3 3 'face 'underline)
  (par-r189s3-state "put")
  (princ (format "%S %S\n" (put-text-property 9 10 'help-echo "x")
                 (condition-case e (put-text-property 1 99 'face 'bold) (error (car e)))))
  (goto-char 4)
  (insert-and-inherit "Z")
  (insert "Y")
  (delete-char -1)
  (let ((s (propertize "abc" 'face 'bold)))
    (put-text-property 0 2 'face 'italic s)
    (princ (format "%S\n" s)))
  (par-r189s3-state "insert"))

(with-temp-buffer
  (let ((n 0))
    (insert "(message \"hi\")\n")
    (add-hook 'before-change-functions (lambda (b e) (push (list b e) n) nil) nil t)
    (setq n nil)
    (goto-char 5)
    (insert "x")
    (delete-char -1)
    (put-text-property 2 9 'face 'bold)
    (princ (format "hook %S\n" (nreverse n))))
  (par-r189s3-state "hooked"))
;;; par-r189s3-edit.el ends here
