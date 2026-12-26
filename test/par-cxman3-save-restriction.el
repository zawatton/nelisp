(defun cxman3-save-restriction-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abcdef")
  (narrow-to-region 2 5)
  (goto-char 3)
  (let ((before (list (point-min) (point-max) (point)))
        (result (save-restriction (widen) (goto-char 1) 'normal-return))
        (after (list (point-min) (point-max) (point))))
    (let ((error-result
           (cxman3-save-restriction-capture
            (lambda () (save-restriction (widen) (goto-char 6) (error "sample"))))))
      (prin1 (list before result after error-result
                   (list (point-min) (point-max) (point))))
      (terpri))))
