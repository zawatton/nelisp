(defun cxman3-with-syntax-table-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (let ((original (syntax-table))
        (temporary (make-syntax-table)))
    (modify-syntax-entry ?@ "w" temporary)
    (let ((before (char-syntax ?@))
          (during (with-syntax-table temporary (char-syntax ?@)))
          (after (char-syntax ?@))
          (error-result
           (cxman3-with-syntax-table-capture
            (lambda ()
              (with-syntax-table temporary
                (char-syntax ?@)
                (error "sample"))))))
      (prin1 (list before during after (eq (syntax-table) original)
                   error-result (char-syntax ?@)))
      (terpri))))
