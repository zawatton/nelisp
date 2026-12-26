;;; -*- lexical-binding: t; -*-
(defun cxspeed5-file-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error err))))
(defun cxspeed5-file-summary (values)
  (list (length values)
        (md5 (mapconcat #'identity (sort (copy-sequence values) #'string<) "\n"))))
(dolist (size '(100 1000))
  (let ((directory (make-temp-file "cxspeed5-" t)))
    (unwind-protect
        (progn
          (dotimes (i size)
            (with-temp-file (expand-file-name (format "item-%05d" i) directory)))
          (let ((default-directory (file-name-as-directory directory))
                (file-name-handler-alist nil))
            (prin1 (list size 'all
                         (cxspeed5-file-capture
                          (lambda ()
                            (cxspeed5-file-summary
                             (all-completions "item-" #'read-file-name-internal))))))
            (terpri)
            (prin1 (list size 'try
                         (cxspeed5-file-capture
                          (lambda () (try-completion "item-00005" #'read-file-name-internal)))))
            (terpri)
            (prin1 (list size 'test
                         (cxspeed5-file-capture
                          (lambda () (test-completion "item-00005" #'read-file-name-internal)))))
            (terpri)
            (prin1 (list size 'metadata
                         (cxspeed5-file-capture
                          (lambda () (completion-metadata "" #'read-file-name-internal nil)))))
            (terpri)
            (prin1 (list size 'bad-query
                         (cxspeed5-file-capture
                          (lambda () (all-completions 7 #'read-file-name-internal)))))
            (terpri)))
      (delete-directory directory t))))
