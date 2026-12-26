;;; -*- lexical-binding: t; -*-
(defun cxspeed5-table-summary (values)
  (list (length values)
        (md5 (mapconcat #'identity values "\n"))
        (md5 (mapconcat #'identity (sort (copy-sequence values) #'string<) "\n"))))
(defun cxspeed5-table-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error err))))
(dolist (size '(100 20000))
  (let* ((values (mapcar (lambda (i) (format "item-%05d" i))
                         (number-sequence 0 (1- size))))
         (dynamic (completion-table-dynamic
                   (lambda (string)
                     (if (equal string "error") (error "dynamic-table")
                       values))))
         (metadata (completion-table-with-metadata
                    dynamic '((category . cxspeed5) (eager-display . t)))))
    (prin1 (list size 'all
                 (cxspeed5-table-capture
                  (lambda () (cxspeed5-table-summary
                              (all-completions "i" dynamic))))))
    (terpri)
    (prin1 (list size 'try
                 (cxspeed5-table-capture
                  (lambda () (try-completion "item-00005" dynamic)))))
    (terpri)
    (prin1 (list size 'test
                 (cxspeed5-table-capture
                  (lambda () (test-completion "item-00005" dynamic)))))
    (terpri)
    (prin1 (list size 'dynamic-metadata
                 (completion-metadata "" dynamic nil)))
    (terpri)
    (prin1 (list size 'metadata
                 (completion-metadata "" metadata nil)))
    (terpri)
    (prin1 (list size 'dynamic-error
                 (cxspeed5-table-capture
                  (lambda () (all-completions "error" dynamic)))))
    (terpri)))
