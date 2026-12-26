;;; -*- lexical-binding: t; -*-
(defun cxspeed5-oa-capture (thunk)
  (condition-case err
      (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(defun cxspeed5-oa-summary (result)
  (list (length result)
        (md5 (mapconcat #'identity result "\n"))
        (md5 (mapconcat #'identity (sort (copy-sequence result) #'string<) "\n"))))
(defun cxspeed5-oa-table (size)
  (let ((table (make-vector (if (= size 100) 401 40009) 0)))
    (dotimes (i size)
      (intern (if (= (% i 20) 1)
                  (format "字-%05d" i)
                (format "item-%05d" i))
              table))
    table))
(dolist (size '(100 20000))
  (let ((table (cxspeed5-oa-table size)))
    (dolist (prefix '("i" "item-00005" "字-00001"))
      (prin1 (list size prefix
                   (cxspeed5-oa-capture
                    (lambda () (cxspeed5-oa-summary
                                (all-completions prefix table))))))
      (terpri))
    (prin1 (list size 'ignore-case
                 (let ((completion-ignore-case t))
                   (cxspeed5-oa-capture
                    (lambda () (cxspeed5-oa-summary
                                (all-completions "ITEM-" table)))))))
    (terpri)
    (prin1 (list size 'regexp
                 (let ((completion-regexp-list '("^item")))
                   (cxspeed5-oa-capture
                    (lambda () (cxspeed5-oa-summary
                                (all-completions "i" table)))))))
    (terpri)
    (prin1 (list size 'try-completion
                 (cxspeed5-oa-capture
                  (lambda () (try-completion "item-00005" table)))))
    (terpri)
    (prin1 (list size 'predicate
                 (cxspeed5-oa-capture
                  (lambda () (cxspeed5-oa-summary
                              (all-completions "i" table
                                               (lambda (symbol) (commandp symbol))))))))
    (terpri)
    (prin1 (list size 'predicate-error
                 (cxspeed5-oa-capture
                  (lambda () (all-completions "i" table
                                              (lambda (_) (error "predicate-failure")))))))
    (terpri)
    (prin1 (list size 'non-string-query
                 (cxspeed5-oa-capture (lambda () (all-completions 7 table)))))
    (terpri)))
