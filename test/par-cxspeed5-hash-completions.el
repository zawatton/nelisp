;;; -*- lexical-binding: t; -*-
(defun cxspeed5-capture (thunk)
  (condition-case err
      (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(defun cxspeed5-summary (result)
  (list (length result)
        (md5 (mapconcat #'identity result "\n"))
        (md5 (mapconcat #'identity (sort (copy-sequence result) #'string<) "\n"))))
(defun cxspeed5-table (size)
  (let ((table (make-hash-table :test 'equal)))
    (dotimes (i size)
      (puthash
       (pcase (% i 5)
         (0 (format "item-%05d" i))
         (1 (format "字-%05d" i))
         (2 (intern (format "symbol-%05d" i)))
         (3 i)
         (_ (cons (format "cons-%05d" i) t)))
       t table))
    table))
(dolist (size '(100 20000))
  (let ((table (cxspeed5-table size)))
    (dolist (prefix '("i" "item-00005" "字-00001"))
      (prin1 (list size prefix
                   (cxspeed5-capture
                    (lambda () (cxspeed5-summary
                                (all-completions prefix table))))))
      (terpri))
    (prin1 (list size 'predicate
                 (cxspeed5-capture
                  (lambda () (cxspeed5-summary
                              (all-completions "i" table
                                               (lambda (key value)
                                                 (and value (stringp key)))))))))
    (terpri)
    (prin1 (list size 'predicate-error
                 (cxspeed5-capture
                  (lambda () (all-completions "i" table
                                              (lambda (&rest _) (error "predicate-failure")))))))
    (terpri)
    (prin1 (list size 'non-string-query
                 (cxspeed5-capture (lambda () (all-completions 7 table)))))
    (terpri)))
(dolist (size '(100 20000))
  (let ((table (cxspeed5-table size)))
    (dolist (prefix '("" "i" "item-00005" "字-00001" "missing"))
      (prin1 (list size prefix
                   (cxspeed5-capture
                    (lambda () (try-completion prefix table)))))
      (terpri))
    (prin1 (list size 'predicate
                 (cxspeed5-capture
                  (lambda ()
                    (try-completion "i" table
                                    (lambda (key value)
                                      (and value (stringp key))))))))
    (terpri)
    (prin1 (list size 'predicate-error
                 (cxspeed5-capture
                  (lambda ()
                    (try-completion "i" table
                                    (lambda (&rest _) (error "predicate-failure")))))))
    (terpri)
    (prin1 (list size 'non-string-query
                 (cxspeed5-capture (lambda () (try-completion 7 table)))))
    (terpri)))
