;;; -*- lexical-binding: t; -*-
(defun cxspeed5-try-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(defun cxspeed5-try-table (size)
  (let ((i size) rows)
    (while (> i 0)
      (setq i (1- i))
      (setq rows (cons (if (= (% i 7) 0)
                           (format "字-%05d" i)
                         (format "item-%05d" i))
                       rows)))
    rows))
(dolist (size '(100 20000))
  (let* ((names (cxspeed5-try-table size))
         (alist (mapcar (lambda (name) (cons name name)) names)))
    (dolist (prefix '("" "i" "item-00005" "item-19999" "字-" "missing"))
      (prin1 (list size 'list prefix
                   (cxspeed5-try-capture (lambda () (try-completion prefix names)))))
      (terpri)
      (prin1 (list size 'alist prefix
                   (cxspeed5-try-capture (lambda () (try-completion prefix alist)))))
      (terpri))
    (prin1 (list size 'predicate
                 (cxspeed5-try-capture
                  (lambda () (try-completion "item-" alist
                                             (lambda (item)
                                               (string-match-p "000" (car item))))))))
    (terpri)
    (prin1 (list size 'predicate-error
                 (cxspeed5-try-capture
                  (lambda () (try-completion "item-" alist
                                             (lambda (&rest _) (error "predicate-failure")))))))
    (terpri)))
(let ((completion-ignore-case t))
  (prin1 (list 'ignore-case
               (try-completion "ITEM-00005" '("item-00005" "item-00006"))))
  (terpri))
(prin1 (list 'bad-query (cxspeed5-try-capture (lambda () (try-completion 7 '("item"))))))
(terpri)
(prin1 (list (quote symbols) (cxspeed5-try-capture (lambda () (try-completion "fo" (quote (foo foo-bar)))))))
(terpri)
(prin1 (list (quote improper) (cxspeed5-try-capture (lambda () (try-completion "a" (cons "alpha" 7))))))
(terpri)
