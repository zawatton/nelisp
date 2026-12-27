;;; -*- lexical-binding: t; -*-
(defun cxspeed5-minibuffer-capture (table prefix &optional predicate)
  (with-temp-buffer
    (insert prefix)
    (goto-char (point-max))
    (let ((minibuffer-completion-table table)
          (minibuffer-completion-predicate predicate)
          (inhibit-message t)
          (ring-bell-function #'ignore))
      (condition-case err
          (list (minibuffer-complete) (buffer-string))
        (error (list 'error err))))))
(dolist (size '(100 20000))
  (let ((table (mapcar (lambda (i) (format "item-%05d" i))
                       (number-sequence 0 (1- size)))))
    (dolist (prefix (if (= size 100)
                        '("i" "item-00005")
                      '("i" "item-00005" "item-19999")))
      (prin1 (list size prefix (cxspeed5-minibuffer-capture table prefix)))
      (terpri))
    (prin1 (list size 'predicate-error
                 (cxspeed5-minibuffer-capture
                  table "item-0" (lambda (&rest _) (error "mini-predicate")))))
    (terpri)
    (prin1 (list size 'dynamic
                 (cxspeed5-minibuffer-capture
                  (completion-table-dynamic (lambda (_string) table)) "i")))
    (terpri)))
(prin1 (list 'multibyte
             (cxspeed5-minibuffer-capture '("字-01" "字-02" "字-03") "字-")))
(terpri)
