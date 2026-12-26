;;; -*- lexical-binding: t; -*-
(require 'minibuffer)
(defvar cxspeed5-sort-history nil)
(defun cxspeed5-sort-capture (kind values)
  (condition-case err
      (let ((copy (copy-sequence values)))
        (setq copy
              (if (eq kind 'history)
                  (let ((minibuffer-history-variable 'cxspeed5-sort-history)
                        (minibuffer-completion-base "")
                        (cxspeed5-sort-history '("item-00005" "item-00002")))
                    (minibuffer-sort-by-history copy))
                (minibuffer-sort-alphabetically copy)))
        (list (length copy) (car copy) (car (last copy))
              (md5 (mapconcat #'identity copy "\n"))))
    (error (list 'error err))))
(dolist (size '(100 20000))
  (let ((values (mapcar (lambda (i) (format "item-%05d" i))
                        (reverse (number-sequence 0 (1- size))))))
    (prin1 (list size 'alphabetical
                 (cxspeed5-sort-capture 'alphabetical values)))
    (terpri)
    (prin1 (list size 'history
                 (cxspeed5-sort-capture 'history values)))
    (terpri)))
(prin1 (list 'sort-error
             (cxspeed5-sort-capture 'alphabetical '("a" 1))))
(terpri)
