;;; -*- lexical-binding: t; -*-
(defun cxspeed5-cap-capture (table prefix &optional predicate)
  (with-temp-buffer
    (insert prefix)
    (goto-char (point-max))
    (let ((completion-at-point-functions
           (list (lambda ()
                   (list (point-min) (point-max) table :predicate predicate))))
          (inhibit-message t)
          (ring-bell-function #'ignore))
      (condition-case err
          (list (completion-at-point) (buffer-string))
        (error (list 'error err))))))
(dolist (size '(100 20000))
  (let ((table (mapcar (lambda (i) (format "item-%05d" i))
                       (number-sequence 0 (1- size)))))
    (dolist (prefix (if (= size 100)
                        '("i" "item-00005")
                      '("i" "item-00005" "item-19999")))
      (prin1 (list size prefix (cxspeed5-cap-capture table prefix)))
      (terpri))
    (prin1 (list size 'predicate-error
                 (cxspeed5-cap-capture table "item-0"
                                       (lambda (&rest _) (error "cap-predicate")))))
    (terpri)))
(prin1 (list 'multibyte
             (cxspeed5-cap-capture '("字-01" "字-02" "字-03") "字-")))
(terpri)
