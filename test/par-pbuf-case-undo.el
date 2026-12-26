;;; par-pbuf-case-undo.el --- undo and change hooks of case conversion -*- lexical-binding: t; -*-

(defvar pbcu-log nil)

(defun pbcu-undo-list ()
  (mapcar (lambda (e) (if (and (consp e) (eq (car e) t)) 'T e)) buffer-undo-list))

(defun pbcu-row (label thunk)
  (prin1 label) (princ " ")
  (prin1 (condition-case e (funcall thunk) (error (cons 'ERR e))))
  (terpri))

(dolist (text '("abc" "aBc" "ABC" "aBC DEF" "éA ß" "123" "" "ǅz" "one two"))
  (dolist (fun '(upcase-region downcase-region capitalize-region
                 upcase-initials-region))
    (pbcu-row
     (list fun text)
     (lambda ()
       (with-temp-buffer
         (insert text)
         (setq buffer-undo-list nil)
         (set-buffer-modified-p nil)
         (setq pbcu-log nil)
         (add-hook 'before-change-functions
                   (lambda (b e) (push (list 'b b e) pbcu-log)) nil t)
         (add-hook 'after-change-functions
                   (lambda (b e l) (push (list 'a b e l) pbcu-log)) nil t)
         (let ((r (funcall fun (point-min) (point-max))))
           (list r (buffer-string) (point) (pbcu-undo-list)
                 (buffer-modified-p) (reverse pbcu-log))))))))

;; Point inside and before the region, then undo.
(dolist (pt '(1 3 5 8))
  (dolist (fun '(upcase-region capitalize-region))
    (pbcu-row
     (list 'undo fun pt)
     (lambda ()
       (with-temp-buffer
         (insert "abc def")
         (goto-char pt)
         (setq buffer-undo-list nil)
         (funcall fun 2 6)
         (let ((list (pbcu-undo-list)))
           (undo-boundary)
           (primitive-undo 1 (cdr buffer-undo-list))
           (list list (buffer-string) (point))))))))

(dolist (form '((upcase-word 2) (upcase-word -1) (capitalize-word 2)
                (downcase-word 1) (upcase-dwim nil)))
  (pbcu-row
   form
   (lambda ()
     (with-temp-buffer
       (insert "abc DEF ghi")
       (goto-char 5)
       (setq buffer-undo-list nil)
       (eval form t)
       (let ((after (list (buffer-string) (point) (pbcu-undo-list))))
         (undo-boundary)
         (primitive-undo 1 (cdr buffer-undo-list))
         (list after (buffer-string) (point)))))))

(pbcu-row 'disabled
          (lambda ()
            (with-temp-buffer
              (buffer-disable-undo)
              (insert "abc")
              (upcase-region 1 4)
              (list (buffer-string) buffer-undo-list))))
(pbcu-row 'read-only
          (lambda ()
            (with-temp-buffer
              (insert "abc")
              (setq buffer-undo-list nil buffer-read-only t)
              (list (condition-case e (upcase-region 1 4) (error (car e)))
                    buffer-undo-list (buffer-string)))))
(pbcu-row 'narrowed
          (lambda ()
            (with-temp-buffer
              (insert "abcdef")
              (narrow-to-region 2 4)
              (setq buffer-undo-list nil)
              (list (condition-case e (upcase-region 1 6)
                      (error (list (car e) (nthcdr 2 e))))
                    (buffer-string) buffer-undo-list))))
