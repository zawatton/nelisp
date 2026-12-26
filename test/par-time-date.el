;;; par-time-date.el --- GNU time-date day conversions -*- lexical-binding: t; -*-
(defun par-time-date--file-base (filename)
  (if (fboundp 'file-name-base)
      (file-name-base filename)
    (let ((i 0) (start 0) (len (length filename)))
      (while (< i len)
        (when (= (aref filename i) ?/)
          (setq start (1+ i)))
        (setq i (1+ i)))
      (let* ((name (substring filename start))
             (n (length name)))
        (cond ((and (>= n 4) (string= (substring name (- n 4)) ".elc"))
               (substring name 0 (- n 4)))
              ((and (>= n 3) (string= (substring name (- n 3)) ".el"))
               (substring name 0 (- n 3)))
              (t name))))))


(prin1 (list 'epoch (days-to-time 0) (days-to-time 1)
             (days-to-time -1) (days-to-time 0.5)))
(terpri)

(set-time-zone-rule "JST-9")
(prin1 (list 'local-day (time-to-days -32401) (time-to-days -32400)
             (time-to-days 53999) (time-to-days 54000)))
(terpri)

(prin1 (cons 'owners
             (mapcar (lambda (name)
                       (par-time-date--file-base (symbol-file name 'defun)))
                     '(days-to-time time-to-days seconds-to-time))))
(terpri)
