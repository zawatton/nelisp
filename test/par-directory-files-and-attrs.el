;;; par-directory-files-and-attrs.el --- Directory attribute rows -*- lexical-binding: t; -*-

(defvar par-dfa-root nil)
(defvar par-dfa-handler-calls 0)

(defun par-dfa-handler (operation &rest args)
  (when (eq operation 'file-attributes)
    (setq par-dfa-handler-calls (1+ par-dfa-handler-calls))
    (error "unexpected per-entry file-attributes handler invocation"))
  (let ((file-name-handler-alist nil))
    (apply operation args)))

(defun par-dfa-rel (value)
  (cond
   ((stringp value)
    (replace-regexp-in-string (regexp-quote par-dfa-root) "$R" value t t))
   ((consp value) (cons (par-dfa-rel (car value)) (par-dfa-rel (cdr value))))
   (t value)))

(defun par-dfa-normalize (entries)
  (sort (mapcar (lambda (entry)
                  (list (file-name-nondirectory (car entry))
                        (car (cdr entry))))
                entries)
        (lambda (a b) (string-lessp (car a) (car b)))))

(defun par-dfa-row (name directory &optional full match)
  (prin1
   (list name
         (condition-case err
             (par-dfa-normalize
              (directory-files-and-attributes directory full match))
           (error (par-dfa-rel err)))))
  (terpri))

(let* ((par-dfa-root (file-name-as-directory (make-temp-file "par-dfa-" t)))
       (default-directory par-dfa-root)
       (file-name-handler-alist nil)
       (long-name (make-string 90 ?x)))
  (unwind-protect
      (progn
        (write-region "a" nil (concat par-dfa-root "a.txt") nil 'q)
        (write-region "zz" nil (concat par-dfa-root "z.txt") nil 'q)
        (make-directory "nested")
        (make-directory "文")
        (make-directory long-name)
        (par-dfa-row 'relative ".")
        (par-dfa-row 'full "." t)
        (par-dfa-row 'match "." nil "^[fz]")
        (par-dfa-row 'multibyte "文")
        (par-dfa-row 'long long-name)
        (let ((file-name-handler-alist (list (cons "a\\.txt\\'" 'par-dfa-handler)))
              (par-dfa-handler-calls 0))
          (par-dfa-row 'per-entry-handler ".")
          (prin1 (list 'handler-calls par-dfa-handler-calls))
          (terpri))
        (par-dfa-row 'missing "absent")
        (par-dfa-row 'bad-type 1))
    (delete-directory par-dfa-root t)))
