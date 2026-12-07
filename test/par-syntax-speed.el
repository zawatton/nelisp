;;; par-syntax-speed.el --- Syntax scan parity -*- lexical-binding: t; -*-

(defmacro par-syntax-case (name &rest body)
  `(progn
     (prin1 (list ',name
                  (condition-case err (with-temp-buffer
                                        (emacs-lisp-mode)
                                        ,@body)
                    (error (car err)))))
     (terpri)))

(defun par-syntax-scan (lookup from count)
  (let ((parse-sexp-lookup-properties lookup))
    (condition-case err (scan-sexps from count)
      (error (car err)))))

(defun par-syntax-state (pos)
  (let ((state (syntax-ppss pos)))
    (list (nth 0 state) (nth 3 state) (nth 4 state) (nth 8 state))))

(par-syntax-case text-property
  (setq-local syntax-propertize-function nil)
  (insert "(a X b)")
  (let ((before (scan-sexps 1 1)))
    (put-text-property 4 5 'syntax-table (string-to-syntax ")"))
    (list before (par-syntax-scan t 1 1) (par-syntax-scan nil 1 1))))

(par-syntax-case overlay-property
  (setq-local syntax-propertize-function nil)
  (insert "(a X b)")
  (let ((overlay (make-overlay 4 5)))
    (list (par-syntax-scan t 1 1)
          (progn (overlay-put overlay 'syntax-table (string-to-syntax ")"))
                 (par-syntax-scan t 1 1))
          (par-syntax-scan nil 1 1)
          (progn (move-overlay overlay 5 6) (par-syntax-scan t 1 1))
          (progn (delete-overlay overlay) (par-syntax-scan t 1 1)))))

(par-syntax-case comment-and-string
  (insert "(a \"first;\nsecond\" ; (comment)\n b)")
  (let ((parse-sexp-ignore-comments t))
    (list (par-syntax-state 12) (par-syntax-state 25)
          (par-syntax-scan t (point-max) -1))))

(par-syntax-case ppss-edits
  (insert "(a b) c")
  (let ((initial (par-syntax-state 5)))
    (goto-char 2)
    (insert "\"")
    (let ((before (par-syntax-state 5)))
      (goto-char (point-max))
      (insert "\"")
      (list initial before (par-syntax-state 5)
            (par-syntax-state (point-max))))))

(par-syntax-case narrowing
  (insert "\"outside\n(a b)\n\"")
  (let ((wide (par-syntax-state 13)))
    (narrow-to-region 10 16)
    (list wide (par-syntax-state 13) (par-syntax-scan t 10 1)
          (par-syntax-scan t 16 -1))))

(par-syntax-case propertize-count
  (insert "(a b)")
  (let ((calls nil))
    (setq-local syntax-propertize-function
                (lambda (start end) (push (list start end) calls)))
    (syntax-ppss (point-max))
    (syntax-ppss (point-max))
    (goto-char 2)
    (insert "c")
    (syntax-ppss (point-max))
    (nreverse calls)))

(par-syntax-case parse-property
  (setq-local syntax-propertize-function nil)
  (insert "(a X b)")
  (put-text-property 4 5 'syntax-table (string-to-syntax "\""))
  (mapcar (lambda (lookup)
            (let ((parse-sexp-lookup-properties lookup))
              (let ((state (parse-partial-sexp 1 7)))
                (list (nth 0 state) (nth 3 state) (nth 8 state)))))
          '(nil t)))

(par-syntax-case syntax-table-mutation
  (setq-local syntax-propertize-function nil)
  (insert "(a) X b\n(c)")
  (let ((table (copy-syntax-table)))
    (set-syntax-table table)
    (modify-syntax-entry ?\n ">" table)
    (let ((parse-sexp-ignore-comments t)
          (before (par-syntax-scan t 9 -1)))
      (modify-syntax-entry ?X "<" table)
      (list before (par-syntax-scan t 9 -1)
            (progn (aset table ?X (string-to-syntax "w"))
                   (par-syntax-scan t 9 -1))))))

(par-syntax-case text-property-edits
  (setq-local syntax-propertize-function nil)
  (insert "(a) X b\n(c)")
  (let ((before (par-syntax-scan t 9 -1)))
    (put-text-property 5 6 'syntax-table (string-to-syntax "<"))
    (let ((with-property (par-syntax-scan t 9 -1)))
      (remove-text-properties 5 6 '(syntax-table nil))
      (list before with-property (par-syntax-scan t 9 -1)))))

(par-syntax-case scan-propertize-count
  (insert "(a X b) (c)")
  (let ((calls nil))
    (setq-local syntax-propertize-function
                (lambda (start end)
                  (push (list start end) calls)
                  (put-text-property 4 5 'syntax-table (string-to-syntax ")"))))
    (let* ((without (par-syntax-scan nil 1 1))
           (before calls)
           (first (par-syntax-scan t 1 1))
           (second (par-syntax-scan t 1 1)))
      (list without before first second (nreverse calls)))))

(par-syntax-case property-from-insert
  (setq-local syntax-propertize-function nil)
  (insert "(a ")
  (let ((before (par-syntax-scan t 1 1)))
    (insert (propertize "X" 'syntax-table (string-to-syntax ")")))
    (list before (par-syntax-scan t 1 1) (par-syntax-scan nil 1 1))))

(par-syntax-case generic-string-scan
  (setq-local syntax-propertize-function nil)
  (insert "(a ) ( ) b)")
  (let ((fence (string-to-syntax "|")))
    (put-text-property 4 5 'syntax-table fence)
    (put-text-property 8 9 'syntax-table fence))
  (list (par-syntax-scan t 4 1) (par-syntax-scan nil 4 1)
        (par-syntax-scan t 1 1) (par-syntax-scan t 9 -1)))

(par-syntax-case property-with-existing-intervals
  (setq-local syntax-propertize-function nil)
  (insert "(a X b)")
  (put-text-property 2 3 'face 'bold)
  (let ((before (par-syntax-scan t 1 1)))
    (put-text-property 4 5 'syntax-table (string-to-syntax ")"))
    (list before (par-syntax-scan t 1 1) (par-syntax-scan nil 1 1))))

(prin1
 (list 'propertize-chunks
       (mapcar
        (lambda (direction)
          (with-temp-buffer
            (emacs-lisp-mode)
            (dotimes (_ 1000) (insert "(a) (b)\n"))
            (let ((calls nil) (parse-sexp-lookup-properties t))
              (setq-local syntax-propertize-function
                          (lambda (start end) (push (list start end) calls)))
              (cond ((eq direction 'partial)
                     (parse-partial-sexp (point-min) (point-max)))
                    ((> direction 0) (scan-sexps (point-min) direction))
                    (t (scan-sexps (point-max) direction)))
              (nreverse calls))))
        '(1 -1 partial))))
(terpri)
