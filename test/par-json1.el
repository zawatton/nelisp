;;; par-json1.el --- JSON numeric tokens and buffer boundaries  -*- lexical-binding: t; -*-

(require 'json)
(require 'nadvice)

(defun par-json1-report (name thunk)
  (prin1 (list name (condition-case err (funcall thunk) (error err))))
  (terpri))

(par-json1-report
 'number-kinds
 (lambda ()
   (json-parse-string
    "[0,-0,17,-24,999999999,1000000000,-999999999,-1000000000,1.0,0.25,-0.0,2e3,-3E-2,2305843009213693952]")))

(par-json1-report
 'integer-overflow
 (lambda ()
   (json-parse-string
    "[999999999999999999,-999999999999999999,2305843009213693951,-2305843009213693952,999999999999999999999999999]")))

(par-json1-report
 'numeric-boundaries
 (lambda ()
   (mapcar (lambda (text)
             (condition-case err (json-parse-string text) (error err)))
           '("1" "-1" "[1,01]" "[1,-01]" " 006" "-01" "1." "0e" "-0e+" "1x" "1 2" "-" "1e9999"
             "[1,]" "[\n1,2?" "[ 1234" "[-12345" "[1\f,2]" "[1,é]"))))

(par-json1-report
 'array-options
 (lambda ()
   (json-parse-string
    "[0,6,{\"é\":null,\"f\":false},true]"
    :array-type 'list :object-type 'alist :null-object '(null) :false-object 0)))

(par-json1-report
 'odd-options
 (lambda ()
   (list (condition-case err (json-parse-string "[1]" :array-type) (error err))
         (with-temp-buffer
           (insert "[1]")
           (goto-char 1)
           (list (condition-case err
                     (json-parse-buffer :object-type 'hash-table :array-type)
                   (error err))
                 (point))))))

(par-json1-report
 'gap-and-point
 (lambda ()
   (mapcar
    (lambda (text)
      (let ((outcomes
             (mapcar (lambda (offset)
                       (with-temp-buffer
                         (insert "x:" text " 1000")
                         (goto-char (+ 3 offset))
                         (insert "X")
                         (delete-char -1)
                         (narrow-to-region 3 (point-max))
                         (goto-char (point-min))
                         (list (json-parse-buffer) (point) (json-parse-buffer) (point))))
                     (number-sequence 0 (length text)))))
        (unless (equal (delete-dups (copy-sequence outcomes)) (list (car outcomes)))
          (error "Results depend on the gap position"))
        (list (length outcomes) (car outcomes))))
    '("[0,-12,123,42]" "[0,-12,1.5e2,42]"))))

(par-json1-report
 'narrowing
 (lambda ()
   (with-temp-buffer
     (insert "[1,2]")
     (narrow-to-region 1 5)
     (goto-char 1)
     (list (condition-case err (json-parse-buffer) (error err))
           (point)))))

(par-json1-report
 'non-ascii-before-point
 (lambda ()
   (with-temp-buffer
     (insert "é[0][7]")
     (goto-char 3)
     (list (json-parse-buffer) (point)))))

(par-json1-report
 'buffer-error
 (lambda ()
   (with-temp-buffer
     (insert "é! [\n -17,019]")
     (goto-char 9)
     (insert "X")
     (delete-char -1)
     (goto-char 3)
     (narrow-to-region 3 (1- (point-max)))
     (string-match "b" "abc")
     (let ((case-fold-search nil)
           (before (point)))
       (list (condition-case err (json-parse-buffer) (error err))
             before (point) (match-data t) case-fold-search)))))

(defun par-json1-callers (name call)
  "Exercise advice and redefinition of NAME through compiled CALL."
  (let ((original (symbol-function name))
        (advice (lambda (fn &rest args) (list 'advised (apply fn args)))))
    (unwind-protect
        (progn
          (advice-add name :around advice)
          (let ((first (funcall call)))
            (advice-remove name advice)
            (fset name (lambda (&rest _) 'redefined))
            (list first (funcall call))))
      (advice-remove name advice)
      (fset name original))))

(par-json1-report
 'string-callers
 (lambda ()
   (let ((parse (byte-compile '(lambda (text) (json-parse-string text)))))
     (par-json1-callers 'json-parse-string (lambda () (funcall parse "[1,2]"))))))

(par-json1-report
 'buffer-callers
 (lambda ()
   (with-temp-buffer
     (insert "[1,2]")
     (goto-char 1)
     (string-match "b" "abc")
     (let ((calls (par-json1-callers
                   'json-parse-buffer (byte-compile '(lambda () (json-parse-buffer))))))
       (list calls (point) (match-data t))))))

(par-json1-report
 'collection
 (lambda ()
   (let ((gc-cons-threshold 1)
         (text (concat "[" (mapconcat #'number-to-string (number-sequence 0 16999) ",") "]")))
     (let ((result (json-parse-string text)))
       (garbage-collect)
       (list (length result) (aref result 0) (aref result 459) (aref result 16999))))))

(princ "PAR-JSON1-COMPLETE\n")
