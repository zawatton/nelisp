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

(par-json1-report
 'integer-output
 (lambda ()
   (list (json-serialize [0 -1 2305843009213693951 -2305843009213693952])
         (decode-coding-string (json-serialize [1 2 "é" -1 :null :false]) 'utf-8)
         (json-serialize [1 2 0 -1 99999999999999999999999 "x" [4 5]]
                         :null-object 2 :false-object 0))))

(par-json1-report
 'insert-hooks
 (lambda ()
   (with-temp-buffer
     (insert "xy")
     (goto-char 2)
     (let* ((calls nil)
            (after-change-functions
             (list (lambda (beg end old) (push (list beg end old) calls)))))
       (json-insert [1 2 3])
       (list (buffer-string) (point) calls)))))

(par-json1-report
 'insert-errors
 (lambda ()
   (with-temp-buffer
     (insert "xy")
     (goto-char 2)
     (let ((invalid (condition-case err (json-insert [1 2 arbitrary]) (error err)))
           (buffer-read-only t))
       (list invalid
             (condition-case err (json-insert [1 2]) (error (car err)))
             (buffer-string) (point))))))

(par-json1-report
 'writer-callers
 (lambda ()
   (with-temp-buffer
     (let ((encode (byte-compile '(lambda (value) (json-serialize value))))
           (insert-value (byte-compile '(lambda (value) (json-insert value)))))
       (list
        (par-json1-callers 'json-serialize (lambda () (funcall encode [1 2])))
        (par-json1-callers 'json-insert (lambda () (funcall insert-value [1 2])))
        (buffer-string))))))

(par-json1-report
 'writer-collection
 (lambda ()
   (let ((values (make-vector 10001 -2))
         (gc-cons-threshold 1))
     (let ((text (json-serialize values)))
       (garbage-collect)
       (list (length text) (substring text 0 6) (substring text -6)
             (multibyte-string-p text))))))

(when (fboundp 'nelisp--json-encode-integer-prefix)
  (unless (and (equal (nelisp--json-encode-integer-prefix [1 2 3] :null :false)
                      '("[1,2,3]" . 3))
               (equal (nelisp--json-encode-integer-prefix [1 -2 "rest"] :null :false)
                      '("[1,-2" . 2))
               (equal (nelisp--json-encode-integer-prefix [1 2 3] 2 :false)
                      '("[1" . 1))
               (equal (nelisp--json-encode-integer-prefix [1 2 3] :null 2)
                      '("[1" . 1)))
    (error "Native JSON writer returned the wrong prefix")))

(princ "PAR-JSON1-COMPLETE\n")
