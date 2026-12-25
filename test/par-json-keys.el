;;; par-json-keys.el --- JSON keys, duplicates, spacing and errors  -*- lexical-binding: t; -*-

(defun par-jk-report (name thunk)
  (prin1 (list name (condition-case err (funcall thunk) (error err))))
  (terpri))

(defun par-jk-dump (value)
  (cond ((hash-table-p value)
         (let (out)
           (maphash (lambda (k v) (push (cons k (par-jk-dump v)) out)) value)
           (list :table (hash-table-count value) (nreverse out))))
        ((vectorp value) (vconcat (mapcar #'par-jk-dump value)))
        ((consp value) (cons (par-jk-dump (car value)) (par-jk-dump (cdr value))))
        (t value)))

(defvar par-jk-texts
  (list "{\"a\":1,\"a\":2,\"b\":3,\"a\":4}"
        "{\"k\":1,\"k2\":2,\"abcdefgh\":3,\"abcdefghi\":4,\"abcdefgh\":5}"
        "[{\"id\":1,\"name\":\"n1\"},{\"id\":2,\"name\":\"n2\"},{\"id\":3,\"name\":\"n3\"}]"
        "[{\"nil\":1,\"t\":2,\"\":3},{\"nil\":1,\"t\":2,\"\":3}]"
        "{\"a b\":{\"a b\":[\"a b\",\"exactly8\",\"ninebytes\",\"seven77\"]}}"
        "{\"\\u00e9t\\u00e9\":\"\\n\",\"日本語\":\"日本語テキスト\",\"abcdefghijklmnop\":1}"
        " \n\t{ \"a\" : [ 1 , -2 , 3.5 , true , false , null ] } \r\n"
        "{\"same-prefix-1\":1,\"same-prefix-2\":2,\"same-prefix-1\":3}"
        "[[],{},[{}],{\"a\":{}}]"
        "{\"a\":1,}" "{\"a\" 1}" "[1,2" "{\"abcdefgh" "\"abc\u0001defghij\"" "[1] x" "" "   " "{\"a\":1 \u0000}"))

(dolist (text par-jk-texts)
  (dolist (type '(hash-table alist plist))
    (dolist (array '(array list))
      (par-jk-report
       type
       (lambda ()
         (par-jk-dump (json-parse-string text :object-type type :array-type array)))))))

;; Many distinct keys, so that cache slots are reused.
(par-jk-report
 'many-keys
 (lambda ()
   (let* ((one (mapconcat (lambda (i) (format "\"key-%d\":%d" i i)) (number-sequence 0 299) ","))
          (value (json-parse-string (concat "[{" one "},{" one "}]") :object-type 'alist)))
     (garbage-collect)
     (list (equal (aref value 0) (aref value 1)) (length (aref value 0))
           (apply #'+ (mapcar #'cdr (aref value 0)))
           (eq (car (nth 7 (aref value 0))) (intern "key-7"))))))

;; Buffer sources with the gap at every position.
(dotimes (gap 24)
  (par-jk-report
   'gap
   (lambda ()
     (with-temp-buffer
       (insert "{\"alpha\":\"beta\",\"é\":1}")
       (goto-char (min (1+ gap) (point-max)))
       (insert "x") (delete-char -1)
       (goto-char (point-min))
       (list (par-jk-dump (json-parse-buffer :object-type 'plist)) (point))))))
