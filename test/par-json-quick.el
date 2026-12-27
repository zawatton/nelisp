;;; par-json-quick.el --- number, literal, key and list quick paths  -*- lexical-binding: t; -*-

(defun par-jq (text &rest args)
  (condition-case err (prin1-to-string (apply #'json-parse-string text args))
    (error (prin1-to-string err))))

(defconst par-jq-atoms
  '("0" "-0" "7" "-7" "01" "-01" "00" "1." "1.e5" ".5" "-" "--1" "+1" "1e" "1e+" "1e-"
    "123456789012345678" "-123456789012345678" "1234567890123456789" "12345678901234567890123"
    "2305843009213693951" "2305843009213693952" "0.5" "-0.0" "0e0" "1E5" "1e+5" "1e-5" "1.5e308"
    "1e400" "1e-400" "1e0001" "1e00001" "1e99999" "4.9e-324" "2.2250738585072011e-308"
    "0.1234567890123456789" "123456789.012345678" "9007199254740993.0" "3.141592653589793"
    "1x" "1.5x" "1-" "1true" "true" "false" "null" "tru" "truex" "true1" "true-" "nulll" "falsE"
    "\"a\"" "[]" "{}"))

;; Forty spaces keep the source long enough for the one-pass number path.
(dolist (a par-jq-atoms)
  (dolist (tail (list "" (concat "," (make-string 40 ?\s) "1]") (concat "]" (make-string 40 ?\s))))
    (let ((text (concat (if (equal tail "") "" "[") a tail)))
      (princ (format "%S %s\n" text (par-jq text))))))

(defun par-jq-norm (v)
  (cond ((hash-table-p v)
         (let (pairs)
           (maphash (lambda (k x) (push (cons k (par-jq-norm x)) pairs)) v)
           (nreverse pairs)))
        ((vectorp v) (vconcat (mapcar #'par-jq-norm v)))
        ((consp v) (cons (par-jq-norm (car v)) (par-jq-norm (cdr v))))
        (t v)))

(defconst par-jq-doc
  (concat "[" (mapconcat
               (lambda (i)
                 (format "{\"id\":%d,\"name\":\"item%d\",\"ok\":true,\"no\":false,\"z\":null,\"abcdefgh\":-%d.25,\"abcdefghij\":[1,[],{}],\"k%d\":%d,\"é\":\"é\",\"v\":[1,2,3]}"
                         i i i (% i 70) i))
               (number-sequence 1 300) ",")
          "]"))

(dolist (gc (list gc-cons-threshold 2000))
  (let ((gc-cons-threshold gc) (gc-cons-percentage 0.0))
    (dolist (ot '(alist plist hash-table))
      (dolist (at '(array list))
        (dotimes (_ 3)
          (let ((v (json-parse-string par-jq-doc :object-type ot :array-type at)))
            (princ (format "%s %s %s\n" ot at (md5 (encode-coding-string (prin1-to-string (par-jq-norm v)) (quote utf-8)))))))))
    (dotimes (n 40)
      (let ((v (json-parse-string
                (concat "[" (mapconcat #'number-to-string (number-sequence 1 n) ",") "]")
                :array-type 'list)))
        (princ (format "%S\n" v))))))
