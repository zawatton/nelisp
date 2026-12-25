;;; par-json-floats.el --- float text and multibyte JSON strings  -*- lexical-binding: t; -*-

(defun par-jf-report (name thunk)
  (prin1 (list name (condition-case err (funcall thunk) (error err))))
  (terpri))

(defvar par-jf-seed 12345)
(defun par-jf-rand (n)
  (setq par-jf-seed (logand (+ (* par-jf-seed 1103515245) 12345) #x7fffffff))
  (% (ash par-jf-seed -7) n))

(defun par-jf-float ()
  (let ((mant (+ (* (par-jf-rand 100000) 1000000000000) (* (par-jf-rand 1000000) 1000000)
                 (par-jf-rand 1000000)))
        (shape (par-jf-rand 4)))
    (cond ((= shape 0) (/ (float mant) 1e17))
          ((= shape 1) (* (if (= (par-jf-rand 2) 0) 1.0 -1.0)
                          (float mant) (expt 10.0 (- (par-jf-rand 60) 45))))
          ((= shape 2) (/ (float (par-jf-rand 1000000)) 100.0))
          (t (float mant)))))

(par-jf-report
 'specials
 (lambda ()
   (mapcar (lambda (x) (list (number-to-string x) (json-serialize x)))
           (list 0.0 -0.0 1.0 -1.5 0.1 0.001 0.0001 1e-5 1e15 1e16 1e21 1e22
                 123456.0 100.25 5e-324 2.2250738585072014e-308 1.7976931348623157e308
                 (expt 2.0 60) (expt 2.0 -60) 9007199254740993.0 4.9e-310 3.0e-293))))

(dotimes (chunk 40)
  (par-jf-report
   (list 'random chunk)
   (lambda ()
     (let (out)
       (dotimes (_ 50)
         (let* ((x (par-jf-float))
                (text (json-serialize (vector x)))
                (back (aref (json-parse-string text) 0)))
           (push (list text (= back x)) out)))
       out))))

(par-jf-report
 'parse
 (lambda ()
   (mapcar (lambda (s) (condition-case e (json-parse-string s) (error e)))
           '("0.30696118749000634" "891.3794114720962" "0.000000000000000000000001"
             "1.00000000000000000000000000001" "123456789012345678.5" "1234567890123456789.5"
             "-0.0" "1e400" "1e-400" "2.5E+3" "2.5e-3" "4.9e-324" "1e99999999999"
             "0.1000000000000000055511151231257827" "9007199254740993.0" "1." "1.e5" "-" "1e+"))))

(par-jf-report
 'strings
 (lambda ()
   (let (out)
     (dolist (s '("日本語の電気保安点検 \"q\"\n\t\\ 報告" "a日b本c" "é€한😀￿\x800"
                  "ascii only but long enough to span words" "\0\x1f\x7f" "テキスト"))
       (dotimes (i 4)
         (let* ((str (concat (make-string i ?x) s))
                (text (json-serialize (vector str (list (cons 'k str))))))
           (push (list text (string-bytes text) (equal (aref (json-parse-string text) 0) str)
                       (json-parse-string (concat "\"\\n" str "\""  ) ))
                 out))))
     (nreverse out))))

(par-jf-report
 'bad-utf8
 (lambda ()
   (mapcar (lambda (s) (condition-case e (json-parse-string s) (error e)))
           (list "\"\\n\xe3\x81\"" "\"\xe3\x81\x82\xe3\"" "\"\\t\xed\xa0\x80\""))))

;; The special float forms of `string-to-number'.
(princ (format "special %S\n" (mapcar #'string-to-number
                                      '("1.0e+INF" "-1.0e+INF" "1e+INF" "0.0e+NaN" "-0.0e+NaN" " 2.5e+INFx" ".5e+INF"
                                        "1.0e+inf" "1.0eINF" "e+INF" "1.0e+IN" "1.5e+2" "1.0e-INF"))))
