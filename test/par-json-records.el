;;; par-json-records.el --- repeated records, floats, escapes, gaps  -*- lexical-binding: t; -*-

;; The reader predicts each key from the one before it, cuts strings and
;; floats straight from their blocks, and decodes escapes without a call.
;; These documents repeat records with small changes, so that predictions
;; come true, fail half way, and fail at the end of the text.

(defvar par-jrec-seed 7)
(defun par-jrec-rand (n)
  (setq par-jrec-seed (logand (+ (* par-jrec-seed 1103515245) 12345) #x7fffffff))
  (% (ash par-jrec-seed -7) n))
(defun par-jrec-pick (v) (aref v (par-jrec-rand (length v))))

(defun par-jrec-sum (text h)
  (dotimes (i (length text))
    (setq h (logand (+ (* h 31) (aref text i)) #x3fffffff)))
  h)

(defun par-jrec-plain (value)
  ;; A printed form in which tables show their entries in order.
  (cond ((hash-table-p value)
         (let (l)
           (maphash (lambda (k v) (push (list k (par-jrec-plain v)) l)) value)
           (cons (hash-table-count value) (nreverse l))))
        ((vectorp value) (mapcar #'par-jrec-plain value))
        ((consp value) (cons (par-jrec-plain (car value)) (par-jrec-plain (cdr value))))
        (t value)))

(defconst par-jrec-forms
  '((:object-type alist) (:object-type plist :array-type list)
    (:object-type hash-table) (:object-type hash-table :array-type list)))

(defun par-jrec-try (text args)
  (prin1-to-string
   (condition-case e (par-jrec-plain (apply #'json-parse-string text args))
     (error e))))

(defconst par-jrec-numbers
  ["0" "-0" "0.0" "-0.0" "7" "-12345" "123456789012345678" "1234567890123456789"
   "2305843009213693951" "2305843009213693952" "-2305843009213693952" "0.5"
   "0.00012345678901234567" "0.33333333333333331" "0.0000000000000000000001"
   "1.7976931348623157e308" "4.9e-324" "1e23" "1E+5" "1.50e-3" "9007199254740993.0"
   "9007199254740991e22" "123456.789012" "-0.1e-7" "100000e22" "3.14159"])
(defconst par-jrec-strings
  ["" "a" "seven77" "eight888" "nine99999" "a/b" "x\\ny" "\\\"" "\\\\" "\\u0041" "\\u00e9"
   "\\u65e5\\u672C" "\\ud83d\\ude00" "日本語" "é" "𐐷" "日本語\\n\\\"𐐷\\\\"
   "plain text which is rather longer than one word\\ttab" "\\b\\f\\r\\/" "\\u0000" "\\uFFFF" "\u007f"])

(defun par-jrec-scalar ()
  (let ((k (par-jrec-rand 5)))
    (cond ((< k 2) (par-jrec-pick par-jrec-numbers))
          ((< k 4) (concat "\"" (par-jrec-pick par-jrec-strings) "\""))
          (t (par-jrec-pick ["true" "false" "null" "[]" "{}"])))))

(defun par-jrec-key ()
  (concat "\"" (par-jrec-pick ["" "k" "id" "abcdefg" "abcdefgh" "abcdefgi" "abcdefghi"
                              "abcdefghijklmnop" "abcdefghijklmnoq" "long_key_name_of_some_length"
                              "nil" "t" "日" "a\\u0062" ":c"])
          (par-jrec-pick ["" "" "1" "2" "33"])
          (if (= (par-jrec-rand 40) 0) (make-string 130 ?k) "") "\""))

(defun par-jrec-shape (depth)
  (let (l)
    (dotimes (_ (par-jrec-pick [0 1 3 4 6 9 16 18]))
      (push (cons (par-jrec-key) (and (< depth 2) (= (par-jrec-rand 5) 0) (par-jrec-shape (1+ depth)))) l))
    (nreverse l)))

(defun par-jrec-record (shape)
  (let (l)
    (dolist (field shape)
      (unless (= (par-jrec-rand 25) 0)
        (push (concat (if (= (par-jrec-rand 25) 0) (par-jrec-key) (car field))
                      (par-jrec-pick ["" "" "" " "]) ":" (par-jrec-pick ["" " " "\n"])
                      (if (cdr field) (par-jrec-record (cdr field)) (par-jrec-scalar)))
              l)
        (when (= (par-jrec-rand 40) 0) (push (car l) l))))
    (concat "{" (mapconcat #'identity (if (= (par-jrec-rand 12) 0) l (nreverse l)) ",") "}")))

(defun par-jrec-document ()
  (let ((shape (par-jrec-shape 0)) l)
    (dotimes (_ (+ 2 (par-jrec-rand 9))) (push (par-jrec-record shape) l))
    (concat "[" (mapconcat #'identity l ",") "]")))

;; Whole documents, and documents cut or damaged at one place.  A digest for
;; every ten documents tells roughly where a difference is.
(dotimes (group 24)
  (let ((h 0) (errors 0))
    (dotimes (_ 10)
      (let* ((text (par-jrec-document)) (n (length text)) (at (par-jrec-rand n)))
        (dolist (args par-jrec-forms)
          (dolist (doc (list text (substring text 0 at)
                             (concat (substring text 0 at)
                                     (par-jrec-pick ["," ":" "\"" "\\" "0" "." "-" "}" "]" "x" "\n"])
                                     (substring text (min n (+ at 1))))))
            (let ((out (par-jrec-try doc args)))
              (when (string-match-p "\\`(json-" out) (setq errors (1+ errors)))
              (setq h (par-jrec-sum out h)))))))
    (princ (format "group %d %d errors %d\n" group h errors))))

;; Each number and string alone, last in its text, and before an error.
(dolist (v (append par-jrec-numbers
                   (mapcar (lambda (s) (concat "\"" s "\"")) par-jrec-strings)
                   '("01" "-" "1." ".5" "1e" "1e+" "0x1" "1.5.5" "\"\\x\"" "\"\\ud800\"" "\"\\udc00\""
                     "\"\\ud83dx\"" "\"\\u12g4\"" "\"\\u123" "\"\\" "\"\t\"" "\"a" "\"日")))
  (dolist (frame '("%s" "[%s]" "[1,%s" "[%s,x]" "{\"a\":%s,\"a\":%s}"))
    (let ((text (replace-regexp-in-string "%s" v frame t t)))
      (princ (format "%S %s\n" text (par-jrec-try text '(:object-type alist)))))))

;; The same through a buffer, with the gap at every place of a small text:
;; value or error, and where point is afterwards.
(dolist (text '("[{\"id\":1,\"name\":\"abc\"},{\"id\":2,\"name\":\"a\\nb\"},{\"id\":0.25,\"name\":\"日本\"}] rest"
                "[{\"id\":1,\"name\":\"abc\"},{\"id\":2,\"name\":\"abd\"},{\"id\":3,\"name\" 1}] rest"
                "[{\"id\":\"日本\\u00e9\"},{\"id\":\"日本\\u00e\"}]"))
  (with-temp-buffer
    (insert text)
    (let ((h 0) last)
      (dotimes (i (length text))
        (goto-char (1+ i)) (insert "x") (delete-char -1)
        (dolist (args par-jrec-forms)
          (goto-char (point-min))
          (setq last (format "%S %d"
                             (condition-case e (par-jrec-plain (apply #'json-parse-buffer args)) (error e))
                             (point)))
          (setq h (par-jrec-sum last h))))
      (princ (format "gap %d %s\n" h last)))))

;; More keys than the cache has rows, all repeated.
(let ((doc (concat "[" (mapconcat
                        (lambda (r)
                          (concat "{" (mapconcat (lambda (i) (format "\"key%d\":%d" (* i (1+ (% r 3))) (+ r i)))
                                                 (number-sequence 0 150) ",") "}"))
                        (number-sequence 0 11) ",") "]")))
  (dolist (args par-jrec-forms)
    (princ (format "wide %d\n" (par-jrec-sum (par-jrec-try doc args) 0)))))

;; Keys are the interned symbols, and equal strings are separate objects.
(let ((v (json-parse-string "[{\"par-jrec-k\":\"s\"},{\"par-jrec-k\":\"s\"}]" :object-type 'alist)))
  (princ (format "%S\n" (list (eq (caar (aref v 0)) 'par-jrec-k) (eq (caar (aref v 1)) 'par-jrec-k)
                              (eq (cdar (aref v 0)) (cdar (aref v 1)))))))
(let* ((text "[{\"key\":[\"s\",1.5]},{\"key\":[\"s\",1.5]}]")
       (v (json-parse-string text)) (a (aref v 0)) (b (aref v 1)) keys)
  (maphash (lambda (k _) (push k keys)) a)
  (maphash (lambda (k _) (push k keys)) b)
  (aset (car keys) 0 ?K)
  (puthash "new" 1 a) (remhash "key" b)
  (princ (format "%S %S %S %S\n" keys text (par-jrec-plain a) (par-jrec-plain b))))

;; Results survive collections in the middle of parses.
(let ((gc-cons-threshold 20000) (h 0) kept)
  (dotimes (i 60)
    (let ((text (par-jrec-document)))
      (push (json-parse-string text :object-type (if (= (% i 2) 0) 'hash-table 'alist)) kept)))
  (garbage-collect)
  (dolist (v kept) (setq h (par-jrec-sum (prin1-to-string (par-jrec-plain v)) h)))
  (princ (format "kept %d\n" h)))
