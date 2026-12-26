;;; par-json-write.el --- json-serialize and json-insert, odd values in odd places  -*- lexical-binding: t; -*-

;; The writer has one loop for ordinary values and leaves the others to
;; slower code.  Each odd value stands here at each kind of place, after
;; ordinary output, and in containers of the sizes where the code changes.

(defun par-jw-try (value &rest args)
  (let* ((text (condition-case e (apply #'json-serialize value args) (error e)))
         (inserted
          (with-temp-buffer
            (insert "日<>")
            (goto-char 3)
            (condition-case e
                (progn (apply #'json-insert value args)
                       (list (point) (buffer-string)))
              (error (list e (point) (buffer-string)))))))
    (if (and (stringp text)
             (equal (cadr inserted) (concat "日<" (decode-coding-string text 'utf-8) ">")))
        (format "%S %S %d" (multibyte-string-p text) text (car inserted))
      (format "%S %S" text inserted))))

(defvar par-jw-uninterned (make-symbol "un"))
(defun par-jw-circular () (let ((l (list (cons 'a 1) (cons 'b 2)))) (setcdr (cdr l) l) l))
(defun par-jw-table (&rest kv)
  (let ((h (make-hash-table :test 'equal)))
    (while kv (puthash (pop kv) (pop kv) h)) h))

(defvar par-jw-values
  (list 0 9 10 -1 -10 99999999 100000000 -99999999 -100000000 4294967296
        most-positive-fixnum most-negative-fixnum (1+ most-positive-fixnum)
        0.0 -0.0 1.5 1e22 -2.5e-7 0.1 123456789.125 1e16 0.0e+NaN 1.0e+INF
        nil t :null :false 'sym "" "a" "seven77" "eight888" "nine99999"
        "q\"b\\s/\b\t\n\f\r\0\e\x1f\x7f" "日本語" "é" "𐐷" "a日b\nc𐐷\"d"
        "\u07ff\u0800\ud7ff\ue000\uffff\U0010ffff"
        "\ud800" "\udfff" (string #x110000) (string #x3fffff) "x\351" (string-to-multibyte "x\351")
        (encode-coding-string "日本" 'utf-8)
        (propertize "prop" 'face 'bold)
        (make-string 1024 ?a) (concat (make-string 1023 ?a) "\n") (concat (make-string 1030 ?b) "\"é")
        [] [1] [nil t] (make-bool-vector 3 t) ?a
        '(a) '(a . 1) '((a . 1)) '((a . 1) . 2) '((a . 1) b) '((a . 1) (b . 2) (a . 3))
        '((1 . 2)) '(("a" . 1)) '((nil . 1) (t . 2)) '(a 1) '(a 1 b) '(:a 1 :b 2 :a 3) '(: 1 :: 2 a 3)
        '(a 1 . 2) '(a . (1 "b" 2)) '((a . 1) . t) (list (cons par-jw-uninterned 1) (cons 'un 2))
        (list (cons (make-symbol "q\"\n日") 1)) (list (cons (make-symbol "x\351") 1))
        (list (cons (make-symbol (make-string 1100 ?k)) 1))
        (par-jw-circular) (let ((l (list :a 1))) (setcdr (cdr l) l) l)
        (par-jw-table) (par-jw-table "a" 1) (par-jw-table "a" 1 "b" [2 (:c 3)])
        (par-jw-table 'a 1) (par-jw-table "a" 1 2 3) (par-jw-table "日\"" "x")
        (let ((h (par-jw-table "a" 1 "b" 2 "c" 3))) (remhash "b" h) h)
        (let ((h (par-jw-table "a" 1))) (remhash "a" h) h)
        (lambda (x) x)))

(dolist (value par-jw-values)
  (dolist (place (list #'identity (lambda (v) (vector "first" v 2))
                       (lambda (v) (list (cons 'k v) (cons 'l "日")))
                       (lambda (v) (list :k 1 :l v))
                       (lambda (v) (par-jw-table "k" "é" "l" v "m" 1))))
    (princ (par-jw-try (funcall place value))) (terpri)))

;; Objects around the size where the check for repeated keys changes.
(dolist (n '(1 7 8 15 16 17 18 31 32 33 64 100))
  (dolist (repeat '(nil 0 1))
    (let (alist plist)
      (dotimes (i n)
        (let ((key (intern (format "key%d" (if (and repeat (= i (1- n))) (min repeat (1- n)) i)))))
          (push (cons key i) alist)
          (push key plist) (push (vector i (list :x "y")) plist)))
      (princ (format "%d %S %s\n%s\n" n repeat (par-jw-try (nreverse alist)) (par-jw-try (nreverse plist)))))))

;; Depth: vectors, alists and tables nest 50 deep.
(dolist (wrap (list #'vector (lambda (v) (list (cons 'a v))) (lambda (v) (list :a v))
                    (lambda (v) (par-jw-table "a" v))
                    (lambda (v) (let (l) (dotimes (i 17) (push (cons (intern (format "d%d" i)) i) l))
                                     (list (cons 'z v) (nreverse l))
                                     (cons (cons 'z v) l)))))
  (dolist (depth '(48 49 50 51))
    (dolist (inner '(1 "é" nil))
      (let ((v inner))
        (dotimes (_ depth) (setq v (funcall wrap v)))
        (let ((out (par-jw-try v)))
          (princ (format "depth %d %d %s\n" depth (length out)
                         (if (string-match-p "too deep\\|nesting" out) out (md5 out nil nil 'utf-8)))))))))

;; Other objects for null and false.
(dolist (args (list '(:null-object nil) '(:null-object nil :false-object t) '(:false-object nil)
                    '(:null-object 1) '(:null-object "a") '(:null-object 1.5) '(:false-object :null)
                    (list :null-object (nth 29 par-jw-values)) (list :false-object par-jw-uninterned)
                    '(:null-object [1]) '(:null-object sym :false-object sym)))
  (dolist (value (list [nil t :null :false 1 1.5 "a" sym [1]] (nth 29 par-jw-values)
                       (vector (nth 29 par-jw-values)) (vector par-jw-uninterned 'un)
                       (list (cons 'a (plist-get args :null-object)) (cons 'b nil))))
    (princ (apply #'par-jw-try value args)) (terpri)))

;; Long results, with growth in every state, written under collections.
(let ((gc-cons-threshold 20000))
  (dolist (unit (list "x" "\"" "日" "ab\ncd" "eight888" 1 12345678 -123456789 1.25 [] '(:a "é") (par-jw-table "k" "v")))
    (let* ((v (make-vector 5000 unit)) (text (json-serialize v)))
      (princ (format "%d %s\n" (length text) (md5 text)))
      (with-temp-buffer
        (insert "é") (json-insert v)
        (princ (format "%d %d %s\n" (point) (position-bytes (point)) (md5 (buffer-string) nil nil 'utf-8)))))))

;; Into a unibyte buffer, and with change hooks, markers and narrowing.
(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert "ab") (json-insert ["é" 1])
  (princ (format "%S %d\n" (buffer-string) (point))))
(with-temp-buffer
  (insert "one two")
  (goto-char 4)
  (let ((m (copy-marker 4)) (n (copy-marker 4 t)) log)
    (add-hook 'after-change-functions (lambda (&rest a) (push a log)) nil t)
    (add-hook 'before-change-functions (lambda (&rest a) (push a log)) nil t)
    (json-insert '(:k "日\n"))
    (princ (format "%S %S %S %S %d\n" (buffer-string) (marker-position m)
                   (marker-position n) log (point)))))
