;;; par-split-leaf.el --- split-string family -*- lexical-binding: t; -*-

(setq print-escape-newlines t print-escape-control-characters t)
;; `[[:space:]]' and `\\s-' read the buffer's syntax table; GNU loads this
;; file with the Lisp table of *scratch* current.
(set-syntax-table (standard-syntax-table))
(defvar par-split--seed 7)
(defun par-split--random (n)
  (setq par-split--seed (% (+ (* par-split--seed 1103515245) 12345) 2147483648))
  (% (/ par-split--seed 65536) n))

(defvar par-split--seps
  (list nil "\n" " " "," ", *" " *, *" " +" " *" "[ \t]+" "[ \f\t\n\r\v]+" "[,;]" "[a-c]+"
        "a" "A" "ab" "\r\n" "\\." "\\.+" "[-.]" "::" "x*" "、" "日" "é" "\\(a\\|b\\)" "^a" "."
        "[^ ]" "[[:space:]]+" " ?" ",\\s-*"))

(defvar par-split--trims
  (list nil "[ \t]+" " " " *" "a+" "[a-z0-9]+" "ab" "、" "\\(a\\|b\\)" "[, ]*"))

(defvar par-split--strings
  (list "" " " "  " "a" "A" "ab" "abc" " a b " "a,b,c" "a, b,  c" ",a,," "a\nb\n" "\n\n" "a\r\nb"
        "foo.bar..baz" "a::b:c" "  lead" "trail  " "\ta\t b\f\v\r" "xxaxbxx" "aaaa" "AbaB"
        "日本語の 文字、と 日本" "é É e" "K k" "K k" "a b c d e f g h i j k l m n o p q r s t u"
        (string-to-multibyte "abc def") (unibyte-string 97 200 32 98) (unibyte-string 200 201)
        "  日  " "、、a、、"))

(defun par-split--show (tag form-result)
  (princ (format "%s %S\n" tag form-result)))

(defun par-split--one (id s sep omit trim)
  (set-match-data (list 990 991))
  (condition-case err
      (let ((r (split-string s sep omit trim)))
        (par-split--show id (list r (match-data t) (eq (car r) s)
                                  (mapcar #'multibyte-string-p r))))
    (error (par-split--show id (list 'error (car err))))))

(let ((i 0))
  (dolist (s par-split--strings)
    (dolist (sep par-split--seps)
      (setq i (1+ i))
      (par-split--one i s sep nil nil)
      (par-split--one i s sep t nil)
      (par-split--one i s sep (= 0 (% i 2)) (nth (% i 10) par-split--trims)))))

(let ((pieces ["a" "b" "c" "A" " " " " "\t" "\n" "," "." "-" ":" "x" "日" "、" "é" "0" "\r"]))
  (dotimes (i 5000)
    (let ((s ""))
      (dotimes (_ (par-split--random 14))
        (setq s (concat s (aref pieces (par-split--random (length pieces))))))
      (let* ((sep (nth (par-split--random (length par-split--seps)) par-split--seps))
             (omit (= 0 (par-split--random 2)))
             (trim (and (= 0 (par-split--random 3))
                        (nth (par-split--random (length par-split--trims)) par-split--trims)))
             (case-fold-search (= 0 (par-split--random 2))))
        (par-split--one (+ 100000 i) s sep omit trim)))))

(dolist (s par-split--strings)
  (par-split--show 'lines (list (string-lines s) (string-lines s t) (string-lines s nil t)
                                (string-split s) (eq (car (string-lines s)) s))))
(dolist (l (list nil '("") '("a") '("a" "b" "") par-split--strings '("日" "a") '("a" 1) '(?a ?b)))
  (dolist (sep (list nil "" " " "、" "--"))
    (par-split--show 'join
                     (condition-case err
                         (let ((r (mapconcat #'identity l sep))) (list r (multibyte-string-p r)))
                       (error (list 'error (car err)))))))
(dolist (args (list '(1) '("a" 1) '(nil " ") '("a b" "[") '("a" "" t)))
  (par-split--show 'err (condition-case err (apply #'split-string args)
                          (error (list 'error (car err))))))
(let ((s (propertize "ab cd" 'face 'bold)))
  (par-split--show 'props (list (split-string s) (split-string s "c") (string-lines s))))

;; Collections during and between large splits.
(let ((text (mapconcat (lambda (i) (format "row %d value" i)) (number-sequence 1 20000) "\n"))
      (keep nil))
  (dotimes (_ 8)
    (push (split-string text "\n") keep)
    (garbage-collect))
  (par-split--show 'gc (mapcar (lambda (l) (list (length l) (car l) (car (last l))
                                                 (equal (mapconcat #'identity l "\n") text)))
                               keep)))

;; Case folding: ASCII, non-ASCII subjects, custom case tables.
(dolist (fold '(t nil))
  (let ((case-fold-search fold))
    (par-split--show
     'fold (list (split-string "aXbxc" "x") (split-string "aKb" "k") (split-string "aKb\u3042" "k")
                 (split-string "K\u212Ak" "k") (split-string "\u017Fs" "s") (split-string "K\u3042k" "k")
                 (split-string "aXb\u3042x" "x") (split-string "\u3042Kb" "k") (split-string "aXbxcé" "x")
                 (split-string "éaÉb" "é") (split-string "aBCd" "bc") (split-string "xxAxx" nil nil "x+")
                 (split-string "Ab" "[a]") (split-string "  two  words ") (split-string "a,b,,c" "," t)
                 (split-string "あ、い、う" "、") (split-string "aXXb" "x" t "X")))))
(with-temp-buffer
  (let ((ct (copy-case-table (standard-case-table))) (case-fold-search t))
    (set-case-syntax-pair ?Q ?z ct)
    (set-case-syntax-pair ?, ?\; ct)
    (set-case-table ct)
    (dotimes (_ 2)
      (par-split--show
       'custom (list (split-string "aQbzcqd" "z") (split-string "aQbzcqd" "q") (split-string "zaQ" nil nil "z")
                     (split-string "a;b,c" ",") (split-string "a;b,c" ";" t) (split-string ";a;" nil nil ",+")
                     (split-string "a;;b" "[,]+") (split-string "a b\nc") (split-string "aXbxc" "x"))))
    (let ((case-fold-search nil))
      (par-split--show 'custom-exact (list (split-string "a;b,c" ",") (split-string "aQbzc" "z"))))))
(par-split--show 'after-custom (list (split-string "a;b,c" ",") (split-string "aQbzc" "z")))

;; Separators and TRIM which a Lisp local holds as a view of the string.
(defun par-split--local (id sep trim)
  (set-match-data (list 990 991))
  (let ((s "a,b;1c2 ,d"))
    (condition-case err
        (par-split--show id (list (split-string s sep) (split-string s sep t trim)
                                  (mapconcat #'identity '("x" "y" "z") sep)
                                  (string-search sep s) (match-data t) sep trim))
      (error (par-split--show id (list 'error (car err)))))))
(let ((sep (char-to-string ?,)) (trim (char-to-string ?\s)))
  (par-split--local 'view-char sep trim)
  (garbage-collect)
  (par-split--local 'view-char-after-gc sep trim))
(let ((sep (number-to-string 1)) (trim (number-to-string 2)))
  (par-split--local 'view-number sep trim))
(let ((sep (symbol-name 'b)) (trim (symbol-name 'd)))
  (par-split--local 'view-symbol sep trim))
(let ((sep (symbol-name (intern (char-to-string ?\;)))) (trim nil))
  (par-split--local 'view-interned sep trim))
(let ((sep (char-to-string ?あ)) (trim (char-to-string ?a)))
  (par-split--local 'view-multibyte sep trim))

;; `mapconcat' with `identity'.
(defun par-split--join ()
  (list (mapconcat 'identity '("a" "b") "-") (mapconcat #'identity ["a" "b"] "-")
        (mapconcat (symbol-function 'identity) '("a" "b") "-") (mapconcat #'identity [] "-")
        (mapconcat #'identity "" "-") (mapconcat #'identity '("a" nil "c") "-")
        (mapconcat #'identity ["a" [98] (99)] ", ")
        (mapconcat #'identity (list (unibyte-string 200) "é" "x") "")
        (mapconcat #'identity (list "é" "x") (unibyte-string 200))
        (mapconcat #'identity (list (unibyte-string 97 200) "b") "::")
        (mapconcat #'identity (list "abc" "日本語" "d") "、")
        (mapconcat #'identity (list "abc" "def") "0123456789abcdef")
        (mapconcat #'identity '("only") 5)
        (condition-case e (mapconcat #'identity '("a" . "b") "-") (error (car e)))
        (condition-case e (mapconcat #'identity '("a" "b") 5) (error (car e)))
        (mapconcat #'identity '("a" "b") nil)))
(par-split--show 'join (par-split--join))
(advice-add 'identity :override (lambda (_x) "Z"))
(par-split--show 'join-advised
                 (list (mapconcat 'identity '("a" "b") "-") (mapconcat #'identity ["a" "b"] "-")
                       (mapconcat (symbol-function 'identity) '("a" "b") "-")))
(advice-remove 'identity (lambda (_x) "Z"))
