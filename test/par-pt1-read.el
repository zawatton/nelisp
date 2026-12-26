;;; -*- lexical-binding: t; -*-
;; Parity rows for `read', `read-from-string' and read errors.  GNU 31.1 output in .gnu.
(defmacro row (name form)
  `(progn (princ ,name) (princ " ")
          (prin1 (condition-case e ,form (error (list 'ERR (car e) (cdr e)))))
          (terpri)))
(defun pt1-read (s)
  (prin1 s) (princ " ")
  (prin1 (condition-case e
             (let* ((r (read-from-string s)) (v (car r)))
               (list v (cdr r) (cond ((stringp v) (list 'str (multibyte-string-p v) (length v))) (t (type-of v)))))
           (error (list 'ERR (car e) (cdr e)))))
  (terpri))
(dolist (s '("" " " "()" "(" ")" "(a" "(a . b)" "(a . )" "( . b)" "(a . b c)" "(. a)" "[" "[1" "]" "\"abc" "?" "?a" "?ab" "?\\C-a" "?\\M-a" "?\\^?" "?\\S-a"
             "?\\H-a" "?\\s-a" "?\\A-a" "?\\x41" "?\\101" "?\\u00e9" "?\\U0001F600" "?\\N{GREEK SMALL LETTER ALPHA}" "?\\N{U+3B1}" "?\\ " "?\\n" "?(" "?)"
             "?\\C-\\M-x" "?é" "?\\é" "\"\\x41\\101\\n\\t\\e\\d\"" "\"\\xe9\"" "\"\\351\"" "\"é\"" "\"\\u00e9\"" "\"a\\ b\"" "\"a\\
b\"" "\"\\C-a\\^b\"" "\"\\M-a\"" "\"\\s\"" "\"\\N{U+41}\"" "\"\\u12\"" "?\\u12" "?\\x" "\"\\xg\"" "\"\\x4000000\""
             "1" "-1" "+1" "1." "1.0" ".5" "-.5" "1e3" "1E-3" "1.e3" "1e" "e1" "+" "-" "." "1+" "1-" "0x1F" "#x1F" "#o17" "#b101" "#X-a" "#24r1N" "#36rzz" "#1r0"
             "#37r1" "#x" "#xg" "1.0e+INF" "-1.0e+INF" "0.0e+NaN" "1e+NaN" "-0.0" "123456789012345678901234567890" "-1234567890123456789012345678901234"
             "00012" "1_000" "1.2.3" "#'foo" "#'" "'" "'a" "`a" ",a" ",@a" "'(a . b)" "`(a ,b ,@c)" "#[0 \"\\300\\207\" [1] 1]" "#s(foo 1 2)" "#s(hash-table data (a 1 b 2))"
             "#s(hash-table test equal size 3 data (\"a\" 1))" "#s()" "#s(1)" "#^[]" "#&8\"\\1\"" "#&9\"\\1\"" "#(\"ab\" 0 1 (face bold))" "#(\"ab\" 0 3 nil)" "#(\"ab\")" "#(1)"
             "#1=(a . #1#)" "#1=[#1#]" "(#1=a #1#)" "#2#" "#1=#1#" "#:foo" "#:" "##" "#_x" "#_" "#!x\n1" "#@3 ab 1" "#$" "#%" "#z" "#<buffer x>" "#" ";c\n2" ";only" "  \n\t a b"
             "a\\ b" "\\," "|a b|" "foo?" "a'b" "a,b" "a`b" "a;b" "a(b" "a\"b\"" "a#b" "?a?b" "'?a" "[?a ?b]" "(a.b)" "(a .b)" "(a. b)" "1.5e400" "-1e400" "é日本" "\f1" "\r\n2"
             "\u3000x" "(quote . 1)" "(a b . (c))" "(a . (b . (c)))" "(function . x)" "(\\` x)" "(, x)" "[a . b]" "#[1 2]" "?\\M-\\C-x"
             "?\\C-ű" "\"\\C-ű\"" "?\\^@" "\"\\^@\"" "#x1.5" "1.0#" "#'a b" "a)" "(a))" "nil" "t" ":k" "#:a:b"))
  (pt1-read s))
(row 'start-end (list (read-from-string "abc def" 3) (read-from-string "abc def" 0 2) (read-from-string "abc def" -3) (read-from-string "(1 2)xx" nil -2)))
(row 'start-bad (read-from-string "abc" 4))
(row 'start-bad2 (read-from-string "abc" 2 1))
(row 'start-nonint (read-from-string "abc" "a"))
(row 'nonstr (read-from-string 'abc))
(row 'read-str (read "(1 2)"))
(row 'read-buf (with-temp-buffer (insert "  foo (bar) 12 ") (goto-char 1) (list (read (current-buffer)) (point) (read (current-buffer)) (point) (read (current-buffer)) (condition-case e (read (current-buffer)) (error (car e))) (point))))
(row 'read-narrow (with-temp-buffer (insert "abc def ghi") (narrow-to-region 5 8) (goto-char (point-min)) (list (read (current-buffer)) (condition-case e (read (current-buffer)) (error e)) (point))))
(row 'read-marker (with-temp-buffer (insert "x y") (let ((m (copy-marker 2))) (list (read m) (marker-position m) (point)))))
(row 'read-fn (let ((chars (string-to-list "(a b)"))) (read (lambda (&optional c) (if c (push c chars) (pop chars))))))
(row 'read-nil-stream (read-from-string "x"))
(row 'read-bad-stream (read 5))
(row 'read-buf-err (with-temp-buffer (insert "(a\n b") (goto-char 1) (read (current-buffer))))
(row 'read-buf-err2 (with-temp-buffer (insert "  )") (goto-char 1) (read (current-buffer))))
(row 'read-buf-err3 (with-temp-buffer (insert "\"ab") (goto-char 1) (read (current-buffer))))
(row 'read-buf-sym (with-temp-buffer (insert "#z") (goto-char 1) (read (current-buffer))))
(row 'mb-read (with-temp-buffer (insert "日本 語") (goto-char 1) (list (read (current-buffer)) (point) (read (current-buffer)) (point))))
(row 'sym-eq (eq (read "#:a") (read "#:a")))
(row 'uninterned (symbol-name (read "#:abc")))
(row 'circ (let ((x (read "#1=(a . #1#)"))) (eq x (cdr x))))
(row 'error-message (mapcar (lambda (s) (condition-case e (read-from-string s) (error (error-message-string e)))) '("(" ")" "#z" "\"a" "?\\u1")))
(row 'locate (read-positioning-symbols "(a b)"))
(row 'positions (let ((read-circle nil)) (read "#1=a")))
(row 'print-symbols (list '1e 'e1 '1.2.3 '\1 '-1.5 '\+1.0e+INF (intern "1.") (intern "+.5e3") (intern "1e+NaN") '(\, a) '`(a ,b ,@c)))
(row 'dot-in-buffer (with-temp-buffer (insert "\n  [a . b]") (goto-char 1) (condition-case e (read (current-buffer)) (error e))))
