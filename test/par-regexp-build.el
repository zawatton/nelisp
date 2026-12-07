;;; par-regexp-build.el --- GNU regexp construction parity -*- lexical-binding: t; -*-

(require 'rx)
(require 'regexp-opt)

(dolist (form '((or "foo" "b10" "baz" (+ digit))
                (or "foo" "bar" "baz" "quux" "frob")
                (seq word-start (or "f.o" "b[r]") word-end)
                (seq symbol-start (+ (any "a-c-]" "_")) symbol-end)
                (or "" (group "ŋ") (regexp "[[:digit:]]"))
                (or)))
  (dolist (no-group '(nil t))
    (prin1 (list 'rx form no-group (rx-to-string form no-group)))
    (terpri)))

(dolist (strings '(nil ("") ("a0" "foo" "bar" "baz" "quux" "frob")
                        ("opts" "opts" "option" "optional" "opt")
                        ("a" "d" "ad" "bcd")
                        ("-" "]" "^" "[" "\\" "+" "ǵ" "Ø" "a+b")))
  (dolist (paren '(nil t "\\(?2:" words symbols))
    (prin1 (list 'regexp-opt strings paren (regexp-opt strings paren)))
    (terpri)))
