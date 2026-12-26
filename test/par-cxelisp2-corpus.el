;;; par-cxelisp2-corpus.el --- seeded reader syntax corpus -*- lexical-binding: t; -*-

(defun par-cxelisp2-next (state limit)
  (let ((next (% (* (car state) 48271) 2147483647)))
    (setcar state next)
    (% next limit)))

(let* ((state (list 246813579))
       (corpus
        '("0" "-0" "#b101101" "#o755" "#xdeadbeef" "#36rZz" "123456789012345678901234567890"
          "1.25" "-0.0" "1e+308" "1e-308" "1.0e+INF" "-1.0e+INF" "0.0e+NaN"
          "[1 2 3]" "(a . b)" "(a b . c)" "nil" "t" "#\\a" "#\\u03bb"
          "?a" "?\\C-a" "?\\M-a" "?\\S-a" "?\\H-a" "?\\A-a" "?\\s-a"
          "?\\C-\\M-a" "?\\M-\\C-a" "?\\C-?" "?\\M- "
          "\"plain\"" "\"escaped\\nline\"" "\"quote: \\\" slash: \\\\\"" "\"λ日本語🙂\""
          "|symbol with spaces|" "|nil|" "|UPPER-case|" "foo\\ bar" "foo\\\\bar"
          "#1=(a . #1#)" "[#1=(x) #1#]" "#1=[a #1#]" "#1=#1#"
          "#s(par-node 7 a b)" "#s(record-type 1 \"x\")" "#&8\"\\377\\000\\377\""
          "#[0 0 nil nil nil]" "#s(hash-table size 65 test equal data (\"a\" 1))"
          "#(\"text\" 0 4 (face bold))" "; line comment\n(1 2)"
          "#| block comment |# 42" "#;ignored kept" "#;#;a b" "#\\NUL"
          "" "(" "(a .)" "#1#" "#2=(x . #1#)" "#q" "#<" "\"unterminated"
          "#\\C-" "#x" "#b102" "#999r0" "[1 2" "foo\\"))
       (corpus
        (append corpus
                (let ((table (make-char-table 'syntax-table))
                      (bits (make-bool-vector 8 t))
                      (hash (make-hash-table :test 'equal)))
                  (puthash "k" [1 2] hash)
                  (list (prin1-to-string table)
                        (prin1-to-string bits)
                        (prin1-to-string hash)
                        (prin1-to-string (record 'par-record 17 "value"))
                        (prin1-to-string (propertize "prop" 'face 'bold))
                        (prin1-to-string (string-as-unibyte "raw\\377"))
                        "#[(x) \"\\bT\\207\" [x] 1]")))))
  (dotimes (i 20000)
    (let* ((text (nth (par-cxelisp2-next state (length corpus)) corpus))
           (result (condition-case err
                       (let* ((read-result (read-from-string text))
                              (value (car read-result))
                              (end (cdr read-result))
                              (printed (prin1-to-string value))
                              (princ-text (with-temp-buffer (princ value (current-buffer))
                                            (buffer-string))))
                         (list 'ok end printed princ-text))
                     (error (list 'error (car err) (cdr err))))))
      (prin1 (list i text result))
      (terpri))))
