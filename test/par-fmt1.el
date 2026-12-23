;;; par-fmt1.el --- Format and printing parity with GNU 31.1 -*- lexical-binding: t; -*-

(defun par-fmt1-line (name thunk)
  (princ name)
  (princ " ")
  (let ((result (let ((text-quoting-style 'curve))
                  (condition-case condition
                      (funcall thunk)
                    (error (list (car condition) (error-message-string condition)))))))
    (prin1 (if (stringp result)
               (list (substring-no-properties result) (multibyte-string-p result) (string-bytes result)
                     (let (properties)
                       (dotimes (i (length result))
                         (push (text-properties-at i result) properties))
                       (nreverse properties)))
             result)))
  (terpri))

(par-fmt1-line 'fields (lambda () (format "%-10s|%5d" "abc" 42)))
(par-fmt1-line 'decimal (lambda () (format "%+09d" -12345)))
(par-fmt1-line 'precision (lambda () (format "%-9.5d" -12)))
(par-fmt1-line 'hex (lambda () (format "%#08x" 171)))
(par-fmt1-line 'negative-hex (lambda () (format "%x" -171)))
(par-fmt1-line 'octal (lambda () (format "%.4o" 63)))
(par-fmt1-line 'string-precision (lambda () (format "%6.2s" "abc")))
(par-fmt1-line 'symbol-precision (lambda () (format "%6.2s" (make-symbol "漢字"))))
(par-fmt1-line 'number-precision (lambda () (format "%6.2s" -42)))
(par-fmt1-line 'number-read-syntax (lambda () (format "%6.2S" -42)))
(par-fmt1-line 'list-read-syntax (lambda () (format "%S" '(a 1))))
(par-fmt1-line 'character (lambda () (format "%3c" ?A)))
(par-fmt1-line 'zero-value (lambda () (format "%4.0d" 0)))
(par-fmt1-line 'zero-and-precision (lambda () (format "%04.2d" 1)))
(par-fmt1-line 'percent (lambda () (format "%% %s" "x")))
(par-fmt1-line 'percent-invalid (lambda () (format "%-3%")))
(par-fmt1-line 'field-number (lambda () (format "%2$s:%1$d" 7 "x")))
(par-fmt1-line 'float (lambda () (format "%5.2f" 1.25)))
(par-fmt1-line 'float-left (lambda () (format "%-7.2f" -1.25)))
(par-fmt1-line 'float-negative-zero (lambda () (format "%7.2f" -0.0)))
(par-fmt1-line 'float-plus (lambda () (format "%+7.2f" 1.25)))
(par-fmt1-line 'float-zero-pad (lambda () (format "%07.2f" 1.25)))
(par-fmt1-line 'float-fixnum (lambda () (format "%5.2f" 2)))
(par-fmt1-line 'float-type (lambda () (format "%5.2f" "1.25")))
(par-fmt1-line 'float-large-precision (lambda () (length (format "%5.300f" 1e308))))
(par-fmt1-line 'float-unused-aggregate
               (lambda () (format "%5.2f" 1.25 '("漢"))))
(par-fmt1-line 'float-mixed
               (lambda () (format "x%5.2f|%d" 1.25 2)))
(par-fmt1-line 'float-template-props
               (lambda () (format (propertize "%5.2f" 'face 'bold) 1.25)))
(par-fmt1-line 'short (lambda () (format "%3")))
(par-fmt1-line 'missing (lambda () (format "%d %s" 1)))
(par-fmt1-line 'specifier (lambda () (format "%q" 1)))
(par-fmt1-line 'type (lambda () (format "%d" 'x)))
(par-fmt1-line 'character-type (lambda () (format "%c" "a")))
(par-fmt1-line 'character-range (lambda () (format "%c" -1)))
(par-fmt1-line 'template-type (lambda () (format ['x] 1)))
(par-fmt1-line 'large-width (lambda () (length (format "%300d" 1))))
(par-fmt1-line 'template-props
               (lambda () (format (propertize "x%5s" 'face 'bold) "abc")))
(par-fmt1-line 'template-props-unpadded
               (lambda () (format (propertize "x%s" 'face 'bold) "abc")))
(par-fmt1-line 'arg-props
               (lambda () (format "x%-5s" (propertize "abc" 'face 'bold))))
(par-fmt1-line 'column-width (lambda () (format "%5.3s" "漢字")))
(par-fmt1-line 'multibyte-character (lambda () (format "%2c" ?漢)))
(par-fmt1-line 'multibyte-template (lambda () (format "漢%5s" "abc")))
(par-fmt1-line 'multibyte-extra (lambda () (format "%5s" "abc" "漢")))
(par-fmt1-line 'control-character
               (lambda () (let ((tab-width 4)) (format "%5s" "\t"))))
(par-fmt1-line 'raw-byte
               (lambda ()
                 (let ((text (format "%5s" (unibyte-string 255))))
                   (list (string-to-list text) (multibyte-string-p text)))))
(par-fmt1-line 'fixnum-limits
               (lambda () (mapcar #'number-to-string
                                  (list most-negative-fixnum most-positive-fixnum))))
(par-fmt1-line 'number-fresh-string
               (lambda ()
                 (let ((a (number-to-string 42)) (b (number-to-string 42)))
                   (aset a 0 ?3)
                   (list a b))))
(par-fmt1-line 'number-type (lambda () (number-to-string "42")))
(par-fmt1-line 'bignum (lambda () (number-to-string (expt 2 100))))
(par-fmt1-line 'float-variable
               (lambda () (let ((float-output-format "%.3f")) (number-to-string 1.25))))
(par-fmt1-line 'printer-overrides (lambda () (prin1-to-string '(1 2) nil t)))
(par-fmt1-line 'printer-unescaped (lambda () (prin1-to-string "a\"b" t)))
(par-fmt1-line 'print-length (lambda () (let ((print-length 1)) (prin1-to-string '(1 2)))))
(par-fmt1-line 'print-level (lambda () (let ((print-level 1)) (prin1-to-string '(a (b))))))
(par-fmt1-line 'string-escape
               (lambda () (let ((print-escape-newlines t)) (prin1-to-string "a\nb"))))
(par-fmt1-line 'circle
               (lambda () (let ((print-circle t) (x (list 'a)))
                            (setcdr x x)
                            (prin1-to-string x))))
(par-fmt1-line 'state
               (lambda ()
                 (with-temp-buffer
                   (insert "abc")
                   (goto-char 2)
                   (string-match "b" "abc")
                   (let ((before (match-data t)))
                     (format "%-10s|%5d" "abc" 42)
                     (list (point) (equal before (match-data t)))))))
(par-fmt1-line 'buffer-local-width
               (lambda ()
                 (list (with-temp-buffer
                         (setq-local tab-width 2)
                         (format "%5s" "\t"))
                       (with-temp-buffer
                         (setq-local tab-width 4)
                         (format "%5s" "\t")))))
(defun par-fmt1-advice (original &rest args)
  (concat "[" (apply original args) "]"))

(par-fmt1-line 'public-advice
               (lambda ()
                 (let ((step (byte-compile '(lambda (x) (format "%05d" x)))))
                   (unwind-protect
                       (progn
                         (advice-add 'format :around #'par-fmt1-advice)
                         (funcall step 12))
                     (advice-remove 'format #'par-fmt1-advice)))))

(par-fmt1-line 'public-redefinition
               (lambda ()
                 (let ((step (byte-compile '(lambda (x) (format "%05d" x))))
                       (original (symbol-function 'format)))
                   (unwind-protect
                       (progn
                         (fset 'format (lambda (_template &rest _args) "redefined"))
                         (funcall step 12))
                     (fset 'format original)))))

(par-fmt1-line 'number-advice
               (lambda ()
                 (let ((step (byte-compile '(lambda (x) (number-to-string x)))))
                   (unwind-protect
                       (progn
                         (advice-add 'number-to-string :around #'par-fmt1-advice)
                         (funcall step 12))
                     (advice-remove 'number-to-string #'par-fmt1-advice)))))

(par-fmt1-line 'number-redefinition
               (lambda ()
                 (let ((step (byte-compile '(lambda (x) (number-to-string x))))
                       (original (symbol-function 'number-to-string)))
                   (unwind-protect
                       (progn
                         (fset 'number-to-string (lambda (_x) "redefined"))
                         (funcall step 12))
                     (fset 'number-to-string original)))))
