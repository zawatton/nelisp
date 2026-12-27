;;; par-cxelisp1-string-glyph-split.el --- string-glyph-split parity -*- lexical-binding: t; -*-
(require 'subr-x)
(defun cxelisp-glyph-split-call (string)
  (condition-case err (list 'ok (string-glyph-split string))
    (error (list 'error (car err) (cdr err)))))
(dolist (value '("" "abc" "a b" "λé" "é" "👍🏽" "🇺🇸" "👨‍👩‍👧" "a\nb" "각" "1️⃣"
                (unibyte-string 65 66) 17 nil))
  (let ((string (eval value t)))
    (prin1 (list value (cxelisp-glyph-split-call string)))
    (terpri)))
