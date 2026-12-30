;;; par-regexp-context-literals.el --- literal ^, $, * and raw ranges  -*- lexical-binding: t; coding: utf-8 -*-
(defun par-rcl-p (x) (princ (format "%S\n" x)))
(defun par-rcl-m (r s) (par-rcl-p (list r s (condition-case e (and (string-match r s) (match-data)) (error e)))))
(dolist (x '(("\\`*a" "*a") ("\\`*" "*") ("^*a" "*a") ("\\(*a\\)" "*a") ("\\|*a" "*a") ("\\(?:*a\\)" "*a") ("\\b*a" "*a") ("\\<*a" "a") ("\\=*a" "*a") ("\\'*" "*") ("\\B*a" "a") ("\\>*a" "*a") ("\\_<*a" "*a") ("\\_>*a" "*a") ("$*a" "*a") ("$$" "ab") ("$$" "a$") ("\\($$\\)" "a$") ("\\(^^\\)" "^b") ("^^" "^b") ("^^*" "^^b") ("a**" "aa") ("a+*?" "aa") ("\\`+a" "+a") ("\\`?a" "?a") ("\\`\\{2\\}" "ab") ("a\\{2\\}\\{3\\}" "aaaaaaa") ("\\(\\)*a" "a") ("$a" "$a") ("a^" "a^") ("a\\|^b" "b") ("x$\\|a" "x$") ("x$\\)" "x$") ("[]a]" "]") ("[^]a]" "]") ("*?a" "*a") ("*??a" "*a") ("^*?a" "*a") ("\\`*?a" "*a"))) (apply #'par-rcl-m x))
(dolist (r '("[f-\323]" "[å-\323]" "[\200-\377]" "[a-\u0100]" "[å-ü]" "[\u0100-\377]" "[^f-\323]"))
 (dolist (s '("f" "é" "Ó" "\u0100" "\323" "\324" "\200" "a" "ü" "\u3042")) (par-rcl-m r s)))
(dolist (x '(("[]]" "]") ("[]-a]" "^") ("[]" "]") ("[^]-a]" "b") ("[]-" "]") ("[b-a]" "b")
             ("[a]-]" "a-]") ("\\(a^\\|^b\\)$" "a^") ("\\(?3:^b\\)" "b") ("a\\(^b\\)" "ab")
             ("a$b" "a$b") ("$\\'" "a") ("$\\)" "a") ("$\\|b" "a") ("$\\(a\\)" "$a") ("$\\" "a")
             ("a\\|$*" "a") ("$+" "$$") ("x$\\{2\\}" "x$$") ("^\\{2\\}" "{2}") ("\\`\\{2\\}" "{2}")))
  (apply #'par-rcl-m x))
(let ((case-fold-search t))
  (dolist (s '("F" "\323" "z" "\u0131" "K" "\u212a")) (par-rcl-m "[f-\323]" s)))
(with-temp-buffer
  (insert "a^b $x\n^y$\n")
  (dolist (r '("a^" " $x" "^^y" "$$" "[f-\323]"))
    (goto-char 1)
    (par-rcl-p (list r (re-search-forward r nil t)))))

;;; par-regexp-context-literals.el ends here
