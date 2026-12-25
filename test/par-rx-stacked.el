;;; -*- lexical-binding: t -*-
;; Runs of repetition operators, which GNU collapses into one.
(dolist (re '("***x" "****x" "**x" "*x" "a**x" "a***x" "a*+x" "a+*x" "a+?*x" "a??x" "a*??x" "a?+x" "\n*** " "***\n*** " "***************\n*** " "*********b" "\\(*\\)x" "\\(**\\)x" "a\\|**x" "a\\{2\\}*x" "a\\{2\\}\\{2\\}x" "a*\\{2\\}x" "^*x" "^**x" "\\(?:a*\\)*x" "\\(a*\\)*x" "\\(a*\\)+x" "\\(a?\\)*x" "\\(?:a*?\\)*x" "a+++++x" "a*****x" "a**********x" "[ab]***x" ".***x" "a?????x" "\\w***x"))
 (dolist (s '("x" "*x" "**x" "aax" "foo bar" "a\nx " "b" "aaaax"))
  (prin1 (list re s (condition-case e (string-match re s) (error (car e))) (condition-case nil (match-end 0) (error nil)))) (terpri)))
