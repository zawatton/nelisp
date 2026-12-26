;;; par-string-replace-args.el --- string-replace argument and result shapes -*- lexical-binding: t; -*-

(setq print-escape-newlines t text-quoting-style 'curve)

(defvar par-sr-values
  (list "" "a" "." "aa" "é" "日本" "abcabc" "xxaaaxx" "日本語日本" (propertize "a" 'p 1)
        (concat "x" (propertize "a.a" 'q 2) "y") (unibyte-string 200) (unibyte-string 97 200 97)
        nil 'a ?a 7 [?a] '(?a)))

(dolist (from par-sr-values)
  (dolist (to (list "" "-" "é" (propertize "<>" 'r 3) nil 'sym ?c '(?x)))
    (dolist (in par-sr-values)
      (prin1 (list from to in
                   (condition-case err
                       (progn
                         (string-match "b" "abc")
                         (let ((r (string-replace from to in)))
                           (list r (and (stringp r) (multibyte-string-p r)) (eq r in) (match-data))))
                     (error (list (car err) (cdr err))))))
      (terpri))))
