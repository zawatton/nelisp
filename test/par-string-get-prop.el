;;; -*- lexical-binding: t; -*-
;; `get-text-property' of strings: every position, the ends, and what makes the
;; native entry hand the call to the Lisp definition.
(put 'par-sgp-cat 'face 'italic)
(defun par-sgp (name s pos prop)
  (prin1 (list name pos prop (condition-case err (get-text-property pos prop s)
                               (error (car err)))))
  (terpri))
(dolist (case (list (list "plain" "abcdef") (list "multi" "日本語abc")
                    (list "props" (concat "ab" (propertize "日本" 'face 'bold 'k 1) "ef"))
                    (list "cat" (propertize "abc" 'category 'par-sgp-cat))
                    (list "empty" "")))
  (dolist (pos (list -1 0 1 2 3 4 (length (cadr case)) (1+ (length (cadr case)))))
    (dolist (prop '(face k category))
      (par-sgp (car case) (cadr case) pos prop))))
(let ((default-text-properties '(face underline)))
  (par-sgp "default" (propertize "ab" 'k 2) 0 'face))
(let ((char-property-alias-alist '((face k))))
  (par-sgp "alias" (propertize "ab" 'k 2) 0 'face))
