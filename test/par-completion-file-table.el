;;; -*- lexical-binding: t; -*-
;; GNU's composed filename tables must keep dollar quoting and predicates
;; when their Lisp providers are compiled by the general native backend.
(let* ((directory (make-temp-file "par-completion-file-table" t))
       (default-directory (file-name-as-directory directory)))
  (unwind-protect
      (progn
        (dolist (name '("alpha.el" "cash$money.el" "日本.el"))
          (write-region "" nil name nil 'silent))
        (make-directory "child")
        (prin1 (sort (all-completions "" #'read-file-name-internal) #'string<))
        (terpri)
        (prin1 (list (try-completion "cash" #'read-file-name-internal)
                     (test-completion "cash$$money.el" #'read-file-name-internal)))
        (terpri)
        (let ((calls nil))
          (prin1 (sort (all-completions
                        "" #'read-file-name-internal
                        (lambda (name)
                          (push (stringp name) calls)
                          (string-suffix-p ".el" name))) #'string<))
          (terpri)
          (prin1 (and calls (not (memq nil calls))))
          (terpri)))
    (delete-directory directory t)))

(let ((input (propertize "a$b" 'face 'bold)))
  (string-match "x" "x")
  (let* ((before (match-data)) (result (minibuffer--double-dollars input)))
    (prin1 (list result (equal before (match-data)) (eq input result)))
    (terpri)))

(let ((original (symbol-function 'replace-regexp-in-string)))
  (unwind-protect
      (progn
        (fset 'replace-regexp-in-string (lambda (&rest _) "replacement"))
        (prin1 (minibuffer--double-dollars "plain"))
        (terpri))
    (fset 'replace-regexp-in-string original)))
