;;; par-plist-put-append.el --- plist insertion preserves the cons spine -*- lexical-binding: t; -*-

(let* ((plist (list :command nil :modes '(lisp-mode) :parser 'ignore))
       (last (nthcdr 5 plist))
       (result (plist-put plist :enabled t)))
  (prin1 (list 'append (eq result plist) (eq last (nthcdr 5 result))
               (cdr last) result))
  (terpri)
  (prin1 (list 'replace (eq (plist-put plist :modes '(emacs-lisp-mode)) plist)
               (cdr last) plist))
  (terpri))

(let* ((plist (list "Command" nil))
       (result (plist-put plist "command" 'ignore #'string-equal-ignore-case)))
  (prin1 (list 'predicate (eq plist result) result))
  (terpri))

(let ((plist (cons :command (cons nil 'dotted))))
  (prin1 (list 'dotted-hit (eq (plist-put plist :command "tool") plist) plist))
  (terpri)
  (prin1 (list 'dotted-miss
               (condition-case problem (plist-put plist :enabled t)
                 (error problem))
               plist))
  (terpri))

(prin1 (list 'empty (plist-put nil :enabled t)
             'odd (condition-case problem (plist-put (list :command) :enabled t)
                    (error problem))))
(terpri)
