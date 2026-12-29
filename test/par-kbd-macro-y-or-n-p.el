;;; par-kbd-macro-y-or-n-p.el --- y-or-n-p reads its answer from a macro -*- lexical-binding: t; -*-
(setenv "LC_ALL" "C.UTF-8")
(setenv "TZ" "UTC0")
;; One question per macro: GNU 31.1 --batch does not return from a macro
;; that answers a second one.
(defvar par-ynp-log nil)
(defun par-ynp-ask () (interactive) (push (y-or-n-p "Go? ") par-ynp-log))
(global-set-key (kbd "C-c y") 'par-ynp-ask)
(dolist (keys '("C-c y y" "C-c y n" "C-c y Y" "C-c y N"))
  (setq par-ynp-log nil)
  (let ((result (condition-case err
                    (progn (execute-kbd-macro (kbd keys)) 'done)
                  (error err))))
    (princ (format "%s => %S %S\n" keys result (reverse par-ynp-log)))))
