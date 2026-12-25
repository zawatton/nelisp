;;; par-with-eval-after-load-lexical.el --- with-eval-after-load keeps lexical captures -*- lexical-binding: t; -*-
;; GNU subr.el expands `with-eval-after-load' to (eval-after-load FILE (lambda () BODY)), so the body
;; closes over the lexical variables around it.  evil-collection-init relies on this (it binds `m' per
;; mode and registers one after-load body per feature).  A quoted-form expansion loses `m' and signals
;; (void-variable m) when the feature loads.  GNU 31.1 is the spec; expected output in the .gnu file.
(defvar weal-log nil)
(defun weal-init (modes)
  (dolist (mode modes)
    (let ((m mode) (reqs (list mode)))
      (when (listp mode) (setq m (car mode) reqs (cdr mode)))
      (dolist (req reqs)
        (with-eval-after-load req
          (push (list 'loaded req 'm m) weal-log))))))
(weal-init '(weal-feat-a (weal-mode-b weal-feat-b) weal-feat-c))
(defvar weal-dir (make-temp-file "weal" t))
(with-temp-file (expand-file-name "weal-feat-c.el" weal-dir) (insert "(provide 'weal-feat-c)\n"))
(add-to-list 'load-path weal-dir)
(defun weal-row (name form)
  (princ (format "%-22s %S\n" name (condition-case e (funcall form) (error (list 'ERR e))))))
(weal-row "provide a" (lambda () (provide 'weal-feat-a) (prog1 (reverse weal-log) (setq weal-log nil))))
(weal-row "provide b" (lambda () (provide 'weal-feat-b) (prog1 (reverse weal-log) (setq weal-log nil))))
(weal-row "require c (file)" (lambda () (require 'weal-feat-c) (prog1 (reverse weal-log) (setq weal-log nil))))
(weal-row "already loaded" (lambda () (let ((m2 'now)) (with-eval-after-load 'weal-feat-a (push (list 'immediate m2) weal-log))) (prog1 (reverse weal-log) (setq weal-log nil))))
(weal-row "counter closure"
          (lambda () (let ((n 0)) (dotimes (_ 3) (with-eval-after-load 'weal-feat-a (setq n (1+ n)))) n)))
(weal-row "expansion is a lambda"
          (lambda () (let ((x (macroexpand '(with-eval-after-load 'f body)))) (list (car x) (car-safe (nth 2 x))))))
(delete-directory weal-dir t)
