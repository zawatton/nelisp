;;; par-unbind-mixed.el --- one unbind over bindings and cleanups  -*- lexical-binding: t; -*-
;; One byte-code unbind of several events: special bindings, save-excursion, save-current-buffer,
;; save-restriction and unwind-protect mixed.  A cleanup may read bindings (backtrace, default-value,
;; buffer-local tricks), signal, throw, or bind and unbind by itself.
(defvar pum-a 1) (defvar pum-b 2) (defvar pum-c 3) (defvar pum-log nil)
(defvar-local pum-l 'dflt)
(defun pum-say (tag v) (princ (format "(%s %S)\n" tag v)))
(defun pum-note (x) (push (list x pum-a pum-b pum-c (default-value 'pum-l) pum-l) pum-log))
(defun pum-run (tag form)
  (setq pum-log nil)
  (let* ((f (let ((lexical-binding t)) (byte-compile form)))
         (v (condition-case e (catch 'pum (funcall f 7)) (error (list 'err e)))))
    (pum-say tag (list v (nreverse pum-log) pum-a pum-b pum-c pum-l (default-value 'pum-l) (point) (buffer-name) (point-max)))))
(with-temp-buffer
  (rename-buffer "pum") (insert "abcdefghij") (goto-char 4)
  (pum-run 'lets '(lambda (x) (let ((pum-a x) (pum-b 8)) (save-excursion (let ((pum-c 9)) (goto-char 2) (pum-note 'in))))))
  (pum-run 'protect '(lambda (x) (let ((pum-a x)) (unwind-protect (let ((pum-b 8)) (pum-note 'in)) (pum-note 'out)))))
  (pum-run 'three '(lambda (x) (let ((pum-a x)) (save-excursion (save-restriction (narrow-to-region 2 5) (goto-char 3) (let ((pum-b x) (pum-c x)) (pum-note 'in) (point-max)))))))
  (pum-run 'reader '(lambda (x) (let ((pum-a x) (pum-b x)) (unwind-protect (setq pum-c 30) (progn (pum-note 'out) (set-default 'pum-l 'new) (mapbacktrace #'ignore) (default-toplevel-value 'pum-a))))))
  (setq pum-b 2 pum-c 3) (set-default 'pum-l 'dflt)
  (pum-run 'nested '(lambda (x) (let ((pum-a x)) (unwind-protect (let ((pum-b x)) (unwind-protect (pum-note 'in) (default-toplevel-value 'pum-a) (pum-note 'o1))) (let ((pum-a 70) (pum-c 71)) (save-excursion (goto-char 1) (pum-note 'o2)))))))
  (pum-run 'signal '(lambda (x) (let ((pum-a x) (pum-b x)) (save-excursion (goto-char 1) (unwind-protect (pum-note 'in) (pum-note 'out) (error "boom"))))))
  (pum-run 'throw '(lambda (x) (let ((pum-a x) (pum-b x)) (save-excursion (goto-char 1) (unwind-protect (pum-note 'in) (throw 'pum 'thrown))))))
  (pum-run 'local '(lambda (x) (let ((pum-a x) (pum-l 'bound)) (save-excursion (unwind-protect (progn (setq-local pum-l 'loc) (pum-note 'in)) (pum-note 'out))))))
  (kill-local-variable 'pum-l)
  (pum-run 'buffer '(lambda (x) (let ((pum-a x)) (with-temp-buffer (insert "zz") (let ((pum-b x)) (save-current-buffer (set-buffer "pum") (pum-note 'in)) (buffer-size))))))
  (pum-run 'killed '(lambda (x) (let ((b (generate-new-buffer "pum-k")) (pum-a x)) (save-excursion (set-buffer b) (let ((pum-b x) (pum-c x)) (kill-buffer b) (pum-note 'in))))))
  (pum-run 'loop '(lambda (x) (let ((n 0)) (dotimes (i 60) (let ((pum-a i) (pum-b x)) (save-excursion (goto-char 1) (let ((pum-c i)) (setq n (+ n pum-a pum-c)))))) n))))
