;;; nelisp-load-macroexpand.el --- GNU load macroexpansion loop -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Adapt GNU Emacs 31.1 eval.c:1283-1354 and :2494-2503. Keep this Lisp
;; implementation in the boot provider, compiled through its existing selector.
(defvar nelisp--native-declaration-macros nil)

(defun macroexpand (form &optional environment)
  "Expand FORM's outer macros using GNU's direct lookup loop."
  (let (next)
    (while
        (and
         (consp form)
         (let* ((def (car form)) (sym def) cell)
           (when (symbolp def)
             ;; Stop on an environment entry, an unbound cell, or the
             ;; self-reference used by native builtin function cells.
             (while (progn
                      (setq cell (and environment (assq sym environment)))
                      (and (not cell)
                           (setq def (symbol-function sym))
                           (symbolp def)
                           (not (eq def sym))))
               (setq sym def)))
           (setq next
                 (if cell
                     (if (cdr cell) (apply (cdr cell) (cdr form)) form)
                   (when (and (consp def) (eq (car def) 'autoload))
                     (setq def (autoload-do-load def sym 'macro)))
                   (if (and (consp def) (eq (car def) 'macro)
                            (not (memq def nelisp--native-declaration-macros)))
                       (apply (cdr def) (cdr form))
                     form)))
           (not (eq next form))))
      (setq form next)))
  form)

(provide 'nelisp-load-macroexpand)
;;; nelisp-load-macroexpand.el ends here
