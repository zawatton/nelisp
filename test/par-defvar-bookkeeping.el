;;; par-defvar-bookkeeping.el --- Variable definition ordering -*- lexical-binding: t; -*-

(defvar par-dvr-writes nil)
(defun par-dvr-watcher (symbol value operation _where)
  (push (list symbol value operation (special-variable-p symbol)) par-dvr-writes))

(add-variable-watcher 'par-dvr-target #'par-dvr-watcher)
(defvar par-dvr-target 7 "First documentation.")
(defvar par-dvr-target (error "Initializer ran twice") "New documentation.")
(let ((par-dvr-target 11))
  (prin1 (list (symbol-value 'par-dvr-target) (default-value 'par-dvr-target)))
  (terpri))
(remove-variable-watcher 'par-dvr-target #'par-dvr-watcher)
(prin1 (list par-dvr-target (special-variable-p 'par-dvr-target)
             (get 'par-dvr-target 'variable-documentation)
             (nreverse par-dvr-writes)
             (special-variable-p 'par-dvr-undeclared)))
(terpri)
