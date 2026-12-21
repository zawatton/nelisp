;;; par-localized-let.el --- let/boundp of automatically buffer-local variables -*- lexical-binding: t; -*-

(defvar par-ll-log nil)
(defun par-ll-watch (sym new op where)
  (push (list sym new op) par-ll-log))

(with-temp-buffer
  (prin1 (list (let ((case-fold-search nil)) case-fold-search) case-fold-search
               (local-variable-p 'case-fold-search)))
  (terpri)
  ;; A set inside a let in a buffer without a local value must not localize it.
  (let ((tab-width 3)) (setq tab-width 5) (prin1 (list tab-width (local-variable-p 'tab-width))))
  (prin1 (list tab-width (local-variable-p 'tab-width) (default-value 'tab-width)))
  (terpri)
  ;; The variable becomes local inside the let.
  (let ((tab-width 7))
    (setq-local tab-width 9))
  (prin1 (list tab-width (local-variable-p 'tab-width)))
  (terpri)
  ;; Buffer switch inside the let.
  (let ((b (current-buffer)))
    (let ((case-fold-search 'x))
      (with-temp-buffer (prin1 case-fold-search))
      (prin1 case-fold-search))
    (prin1 (list (eq b (current-buffer)) case-fold-search)))
  (terpri)
  (prin1 (list (boundp 'case-fold-search) (boundp 'tab-width) (boundp 'par-ll-nonexistent)
               (condition-case e (symbol-value 'case-fold-search) (error e))))
  (terpri)
  ;; Watchers still fire for let of a localized variable.
  (add-variable-watcher 'case-fold-search #'par-ll-watch)
  (let ((case-fold-search nil)) nil)
  (prin1 (nreverse par-ll-log))
  (remove-variable-watcher 'case-fold-search #'par-ll-watch)
  (terpri))
