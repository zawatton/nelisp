;;; par-autoload-silent.el --- an autoload loads without a message -*- lexical-binding: t; -*-

(defun par-said (form)
  (with-temp-buffer
    (call-process (expand-file-name invocation-name invocation-directory)
                  nil t nil "--batch" "-Q" "--eval" (prin1-to-string form))
    (prin1 (buffer-string))
    (terpri)))
(par-said '(progn (autoload 'delete-duplicate-lines "sort" nil t)
                  (autoload 'tabify "tabify" nil t)
                  (with-temp-buffer (insert "a\n") (tabify (point-min) (point-max)))
                  (princ "called")))
(par-said '(progn (autoload 'rot13-string "rot13") (princ (rot13-string "abc"))))
(par-said '(progn (autoload 'par-macro "cl-macs" nil nil 'macro)
                  (autoload 'dom-tag "dom")
                  (autoload-do-load (symbol-function 'dom-tag) 'dom-tag)
                  (princ (dom-tag '(a nil)))))
