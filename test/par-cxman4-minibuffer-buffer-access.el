;;; par-cxman4-minibuffer-buffer-access.el --- Minibuffer accessors parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-exercise-accessor (function)
  (list
   (with-temp-buffer
     (insert (propertize "aλ" 'face 'bold))
     (funcall function))
   (with-temp-buffer (funcall function))
   (cxman4-capture-call function 'extra)))
(defun cxman4-exercise-delete-minibuffer-contents ()
  (list (with-temp-buffer
          (insert "aλ")
          (delete-minibuffer-contents)
          (buffer-string))
        (with-temp-buffer
          (delete-minibuffer-contents)
          (buffer-string))
        (cxman4-capture-call #'delete-minibuffer-contents 'extra)))
(prin1 (list (cxman4-exercise-accessor #'minibuffer-prompt-end)
             (cxman4-exercise-accessor #'minibuffer-contents)
             (cxman4-exercise-accessor #'minibuffer-contents-no-properties)
             (cxman4-exercise-accessor #'minibuffer-prompt-width)
             (cxman4-exercise-accessor #'minibufferp)
             (cxman4-exercise-delete-minibuffer-contents)))
(terpri)
