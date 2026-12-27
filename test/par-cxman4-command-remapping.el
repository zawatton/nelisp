;;; par-cxman4-command-remapping.el --- Command remapping parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((map (make-sparse-keymap)))
   (define-key map [remap ignore] 'forward-char)
   (list (command-remapping 'ignore map)
         (command-remapping 'forward-char map)
         (cxman4-capture-call #'command-remapping 17 map))))
(terpri)
