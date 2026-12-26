;;; par-cxman4-buffer-identities.el --- Buffer identity parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((buffer (get-buffer-create "cxman4-buffer")))
   (let ((name-results (list (buffer-name buffer) (buffer-name nil)
                             (cxman4-capture-call #'buffer-name 17))))
     (let ((live-results (list (buffer-live-p buffer)
                               (buffer-live-p "cxman4-buffer")
                               (buffer-live-p 17)))
           (p-results (list (bufferp buffer) (bufferp nil) (bufferp 17))))
       (kill-buffer buffer)
       (list p-results live-results (buffer-live-p buffer) name-results)))))
(terpri)
