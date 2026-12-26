;;; par-cxman4-process-properties.el --- Process property parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((process (start-process "cxman4-properties" nil "/bin/cat")))
   (unwind-protect
       (list (list (process-put process :cxman4 "value")
                   (process-put process :cxman4 nil)
                   (cxman4-capture-call #'process-put 17 :cxman4 "bad"))
             (list (process-get process :cxman4)
                   (process-get process :missing)
                   (cxman4-capture-call #'process-get 17 :cxman4)))
     (delete-process process))))
(terpri)
