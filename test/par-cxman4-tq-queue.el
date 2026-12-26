;;; par-cxman4-tq-queue.el --- transaction queue parity -*- lexical-binding: t; -*-
(require 'tq)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let* ((process (make-pipe-process :name "cxman4-tq" :buffer nil :noquery t))
       (queue (tq-create process))
       (live (buffer-live-p (tq-buffer queue))))
  (unwind-protect
      (progn
        (tq-close queue)
        (prin1 (list live (not (buffer-live-p (tq-buffer queue)))
                     (cxman4-capture-call #'tq-create)
                     (cxman4-capture-call #'tq-create process process)
                     (cxman4-capture-call #'tq-close)
                     (cxman4-capture-call #'tq-close queue queue)))
        (terpri))
    (when (process-live-p process) (delete-process process))))
