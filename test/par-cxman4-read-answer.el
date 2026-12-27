;;; par-cxman4-read-answer.el --- batch answer prompts -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (load (expand-file-name "cxman4-minibuffer-input-loader.el"
                          (file-name-directory test-file)) nil t))
(defun cxman4-read-answer-capture (&rest args)
  (condition-case err (apply #'read-answer args)
    (error (list (car err) (cdr err)))))
(let ((answers '(("yes" ?y "do it") ("no" ?n "skip it")))
      (read-answer-short nil))
  (prin1 (list (read-answer "Proceed? " answers)
               (read-answer "Skip? " answers)
               (cxman4-read-answer-capture "Choice? " 42))))
(terpri)
