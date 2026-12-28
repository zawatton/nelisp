;;; par-cxelisp2-reader-char-table.el --- reader parity -*- lexical-binding: t; -*-

(require 'emacs-char-table nil t)
(let* ((source "#^[nil nil syntax-table nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil]")
       (result (condition-case err
                   (let* ((read-result (read-from-string source))
                          (object (car read-result)))
                     (list 'ok (cdr read-result) (prin1-to-string object)))
                 (error (list 'error (car err) (cdr err))))))
  (prin1 (list source result))
  (terpri))
