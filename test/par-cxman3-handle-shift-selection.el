;;; -*- lexical-binding: t; -*-
(prin1 (list (handle-shift-selection)
             (let ((shift-select-mode nil)
                   (mark-active nil))
               (handle-shift-selection)
               mark-active)
             (condition-case e (handle-shift-selection t)
               (error (cons 'error e)))))
(terpri)
