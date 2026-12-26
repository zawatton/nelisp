;; -*- lexical-binding: t; -*-
(let ((buffer (get-scratch-buffer-create)))
  (prin1 (list initial-major-mode
               (buffer-local-value 'major-mode buffer)))
  (terpri))
