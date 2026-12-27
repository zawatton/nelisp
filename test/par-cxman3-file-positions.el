;; -*- lexical-binding: t; -*-
(defun cxman3-filepos-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (set-buffer-file-coding-system 'utf-8-unix)
  (insert "aλb")
  (prin1 (list (bufferpos-to-filepos 1) (bufferpos-to-filepos 2)
               (bufferpos-to-filepos 3) (bufferpos-to-filepos 4)
               (filepos-to-bufferpos 0) (filepos-to-bufferpos 1)
               (filepos-to-bufferpos 3) (filepos-to-bufferpos 4)
               (cxman3-filepos-capture (lambda () (bufferpos-to-filepos "x")))
               (cxman3-filepos-capture (lambda () (filepos-to-bufferpos -1)))))
  (terpri))
