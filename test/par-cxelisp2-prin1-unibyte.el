;;; par-cxelisp2-prin1-unibyte.el --- prin1 to unibyte streams -*- lexical-binding: t; -*-
(dolist (object (list "éa" (list (unibyte-string 255))))
  (dolist (stream-kind '(buffer marker))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((marker (point-marker)))
        (prin1 object (if (eq stream-kind 'buffer) (current-buffer) marker))
        (prin1 (list stream-kind (append (buffer-string) nil)))
        (terpri)))))
