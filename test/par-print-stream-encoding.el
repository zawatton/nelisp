;;; par-print-stream-encoding.el --- Byte and character output streams -*- lexical-binding: t; -*-

(dolist (printer '(prin1 princ print))
  (dolist (object (list '("éa") (list (unibyte-string 255))))
    (dolist (multibyte '(nil t))
      (dolist (stream '(buffer marker))
        (with-temp-buffer
          (set-buffer-multibyte multibyte)
          (let ((marker (point-marker)))
            (funcall printer object (if (eq stream 'buffer) (current-buffer) marker))
            (prin1 (list 'encoding multibyte printer stream
                         (append (buffer-string) nil)
                         (point) (marker-position marker)))
            (terpri))))))
  (let ((characters nil))
    (funcall printer (list "é" (unibyte-string 255))
             (lambda (char) (push char characters)))
    (prin1 (list 'encoding printer 'function (nreverse characters)))
    (terpri)))
