;;; par-cxelisp2-princ-text-properties.el --- plain princ parity -*- lexical-binding: t; -*-

(let* ((text (car (read-from-string "#(\"text\" 0 4 (face bold))")))
       (plain (with-temp-buffer
                (princ text (current-buffer))
                (buffer-string))))
  (prin1 (list (text-properties-at 0 text)
               plain
               (text-properties-at 0 plain)))
  (terpri))
