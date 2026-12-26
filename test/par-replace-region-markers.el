;;; -*- lexical-binding: t -*-
(with-temp-buffer
  (let ((tmpbuf (current-buffer)))
    (insert "  be  ")
    (narrow-to-region (+ (point-min) 2) (- (point-max) 2))
    (dolist (args (list (list tmpbuf) (list (vector tmpbuf (point-min) (point-max))) (list "be") (list (vector tmpbuf (point-min) (point-max)) 0) (list "be" 0)))
      (with-temp-buffer
        (insert "here is some text")
        (let ((ms (list (copy-marker 6) (copy-marker 6 t) (copy-marker 7) (copy-marker 7 t) (copy-marker 8) (copy-marker 8 t))))
          (apply #'replace-region-contents 6 8 args)
          (princ (format "%S %S %d %S\n" (buffer-string) (point) (point-max) (mapcar #'marker-position ms)))))
      (widen))))
