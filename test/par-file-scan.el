;;; -*- lexical-binding: t; -*-
;; What `insert-file-contents' finds in the bytes of a file, with each thing at
;; every offset around the 8-byte steps of the scan, and at the end of a part.
(defun par-scan (bytes &optional beg end)
  (let ((file (make-temp-file "par-scan")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region bytes nil file nil 'quiet))
          (with-temp-buffer
            (insert-file-contents file nil beg end)
            (list last-coding-system-used (buffer-size)
                  (md5 (buffer-string) nil nil 'utf-8-emacs-unix)
                  (append (buffer-substring (max (point-min) (- (point-max) 4)) (point-max)) nil))))
      (delete-file file))))
(dolist (case '(("crlf" "\r\n") ("lf" "\n") ("cr" "\r") ("crlf-lf" "\r\n\n") ("lf-crlf" "\n\r\n")
                ("cr-crlf" "\r\r\n") ("nul" "\0") ("nul-crlf" "\r\n\0") ("esc" "\e") ("so" "\016")
                ("si" "\017") ("two" "\303\251") ("three" "\346\227\245") ("four" "\360\237\230\200")
                ("three-crlf" "\346\227\245\r\n") ("bad" "\377") ("bad-lead" "\346a") ("surrogate" "\355\240\200")
                ("ed" "\355\200\200") ("bom" "\357\273\277") ("tab" "\t")))
  (dolist (pad '(0 1 6 7 8 9 15 16 17))
    (dolist (tail '(0 1 8))
      (prin1 (list (car case) pad tail
                   (par-scan (concat (make-string pad ?a) (cadr case) (make-string tail ?b)))))
      (terpri))))
(dolist (pad '(0 5 6 7 8 9))
  (dolist (cut '(1 2 3))
    (prin1 (list "part" pad cut
                 (par-scan (concat (make-string pad ?a) "\346\227\245\346\234\254\n") 0 (+ pad cut))
                 (par-scan (concat (make-string pad ?a) "\r\nz\r\n") 0 (+ pad cut))))
    (terpri)))
