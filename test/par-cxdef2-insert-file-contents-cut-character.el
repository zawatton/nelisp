;;; par-cxdef2-insert-file-contents-cut-character.el --- file range parity -*- lexical-binding: t; -*-

(defun par-cxdef2-read-range (file beg end)
  (with-temp-buffer
    (insert-file-contents file nil beg end)
    (string-to-list (buffer-string))))

(let ((file (make-temp-file "cxdef2-range")))
  (unwind-protect
      (progn
        (let ((coding-system-for-write (intern "no-conversion")))
          (write-region (unibyte-string 65 226 130 172 66) nil file nil (intern "silent")))
        (prin1 (list (par-cxdef2-read-range file 1 4)
                     (par-cxdef2-read-range file 2 4)
                     (par-cxdef2-read-range file 3 5)))
        (terpri)
        (delete-file file)
        (prin1 (condition-case err (insert-file-contents file)
                 (error (list (car err)))))
        (terpri))
    (when (file-exists-p file) (delete-file file))))
