;;; ir-ifj-row.el --- insert-file-contents of a Japanese UTF-8 file -*- lexical-binding: t; -*-

(defun selfgate-ifj (n)
  "Insert a 1 MB UTF-8 file of Japanese text N times and check the result."
  (let* ((line (concat (make-string 40 ?\u3042) "abc" (make-string 40 ?\u65e5) "\n"))
         (text (apply #'concat (make-list 4000 line)))
         (file (make-temp-file "selfgate-ifj-"))
         (size 0))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region text nil file nil 'silent))
          (with-temp-buffer (insert-file-contents file))
          (pcf-ir-request 0)
          (dotimes (_ n)
            (with-temp-buffer
              (insert-file-contents file)
              (setq size (buffer-size))))
          (pcf-ir-request 1)
          (when (> n 0)
            (unless (= size (length text))
              (error "Unexpected size %S" size))))
      (delete-file file)))
  (princ "IR-ROW-COMPLETE\n"))
