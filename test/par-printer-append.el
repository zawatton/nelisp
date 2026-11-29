;;; par-printer-append.el --- Printer and write-region parity -*- lexical-binding: t; -*-

(let ((form (list 'quote (vector (intern "?start") (intern "a#b")
                                (intern ".1a") (intern "a b")
                                "x\"\\\n\f" (unibyte-string 255)))))
  (dolist (quoted '(t nil))
    (let ((print-quoted quoted)
          (print-escape-newlines t))
      (prin1 (list (prin1-to-string form) (format "%S" form)))
      (terpri))))

(let ((float-output-format "%.2f"))
  (prin1 (list (prin1-to-string [2.75 -0.0 1.25])
               (format "%S" [2.75 -0.0 1.25])))
  (terpri))

(let ((shared (list "a")))
  (let ((print-circle t) (print-length 3))
    (prin1 (prin1-to-string (vector shared shared 'a 'b)))
    (terpri)))

(let* ((directory (make-temp-file "par-append" t))
       (file (expand-file-name "data" directory))
       (coding-system-for-write 'no-conversion))
  (unwind-protect
      (progn
        (write-region (unibyte-string 195) nil file nil 'silent)
        (with-temp-buffer
          (insert "modified")
          (prin1 (list (write-region (unibyte-string 169) 'ignored file t 'silent)
                       (buffer-modified-p)
                       last-coding-system-used))
          (terpri))
        (let ((coding-system-for-write 'utf-8-dos))
          (prin1 (condition-case err
                     (list (write-region "λ\n" nil file t 'silent)
                           last-coding-system-used)
                   (coding-system-error err)))
          (terpri))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file)
          (prin1 (append (buffer-string) nil))
          (terpri)))
    (delete-directory directory t)))

(defun par-append-file-handler (operation &rest arguments)
  (cons operation arguments))
(put 'par-append-file-handler 'operations '(write-region))
(let ((file-name-handler-alist
       '(("\\`/par-append:" . par-append-file-handler))))
  (prin1 (write-region "line" 'ignored "/par-append:log" t 'silent))
  (terpri))
