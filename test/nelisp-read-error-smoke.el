;;; nelisp-read-error-smoke.el --- A failed read signals -*- lexical-binding: t; -*-

;; Run by nelisp-read-error-smoke.sh, on GNU Emacs and on NeLisp.  The file
;; to read is in NELISP_READ_FILE, the operation in NELISP_READ_OP.  Prints
;; one line: the result or the whole signal, then the state of the buffer.

(let ((file (getenv "NELISP_READ_FILE"))
      (op (getenv "NELISP_READ_OP"))
      (copy (getenv "NELISP_READ_COPY")))
  (with-temp-buffer
    (insert "abc")
    (goto-char 2)
    (set-buffer-modified-p nil)
    (let ((result
           (condition-case err
               (progn
                 (cond
                  ((equal op "ifc") (insert-file-contents file))
                  ((equal op "literally") (insert-file-contents-literally file))
                  ((equal op "range") (insert-file-contents file nil 10 200000))
                  ((equal op "visit") (insert-file-contents file t nil nil t))
                  ((equal op "replace") (insert-file-contents file nil nil nil t))
                  ((equal op "load") (load file nil t t))
                  ((equal op "copy") (copy-file file copy t)))
                 (list 'ok (buffer-size)))
             (error err))))
      (princ (format "%s %S %S %d %S\n" op result
                     (if (< (buffer-size) 10) (buffer-string) (buffer-size))
                     (point) (buffer-modified-p))))))
