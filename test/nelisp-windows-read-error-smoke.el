;;; nelisp-windows-read-error-smoke.el --- A failed ReadFile signals -*- lexical-binding: t; -*-

;; The Windows reader under Wine: `Z:/proc/self/mem' is the Linux file, which
;; cannot be read at offset 0, so ReadFile really fails.  Run with --load.
;; The last value is "read-error-ok", what was seen instead, or "no-wine".
;; (Wine does not enforce LockFile ranges against ReadFile.)

(if (not (file-exists-p "Z:/proc/self/mem"))
    "no-wine"
  (let ((seen nil))
    (with-temp-buffer
      (insert "abc")
      (dolist (reader '(insert-file-contents-literally insert-file-contents load))
        (setq seen
              (cons (condition-case err
                        (progn (if (eq reader 'load)
                                   (load "Z:/proc/self/mem" nil t t)
                                 (funcall reader "Z:/proc/self/mem"))
                               'no-error)
                      (error (list (car err) (car (cdr err))
                                   (car (cdr (cdr err))) (buffer-size))))
                    seen))))
    (let ((want '(file-error "Read error" "Input/output error" 3)))
      (if (equal seen (list want want want))
          "read-error-ok"
        (prin1-to-string seen)))))
