;;; par-cxman4-format-time-string.el --- Explicit time formatting parity -*- lexical-binding: t; -*-

(prin1 (format-time-string "%Y-%m-%d %H:%M:%S %z" 0 t))
(terpri)
(prin1 (format-time-string "%Y-%m-%d %H:%M:%S" -1 t))
(terpri)
(prin1 (list (condition-case err (format-time-string)
               (error (list (car err) (cdr err))))
             (condition-case err (format-time-string "%Y" 0 t nil)
               (error (list (car err) (cdr err))))))
(terpri)
