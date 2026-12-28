;;; par-cxman4-time-encoding.el --- UTC time encoding parity -*- lexical-binding: t; -*-

(prin1 (decode-time (encode-time 0 0 0 1 1 2000 t) t))
(terpri)
(prin1 (decode-time -1 t))
(terpri)
(prin1 (list (condition-case err (encode-time)
               (error (list (car err) (cdr err))))
             (condition-case err (decode-time 0 t nil nil)
               (error (list (car err) (cdr err))))
             (condition-case err (decode-time 0 t nil)
               (error (list (car err) (cdr err))))))
(terpri)
