;;; ir-prin1-lsp-row.el --- Nested alist printing -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-prin1-lsp (n)
  (let ((data (mapcar (lambda (i) (cons i (list (list 'name "value") (list 'ready t))))
                      (number-sequence 1 200))))
    (dotimes (_ n)
      (setq selfgate-sink (prin1-to-string data)))
    (when (and (> n 0)
               (not (and (string-prefix-p "((1 (name \"value\") (ready t))" selfgate-sink)
                         (string-suffix-p "(200 (name \"value\") (ready t)))" selfgate-sink))))
      (error "Unexpected nested alist output"))
    (princ "IR-ROW-COMPLETE\n")))
