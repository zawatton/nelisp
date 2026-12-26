;;; par-cxman1-format.el --- format-message buffer and argument rows -*- lexical-binding: t; -*-

(prin1 (format-message "buffer:%s" (current-buffer))) (terpri)
(prin1 (format-message "%%/%s" (current-buffer))) (terpri)
(prin1 (format-message "text:%s" "value")) (terpri)
(prin1 (format-message "")) (terpri)
(prin1 (condition-case e (format-message 7) (error (cons (car e) (cdr e))))) (terpri)
