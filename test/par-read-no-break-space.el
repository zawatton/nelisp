;;; par-read-no-break-space.el --- NO-BREAK SPACE ends a token -*- lexical-binding: t -*-

;;; Code:

(defun par-read-no-break-space (text)
  (read-from-string text))
(dolist (text (list "(a .\u00a0b)" "a\u00a0b" "\u00a0x" "(1\u00a02)" "(a . b)"
                    (copy-sequence "(c .\u00a0d)")))
  (prin1 (par-read-no-break-space text))
  (terpri))
(prin1 (length (read "\"a\u00a0b\"")))
(terpri)

;;; par-read-no-break-space.el ends here
