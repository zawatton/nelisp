;;; par-read-no-break-space.el --- NO-BREAK SPACE ends a token -*- lexical-binding: t -*-

;;; Code:

(dolist (text '("(a .\u00a0b)" "a\u00a0b" "\u00a0x" "(1\u00a02)"))
  (prin1 (read-from-string text))
  (terpri))
(prin1 (length (read "\"a\u00a0b\"")))
(terpri)

;;; par-read-no-break-space.el ends here
