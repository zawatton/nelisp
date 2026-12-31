;;; nelisp-test-word-ops.el --- Host forms of native word operations -*- lexical-binding: t; -*-

;; Tests that evaluate native source on the host meet the `sar' forms that
;; the word macros (vw-*) expand to.

;;; Code:

(defun sar (word count)
  "Shift the 64-bit WORD, read as a signed value, right by COUNT bits."
  (ash (if (>= word (ash 1 63)) (- word (ash 1 64)) word) (- count)))

(provide 'nelisp-test-word-ops)
;;; nelisp-test-word-ops.el ends here
