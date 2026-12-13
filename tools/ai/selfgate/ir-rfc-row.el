;;; ir-rfc-row.el --- Cold regexp compilation -*- lexical-binding: t; -*-

(defun selfgate-rfc (n)
  "Compile and match each generated regexp once."
  (selfgate-regexp-parity "rfc" n))
