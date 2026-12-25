;;; ir-rsr-row.el --- Literal search and replace -*- lexical-binding: t; -*-

(defun selfgate-rsr (n)
  "Search and replace literal occurrences of defun in subr.el."
  (selfgate-regexp-parity "rsr" n))
