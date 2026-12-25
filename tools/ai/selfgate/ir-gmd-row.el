;;; ir-gmd-row.el --- Grouped match-data retrieval -*- lexical-binding: t; -*-

(defun selfgate-gmd (n)
  "Match a string with two groups and retrieve the match data."
  (selfgate-regexp-parity "gmd" n))
