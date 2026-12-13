;;; ir-rcjs-row.el --- Japanese-category string search -*- lexical-binding: t; -*-

(defun selfgate-rcjs (n)
  "Find a Japanese-category run in a mixed string."
  (selfgate-regexp-parity "rcjs" n))
