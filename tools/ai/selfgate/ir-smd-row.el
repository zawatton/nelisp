;;; ir-smd-row.el --- Integer match-data installation -*- lexical-binding: t; -*-

(defun selfgate-smd (n)
  "Install three integer match spans."
  (selfgate-regexp-parity "smd" n))
