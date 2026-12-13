;;; ir-orgen-row.el --- ASCII twin Org parsing workload -*- lexical-binding: t; -*-

(load (expand-file-name "ir-orgjp-row.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-orgen (n)
  (selfgate-orgmb1-parse "en" n))
