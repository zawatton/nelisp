;;; ir-pyfs-row.el --- First screen of CPython argparse -*- lexical-binding: t; -*-

(load (expand-file-name "ir-pyfl-row.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-pyfs (n)
  (selfgate-python-fontify n t))
