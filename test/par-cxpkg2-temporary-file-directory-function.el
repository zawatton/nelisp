;; -*- lexical-binding: t; -*-
(prin1 (list (temporary-file-directory)
             (let ((default-directory "/mnt"))
               (temporary-file-directory))))
(terpri)
