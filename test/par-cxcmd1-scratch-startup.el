;; -*- lexical-binding: t; -*-
(let ((harness (expand-file-name "../tools/ai/command-sweep.el"
                                   (file-name-directory load-file-name))))
  (load harness nil t))
(command-sweep--prepare-scratch)
(princ (format "scratch-mode=%S\n"
               (with-current-buffer "*scratch*" major-mode)))
