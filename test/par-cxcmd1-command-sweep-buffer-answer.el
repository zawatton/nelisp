;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(command-sweep--prepare-scratch)
(princ (format "buffer-a=%S\n" (buffer-name (get-buffer "a"))))
