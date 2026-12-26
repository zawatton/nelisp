;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(princ (format "unique=%S\n"
               (not (equal (command-sweep--command-file-path "ebnf-eps-file")
                           (command-sweep--command-file-path "ebnf-syntax-file")))))
