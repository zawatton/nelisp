;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(princ (format "ebnf=%S\nother=%S\n"
               (command-sweep--command-text "ebnf-syntax-buffer" "generic")
               (command-sweep--command-text "other-command" "generic")))
