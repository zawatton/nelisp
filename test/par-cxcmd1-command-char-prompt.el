;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(princ (format "answer=%S\n"
               (command-sweep--prompt-answer
                '("Remove marks (RET means all):") ?a t)))
