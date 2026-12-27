;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "file-cache-add-directory-using-find")
(command-sweep-main)
