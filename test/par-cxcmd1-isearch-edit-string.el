;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "isearch-edit-string")
(setenv "COMMAND_SWEEP_ANSWERS" "(\"alpha\")")
(command-sweep-main)
