;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "kill-matching-buffers-no-ask")
(setenv "COMMAND_SWEEP_ANSWERS" "(\"zzzz-no-such\")")
(command-sweep-main)
