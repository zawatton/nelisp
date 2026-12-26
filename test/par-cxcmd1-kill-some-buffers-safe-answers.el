;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "kill-some-buffers")
(setenv "COMMAND_SWEEP_ANSWERS" "(nil nil nil nil nil nil nil nil nil nil)")
(command-sweep-main)
