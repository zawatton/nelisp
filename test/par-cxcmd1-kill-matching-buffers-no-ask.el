;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(put 'kill-matching-buffers-no-ask 'interactive-form
     '(interactive
       (list (command-sweep--prompt-answer
              '("Kill buffers matching this regular expression: ")
              "zzzz-no-such")))
)
(setenv "COMMAND_SWEEP_CHILD" "kill-matching-buffers-no-ask")
(command-sweep-main)
