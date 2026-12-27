;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_ANSWERS" (prin1-to-string (list "smiling face")))
(setenv "COMMAND_SWEEP_CHILD" "isearch-emoji-by-name")
(require (quote emoji))
(let ((ring-bell-function (quote ignore))) (cl-letf (((symbol-function (quote emoji--read-emoji)) (lambda () (cons "☺" nil))) ((symbol-function (quote ding)) (lambda (&rest _args) nil))) (command-sweep-main)))
