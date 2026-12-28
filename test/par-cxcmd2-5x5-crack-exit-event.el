;;; par-cxcmd2-5x5-crack-exit-event.el --- bounded 5x5 crack commands
;;; -*- lexical-binding: t; -*-
(load-file (expand-file-name "../tools/ai/command-sweep-cxcmd2.el"
                             (file-name-directory load-file-name)))
(dolist (command '("5x5-crack-mutating-best"
                   "5x5-crack-mutating-current"
                   "5x5-crack-randomly"
                   "5x5-crack-xor-mutate"))
  (cxcmd2-run command))
(require 'ert)
(ert-deftest par-cxcmd2-5x5-crack-commands-are-interactive ()
  (dolist (command '(5x5-crack-mutating-best 5x5-crack-mutating-current
                     5x5-crack-randomly 5x5-crack-xor-mutate))
    (should (commandp command))))
