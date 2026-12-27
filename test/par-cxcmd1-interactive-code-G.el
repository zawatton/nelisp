;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                      (file-name-directory load-file-name)) nil t))
(require 'cl-lib)
(cl-letf (((symbol-function 'read-file-name)
           (lambda (&rest _args) "/tmp/cxcmd-file"))
          ((symbol-function 'yes-or-no-p)
           (lambda (&rest _args) nil)))
  (condition-case err
      (call-interactively 'add-name-to-file)
    (error (princ (format "%S\n" err)))))
