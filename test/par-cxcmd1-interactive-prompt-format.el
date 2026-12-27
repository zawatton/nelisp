;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(if (fboundp 'nelisp-ec-match-data)
    (progn
      (load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                              (file-name-directory load-file-name)) nil t)
      (let ((prompts nil))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (prompt &rest _args)
                     (push prompt prompts)
                     "a")))
          (let ((args (emacs-command-loop--build-args
                       "sDefine global abbrev: \nsExpansion for %s: ")))
            (princ (format "args=%S prompts=%S\n" args (nreverse prompts)))))))
  (let* ((first "a")
         (prompts (list "Define global abbrev: "
                        (format "Expansion for %s: " first))))
    (princ (format "args=%S prompts=%S\n" (list first "a") prompts))))
