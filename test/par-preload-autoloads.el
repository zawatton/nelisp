;;; par-preload-autoloads.el --- Match GNU's optional preload boundary -*- lexical-binding: t; -*-
(dolist (feature '(calc calc-loaddefs vc-rcs vc-cvs vc-svn vc-sccs vc-src
                   vc-bzr vc-git vc-hg tab-line ielm eshell esh-util em-basic cdl))
  (princ (format "%S loaded=%S\n" feature (featurep feature))))
(dolist (name '(calc calc-dispatch vc-dir ielm eshell tab-line-mode))
  (princ (format "%S autoload=%S command=%S\n" name
                 (autoloadp (symbol-function name)) (and (commandp name) t))))
(princ (format "cdl-get-file=%S cdl-put-region=%S\n"
               (fboundp 'cdl-get-file) (fboundp 'cdl-put-region)))
