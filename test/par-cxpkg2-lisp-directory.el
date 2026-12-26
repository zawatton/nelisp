;;; par-cxpkg2-lisp-directory.el --- Lisp root initialization -*- lexical-binding: t; -*-
(when (fboundp 'nemacs-runtime-dump-reinit) (nemacs-runtime-dump-reinit))
(prin1 (equal lisp-directory
              (file-truename
               (file-name-directory
                (locate-file "subr" load-path (get-load-suffixes))))))
(terpri)
