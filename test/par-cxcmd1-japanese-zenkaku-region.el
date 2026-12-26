;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'translate-region-internal)
  (fmakunbound 'replace-region-contents)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-editfns-2.el"
                               (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "japanese-zenkaku-region")
(command-sweep-main)
