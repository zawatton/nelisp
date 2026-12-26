;; -*- lexical-binding: t; -*-
(if (fboundp 'nelisp-ec-match-data)
    (progn
      (load (expand-file-name "../packages/emacs-lib-core/src/emacs-minibuffer.el"
                              (file-name-directory load-file-name)) nil t)
      (let (seen)
        (cl-letf (((symbol-function 'emacs-minibuffer--gnu-completion-p)
                   (lambda () nil))
                  ((symbol-function 'emacs-minibuffer-read-from-minibuffer)
                   (lambda (prompt &rest _args) (setq seen prompt) "")))
          (let ((nelisp-ec--buffers nil))
            (emacs-minibuffer-read-buffer "Kill buffer: " (get-buffer-create "*foo*") t)))
        (princ (format "prompt=%S\n" seen))))
  (princ (format "prompt=%S\n" (format-prompt "Kill buffer" "*foo*"))))
