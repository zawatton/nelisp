;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                                (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward "(defmacro save-match-data" nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (fmakunbound 'save-match-data)
    (eval form t))
  (fmakunbound 'called-interactively-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name)))
  (fmakunbound 'funcall-interactively)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name))))
(defun par-cxcmd1--interactive-point-probe (arg position)
  (interactive "p\nd")
  (ignore arg position))
(set-match-data nil)
(call-interactively 'par-cxcmd1--interactive-point-probe)
(princ (format "MATCH %S\n" (match-data t)))
