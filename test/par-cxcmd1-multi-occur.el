;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../lisp/nelisp-stdlib-misc.el"
                                (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward "(defun message" nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (unless form (error "message definition not found"))
    (fmakunbound 'message)
    (eval form t)))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "multi-occur")
(setenv "COMMAND_SWEEP_ANSWERS" "(\"*command-sweep-target*\" \"\" \"a\")")
(command-sweep-main)
