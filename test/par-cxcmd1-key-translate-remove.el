;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                       (file-name-directory load-file-name)))
    (dolist (name '(nelisp--key-translate-select-init-table
                    nelisp--key-translate-select-install-advice))
      (goto-char (point-min))
      (re-search-forward (format "^(defun %s" name))
      (goto-char (match-beginning 0))
      (eval (read (current-buffer)) t)))
  (nelisp--key-translate-select-install-advice))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "key-translate-remove")
(command-sweep-main)
