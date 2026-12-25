;;; par-describe-variable-help.el --- Variable help text -*- lexical-binding: t; -*-

(defvar par-help-target 37 "Documentation for the target variable.")
(defvaralias 'par-help-alias 'par-help-target "Documentation for its alias.")

(let ((load-path (cons (file-name-directory load-file-name) load-path))
      (help-window-select nil)
      (text-quoting-style 'grave)
      (print-escape-newlines t))
  (dolist (name '(par-help-target par-help-alias fill-column))
    (describe-variable name)
    (prin1 (list name (with-current-buffer "*Help*" (buffer-substring-no-properties
                                                    (point-min) (point-max)))))
    (terpri)
    (kill-buffer "*Help*")))
