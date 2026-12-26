;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (fmakunbound 'substitute-command-keys)
  (load-file (expand-file-name "../lisp/nelisp-substitute-command-keys.el"
                               (file-name-directory load-file-name))))
(with-temp-buffer
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c x") 'describe-mode)
    (use-local-map map)
    (let ((result (save-match-data
                    (substitute-command-keys "See \\[describe-mode] for help."))))
      (princ (format "RESULT %S\n" result)))))
