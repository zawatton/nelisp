;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                          (file-name-directory load-file-name)) nil t))
(with-temp-buffer
  (let ((saved (current-buffer)))
    (save-window-excursion
      (set-buffer "*scratch*"))
    (princ (format "same=%S name=%S\n"
                   (eq (current-buffer) saved) (buffer-name)))))
