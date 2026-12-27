;;; par-cxcmd2-read-buffer-default.el --- buffer object default conversion
;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-minibuffer.el"
                               (file-name-directory load-file-name))))
(defun par-cxcmd2-read-buffer-hook (_prompt default &optional _require-match _predicate)
  default)
(defun par-cxcmd2-read-buffer-probe ()
  (with-temp-buffer
    (let ((read-buffer-function #'par-cxcmd2-read-buffer-hook))
      (read-buffer "Buffer: " (current-buffer)))))
(prin1 (par-cxcmd2-read-buffer-probe))
(terpri)
(require 'ert)
(ert-deftest par-cxcmd2-read-buffer-converts-default-buffer ()
  (with-temp-buffer
    (let ((read-buffer-function #'par-cxcmd2-read-buffer-hook))
      (should (equal (read-buffer "Buffer: " (current-buffer))
                     (buffer-name (current-buffer)))))))
