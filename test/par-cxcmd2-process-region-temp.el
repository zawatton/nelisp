;;; par-cxcmd2-process-region-temp.el --- process input temp path
;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-process.el"
                               (file-name-directory load-file-name))))
(defun par-cxcmd2-process-region-probe ()
  (with-temp-buffer
    (let ((status (call-process-region "probe\n" nil "cat" nil (current-buffer))))
      (list status (buffer-string)))))
(prin1 (par-cxcmd2-process-region-probe))
(terpri)
(require 'ert)
(ert-deftest par-cxcmd2-process-region-temp-path ()
  (should (equal (par-cxcmd2-process-region-probe) '(0 "probe\n"))))
