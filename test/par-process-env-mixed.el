;; -*- lexical-binding: t -*-
;; A child sees exactly `process-environment': variables removed from it and new
;; ones at the same time, in any order.  Until r199 the plain start put a
;; "-u NAME" after the first NAME=VALUE of env(1), and every process failed.
(defun par-pe-run (env)
  (let ((process-environment env))
    (with-temp-buffer
      (list (call-process "/bin/sh" nil t nil "-c"
                          "echo ${HOME-unset} ${PAR_PE-unset} ${PAR_PF-unset}")
            (buffer-string)))))
(let ((no-home (seq-remove (lambda (e) (string-prefix-p "HOME=" e))
                           process-environment)))
  (princ (format "%S\n" (par-pe-run (cons "PAR_PE=1" no-home))))
  (princ (format "%S\n" (par-pe-run (append no-home '("PAR_PE=1")))))
  (princ (format "%S\n" (par-pe-run (append '("HOME" "PAR_PE=1" "PAR_PF=2")
                                            process-environment))))
  (princ (format "%S\n" (par-pe-run (append '("PAR_PE=1" "HOME" "PAR_PF=2")
                                            process-environment)))))
