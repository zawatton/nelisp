;;; par-langs2-flymake.el --- flymake with the elisp back ends -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(require 'flymake)

(defvar pl2-fm-source
  ";;; pl2fm.el --- sample -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(defun pl2fm-one (arg)
  \"return the ARG\"
  (let ((unused 2))
    (car arg arg)))

(provide 'pl2fm)
;;; pl2fm.el ends here
")

(defun pl2-diag (d)
  (pl2-say "%s %s %s %s" (flymake-diagnostic-type d)
           (pl2-pos (flymake-diagnostic-beg d))
           (pl2-pos (flymake-diagnostic-end d))
           (flymake-diagnostic-text d)))

(defun pl2-wait (pred seconds)
  (let ((end (+ (float-time) seconds)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (funcall pred)))

(let* ((dir (make-temp-file "pl2fm" t))
       (file (expand-file-name "pl2fm.el" dir)))
  (unwind-protect
      (progn
        (with-temp-file file (insert pl2-fm-source))
        (find-file file)
        (setq-local trusted-content :all)
        (dolist (backend '(elisp-flymake-checkdoc elisp-flymake-byte-compile))
          (pl2-try backend
            (let (result done)
              (funcall backend (lambda (diags &rest _)
                                 (setq result diags done t)))
              (pl2-wait (lambda () done) 60)
              (pl2-say "== %S done %S" backend done)
              (mapc #'pl2-diag
                    (sort (copy-sequence result)
                          (lambda (a b) (< (flymake-diagnostic-beg a)
                                           (flymake-diagnostic-beg b))))))))
        (pl2-try "mode"
          (let ((inhibit-message t))
            (flymake-mode 1)
            (flymake-start)
            (pl2-wait (lambda ()
                        (and (flymake-reporting-backends)
                             (null (cl-set-difference (flymake-running-backends)
                                                      (flymake-reporting-backends)))))
                      60))
          (pl2-say "== mode %S" (length (flymake-diagnostics)))
          (mapc #'pl2-diag (flymake-diagnostics))
          (goto-char (point-min))
          (let ((inhibit-message t)) (flymake-goto-next-error 1 nil t))
          (pl2-say "next %s" (pl2-pos (point))))
        (set-buffer-modified-p nil)
        (kill-buffer))
    (delete-directory dir t)))
