;;; par-win-plain-start.el --- Things the tools use in a plain start  -*- lexical-binding: t; -*-

;; 2026-12-31: on Windows negative numbers were formatted as -0 or crashed,
;; and `call-process' was missing.  The rows hold on every system.

;;; Code:

(dolist (c '(("%e" -1) ("%e" -2.5) ("%g" -1.5) ("%.3f" -1.25) ("%7.2f|" -1.25)
             ("%-7.2f|" -1.25) ("%.0f" -2.0) ("%f" -0.0) ("%e" -1.5e300)
             ("%g" -1.0e-300) ("%.3f" 1.25)))
  (prin1 (list c (apply #'format c)))
  (terpri))
(let* ((win (eq system-type 'windows-nt))
       (shell (if win "cmd.exe" "sh"))
       (flag (if win "/c" "-c"))
       (out (make-temp-file "par-win-plain")))
  (prin1 (list 'status (call-process shell nil nil nil flag "exit 3")))
  (terpri)
  (prin1 (list 'found (and (executable-find shell) t)))
  (terpri)
  (prin1 (list 'file (call-process shell nil (list :file out) nil
                                   flag "echo hello")
               (> (nth 7 (file-attributes out)) 4)))
  (terpri)
  (with-temp-buffer
    (prin1 (list 'buffer (call-process shell nil t nil flag "echo hello")
                 (progn (goto-char (point-min))
                        (looking-at "hello"))))
    (terpri))
  (prin1 (list 'missing (condition-case err (call-process "no-such-program-x")
                          (error (car err)))))
  (terpri)
  (delete-file out))
(let ((process-environment (cons "NlMixed=1" process-environment)))
  (prin1 (list 'env (getenv "NlMixed")
               (equal (getenv "NLMIXED")
                      (and (eq system-type 'windows-nt) "1"))))
  (terpri))

;; The primitive below `call-process' without a redirection vector, as nelix
;; calls it.  GNU has no such function.
(let ((program (if (eq system-type 'windows-nt) "cmd.exe" "/bin/sh"))
      (switch (if (eq system-type 'windows-nt) "/c" "-c")))
  (prin1 (list 'direct
               (or (not (fboundp 'nelisp-process-call-process))
                   (equal 3 (funcall 'nelisp-process-call-process program
                                     nil nil nil switch "exit 3")))))
  (terpri))

;;; par-win-plain-start.el ends here
