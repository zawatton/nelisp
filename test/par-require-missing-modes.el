;;; par-require-missing-modes.el --- Explicit require of an absent mode -*- lexical-binding: t; -*-

;; Synthetic package shaped like evil-collection-require.  No public package
;; sources or user configuration are needed.  TMPDIR is isolated by the runner.
(let* ((root (make-temp-file "par-ecreq-" t))
       (package (expand-file-name "par-ecreq-package.el" root))
       (load-path (cons root load-path)))
  (unwind-protect
      (progn
        (with-temp-file package
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defvar par-ecreq-base (file-name-directory load-file-name))\n"
                  "(defun par-ecreq-require (mode &optional noerror)\n"
                  "  (let* ((name (symbol-name mode))\n"
                  "         (feature (intern (format \"par-ecreq-%s\" name)))\n"
                  "         (file (expand-file-name\n"
                  "                (format \"modes/%s/par-ecreq-%s\" name name)\n"
                  "                par-ecreq-base)))\n"
                  "    (require feature file noerror)))\n"
                  "(provide 'par-ecreq-package)\n"))
        (require 'par-ecreq-package)
        (prin1 (list 'missing-modes (file-directory-p (expand-file-name "modes" root))))
        (terpri)
        (prin1 (list 'locate (locate-file "modes/unimpaired/par-ecreq-unimpaired"
                                        (list root) '(".elc" ".el" ""))))
        (terpri)
        (dolist (compiled '(nil t))
          (when compiled (byte-compile 'par-ecreq-require))
          (prin1 (list 'noerror compiled (par-ecreq-require 'unimpaired t)))
          (terpri)
          (prin1
           (list 'missing compiled
                 (condition-case err
                     (par-ecreq-require 'unimpaired)
                   (error
                    (list (car err) (nth 1 err) (nth 2 err)
                          (equal (nth 3 err)
                                 (expand-file-name
                                  "modes/unimpaired/par-ecreq-unimpaired" root)))))))
          (terpri))
        (prin1 (list 'absolute-noerror (require 'par-ecreq-abs "/nonexistent/par-ecreq-abs" t)))
        (terpri))
    (delete-directory root t)))
