;;; nelisp-project-source.el --- Prepare source-based application payloads -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun nelisp-project-source-wrap (file entry &optional profile)
  "Validate FILE as Lisp without executing it; append a call to ENTRY."
  (unless (string-match-p "\\`[a-zA-Z][a-zA-Z0-9_-]*\\'" entry)
    (error "Invalid project entry name"))
  (with-temp-buffer
    (insert-file-contents file)
    (emacs-lisp-mode)
    (check-parens)
    (goto-char (point-min))
    (let ((names (list (intern entry))))
      (while (progn
               (skip-chars-forward " \t\r\n")
               (while (eq (char-after) ?\;)
                 (forward-line 1)
                 (skip-chars-forward " \t\r\n"))
               (not (eobp)))
        (let ((form (read (current-buffer))))
          (when (and profile (memq (car-safe form) '(defun cl-defun)))
            (when (string-prefix-p "nelisp-project-profile-" (symbol-name (cadr form)))
              (error "Application defines a reserved profiling name"))
            (push (cadr form) names))))
      ;; Exit before --eval's value-printing wrapper: an application must not
      ;; gain a trailing "0" line merely because it was packaged.
      (concat
       "(progn\n(setq command-line-args-left (nthcdr 3 nelisp-standalone-argv))\n"
       (when profile
         (with-temp-buffer
           (insert-file-contents
            (or (locate-file "nelisp-project-profile.el" load-path)
                (error "Profiling support source is missing")))
           (concat (buffer-string) "\n")))
       (buffer-string) "\n"
       (if profile
           (format "(nelisp-project-profile-run '%S '%S)"
                   (intern entry) (delete-dups (nreverse names)))
         (concat "(" entry ")"))
       "\n(nelisp--exit-process 0))"))))

(defun nelisp-project-source-main ()
  "Prepare the private build snapshot under a standalone NeLisp runtime."
  (let ((source (nelisp-project-source-wrap
                 (getenv "NELISP_PROJECT_SOURCE")
                 (getenv "NELISP_PROJECT_ENTRY")
                 (equal (getenv "NELISP_PROJECT_PROFILE") "profile"))))
    (when (string-search "\0" source)
      (error "Application source cannot contain a literal NUL"))
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region source nil (getenv "NELISP_PROJECT_PAYLOAD") nil 'silent))))

(provide 'nelisp-project-source)
;;; nelisp-project-source.el ends here
