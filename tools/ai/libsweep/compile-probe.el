;;; compile-probe.el --- byte-compile one library, load the result, describe it  -*- lexical-binding: t; -*-
;; Run identically by GNU Emacs and the standalone runtime.  Environment:
;; LS_SOURCE (the .el file), LS_NAMES (file holding a list of "f:NAME" /
;; "v:NAME" strings).  Public names (no "--") are compared: whether they are
;; bound, the arity of functions and the values of user options.
(require 'bytecomp)

(defun libsweep-value (value)
  (if (hash-table-p value)
      "#<hash-table>"
    (let ((print-circle t) (print-level 5) (print-length 30)
          (print-escape-newlines t) (print-escape-control-characters t))
      (replace-regexp-in-string "#<[^>]*>" "#<>" (prin1-to-string value) t t))))

(let* ((source (getenv "LS_SOURCE"))
       (copy (expand-file-name (file-name-nondirectory source)
                               temporary-file-directory))
       (names (with-temp-buffer
                (insert-file-contents (getenv "LS_NAMES"))
                (goto-char (point-min))
                (read (current-buffer))))
       (compiled "ok")
       (result "ok"))
  (copy-file source copy t)
  (condition-case err
      (let ((done (byte-compile-file copy)))
        (unless (eq done t) (setq compiled (format "%S" done))))
    (error (setq compiled (prin1-to-string err))))
  (message "@@BEGIN")
  (when (file-exists-p (concat copy "c"))
    (condition-case err
        (load (concat copy "c") nil nil t)
      (error (setq result (prin1-to-string err)))))
  (message "@@LOADED %s" result)
  (princ (format "@@X compiled\t%s\n" compiled))
  (dolist (entry names)
    (unless (string-match-p "--" entry)
      (let ((sym (intern (substring entry 2))))
        (condition-case err
            (cond
             ((eq (aref entry 0) ?f)
              (princ (format "@@X %s\t%s\n" entry
                             (if (fboundp sym)
                                 (libsweep-value (func-arity (indirect-function sym)))
                               "unbound"))))
             ((not (boundp sym)) (princ (format "@@X %s\tunbound\n" entry)))
             ((get sym 'standard-value)
              (princ (format "@@X %s\toption %s\n" entry
                             (libsweep-value (default-value sym)))))
             (t (princ (format "@@X %s\tbound\n" entry))))
          (error (princ (format "@@X %s\terror %S\n" entry (car err))))))))
  (princ "@@END\n"))
