;;; probe.el --- load one library and describe it  -*- lexical-binding: t; -*-
;; Run identically by GNU Emacs and the standalone runtime.  Environment:
;; LS_LIB (library name), LS_HOW (require|load), LS_NAMES (file holding a
;; list of "f:NAME" / "v:NAME" strings).  Everything printed between
;; @@BEGIN and @@LOADED is what loading the library said.
(defun libsweep-flat (string)
  (mapconcat #'identity (split-string string "\n") "\\n"))

(let* ((lib (getenv "LS_LIB"))
       (how (getenv "LS_HOW"))
       (names (with-temp-buffer
                (insert-file-contents (getenv "LS_NAMES"))
                (goto-char (point-min))
                (read (current-buffer))))
       (result "ok"))
  ;; The two markers around the load go through `message': GNU buffers its
  ;; stdout, so anything else would let messages escape the bracket.
  (message "@@BEGIN")
  (condition-case err
      (if (equal how "require")
          (require (intern lib))
        (load lib nil nil))
    (error (setq result (prin1-to-string err))))
  (message "@@LOADED %s" result)
  (dolist (entry names)
    (let ((sym (intern (substring entry 2)))
          (print-circle t)
          (print-level 6)
          (print-length 20))
      (if (eq (aref entry 0) ?v)
          (progn (princ "@@N ") (princ entry)
                 (princ (if (boundp sym) " bound\n" " unbound\n")))
        (princ "@@N ") (princ entry)
        (if (not (fboundp sym))
            (princ " unbound\n")
          (princ " bound\n")
          (condition-case err
              (when (commandp sym)
                (princ "@@C ") (princ entry) (princ " iform=")
                (princ (libsweep-flat (prin1-to-string (interactive-form sym))))
                (princ "\n@@C ") (princ entry) (princ " arity=")
                (prin1 (func-arity (indirect-function sym)))
                (princ "\n"))
            (error (princ "@@C ") (princ entry) (princ " error=")
                   (prin1 (car err)) (princ "\n")))))))
  (let ((extra (getenv "LS_EXTRA")))
    (unless (member extra '(nil ""))
      (condition-case err
          (load extra nil t t)
        (error (princ (format "@@X extra-error\t%S\n" err))))))
  (princ "@@END\n"))
