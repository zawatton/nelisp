;;; par-cxman4-process-environment.el --- Environment parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-callproc.el"
                         (file-name-directory test-file)))
      (dolist (definition
               '("(defun emacs-callproc-getenv"
                 "(defun getenv (&rest arguments)"
                 "(defun setenv (&rest arguments)"))
        (goto-char (point-min))
        (search-forward definition)
        (backward-char (length definition))
        (eval (read (current-buffer)))))))

(prin1 (let ((process-environment (copy-sequence process-environment)))
         (setenv "NELISP_CXMAN4_TEST" "alpha")
         (list (list (getenv "NELISP_CXMAN4_TEST")
                     (getenv "NELISP_CXMAN4_TEST" nil)
                     (condition-case err (getenv "NELISP_CXMAN4_TEST" nil nil)
                       (error (list (car err) (cdr err)))))
               (list (setenv "NELISP_CXMAN4_TEST" "beta")
                     (progn (setenv "NELISP_CXMAN4_TEST" nil)
                            (getenv "NELISP_CXMAN4_TEST"))
                     (condition-case err (setenv)
                       (error (list (car err) (cdr err))))))))
(terpri)
