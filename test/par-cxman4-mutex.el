;;; par-cxman4-mutex.el --- Mutex queries -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-thread-1.el"
                         (file-name-directory test-file)))
      (dolist (definition
               '("(defun emacs-cc-thread-1--mutex-p"
                 "(defun emacs-cc-thread-1--type-error"
                 "(defun make-mutex (&rest arguments)"
                 "(defun mutex-name (&rest arguments)"))
        (goto-char (point-min))
        (search-forward definition)
        (backward-char (length definition))
        (eval (read (current-buffer)))))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-thread-predicates-1.el"
                         (file-name-directory test-file)))
      (search-forward "(defun mutexp (&rest arguments)")
      (backward-char (length "(defun mutexp (&rest arguments)"))
      (eval (read (current-buffer))))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-census-process-w301.el"
                         (file-name-directory test-file)))
      (dolist (definition
               '("(defun emacs-cc-census-process-w301--check-mutex"
                 "(defun mutex-lock (&rest arguments)"
                 "(defun mutex-unlock (&rest arguments)"))
        (goto-char (point-min))
        (search-forward definition)
        (backward-char (length definition))
        (eval (read (current-buffer)))))))

(prin1 (let ((mutex (make-mutex "cxman4")))
         (list (mutexp mutex) (mutex-name mutex) (mutexp nil))))
(terpri)
(prin1 (mutex-name (make-mutex)))
(terpri)
(prin1 (list (condition-case err (make-mutex "a" "b")
               (error (list (car err) (cdr err))))
             (condition-case err (mutexp)
               (error (list (car err) (cdr err))))
             (condition-case err (mutex-name)
               (error (list (car err) (cdr err))))))
(terpri)
(prin1 (let ((mutex (make-mutex)))
         (list (mutex-lock mutex) (mutex-unlock mutex))))
(terpri)
(prin1 (list (condition-case err (mutex-lock nil)
               (error (list (car err) (cdr err))))
             (condition-case err (mutex-unlock nil)
               (error (list (car err) (cdr err))))
             (condition-case err (mutex-lock)
               (error (list (car err) (cdr err))))
             (condition-case err (mutex-unlock)
               (error (list (car err) (cdr err))))))
(terpri)
