;;; par-cxman4-keymap-convenience.el --- Keymap set/unset parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (defvar nelisp-stdlib-sparse-keymap--keymap-set-implementation
      (symbol-function 'keymap-set))
    (defvar nelisp-stdlib-sparse-keymap--keymap-unset-implementation
      (symbol-function 'keymap-unset))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../lisp/nelisp-stdlib-sparse-keymap.el"
                         (file-name-directory test-file)))
      (dolist (name '("keymap-set" "keymap-unset"))
        (goto-char (point-min))
        (search-forward (concat "(defun " name " ("))
        (backward-char (length (concat "(defun " name " (")))
        (eval (read (current-buffer)))))))

(prin1 (let ((map (make-sparse-keymap)))
         (list (keymap-set map "C-c x" 'ignore)
               (lookup-key map (kbd "C-c x")))))
(terpri)
(prin1 (let ((map (make-sparse-keymap)))
         (list (keymap-set map "C-c λ" 'forward-char)
               (lookup-key map (kbd "C-c λ"))
               (condition-case err (keymap-set map "" nil)
                 (error (list (car err) (cdr err)))))))
(terpri)
(prin1 (let ((map (make-sparse-keymap)))
         (keymap-set map "C-a" 'ignore)
         (list (keymap-unset map "C-a")
               (lookup-key map (kbd "C-a"))
               (keymap-set map "C-a" 'ignore)
               (keymap-unset map "C-a" t)
               (condition-case err (keymap-set map "C-b")
                 (error (list (car err) (cdr err))))
               (condition-case err (keymap-unset map)
                 (error (list (car err) (cdr err)))))))
(terpri)
