;;; par-cxman4-keymap-parent.el --- Keymap parents and copying -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (defvar nelisp-stdlib-sparse-keymap--set-parent-implementation
      (symbol-function 'set-keymap-parent))
    (defvar nelisp-stdlib-sparse-keymap--parent-implementation
      (symbol-function 'keymap-parent))
    (defvar nelisp-stdlib-sparse-keymap--copy-implementation
      (symbol-function 'copy-keymap))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../lisp/nelisp-stdlib-sparse-keymap.el"
                         (file-name-directory test-file)))
      (dolist (name '("keymap-parent" "set-keymap-parent" "copy-keymap"))
        (goto-char (point-min))
        (search-forward (concat "(defun " name " ("))
        (backward-char (length (concat "(defun " name " (")))
        (eval (read (current-buffer)))))))

(prin1 (let ((parent (make-sparse-keymap))
             (child (make-sparse-keymap)))
         (list (set-keymap-parent child parent)
               (eq (keymap-parent child) parent)
               (set-keymap-parent child nil)
               (keymap-parent child)
               (keymap-parent parent))))
(terpri)
(prin1 (let ((map (make-sparse-keymap)))
         (define-key map (kbd "C-c x") 'ignore)
         (let ((copy (copy-keymap map)))
           (list (keymapp copy)
                 (eq (lookup-key copy (kbd "C-c x")) 'ignore)
                 (condition-case err (copy-keymap nil)
                   (error (list (car err) (cdr err))))))))
(terpri)
(prin1 (list (condition-case err (set-keymap-parent)
               (error (list (car err) (cdr err))))
             (condition-case err (keymap-parent)
               (error (list (car err) (cdr err))))
             (condition-case err (copy-keymap nil nil)
               (error (list (car err) (cdr err))))) )
(terpri)
