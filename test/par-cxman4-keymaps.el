;;; par-cxman4-keymaps.el --- Keymap manual parity samples -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                         (file-name-directory test-file)))
      (dolist (name '(nelisp--prn-contains-char-table-p
                      nelisp--prn-emacs-char-table
                      nelisp--prn-object
                      prin1-to-string))
        (goto-char (point-min))
        (search-forward (format "(defun %s " name))
        (backward-char (length (format "(defun %s " name)))
        (eval (read (current-buffer)))))))

(when (fboundp 'nelisp-stdlib-sparse-keymap-install)
  (nelisp-stdlib-sparse-keymap-install))

(let ((map (make-sparse-keymap)))
  (define-key map [foo] (make-sparse-keymap))
  (define-key map [foo bar] 'forward-char)
  (prin1 (list (lookup-key map [foo bar])
               (lookup-key map [foo baz])
               (lookup-key map [foo])
               (lookup-key nil [foo])
               (condition-case err (lookup-key map)
                 (error (list (car err) (cdr err))))
               (condition-case err (define-key map [other])
                 (error (list (car err) (cdr err))))))
  (terpri))

(prin1 (list (make-sparse-keymap)
             (make-sparse-keymap nil)
             (make-sparse-keymap "prompt")
             (condition-case err (make-sparse-keymap nil nil)
               (error (list (car err) (cdr err))))))
(terpri)

(prin1 (mapcar #'prin1-to-string
               (list (make-keymap)
                     (make-keymap "prompt")
                     (condition-case err (make-keymap nil nil)
                       (error (list (car err) (cdr err)))))))
(terpri)

(prin1
 (list (string-to-list (kbd "C-x C-f"))
       (string-to-list (kbd "RET"))
       (string-to-list (kbd "λ"))
       (condition-case err (kbd nil)
         (error (list (car err) (cdr err))))))
(terpri)

(prin1 (list (event-convert-list '(control ?a))
             (event-convert-list '(control meta ?a))
             (event-convert-list '(control ?λ))
             (condition-case err (event-convert-list)
               (error (list (car err) (cdr err))))))
(terpri)

(prin1 (list (keymapp (make-sparse-keymap))
             (keymapp nil)
             (keymapp "not a keymap")
             (condition-case err (keymapp)
               (error (list (car err) (cdr err))))))
(terpri)

(let ((map (make-sparse-keymap)))
  (define-key map (kbd "C-c x") 'forward-char)
  (prin1 (list (keymap-lookup map "C-c x")
               (keymap-lookup map "C-c z")
               (keymap-lookup map "C-c")
               (condition-case err (keymap-lookup map)
                 (error (list (car err) (cdr err))))))
  (terpri))
