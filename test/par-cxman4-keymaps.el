;;; par-cxman4-keymaps.el --- Keymap manual parity samples -*- lexical-binding: t; -*-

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
