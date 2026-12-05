;;; par-embark-load-keymap.el --- Exercise keymap operations used at load time -*- lexical-binding: t; -*-

(dolist (key '("" "C-abc" "a  b" "M-C-x" "<broken" "C-x x"))
  (prin1
   (list key
         (condition-case err (key-valid-p key) (error err))
         (condition-case err
             (keymap-set (make-sparse-keymap) key 'ignore)
           (error err))))
  (terpri))

(let* ((parent (define-keymap "x" 'parent-command))
       (map (define-keymap :parent parent))
       (menu (list 'menu-item "Fixture" 'ignore :help "Fixture help")))
  (define-key map [remap forward-char] 'backward-char)
  (define-key map [?p] 'ignore)
  (define-key map [?m] menu)
  (define-key map [?x] nil)
  (prin1
   (list (eq (keymap-parent map) parent)
         (lookup-key parent [?x])
         (lookup-key map [?x])
         (lookup-key map [remap forward-char])
         (lookup-key map [remap backward-char])
         (condition-case err (define-key map [?p ?q] 'ignore) (error err))
         (lookup-key map [?p])
         (lookup-key map [?m])
         (cdr (assq ?m (cdr map)))))
  (terpri)
  (define-key map [?x] nil t)
  (prin1 (lookup-key map [?x]))
  (terpri))
