;;; par-keymap-substitute-oldmap.el --- Substitution through a live OLDMAP -*- lexical-binding: t; -*-

(let* ((target (make-sparse-keymap))
       (oldmap (make-sparse-keymap))
       (item '(menu-item "Item" par-keymap-old)))
  (autoload 'par-keymap-unavailable "par-keymap-nonexistent-library" nil nil 'keymap)
  ;; The first binding is visited before the embedded keymap is autoloaded.
  (setcdr oldmap (list (cons 'item item) 'par-keymap-unavailable))
  (define-key target [unrelated] 'par-keymap-old)
  (prin1
   (list (condition-case e
             (substitute-key-definition 'par-keymap-old 'par-keymap-new target oldmap)
           (file-error (quote missing-library)) (error (car e)))
         (lookup-key oldmap [item])
         (lookup-key target [item])
         (lookup-key target [unrelated])))
  (terpri))
