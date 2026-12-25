;;; par-keymap-sorted-live.el --- Sorted traversal before and after parent resolution -*- lexical-binding: t; -*-

(let ((map (make-sparse-keymap))
      (parent (make-sparse-keymap))
      visited)
  (define-key map [3] 'third)
  (define-key map [1] 'first)
  (define-key parent [2] 'second)
  (set-keymap-parent map parent)
  (map-keymap-sorted (lambda (event _) (push event visited)) map)
  (prin1 (nreverse visited))
  (terpri))

(let ((map (make-sparse-keymap)) visited)
  (autoload 'par-keymap-unavailable "par-keymap-nonexistent-library" nil nil 'keymap)
  (setcdr map (list '(2 . second) 'par-keymap-unavailable))
  (prin1 (list (map-keymap-internal #'ignore map)
               (condition-case e
                   (map-keymap-sorted (lambda (event _) (push event visited)) map)
                 (file-error (quote missing-library)) (error (car e)))
               visited))
  (terpri))
