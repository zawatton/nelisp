;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "x日ab語yz")
  (put-text-property 2 6 'face 'bold)
  (narrow-to-region 2 7)
  (prin1 (list (get-text-property 2 'face) (get-text-property 5 'face)
               (get-text-property 6 'face) (get-text-property 7 'face)
               (get-text-property 3 'face (current-buffer))))
  (terpri)
  (put-text-property 3 4 'face 'italic)
  (prin1 (list (get-text-property 3 'face) (get-text-property 4 'face)))
  (terpri)
  (goto-char 3)
  (insert "本")
  (delete-region 4 5)
  (prin1 (list (get-text-property 2 'face) (get-text-property 4 'face)
               (get-text-property 5 'face)
               (let ((s (propertize "東ab" 'face 'bold)))
                 (get-text-property 0 'face s))))
  (terpri))

(with-temp-buffer
  (insert "甲abc乙def")
  (put-text-property 2 8 'face 'bold)
  (let ((clone (clone-indirect-buffer " prim1-shared-properties" nil)))
    (unwind-protect
        (progn
          (with-current-buffer clone
            (narrow-to-region 3 8)
            (prin1 (get-text-property 5 'face))
            (terpri))
          (put-text-property 4 6 'face 'italic)
          (with-current-buffer clone
            (prin1 (mapcar (lambda (pos) (get-text-property pos 'face))
                           '(3 4 5 6 7)))
            (terpri)))
      (kill-buffer clone))))
