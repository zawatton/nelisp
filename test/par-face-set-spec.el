;;; -*- lexical-binding: t; -*-

(let ((frame (selected-frame))
      (child 'par-face-set-spec-child)
      (first 'par-face-set-spec-first)
      (second 'par-face-set-spec-second))
  (make-face first)
  (make-face second)
  (set-face-attribute first nil :foreground "red")
  (set-face-attribute second nil :foreground "blue" :weight 'bold)
  (face-spec-set child
                 '((t (:inherit (par-face-set-spec-first par-face-set-spec-second)
                       :slant italic))))
  (prin1 (list 'spec
               (face-attribute child :inherit frame)
               (face-attribute child :foreground frame t)
               (face-attribute child :weight frame t)
               (face-attribute child :slant frame)
               (face-attribute child :slant t)))
  (terpri)
  (set-face-attribute child nil :foreground "green")
  (set-face-attribute child frame :foreground 'unspecified)
  (set-face-attribute child t :slant 'reset)
  (prin1 (list 'stores
               (face-attribute child :foreground frame)
               (face-attribute child :foreground frame t)
               (face-attribute child :foreground t)
               (face-attribute child :slant frame)
               (face-attribute child :slant t)))
  (terpri)
  (face-spec-set child '((t (:inherit (par-face-set-spec-second)))))
  (prin1 (list 'recalc
               (face-attribute child :foreground frame t)
               (face-attribute child :slant frame)
               (face-attribute child :foreground t)
               (face-attribute child :slant t)))
  (terpri)
  (prin1 (list 'invalid-frame
               (condition-case err
                   (progn (set-face-attribute child 'no-frame :weight 'light) nil)
                 (wrong-type-argument (cadr err)))))
  (terpri))
