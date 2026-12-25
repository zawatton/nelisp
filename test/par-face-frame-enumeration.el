;;; par-face-frame-enumeration.el --- Frame enumeration inside a face broadcast -*- lexical-binding: t; -*-

(defface par-face-frame-enumeration '((t :foreground "blue"))
  "Existing face with a frame-local foreground.")

(defvar par-face-frame-enumeration--calls 0)

(defun par-face-frame-enumeration--record (&rest _)
  (setq par-face-frame-enumeration--calls
        (1+ par-face-frame-enumeration--calls)))

(let ((face 'par-face-frame-enumeration)
      (frame (selected-frame)))
  (advice-add 'frame-list :before #'par-face-frame-enumeration--record)
  (unwind-protect
      (set-face-attribute face nil :foreground "red")
    (advice-remove 'frame-list #'par-face-frame-enumeration--record))
  (prin1 (list 'broadcast par-face-frame-enumeration--calls
               (face-attribute face :foreground frame)
               (face-attribute face :foreground t)
               (get face 'face-modified)))
  (terpri)
  (let ((provider (symbol-function 'frame-list)))
    (unwind-protect
        (progn
          (fset 'frame-list (lambda () nil))
          (set-face-attribute face nil :foreground "green"))
      (fset 'frame-list provider)))
  (prin1 (list 'replaced-frame-list
               (face-attribute face :foreground frame)
               (face-attribute face :foreground t)))
  (terpri)
  (let ((frames (frame-list)))
    (setcar frames nil)
    (prin1 (list 'fresh-frame-list (memq nil (frame-list))
                 (and (memq frame (frame-list)) t)))
    (terpri)))
