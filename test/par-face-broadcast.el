;;; par-face-broadcast.el --- Existing face attribute broadcasts -*- lexical-binding: t; -*-

(defface par-face-broadcast '((t :foreground "blue")) "Face for broadcast checks.")
(put 'par-face-broadcast-alias 'face-alias 'par-face-broadcast)

(defvar par-face-broadcast--calls nil)

(defun par-face-broadcast--record-call (_face _attr _value &optional frame)
  (push (cond ((eq frame 0) 'all)
              ((eq frame t) 'defaults)
              (t 'frame))
        par-face-broadcast--calls))

(let* ((face 'par-face-broadcast)
       (alias 'par-face-broadcast-alias)
       (frame (selected-frame))
       (local (internal-lisp-face-p face frame))
       (global (internal-lisp-face-p face)))
  (advice-add 'internal-set-lisp-face-attribute :before
              #'par-face-broadcast--record-call)
  (unwind-protect
      (set-face-attribute alias nil :foreground "red")
    (advice-remove 'internal-set-lisp-face-attribute
                   #'par-face-broadcast--record-call))
  (prin1 (list 'broadcast (reverse par-face-broadcast--calls)
               (eq local (internal-lisp-face-p face frame))
               (eq global (internal-lisp-face-p face))
               (face-attribute face :foreground frame)
               (face-attribute face :foreground t)
               (get face 'face-modified)))
  (terpri)
  (set-face-attribute alias t :foreground 'unspecified)
  (face-spec-set alias '((t :weight bold)))
  (prin1 (list 'recalculated
               (face-attribute face :foreground frame)
               (face-attribute face :foreground t)
               (face-attribute face :weight frame)
               (face-attribute face :weight t)
               (get face 'face-modified)))
  (terpri))
