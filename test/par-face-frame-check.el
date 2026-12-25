;;; par-face-frame-check.el --- Explicit frame lookup during face updates -*- lexical-binding: t; -*-

(defface par-face-frame-check '((t :foreground "blue")) "Face for frame checks.")

(defvar par-face-frame-check--queries 0)

(defun par-face-frame-check--record-query (&rest _)
  (setq par-face-frame-check--queries (1+ par-face-frame-check--queries)))

(let* ((face 'par-face-frame-check)
       (frame (selected-frame))
       (local (internal-lisp-face-p face frame))
       (global (internal-lisp-face-p face)))
  (advice-add 'frame-live-p :before #'par-face-frame-check--record-query)
  (unwind-protect
      (progn
        (internal-set-lisp-face-attribute face :foreground "red" frame)
        (prin1 (list 'frame-queries par-face-frame-check--queries))
        (terpri))
    (advice-remove 'frame-live-p #'par-face-frame-check--record-query))
  (prin1 (list 'attributes
               (eq local (internal-lisp-face-p face frame))
               (eq global (internal-lisp-face-p face))
               (face-attribute face :foreground frame)
               (face-attribute face :foreground t)
               (get face 'face-modified)))
  (terpri)
  (prin1 (list 'invalid-frame
               (condition-case err
                   (internal-set-lisp-face-attribute face :foreground "green" 'invalid-frame)
                 (wrong-type-argument (list (car err) (cadr err))))
               (face-attribute face :foreground frame)))
  (terpri))
