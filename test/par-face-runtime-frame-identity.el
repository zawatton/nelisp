;;; par-face-runtime-frame-identity.el --- Validate frames in face setters -*- lexical-binding: t; -*-

(defface par-face-runtime-frame-identity '((t :foreground "blue"))
  "Face with a separate frame-local definition.")

(let* ((face 'par-face-runtime-frame-identity)
       (frame (selected-frame))
       (local (internal-lisp-face-p face frame))
       (global (internal-lisp-face-p face)))
  (dolist (candidate '(((nemacs-frame . t) (backend . stub) (dead . nil))
                       ((not-a-frame . t) . tail)))
    (prin1 (list 'invalid-frame
                 (condition-case err
                     (internal-set-lisp-face-attribute face :foreground "green" candidate)
                   (wrong-type-argument (list (car err) (cadr err)))
                   (error (car err)))))
    (terpri))
  (internal-set-lisp-face-attribute face :foreground "red" frame)
  (prin1 (list 'live-frame
               (eq local (internal-lisp-face-p face frame))
               (eq global (internal-lisp-face-p face))
               (face-attribute face :foreground frame)
               (face-attribute face :foreground t)
               (get face 'face-modified)))
  (terpri))
