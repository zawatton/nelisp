;;; -*- lexical-binding: t; -*-

(let ((face 'par-init-face-defaults)
      (frame (selected-frame)))
  (custom-declare-face face '((t :inherit default :foreground "red")) nil)
  (internal-set-lisp-face-attribute face :foreground 'unspecified t)
  (internal-set-lisp-face-attribute face :underline 'reset t)
  (prin1 (list 'defaults
               (internal-get-lisp-face-attribute face :foreground t)
               (aref (cdr (gethash face face--new-frame-defaults)) 9)
               (internal-get-lisp-face-attribute face :underline t)
               (internal-get-lisp-face-attribute face :foreground frame)))
  (terpri)
  (internal-merge-in-global-face face frame)
  (prin1 (list 'merged
               (aref (gethash face (frame--face-hash-table frame)) 9)
               (internal-get-lisp-face-attribute face :inherit frame)))
  (terpri)
  (let* ((table (frame--face-hash-table frame))
         (original (gethash face table))
         (replacement (copy-sequence original))
         (child (make-face 'par-init-face-child)))
    ;; The replacement inherits CHILD only on this frame.
    (aset replacement 16 child)
    (aset replacement 9 "blue")
    (unwind-protect
        (progn
          (puthash face replacement table)
          (internal-set-lisp-face-attribute face :weight 'bold frame)
          (prin1 (list 'local-table
                       (face-attribute face :foreground frame)
                       (aref replacement 5)
                       (aref original 5)))
          (terpri)
          (prin1
           (list 'inheritance
                 (condition-case err
                     (internal-set-lisp-face-attribute child :inherit face frame)
                   (error (car err)))
                 (internal-set-lisp-face-attribute child :inherit face t)))
          (terpri)
          (prin1 (list 'reset
                       (eq replacement (internal-make-lisp-face face frame))
                       (aref replacement 5)
                       (internal-get-lisp-face-attribute face :underline t)))
          (terpri))
      (puthash face original table))))
