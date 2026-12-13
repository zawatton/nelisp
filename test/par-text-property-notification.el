;;; par-text-property-notification.el --- Property side effects -*- lexical-binding: t; -*-

(dolist (mode '(quiet hooked inhibited))
  (with-temp-buffer
    (insert "abcdef")
    (set-buffer-modified-p nil)
    (buffer-enable-undo)
    (let (changes)
      (unless (eq mode 'quiet)
        (add-hook 'before-change-functions
                  (lambda (&rest args) (push (cons 'before args) changes)) nil t)
        (add-hook 'after-change-functions
                  (lambda (&rest args) (push (cons 'after args) changes)) nil t))
      (let ((inhibit-modification-hooks (eq mode 'inhibited)))
        (put-text-property 2 4 'face 'bold)
        (add-text-properties 4 6 '(face italic))
        (put-text-property 2 4 'face 'bold))
      (prin1 (list mode (buffer-modified-p) buffer-undo-list
                   (nreverse changes)
                   (get-text-property 2 'face)
                   (get-text-property 5 'face)))
      (terpri))))

;; A previous hook-bearing buffer cannot permanently tax unrelated buffers.
;; A category in this buffer can also acquire a hook after it was installed.
(with-temp-buffer
  (insert "abcdef")
  (let ((category (make-symbol "par-property-category"))
        calls)
    (put-text-property 4 6 'category category)
    (put category 'modification-hooks
         (list (lambda (&rest args) (push args calls))))
    (put-text-property 1 3 'face 'bold)
    (put-text-property 4 6 'face 'bold)
    (let ((inhibit-modification-hooks t))
      (add-text-properties 4 6 '(mouse-face highlight)))
    (prin1 (list 'category calls (get-text-property 4 'mouse-face)))
    (terpri)))
