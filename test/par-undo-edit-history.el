;;; par-undo-edit-history.el --- History and replay of public edits -*- lexical-binding: t; -*-

(require 'bytecomp)

(with-temp-buffer
  (buffer-enable-undo)
  (insert "ab")
  (insert "c")
  (goto-char 2)
  (undo-boundary)
  (insert "日本")
  (goto-char 3)
  (undo-boundary)
  (delete-region 3 4)
  (put-text-property 1 2 'face 'bold)
  (undo-boundary)
  (prin1 (list 'mixed buffer-undo-list))
  (terpri)
  (let ((history buffer-undo-list))
    (buffer-disable-undo)
    (primitive-undo 2 history)
    (prin1 (list 'mixed-after (buffer-substring-no-properties (point-min) (point-max))
                 (get-text-property 1 'face) (point)))
    (terpri)))

(with-temp-buffer
  (insert "saved")
  (set-buffer-modified-p nil)
  (buffer-enable-undo)
  (insert "!")
  (let ((history buffer-undo-list))
    (buffer-disable-undo)
    (primitive-undo 1 history))
  (prin1 (list 'modified (buffer-string) (buffer-modified-p)))
  (terpri))

(with-temp-buffer
  (insert "abcdef")
  (buffer-enable-undo)
  (let ((front (copy-marker 2 t))
        (inside (copy-marker 3 nil))
        (moved (copy-marker 4 t))
        (end (copy-marker 5 nil))
        (after (copy-marker 6 t)))
    (delete-region end front)
    (set-marker moved (point-max))
    (let ((history buffer-undo-list))
      (buffer-disable-undo)
      (primitive-undo 1 history))
    (prin1 (list 'markers (buffer-string)
                 (mapcar #'marker-position (list front inside moved end after))))
    (terpri)))

(with-temp-buffer
  (insert "abcdef")
  (buffer-enable-undo)
  (goto-char 2)
  (insert "X")
  (goto-char 7)
  (undo-boundary)
  (insert "Y")
  (undo-boundary)
  (goto-char 1)
  (set-mark 4)
  (let ((transient-mark-mode nil)
        (inhibit-message t)
        (last-command nil))
    (undo '(4)))
  (prin1 (list 'region (buffer-string) (point) (mark)))
  (terpri))

(let ((step (byte-compile
             '(lambda () (funcall (symbol-function 'insert) "x") (delete-region 1 2))))
      (enabled (generate-new-buffer "undo-enabled"))
      (disabled (generate-new-buffer " *undo-disabled*")))
  (unwind-protect
      (progn
        (with-current-buffer enabled (buffer-enable-undo) (funcall step))
        (with-current-buffer disabled (buffer-disable-undo) (funcall step))
        (prin1 (list 'buffer-local
                     (buffer-local-value 'buffer-undo-list enabled)
                     (buffer-local-value 'buffer-undo-list disabled)))
        (terpri)
        (with-current-buffer disabled
          (set-buffer-modified-p nil)
          (prin1 (list 'buffer-modified-local
                       (buffer-modified-p disabled)
                       (buffer-modified-p enabled)))
          (terpri))
        (with-current-buffer enabled
          (let ((original (symbol-function 'insert)))
            (unwind-protect
                (progn
                  (fset 'insert (lambda (&rest _) (funcall original "yz")))
                  (funcall step)
                  (prin1 (list 'redefined (buffer-string) buffer-undo-list))
                  (terpri))
              (fset 'insert original)))))
    (kill-buffer enabled)
    (kill-buffer disabled)))

(with-temp-buffer
  (buffer-enable-undo)
  (let ((step (byte-compile '(lambda () (insert "x")))))
    (unless (byte-code-function-p step)
      (error "Expected a byte-compiled insert"))
    (funcall step)
    (funcall step)
    (prin1 (list 'fixed-insert-amalgamation buffer-undo-list))
    (terpri)))

;;; par-undo-edit-history.el ends here
