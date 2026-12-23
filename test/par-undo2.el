;;; par-undo2.el --- Undo recording through ordinary edits -*- lexical-binding: t; -*-

(defun undo2-test-edit (state)
  (with-temp-buffer
    (insert "abcd")
    (goto-char 3)
    (buffer-enable-undo)
    (set-buffer-modified-p t)
    (pcase state
      ('disabled (buffer-disable-undo))
      ('first-change (set-buffer-modified-p nil))
      ('boundary (insert "x") (undo-boundary))
      ('boundary-point (insert "x") (undo-boundary) (goto-char 2))
      ('adjacent (insert "x"))
      ('nonadjacent (insert "x") (goto-char 2))
      ('properties (let ((buffer-undo-list t))
                     (put-text-property 2 4 'face 'bold)))
      ('read-only (setq buffer-read-only t))
      ('before-error
       (add-hook 'before-change-functions (lambda (&rest _) (error "before")) nil t))
      ('after-error
       (add-hook 'after-change-functions (lambda (&rest _) (error "after")) nil t)))
    (let ((result
           (condition-case err
               (progn
                 (if (eq state 'empty)
                     (insert "" "")
                   (insert "y")
                   (delete-char -1))
                 'ok)
             (buffer-read-only (car err))
             (error (error-message-string err)))))
      (list state result (buffer-substring-no-properties (point-min) (point-max))
            (point) (buffer-modified-p)
            (mapcar (lambda (pos) (get-text-property pos 'face))
                    (number-sequence (point-min) (1- (point-max))))
            (if (listp buffer-undo-list)
                (mapcar (lambda (entry)
                          (if (and (consp entry) (markerp (car entry)))
                              (cons 'marker (cdr entry))
                            entry))
                        buffer-undo-list)
              buffer-undo-list)))))

(dolist (state '(ordinary disabled empty first-change boundary boundary-point adjacent nonadjacent properties
                          read-only before-error after-error))
  (prin1 (undo2-test-edit state))
  (terpri))

(with-temp-buffer
  (insert "abcd")
  (goto-char 3)
  (buffer-enable-undo)
  (let ((buffer-undo-list nil))
    (insert "x")
    (delete-char -1)
    (prin1 (list 'dynamic buffer-undo-list)))
  (prin1 (list 'restored buffer-undo-list))
  (terpri))

;; A compiled caller should see advice installed after it was compiled.
(let ((edit (byte-compile (lambda (insert-name delete-name)
                            (funcall insert-name "x")
                            (funcall delete-name -1))))
      calls
      (insert-advice nil)
      (delete-advice nil))
  (setq insert-advice (lambda (&rest _) (push 'insert calls))
        delete-advice (lambda (&rest _) (push 'delete-char calls)))
  (with-temp-buffer
    (unwind-protect
        (progn
          (advice-add 'insert :before insert-advice)
          (advice-add 'delete-char :before delete-advice)
          (funcall edit 'insert 'delete-char))
      (advice-remove 'insert insert-advice)
      (advice-remove 'delete-char delete-advice))
    (prin1 (list 'advice (nreverse calls) (point) (buffer-string)))
    (terpri)))

(with-temp-buffer
  (insert "abcdef")
  (goto-char 5)
  (buffer-enable-undo)
  (let ((keep (copy-marker 4)))
    (delete-region 2 5)
    (prin1 (list 'markers (marker-position keep)
                 (mapcar (lambda (record)
                           (if (markerp (car-safe record))
                               (cons 'marker (cdr record))
                             record))
                         buffer-undo-list)))
    (terpri)))

(princ "undo2 complete\n")
