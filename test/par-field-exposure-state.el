;;; par-field-exposure-state.el --- field cache exposure parity  -*- lexical-binding: t; -*-

(setq print-escape-newlines t)

;; Repeatedly publishing a live plist must preserve intervening mutations.
(prin1
 (with-temp-buffer
   (insert "abcdef") (goto-char 4)
   (put-text-property 1 7 'face 'bold)
   (put-text-property 3 5 'field nil)
   (let ((live (text-properties-at 3)))
     (setcar (cdr (memq 'field live)) 'editable)
     (let ((first (list (line-beginning-position) (line-end-position))))
       (text-properties-at 3)
       (list 'field-republished first
             (list (line-beginning-position) (line-end-position)))))))
(terpri)

;; The quiet path still marks a real property change without hooks or undo.
(prin1
 (with-temp-buffer
   (insert "abc")
   (let ((inhibit-read-only t) (inhibit-modification-hooks t) (buffer-undo-list t))
     (set-buffer-modified-p nil)
     (let ((changed (list (put-text-property 1 3 'fontified t)
                          (buffer-modified-p))))
       (set-buffer-modified-p nil)
       (list 'quiet-property-put changed
             (list (put-text-property 1 3 'fontified t) (buffer-modified-p)))))))
(terpri)

;; Keeping the single-property key must preserve public returns and notifications.
(prin1
 (with-temp-buffer
   (insert "abc")
   (set-buffer-modified-p nil)
   (let* ((events nil)
          (after-change-functions
           (list (lambda (beg end old) (push (list beg end old) events))))
          (changed (list (put-text-property 1 3 'face 'bold)
                         (buffer-modified-p) (nreverse events))))
     (setq events nil)
     (set-buffer-modified-p nil)
     (list 'property-put-contract changed
           (list (put-text-property 1 3 'face 'bold)
                 (buffer-modified-p) events)
           (let ((text (copy-sequence "abc")))
             (list (put-text-property 0 3 'face 'bold text)
                   (put-text-property 1 2 'field 'editable text)
                   (get-text-property 1 'field text)))))))
(terpri)

;; A child created after base exposure sees direct live-plist mutation.
(prin1
 (with-temp-buffer
   (insert "abcdef") (goto-char 4)
   (put-text-property 1 7 'face 'bold)
   (put-text-property 3 5 'field nil)
   (let ((live (text-properties-at 3)))
     (setcar (cdr (memq 'field live)) 'editable)
     (let ((child (make-indirect-buffer (current-buffer) " *par-field-live-late-child*")))
       (unwind-protect
           (list 'field-indirect-late
                 (list (line-beginning-position) (line-end-position))
                 (with-current-buffer child
                   (goto-char 4)
                   (list (line-beginning-position) (line-end-position))))
         (kill-buffer child))))))
(terpri)

;; Erasing an overlay field/category keeps field motion correct after reuse.
(prin1
 (with-temp-buffer
   (insert "abcdef") (goto-char 4)
   (let ((category (make-symbol "erase-field-category")))
     (put category 'field 'editable)
     (let ((field (make-overlay 3 5)) (categorized (make-overlay 3 5)))
       (overlay-put field 'field 'editable)
       (overlay-put categorized 'category category)
       (list 'erase-field-overlays
             (progn (erase-buffer) (list (line-beginning-position) (line-end-position)))
             (progn (insert "abcdef") (goto-char 4)
                    (list (line-beginning-position) (line-end-position))))))))
(terpri)
