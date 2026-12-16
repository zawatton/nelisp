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
