;;; par-primitive-buffer-edits.el --- GNU edit and line primitive parity  -*- lexical-binding: t; -*-

(defun par-primitive-result (thunk)
  (condition-case err
      (funcall thunk)
    (error (car err))))

(defvar par-primitive-events nil)
(setq print-escape-newlines t)

(defun par-primitive-before (beg end)
  (push (list 'before beg end) par-primitive-events))

(defun par-primitive-after (beg end old-length)
  (push (list 'after beg end old-length) par-primitive-events))

(defun par-primitive-overlay (overlay after beg end &optional old-length)
  (push (list (overlay-get overlay 'tag) after beg end old-length)
        par-primitive-events))

(prin1
 (with-temp-buffer
   (insert "abc")
   (goto-char 2)
   (setq buffer-read-only t)
   (list 'read-only
         (par-primitive-result (lambda () (insert "x")))
         (par-primitive-result (lambda () (insert-char ?x)))
         (par-primitive-result (lambda () (insert-before-markers "x")))
         (par-primitive-result (lambda () (delete-char 1)))
         (par-primitive-result (lambda () (delete-region 2 3)))
         (let ((inhibit-read-only t))
           (insert "x")
           (delete-char -1)
           (insert-before-markers "y")
           (delete-region 2 3)
           (buffer-string)))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "abc")
   (put-text-property 2 3 'read-only 'locked)
   (goto-char 3)
   (list 'text-read-only
         (par-primitive-result (lambda () (insert "x")))
         (par-primitive-result (lambda () (delete-char -1)))
         (par-primitive-result (lambda () (delete-region 2 3)))
         (let ((inhibit-read-only '(unrelated)))
           (par-primitive-result (lambda () (delete-char -1))))
         (let ((inhibit-read-only '(locked)))
           (delete-char -1)
           (buffer-string)))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "abc")
   (goto-char 2)
   (let ((before-change-functions '(par-primitive-before))
         (after-change-functions '(par-primitive-after))
         (par-primitive-events nil))
     (insert "x" "q")
     (delete-char -1)
     (insert-char ?z 2)
     (delete-region 1 2)
     (let ((inhibit-modification-hooks t))
       (insert "w")
       (delete-char -1))
     (list 'hooks (nreverse par-primitive-events) (buffer-string)))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "abcd")
   (let ((front (make-overlay 2 3)) (behind (make-overlay 3 4))
         (par-primitive-events nil))
     (overlay-put front 'tag 'front)
     (overlay-put front 'insert-in-front-hooks '(par-primitive-overlay))
     (overlay-put behind 'tag 'behind)
     (overlay-put behind 'insert-behind-hooks '(par-primitive-overlay))
     (goto-char 2)
     (insert "x")
     (goto-char (overlay-end behind))
     (insert-before-markers "y")
     (list 'overlay (nreverse par-primitive-events) (buffer-string)))))
(terpri)

(prin1
 (with-temp-buffer
   (setq buffer-undo-list nil)
   (insert "abc")
   (delete-char -1)
   (insert-char ?z 2)
   (insert-before-markers "w")
   (delete-region 1 2)
   (list 'undo buffer-undo-list (buffer-string))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "abc")
   (goto-char 2)
   (let ((left (copy-marker 1))
         (before (copy-marker 2))
         (after (copy-marker 2 t))
         (right (copy-marker 3)))
     (insert "x")
     (let ((first (mapcar #'marker-position (list left before after right))))
       (goto-char 2)
       (insert-before-markers "y")
       (list 'markers first
             (mapcar #'marker-position (list left before after right))
             (mapcar #'marker-insertion-type (list left before after right))
             (buffer-string))))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "甲\t𐐷\n乙")
   (goto-char 4)
   (list 'multibyte (point) (current-column)
         (buffer-substring-no-properties (copy-marker 2) 4)
         (line-beginning-position) (line-end-position)
         (forward-line) (point) (move-to-column 2) (point)
         (let ((indent-tabs-mode nil)) (indent-to 4))
         (buffer-string))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "aa\nbb\ncc\n")
   (narrow-to-region 2 8)
   (goto-char 3)
   (let ((bad (par-primitive-result (lambda () (delete-region 1 3))))
         (slice (buffer-substring-no-properties 2 5)))
     (insert "x")
     (delete-char -1)
     (list 'narrow bad slice
           (point-min) (point-max) (line-beginning-position) (line-end-position)
           (line-beginning-position 2) (line-end-position 2)
           (forward-line 3) (point)
           (forward-line) (point)))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "abcdef\nxyz")
   (put-text-property 3 5 'field 'editable)
   (goto-char 4)
   (list 'field (get-text-property (point) 'field)
         (line-beginning-position) (line-end-position)
         (let ((inhibit-field-text-motion t))
           (list (line-beginning-position) (line-end-position)))
         (forward-line) (point))))
(terpri)

(prin1
 (with-temp-buffer
   (set-buffer-modified-p nil)
   (let ((before (buffer-chars-modified-tick)))
     (insert "")
     (let ((empty (list (buffer-modified-p) (- (buffer-chars-modified-tick) before))))
       (insert "x")
       (let ((added (list (buffer-modified-p) (- (buffer-chars-modified-tick) before))))
         (delete-char -1)
         (list 'modified empty added
               (buffer-modified-p) (- (buffer-chars-modified-tick) before)))))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "abcde\n12345")
   (put-text-property 2 5 'field 'first)
   (put-text-property 7 9 'field 'second)
   (goto-char 5)
   (list 'field-next-line (line-beginning-position 2) (line-end-position 2))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "abcdef")
   (overlay-put (make-overlay 3 5) 'field 'editable)
   (goto-char 4)
   (list 'overlay-field (line-beginning-position) (line-end-position))))
(terpri)

(prin1
 (with-temp-buffer
   (list 'arity (insert) (insert-before-markers)
         (par-primitive-result (lambda () (insert nil)))
         (par-primitive-result (lambda () (insert-before-markers nil)))
         (par-primitive-result (lambda () (insert "x" 'invalid)))
         (buffer-string))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "甲x")
   (let ((before-change-functions '(par-primitive-before))
         (after-change-functions '(par-primitive-after))
         (par-primitive-events nil)
         (step (byte-compile
                '(lambda ()
                   (insert "y" "z")
                   (delete-region 2 3)
                   (let ((indent-tabs-mode nil)) (indent-to 5))
                   (list (current-column) (line-end-position) (buffer-string))))))
     (list 'bytecode (funcall step) (nreverse par-primitive-events)))))
(terpri)

;; Warm a negative field-presence result before changing each property store.
(prin1
 (with-temp-buffer
   (insert "abcdef")
   (put-text-property 1 7 'face 'bold)
   (goto-char 4)
   (let ((plain (list (line-beginning-position) (line-end-position))))
     (put-text-property 3 5 'field 'editable)
     (let ((field (list (line-beginning-position) (line-end-position))))
       (remove-text-properties 1 7 '(field nil))
       (let ((cleared (list (line-beginning-position) (line-end-position))))
         (overlay-put (make-overlay 3 5) 'field 'overlay)
         (list 'field-presence plain field cleared
               (list (line-beginning-position) (line-end-position))
               (let ((inhibit-field-text-motion t))
                 (list (line-beginning-position) (line-end-position)))))))))
(terpri)

(prin1
 (with-temp-buffer
   (insert "abcdef")
   (goto-char 4)
   (let ((category (make-symbol "line-field-category")))
     (put-text-property 3 5 'category category)
     (let ((plain (list (line-beginning-position) (line-end-position))))
       (put category 'field 'editable)
       (list 'field-category plain
             (line-beginning-position) (line-end-position))))))
(terpri)

;; Field presence cache mutation and fallback coverage.
(prin1
 (with-temp-buffer
   (insert "abcdef") (goto-char 4)
   (put-text-property 1 7 'face 'bold)
   (put-text-property 3 5 'field nil)
   (let ((live (text-properties-at 3)) (plain (list (line-beginning-position) (line-end-position))))
     (setcar (cdr (memq 'field live)) 'editable)
     (list 'field-live-plist plain (list (line-beginning-position) (line-end-position)))))) (terpri)
(prin1
 (with-temp-buffer
   (insert "abcdef") (goto-char 4)
   (let ((other (generate-new-buffer " *par-primitive-overlay-source*")))
     (unwind-protect
         (let ((plain (list (line-beginning-position) (line-end-position))) ov)
           (with-current-buffer other
             (insert "abcdef")
             (setq ov (make-overlay 3 5))
             (overlay-put ov 'field 'editable))
           (move-overlay ov 3 5 (current-buffer))
           (list 'field-moved-overlay plain (list (line-beginning-position) (line-end-position))))
       (kill-buffer other))))) (terpri)
(prin1
 (with-temp-buffer
   (insert "abcdef") (goto-char 4)
   (let ((plain (list (line-beginning-position) (line-end-position))))
     (goto-char 3) (insert (propertize "xy" 'field 'editable)) (goto-char 4)
     (list 'field-string-graft plain (list (line-beginning-position) (line-end-position)))))) (terpri)
(prin1
 (with-temp-buffer
   (insert "abcdef") (goto-char 4)
   (put-text-property 3 5 'par-field-alias 'editable)
   (let ((plain (list (line-beginning-position) (line-end-position))) (char-property-alias-alist '((field par-field-alias))))
     (list 'field-property-alias plain (list (line-beginning-position) (line-end-position)))))) (terpri)
;; Exposing a child's live plist invalidates every sibling's negative.
(prin1
 (with-temp-buffer
   (insert "abcdef")
   (put-text-property 1 7 'face 'bold)
   (put-text-property 3 5 'field nil)
   (goto-char 4)
   (let ((child (make-indirect-buffer (current-buffer) " *par-primitive-field-live-child*")))
     (unwind-protect
         (let ((base-plain (list (line-beginning-position) (line-end-position)))
               (child-plain (with-current-buffer child
                              (goto-char 4)
                              (list (line-beginning-position) (line-end-position)))))
           (with-current-buffer child
             (let ((live (text-properties-at 3)))
               (setcar (cdr (memq 'field live)) 'editable)))
           (list 'field-indirect-live base-plain child-plain
                 (list (line-beginning-position) (line-end-position))
                 (with-current-buffer child
                   (list (line-beginning-position) (line-end-position)))))
       (kill-buffer child)))))
(terpri)
