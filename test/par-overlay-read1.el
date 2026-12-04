;;; par-overlay-read1.el --- Public overlay reads after mutation -*- lexical-binding: t; -*-

(defun overlay-read1-ids (overlays)
  (mapcar (lambda (overlay) (overlay-get overlay 'read1-id)) overlays))

(defun overlay-read1-accessors (overlay)
  (list (overlay-start overlay) (overlay-end overlay)
        (eq (overlay-buffer overlay) (current-buffer))
        (overlay-get overlay 'read1-id) (overlay-properties overlay)))

(with-temp-buffer
  (insert (make-string 40 ?x))
  (let ((items nil))
    (dotimes (index 20)
      (push (make-overlay (1+ index) (+ index 4)) items))
    (let ((overlay (car items)))
      (overlay-put overlay 'read1-id 'tail)
      (princ (format "LIVE %S\n" (overlay-read1-accessors overlay)))
      (goto-char 2)
      (insert "xyz")
      ;; An accessor must leave lazy offsets alone.  The GNU run uses
      ;; the public result as its reference and has no NeLisp tick.
      (let* ((node (and (fboundp 'nelisp-ov--node) (nelisp-ov--node overlay)))
             (tick (and node (aref node 8)))
             (result (overlay-read1-accessors overlay)))
        (princ (format "SHIFTED %S read-only=%S\n"
                       result (or (null node) (eq tick (aref node 8))))))
      (move-overlay overlay 8 12)
      (princ (format "MOVED %S\n" (overlay-read1-accessors overlay)))
      (delete-overlay overlay)
      (princ (format "DELETED %S\n" (overlay-read1-accessors overlay))))))

(dolist (call '((overlay-start 42) (overlay-end a) (overlay-buffer nil)
                (overlay-get "x" read1-id) (overlay-properties (1 2))))
  (condition-case data
      (apply (car call) (cdr call))
    (wrong-type-argument (prin1 data) (terpri))))

(with-temp-buffer
  (insert "abcdef")
  (let* ((first (make-overlay 2 5 nil nil t))
         (second (make-overlay 3 6 nil t nil))
         (empty (make-overlay 3 3 nil nil t))
         (trailing (make-overlay 7 7)))
    (overlay-put first 'read1-id 'first)
    (overlay-put second 'read1-id 'second)
    (overlay-put empty 'read1-id 'empty)
    (overlay-put trailing 'read1-id 'trailing)
    (overlay-put empty 'priority 10)
    (princ (format "TIES %S %S %S %S\n"
                   (overlay-read1-ids (overlays-at 3))
                   (overlay-read1-ids (overlays-at 3 t))
                   (get-char-property 3 'read1-id)
                   (get-pos-property 3 'read1-id)))
    (dolist (range '((3 3) (2 3) (3 4) (6 7) (7 7) (8 7)))
      (princ (format "IN %S %S\n" range
                     (overlay-read1-ids (apply #'overlays-in range)))))
    (dolist (position '(0 1 2 3 4 6 7 8))
      (princ (format "CHANGES %d %d %d\n" position
                     (next-overlay-change position)
                     (previous-overlay-change position))))
    (goto-char 3)
    (insert "x")
    (goto-char (overlay-end first))
    (insert "y")
    (princ (format "ADVANCE %S\n"
                   (mapcar #'overlay-read1-accessors (list first second empty))))))

(with-temp-buffer
  (insert "abcd")
  (let ((overlay (make-overlay 1 3)))
    (unwind-protect
        (progn
          (put nil 'read1-category 'inherited)
          (overlay-put overlay 'category nil)
          (princ (format "NIL CATEGORY %S %S %S\n"
                         (overlay-get overlay 'read1-category)
                         (get-char-property 2 'read1-category)
                         (get-pos-property 2 'read1-category))))
      (put nil 'read1-category nil))))

(with-temp-buffer
  (insert "abcdef")
  (make-overlay 1 1)
  (make-overlay 4 4)
  (make-overlay 7 7)
  (dolist (position '(0 1 2 4 5 7 8))
    (princ (format "EMPTY CHANGES %d %d %d\n" position
                   (next-overlay-change position)
                   (previous-overlay-change position)))))

(save-window-excursion
  (with-temp-buffer
    (insert "abcd")
    (let* ((window (selected-window))
           (other (split-window window))
           (wide (make-overlay 1 4))
           (narrow (make-overlay 2 3)))
      (set-window-buffer window (current-buffer))
      (set-window-buffer other (current-buffer))
      (overlay-put wide 'read1-id 'wide)
      (overlay-put narrow 'read1-id 'narrow)
      (overlay-put wide 'window 'all)
      (overlay-put narrow 'window other)
      (princ (format "WINDOW %S %S %S\n"
                     (overlay-read1-ids (overlays-at 2 t))
                     (overlay-read1-ids (overlays-at 2 window))
                     (overlay-read1-ids (overlays-at 2 other)))))))

(save-window-excursion
  (with-temp-buffer
    (insert "abcdef")
    (let* ((window (selected-window))
           (other (split-window window))
           (wide (make-overlay 1 6 nil nil t))
           (narrow (make-overlay 3 5 nil t nil)))
      (set-window-buffer window (current-buffer))
      (set-window-buffer other (current-buffer))
      (overlay-put wide 'read1-id 'wide)
      (overlay-put narrow 'read1-id 'narrow)
      (overlay-put narrow 'priority 10)
      (overlay-put narrow 'window other)
      (princ (format "WINDOW POS PROPERTY %S %S\n"
                     (get-pos-property 3 'read1-id other)
                     (get-pos-property 5 'read1-id other)))
      (princ (format "WINDOW CHAR PROPERTY %S %S\n"
                     (get-char-property 3 'read1-id window)
                     (get-char-property 3 'read1-id other))))))

(save-window-excursion
  (with-temp-buffer
    (insert "abcd")
    (let* ((window (selected-window))
           (dead (split-window window))
           (overlay (make-overlay 1 3)))
      (set-window-buffer window (current-buffer))
      (set-window-buffer dead (current-buffer))
      (overlay-put overlay 'read1-id 'restricted)
      (overlay-put overlay 'window dead)
      (delete-window dead)
      (princ (format "DEAD WINDOW %S %S %S\n"
                     (overlay-read1-ids (overlays-at 2 window))
                     (get-char-property 2 'read1-id window)
                     (condition-case data (get-char-property 2 'read1-id dead)
                       (wrong-type-argument (cadr data))))))))

;;; par-overlay-read1.el ends here
