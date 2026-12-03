;;; par-text-property-random.el --- seeded text property parity -*- lexical-binding: t; -*-

(defvar par-tp-state)

(defun par-tp-random (bound)
  ;; Use a fixed 16-bit state so the sequence is independent of Emacs random.
  (setq par-tp-state (logand 65535 (+ (* par-tp-state 25173) 13849)))
  (% (ash par-tp-state -4) bound))

(defun par-tp-intervals (object start end)
  (let (runs)
    (while (< start end)
      (push (cons start (text-properties-at start object)) runs)
      (setq start (next-property-change start object end)))
    (nreverse runs)))

(defun par-tp-step (object step)
  (let* ((string (stringp object))
         (lo (if string 0 (point-min)))
         (hi (if string (length object) (point-max)))
         (a (+ lo (par-tp-random (1+ (- hi lo)))))
         (b (+ lo (par-tp-random (1+ (- hi lo)))))
         (start (min a b))
         (end (max a b))
         (prop (aref [face fontified invisible flag] (par-tp-random 4)))
         (value (aref [nil t bold folded] (par-tp-random 4)))
         (limit (and (zerop (% step 2)) end))
         (operation (par-tp-random (if string 8 11))))
    (list
     operation start end prop value
     (cond
      ((= operation 0) (put-text-property start end prop value object))
      ((= operation 1) (add-text-properties start end (list prop value) object))
      ((= operation 2) (remove-text-properties start end (list prop nil) object))
      ((= operation 3) (set-text-properties start end (and value (list prop value)) object))
      ((= operation 4) (remove-list-of-text-properties start end (list prop) object))
      ((= operation 5) (list (next-property-change start object limit)
                            (next-single-property-change start prop object limit)
                            (next-single-char-property-change start prop object limit)))
      ((= operation 6) (previous-single-char-property-change
                        end prop object (and limit start)))
      ((= operation 7) (list (text-property-any start end prop value object)
                            (text-property-not-all start end prop value object)))
      ((= operation 8)
       (when (< (- hi lo) 40)
         (goto-char start)
         (if limit (insert-and-inherit "界") (insert "x"))))
      ((= operation 9) (delete-region start (min end (+ start 3))))
      (t
       (let ((outer (make-overlay lo hi))
             (inner (make-overlay start end)))
         (unwind-protect
             (progn
               (overlay-put outer 'priority (if limit 1 '(nil . 3)))
               (overlay-put inner 'priority (if limit 2 '(nil . 2)))
               (overlay-put outer prop 'outer)
               (overlay-put inner prop value)
               (list (next-single-char-property-change start prop nil limit)
                     (previous-single-char-property-change end prop nil (and limit start))))
           (delete-overlay inner)
           (delete-overlay outer))))))))

(dolist (seed '(31 3141 59265))
  (with-temp-buffer
    (insert "abc日本語def")
    (put-text-property 2 5 'face 'italic)
    (put-text-property 5 7 'invisible 'folded)
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (set-buffer-modified-p nil)
    (let ((par-tp-state seed)
          (tick (buffer-modified-tick))
          (chars-tick (buffer-chars-modified-tick))
          (string (copy-sequence "雪 abc 火")))
      (dotimes (step 300)
        ;; Keep each step's complete undo list small and local to that step.
        (setq buffer-undo-list nil)
        (let ((buffer-result (par-tp-step nil step))
              (string-result (par-tp-step string step)))
          (prin1 (list seed step buffer-result string-result
                       (buffer-substring-no-properties (point-min) (point-max))
                       (par-tp-intervals nil (point-min) (point-max))
                       (par-tp-intervals string 0 (length string))
                       (- (buffer-modified-tick) tick)
                       (- (buffer-chars-modified-tick) chars-tick)
                       (buffer-modified-p) buffer-undo-list))
          (terpri))))))
