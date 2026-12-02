;;; par-overlay-iterator-r16.el --- overlay interval query coverage -*- lexical-binding: t; -*-

(defun r16-overlay-ids (overlays)
  (mapcar (lambda (overlay) (overlay-get overlay 'r16-id)) overlays))

(defun r16-sorted-ids (overlays)
  (sort (r16-overlay-ids overlays) #'<))

(defun r16-overlay-order-key (overlay)
  (let ((priority (overlay-get overlay 'priority)))
    (list (overlay-start overlay)
          (overlay-end overlay)
          (cond ((null priority) 0)
                ((integerp priority) priority)
                ((consp priority) (if (integerp (car priority))
                                      (car priority) 0))
                (t 0))
          (if (consp priority)
              (if (integerp (cdr priority)) (cdr priority) 0)
            0))))

(defun r16-sorted-order-ids (overlays)
  "Canonicalize exact priority/bounds ties whose GNU order is an address tie-break."
  (let ((rest overlays) (out nil))
    (while rest
      (let ((key (r16-overlay-order-key (car rest)))
            (group nil))
        (while (and rest (equal key (r16-overlay-order-key (car rest))))
          (push (car rest) group)
          (setq rest (cdr rest)))
        (setq group
              (sort group
                    (lambda (a b)
                      (< (overlay-get a 'r16-id)
                         (overlay-get b 'r16-id)))))
        (setq out (nconc out (r16-overlay-ids group)))))
    out))

(defun r16-overlay-bounds (overlay)
  (list (overlay-get overlay 'r16-id)
        (overlay-start overlay)
        (overlay-end overlay)))

(defun r16-overlay-snapshot (tag)
  (dolist (position '(1 2 4 6 7 8))
    (princ (format "%s AT %d set=%S raw=%S sorted=%S\n"
                   tag position
                   (r16-sorted-ids (overlays-at position nil))
                   (r16-overlay-ids (overlays-at position nil))
                   (r16-sorted-order-ids (overlays-at position t)))))
  (dolist (range '((1 2) (2 4) (4 7) (7 8) (8 9) (4 4) (8 8)))
    (princ (format "%s IN %S set=%S raw=%S\n"
                   tag range
                   (r16-sorted-ids (overlays-in (car range) (cadr range)))
                   (r16-overlay-ids (overlays-in (car range) (cadr range)))))))

(with-temp-buffer
  (insert "abcdefg")
  (let ((items nil))
    (dolist (spec '((1 1 nil nil nil)
                    (1 4 nil nil nil)
                    (4 4 nil nil nil)
                    (8 8 nil nil nil)
                    (2 6 t nil nil)
                    (2 6 nil nil t)
                    (2 6 t t nil)
                    (3 8 nil nil nil)
                    (4 7 nil nil nil)
                    (4 7 nil nil nil)
                    (4 7 nil nil nil)))
      (let* ((id (1+ (length items)))
             (overlay (make-overlay (nth 0 spec) (nth 1 spec) nil
                                    (nth 2 spec) (nth 3 spec))))
        ;; The fifth field is reserved for readability in the fixture table.
        (when (nth 4 spec)
          (overlay-put overlay 'r16-rear-marker t))
        (overlay-put overlay 'r16-id id)
        (push overlay items)))
    (setq items (nreverse items))
    (dolist (overlay items)
      (overlay-put overlay 'priority
                   (pcase (overlay-get overlay 'r16-id)
                     (6 4)
                     (7 4)
                     (8 '(4 . 2))
                     (9 8)
                     (10 4)
                     (11 4)
                     (_ nil))))
    (r16-overlay-snapshot "BOUNDARY")
    (princ (format "BOUNDARY CHANGES %S\n"
                   (mapcar (lambda (position)
                             (list position (next-overlay-change position)
                                   (previous-overlay-change position)))
                           '(1 2 3 4 6 7 8))))
    (let ((overlay (nth 8 items)))
      (overlays-at 4 t)
      (overlay-put overlay 'priority 12)
      (princ (format "PRIORITY-UPDATED %S\n"
                     (r16-sorted-order-ids (overlays-at 4 t)))))
    (save-restriction
      (narrow-to-region 3 7)
      (princ (format "NARROW AT %S\n"
                     (mapcar (lambda (position)
                               (cons position
                                     (r16-sorted-ids (overlays-at position nil))))
                             '(3 4 6 7))))
      (princ (format "NARROW IN %S\n"
                     (r16-sorted-ids (overlays-in 3 7))))
      (princ (format "NARROW CHANGES %S\n"
                     (mapcar (lambda (position)
                               (list position (next-overlay-change position)
                                     (previous-overlay-change position)))
                             '(3 4 6 7)))))))

(defun r16-insertion-scenario (position)
  (with-temp-buffer
    (insert "abcdefghij")
    (let ((items nil)
          (flags '((nil nil) (t nil) (nil t) (t t))))
      (dolist (advance flags)
        (let* ((id (1+ (length items)))
               (overlay (make-overlay 3 7 nil (car advance) (cadr advance))))
          (overlay-put overlay 'r16-id id)
          (push overlay items)))
      (goto-char position)
      (insert "X")
      (princ (format "INSERT %d %S\n"
                     position
                     (mapcar #'r16-overlay-bounds (nreverse items)))))))

(defun r16-deletion-scenario (begin end)
  (with-temp-buffer
    (insert "abcdefghij")
    (let ((items nil)
          (flags '((nil nil) (t nil) (nil t) (t t))))
      (dolist (advance flags)
        (let* ((id (1+ (length items)))
               (overlay (make-overlay 3 7 nil (car advance) (cadr advance))))
          (overlay-put overlay 'r16-id id)
          (push overlay items)))
      (delete-region begin end)
      (princ (format "DELETE %d %d %S\n"
                     begin end
                     (mapcar #'r16-overlay-bounds (nreverse items)))))))

(dolist (position '(2 3 5 7 8))
  (r16-insertion-scenario position))
(dolist (range '((2 3) (3 4) (4 6) (6 7) (7 8) (2 8)))
  (r16-deletion-scenario (car range) (cadr range)))

(with-temp-buffer
  (insert "abcd")
  (let ((empty (make-overlay 2 2))
        (nonempty (make-overlay 2 4)))
    (overlay-put empty 'r16-id 1)
    (overlay-put empty 'evaporate t)
    (overlay-put nonempty 'r16-id 2)
    (overlay-put nonempty 'evaporate t)
    (princ (format "EVAPORATE-EMPTY %S\n" (overlay-buffer empty)))
    (delete-region 2 4)
    (princ (format "EVAPORATE-DELETED %S\n" (overlay-buffer nonempty)))))

;; Exercise the one-entry caches with public list mutation, property changes,
;; tree moves, text edits, deletion/recreation, and buffer switches.
(with-temp-buffer
  (insert "abcdefg")
  (let* ((first (make-overlay 2 5))
         (second (make-overlay 3 6))
         (property 'r16-cache-property))
    (overlay-put first 'r16-id 101)
    (overlay-put second 'r16-id 102)
    (overlay-put first property 'old-value)
    (princ (format "CACHE-PROP-WARM %S\n" (get-char-property 3 property)))
    (let ((pair (get-char-property-and-overlay 3 property)))
      (princ (format "CACHE-PROP-PAIR %S\n"
                     (list (car pair) (overlay-get (cdr pair) 'r16-id)))))
    (overlay-put first property 'updated-value)
    (princ (format "CACHE-PROP-UPDATED %S\n" (get-char-property 3 property)))
    (let ((result (overlays-at 3 nil)))
      (setcar result 'caller-change)
      (setcdr result nil))
    (princ (format "CACHE-MUTATED-AT %S\n"
                   (r16-overlay-ids (overlays-at 3 nil))))
    (let ((result (overlays-in 3 4)))
      (setcar result 'caller-change)
      (setcdr result nil))
    (princ (format "CACHE-MUTATED-IN %S\n"
                   (r16-overlay-ids (overlays-in 3 4))))
    (overlay-put first 'priority 1)
    (overlay-put second 'priority 2)
    (overlays-at 3 t)
    (princ (format "CACHE-SORTED-BEFORE %S\n"
                   (r16-overlay-ids (overlays-at 3 t))))
    (overlay-put first 'priority 4)
    (princ (format "CACHE-SORTED-AFTER %S\n"
                   (r16-overlay-ids (overlays-at 3 t))))
    (move-overlay first 4 6)
    (princ (format "CACHE-MOVE-BEGIN %S\n"
                   (list (get-char-property 3 property)
                         (get-char-property 4 property))))
    (move-overlay first 4 5)
    (princ (format "CACHE-MOVE-END %S\n"
                   (list (get-char-property 4 property)
                         (get-char-property 5 property))))
    (goto-char 1)
    (insert "X")
    (princ (format "CACHE-INSERT %S\n"
                   (list (get-char-property 4 property)
                         (get-char-property 5 property))))
    (delete-region 1 2)
    (princ (format "CACHE-DELETE %S\n"
                   (list (get-char-property 4 property)
                         (get-char-property 5 property))))
    (delete-overlay first)
    (princ (format "CACHE-DELETED %S\n"
                   (get-char-property 4 property)))
    (setq first (make-overlay 2 5))
    (overlay-put first 'r16-id 103)
    (overlay-put first property 'recreated-value)
    (princ (format "CACHE-RECREATED %S\n"
                   (get-char-property 3 property)))
    (let ((main-buffer (current-buffer)))
      (with-temp-buffer
        (insert "abcdefg")
        (let ((other (make-overlay 2 5)))
          (overlay-put other 'r16-id 201)
          (overlay-put other property 'other-buffer-value)
          (princ (format "CACHE-OTHER %S %S\n"
                         (get-char-property 3 property)
                         (r16-overlay-ids (overlays-in 2 4))))))
      (with-current-buffer main-buffer
        (princ (format "CACHE-RETURN %S %S\n"
                       (get-char-property 3 property)
                       (r16-overlay-ids (overlays-in 2 4))))))))

(defvar r16-random-state 314159265)
(defun r16-random-next ()
  (setq r16-random-state
        (logand (+ (* r16-random-state 1103515245) 12345) 2147483647)))

(defun r16-brute-at (overlays position)
  (let ((result nil))
    (dolist (overlay overlays)
      (let ((begin (overlay-start overlay))
            (end (overlay-end overlay)))
        (when (and (<= begin position) (< position end))
          (push overlay result))))
    result))

(defun r16-brute-in (overlays begin end)
  (let ((result nil))
    (dolist (overlay overlays)
      (let ((obeg (overlay-start overlay))
            (oend (overlay-end overlay)))
        (when (or (and (< obeg end) (< begin oend))
                  (and (= obeg oend)
                       (or (= obeg begin)
                           (and (= obeg (point-max))
                                (<= begin obeg end)))))
          (push overlay result))))
    result))

(defun r16-list-difference (left right)
  (let ((result nil))
    (dolist (item left)
      (unless (memq item right)
        (push item result)))
    (nreverse result)))

(with-temp-buffer
  (insert (make-string 64 ?x))
  (let ((items nil))
    (dotimes (i 256)
      (let* ((begin (+ 1 (% (r16-random-next) 65)))
             (end (+ begin (% (r16-random-next) (1+ (- 65 begin)))))
             (front (= (% (r16-random-next) 4) 0))
             (rear (= (% (r16-random-next) 4) 0))
             (major (% (r16-random-next) 7))
             (minor (% (r16-random-next) 4))
             (priority (if (= (% (r16-random-next) 2) 0)
                           major (cons major minor)))
             (overlay (make-overlay begin end nil front rear)))
        (overlay-put overlay 'r16-id i)
        (overlay-put overlay 'priority priority)
        (push overlay items)))
    (setq items (nreverse items))
    (let ((at-ok t)
          (in-ok t)
          (positions '(1 2 16 32 48 64 65))
          (ranges '((1 2) (2 16) (16 32) (32 64) (64 65) (20 20))))
      (dolist (position positions)
        (let ((actual (r16-sorted-ids (overlays-at position nil)))
              (expected (r16-sorted-ids (r16-brute-at items position))))
          (unless (equal actual expected)
            (setq at-ok nil)
            (princ (format "RANDOM-AT-MISMATCH %d actual=%S expected=%S\n"
                           position actual expected))
            (let ((missing (r16-list-difference expected actual))
                  (extra (r16-list-difference actual expected)))
              (dolist (id (append missing extra))
                (let ((overlay (nth id items)))
                  (princ (format "RANDOM-AT-ITEM %d %S %S priority=%S\n"
                                 id (overlay-start overlay) (overlay-end overlay)
                                 (overlay-get overlay 'priority)))))))))
      (dolist (range ranges)
        (let ((actual (r16-sorted-ids (overlays-in (car range) (cadr range))))
              (expected (r16-sorted-ids (r16-brute-in items (car range) (cadr range)))))
          (unless (equal actual expected)
            (setq in-ok nil)
            (princ (format "RANDOM-IN-MISMATCH %S actual=%S expected=%S\n"
                           range actual expected)))))
      (princ (format "RANDOM-BRUTE seed=314159265 overlays=%d at=%S in=%S\n"
                     (length items) at-ok in-ok))
      (dolist (position '(1 16 32 48 64 65))
        (princ (format "RANDOM-SORTED-AT %d %S\n"
                       position (r16-sorted-order-ids (overlays-at position t))))))))

;;; par-overlay-iterator-r16.el ends here
