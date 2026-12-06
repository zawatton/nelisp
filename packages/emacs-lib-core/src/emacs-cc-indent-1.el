;;; emacs-cc-indent-1.el --- indent.c primitives -*- lexical-binding: t; -*-

(defun emacs-cc-indent-1--text ()
  "Return current buffer text without properties."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun emacs-cc-indent-1--line-col (text pos)
  "Return (LINE . COLUMN) for POS in TEXT."
  (let ((i 0) (line 0) (col 0) (tab (max 1 (or tab-width 8))))
    (while (< i (min (max 0 pos) (length text)))
      (let ((ch (aref text i)))
        (if (= ch ?\n) (setq line (1+ line) col 0)
          (setq col (if (= ch ?\t) (* tab (1+ (/ col tab)))
                      (+ col (if (and (fboundp 'char-width)
                                      (numberp (char-width ch)))
                                 (max 0 (char-width ch)) 1)))))
        (setq i (1+ i))))
    (cons line col)))

(unless (fboundp 'compute-motion)
  (defun compute-motion (from frompos to topos width offsets window)
    "Scan current buffer from FROM and return ending position and screen location.
See GNU Emacs `compute-motion' for the argument semantics."
    (ignore window)
    (unless (or (integerp from) (markerp from))
      (signal 'wrong-type-argument (list 'integer-or-marker-p from)))
    (unless (and (consp frompos) (integerp (car frompos)) (integerp (cdr frompos)))
      (signal 'wrong-type-argument (list 'consp frompos)))
    (unless (or (null to) (integerp to)) (signal 'wrong-type-argument (list 'integerp to)))
    (unless (or (null topos) (consp topos)) (signal 'wrong-type-argument (list 'consp topos)))
    (let* ((text (emacs-cc-indent-1--text))
           (start (max (point-min) (min from (point-max))))
           (limit (max start (min (or to (point-max)) (point-max))))
           (h (car frompos)) (v (cdr frompos))
           (target-v (and topos (cdr topos))) (target-h (and topos (car topos)))
           ;; In batch mode a nil WINDOW has no display continuation state;
           ;; GNU's primitive counts buffer newlines and does not wrap by WIDTH.
           (max-width (if (and window (window-live-p window))
                          (or width (window-body-width window)) 0))
           (scroll (or (car-safe offsets) 0)) (taboff (or (cdr-safe offsets) 0))
           (pos start) (prev h) (contin nil))
      (while (and (< pos limit)
                  (not (and target-v (or (> v target-v)
                                         (and (= v target-v) (>= h target-h))))))
        (let* ((p (1- pos)) (ch (aref text p)) (w (if (= ch ?\t)
              (- (* (max 1 tab-width) (1+ (/ (+ h taboff) (max 1 tab-width)))) (+ h taboff))
              (if (= ch ?\n) 0 (max 1 (or (and (fboundp 'char-width) (char-width ch)) 1))))))
          (setq prev h)
          (if (= ch ?\n) (setq pos (1+ pos) v (1+ v) h 0 contin nil)
            (if (and (> max-width 0) (> (+ h w) max-width) (> h 0))
                (setq v (1+ v) h 0 contin t prev 0)
              (setq h (+ h w) pos (1+ pos) contin nil)
              (when (= v 0) (setq prev h))))))
      (list pos h v prev contin))))

(defun emacs-cc-indent-1--line-start (&optional position)
  "Return the current narrowed buffer's line start at POSITION.
When POSITION is omitted, use point."
  (save-excursion
    (when position (goto-char position))
    (let ((minimum (point-min)))
      (while (and (> (point) minimum) (not (eq (char-before) ?\n)))
        (backward-char 1))
      (point))))

(defun emacs-cc-indent-1--vertical-motion (lines &optional cur-col)
  "Move point by LINES no-wrap lines and return the number traversed.
CUR-COL is accepted for compatibility but does not affect destinations."
  (let* ((cols (and (consp lines) (car lines)))
         (n (if (consp lines) (cdr lines) lines))
         (minimum (point-min))
         (maximum (point-max))
         (start (emacs-cc-indent-1--line-start))
         (remaining (abs (if (integerp n) n
                           (signal 'wrong-type-argument (list 'fixnump n)))))
         (moved 0)
         (column 0)
         end)
    ;; The fallback maps each buffer line to one screen line without wrapping.
    ;; Visit only the lines traversed instead of copying and rescanning the
    ;; entire narrowed buffer.
    (ignore cur-col)
    (if (< n 0)
        (while (> remaining 0)
          ;; Step over the separator before finding the previous line's BOL.
          (if (<= start minimum)
              (setq remaining 0)
            (goto-char (1- start))
            (setq start (emacs-cc-indent-1--line-start)
                  moved (1- moved)
                  remaining (1- remaining))))
      (while (> remaining 0)
        (goto-char start)
        (while (and (< (point) maximum) (not (eq (char-after) ?\n)))
          (forward-char 1))
        (if (and (< (point) maximum) (eq (char-after) ?\n))
            (progn
              (forward-char 1)
              (setq start (point)
                    moved (1+ moved)
                    remaining (1- remaining)))
          (setq start maximum remaining 0))))
    (goto-char start)
    ;; GNU uses COLS only in the display path; preserve the fallback's
    ;; interactive character-width stepping when a column is supplied.
    (when (and cols (not noninteractive)) (setq column cols))
    (setq end (save-excursion
                (while (and (< (point) maximum) (not (eq (char-after) ?\n)))
                  (forward-char 1))
                (point)))
    (let ((col 0))
      (while (and (< (point) end) (< col column))
        (setq col (+ col (max 1 (or (and (fboundp 'char-width)
                                        (char-width (char-after))) 1))))
        (forward-char 1)))
    moved))

(unless (fboundp 'vertical-motion)
  (defun vertical-motion (&rest args)
    "Move point by LINES screen lines and return the number traversed."
    (unless (and (<= 1 (length args)) (<= (length args) 3))
      (signal 'wrong-number-of-arguments (list 'vertical-motion (length args))))
    (emacs-cc-indent-1--vertical-motion (car args) (nth 2 args))))

(provide 'emacs-cc-indent-1)
