;;; emacs-cc-indent-1.el --- indent.c primitives -*- lexical-binding: t; -*-

(declare-function emacs-redisplay--window-hscroll "emacs-redisplay" (window))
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
    (forward-line 0)
    (point)))

(defun emacs-cc-indent-1--invisible-position-p (position)
  "Return non-nil when POSITION is hidden by text or an overlay."
  (or (and (fboundp 'emacs-redisplay--invisible-at-p)
           (emacs-redisplay--invisible-at-p
            position (current-buffer)
            (and (fboundp 'overlays-at) (overlays-at position))))
      (and (fboundp 'invisible-p) (invisible-p position))))

(defun emacs-cc-indent-1--invisibility-boundary (position backward limit)
  "Return the nearest invisibility boundary from POSITION toward LIMIT."
  (let ((overlays (and (fboundp 'overlays-at) (overlays-at position)))
        boundary)
    (dolist (overlay overlays)
      (when (overlay-get overlay 'invisible)
        (let ((candidate (if backward
                             (overlay-start overlay)
                           (overlay-end overlay))))
          (when candidate
            (if backward
                (when (and (< candidate position) (>= candidate limit)
                           (or (null boundary) (> candidate boundary)))
                  (setq boundary candidate))
              (when (and (> candidate position) (<= candidate limit)
                         (or (null boundary) (< candidate boundary)))
                (setq boundary candidate)))))))
    (or boundary
        (and (fboundp 'emacs-redisplay--invisibility-boundary)
             (emacs-redisplay--invisibility-boundary
              position (current-buffer) backward limit))
        (if backward
            (or (and (fboundp 'previous-single-property-change)
                     (previous-single-property-change
                      position 'invisible nil limit))
                (and (fboundp 'previous-overlay-change)
                     (previous-overlay-change position))
                limit)
          (or (and (fboundp 'next-single-property-change)
                   (next-single-property-change position 'invisible nil limit))
              (and (fboundp 'next-overlay-change)
                   (next-overlay-change position))
              limit)))))

(defun emacs-cc-indent-1--visible-line-step (position direction minimum maximum)
  "Return the next visible logical line position from POSITION in DIRECTION."
  (save-excursion
    (goto-char position)
    (let ((candidate
           (if (< direction 0)
               (if (<= position minimum)
                   minimum
                 (goto-char (1- position))
                 (emacs-cc-indent-1--line-start))
             ;; The last line has no next one unless a newline ends it.
             (and (= (forward-line 1) 0)
                  (eq (char-after (1- (point))) ?\n)
                  (<= (point) maximum)
                  (point)))))
      (while (and (integerp candidate)
                  (if (< direction 0) (> candidate minimum)
                    (< candidate maximum))
                  (emacs-cc-indent-1--invisible-position-p candidate))
        (let ((boundary
               (emacs-cc-indent-1--invisibility-boundary
                candidate (< direction 0)
                (if (< direction 0) minimum maximum))))
          (if (< direction 0)
              (setq candidate
                    (emacs-cc-indent-1--line-start
                     (max minimum (min maximum (1- (min candidate boundary))))))
            (setq candidate
                  (max candidate
                       (min maximum (if (> boundary candidate)
                                        boundary (1+ candidate))))))))
      (when (and (> direction 0) (integerp candidate)
                 (< candidate maximum)
                 (eq (char-after candidate) ?\n)
                 (emacs-cc-indent-1--invisible-position-p (1- candidate)))
        (setq candidate (1+ candidate)))
      candidate)))

(defun emacs-cc-indent-1--invisible-motion-near-p (position)
  "Whether a display-line motion from POSITION can cross hidden text."
  (or (emacs-cc-indent-1--invisible-position-p position)
      (save-excursion
        (goto-char position)
        (forward-line 1)
        (emacs-cc-indent-1--invisible-position-p (point)))))

(defun emacs-cc-indent-1--invisible-overlay-in-range-p (start end)
  "Whether [START, END) contains an invisible overlay."
  (let ((overlays (overlays-in start end)) found)
    (while (and overlays (not found))
      (setq found (overlay-get (car overlays) 'invisible)
            overlays (cdr overlays)))
    found))

(declare-function emacs-window-builtins--gui-row-motion "emacs-window-builtins" (position count window))

;; The GUI counts the rows its own layout makes, as GNU's iterator does.
(defun emacs-cc-indent-1--gui-vertical-motion (lines window)
  "Move point by LINES screen rows of GUI WINDOW; return the rows moved.
LINES is a count, which leaves point at the row's start, or (COLS . COUNT)."
  (let* ((cols (and (consp lines) (car lines)))
         (motion (emacs-window-builtins--gui-row-motion
                  (point) (if (consp lines) (cdr lines) lines) window)))
    (goto-char (car motion))
    (when (and cols (> cols 0))
      (let* ((start (point))
             (next (emacs-window-builtins--gui-row-motion start 1 window))
             (limit (if (= (cdr next) 1)
                        ;; Stay before the next row: before the line's
                        ;; newline, hidden text before it included.
                        (1- (car next))
                      (point-max))))
        ;; Columns count from the left edge of a window scrolled sideways.
        (move-to-column (+ (current-column) (truncate cols) (emacs-redisplay--window-hscroll window)))
        (when (> (point) limit) (goto-char limit))
        (when (< (point) start) (goto-char start))))
    (cdr motion)))

(defun emacs-cc-indent-1--past-shown-text (column)
  "Move point past hidden text when COLUMN lies beyond the shown line.
As in GNU, a column at or inside the ellipsis of hidden text leaves point
after the hidden text."
  (when (and (eq (char-after) ?\n)
             (invisible-p (point))
             (< (current-column) column))
    (let ((next (emacs-cc-indent-1--visible-line-step
                 (emacs-cc-indent-1--line-start) 1 (point-min) (point-max))))
      (when (and next (> next (1+ (point))))
        (goto-char (1- next))))))

(defun emacs-cc-indent-1--shown-lines (n)
  "Return the start of the Nth shown line from point's line."
  (let ((position (emacs-cc-indent-1--line-start))
        (direction (if (< n 0) -1 1))
        (count (abs n)))
    (while (> count 0)
      (let ((next (emacs-cc-indent-1--visible-line-step
                   position direction (point-min) (point-max))))
        (if (or (null next) (= next position))
            (setq count 0)
          (setq position next
                count (1- count)))))
    position))

(defun emacs-cc-indent-1--rows-may-differ-p (n window &optional shown-only)
  "Whether the N lines from point may take other than N screen rows in WINDOW.
A line can wrap, or text can be hidden or replaced; otherwise each line is
one row and counting lines is enough.  Longer motions always count rows:
looking at each line would cost more than counting its rows.
With SHOWN-ONLY, hidden text is not a reason: the caller skips hidden lines
itself, and only a line that can wrap or carries a prefix or display text
needs rows."
  (or (> (abs n) 2)
      (save-excursion
        (let* ((here (point))
               (start (progn (forward-line (min n 0)) (point)))
               (end (progn (forward-line (1+ (abs n))) (point)))
               (width (window-body-width window)))
          ;; With SHOWN-ONLY the lines looked at are the shown ones: hidden
          ;; lines lie between a heading and the wrapping one before it.
          ;; Without hidden text these are the lines just found.
          (when (and shown-only
                     (or (overlays-in start end)
                         (text-property-not-all start end 'invisible nil)))
            (goto-char here)
            (setq start (emacs-cc-indent-1--shown-lines (min n 0)))
            (goto-char start)
            (setq end (emacs-cc-indent-1--shown-lines (1+ (abs n)))))
          (or (bound-and-true-p line-prefix) (bound-and-true-p wrap-prefix)
              (and (not shown-only) (overlays-in start end))
              (and (not shown-only)
                   (text-property-not-all start end 'invisible nil))
              (text-property-not-all start end 'display nil)
              (text-property-not-all start end 'line-prefix nil)
              (text-property-not-all start end 'wrap-prefix nil)
              (and (not truncate-lines)
                   (let ((found nil))
                     (goto-char start)
                     (while (and (not found) (< (point) end))
                       (let* ((bol (point))
                              (eol (line-end-position))
                              (chars (- eol bol)))
                         ;; A character takes at least one column and at
                         ;; most two; only a tab takes more.
                         (setq found
                               (or (>= chars width)
                                   (and (or (>= (* 2 chars) width)
                                            (search-forward "\t" eol t))
                                        (progn (goto-char eol)
                                               (>= (current-column) width)))))
                         (goto-char eol)
                         (forward-line 1)))
                     found)))))))

(defun emacs-cc-indent-1--vertical-motion (lines &optional cur-col window)
  "Move point by LINES displayed lines and return the number traversed.
Use the GUI row matrix when available, and skip hidden runs when requested."
  (let* ((cols (let ((value (and (consp lines) (car lines))))
                 ;; `line-move-visual' gives its goal column as a float;
                 ;; the rows below count whole columns.
                 (if (floatp value) (truncate value) value)))
         (n (if (consp lines) (cdr lines) lines))
         (minimum (point-min))
         (maximum (point-max))
         (line-start (emacs-cc-indent-1--line-start))
         (remaining (abs (if (integerp n) n
                           (signal 'wrong-type-argument (list 'fixnump n)))))
         ;; Without a column the motion ends at the start of the row.
         (column (or cols 0))
         ;; Folded or hidden text nearby: the matrix is not consulted.
         (skip-matrix (and (not noninteractive)
                           (bound-and-true-p line-move-ignore-invisible)
                           (emacs-cc-indent-1--invisible-motion-near-p (point))))
         (display-moved
          (and (progn
                 ;; Say no matrix was used, unless the call below finds one.
                 (when (boundp 'emacs-redisplay--vertical-move-matrix)
                   (set 'emacs-redisplay--vertical-move-matrix nil))
                 (not noninteractive))
               (not (and (bound-and-true-p line-move-ignore-invisible)
                         (or skip-matrix
                             (and (> (abs n) 100)
                                  (emacs-cc-indent-1--invisible-overlay-in-range-p
                                   minimum maximum)))))
               (bound-and-true-p line-move-visual)
               (fboundp 'emacs-redisplay-move-point-vertically)
               (emacs-redisplay-move-point-vertically column n)))
         (display-motion-p (and display-moved t))
         (start (if display-motion-p (point) line-start))
         (moved (or display-moved 0))
         end)
    (cond
     (display-motion-p nil)
     ;; Without a current matrix, still count screen rows: a wrapped line
     ;; takes several, and hidden lines take none.
     ((and (/= n 0)
           ;; With a current matrix the target lies past its rows, as at the
           ;; bottom of the window; lines are counted there as before.  The
           ;; motion over painted rows used the selected window's matrix, so
           ;; this holds only when WINDOW is that window.
           (not (and (boundp 'emacs-redisplay--vertical-move-matrix)
                     (eq (symbol-value 'emacs-redisplay--vertical-move-matrix)
                         window)))
           (not noninteractive)
           (bound-and-true-p line-move-visual)
           (emacs-window-p window)
           (eq (window-buffer window) (current-buffer))
           (fboundp 'emacs-window-builtins--gui-rows-p)
           (emacs-window-builtins--gui-rows-p window)
           ;; Next to hidden text the matrix was not consulted; lines are
           ;; counted with hidden lines skipped unless one can wrap.
           (emacs-cc-indent-1--rows-may-differ-p n window skip-matrix))
      (setq moved (emacs-cc-indent-1--gui-vertical-motion lines window)
            display-motion-p t
            start (point)))
     ;; GNU's vmotion counts screen lines in batch too, and on a terminal
     ;; where the target lies outside the painted rows.
     ((and (or noninteractive
               (and (/= n 0)
                    (fboundp 'emacs-window-builtins--gui-rows-p)
                    (eq (window-buffer window) (current-buffer))
                    (not (emacs-window-builtins--gui-rows-p window))))
           (emacs-window-p window)
           (not (and (boundp 'selective-display) (integerp selective-display))))
      (let ((motion (emacs-window-builtins--batch-motion-scan
                     (point) n (emacs-window-builtins--batch-scroll-width window))))
        (setq start (car motion) moved (cdr motion))))
     ((and (/= n 0)
           (or (and (boundp 'line-move-ignore-invisible)
                    line-move-ignore-invisible)
               (and (boundp 'selective-display)
                    (integerp selective-display))))
      (let ((direction (if (< n 0) -1 1)))
        (while (> remaining 0)
          (let ((next (emacs-cc-indent-1--visible-line-step
                       start direction minimum maximum)))
            (if (or (null next) (= next start) (>= next maximum))
                ;; Past the last newline there is one more, empty, line.
                (setq moved (if (and next (> next start) (> direction 0))
                                (1+ moved)
                              moved)
                      start (if next next maximum)
                      remaining 0)
              (setq start next
                    moved (+ moved direction)
                    remaining (1- remaining)))))))
     ((< n 0)
      (while (> remaining 0)
        ;; Step over the separator before finding the previous line's BOL.
        (if (<= start minimum)
            (setq remaining 0)
          (goto-char (1- start))
          (setq start (emacs-cc-indent-1--line-start)
                moved (1- moved)
                remaining (1- remaining)))))
     (t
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
          (setq start maximum remaining 0)))))
    (goto-char start)
    ;; The headless fallback treats a requested column as character columns.
    (when (and (not display-motion-p)
               (or cols cur-col) (not noninteractive))
      (setq end (save-excursion
                  (while (and (< (point) maximum) (not (eq (char-after) ?\n)))
                    (forward-char 1))
                  (point)))
      (let ((col 0))
        (while (and (< (point) end) (< col column))
          (setq col (+ col (if (eq (char-after) ?\t)
                               (- tab-width (% col tab-width))
                             (max 1 (or (and (fboundp 'char-width)
                                             (char-width (char-after))) 1)))))
          (forward-char 1))))
    (when (and cols (> cols 0))
      (emacs-cc-indent-1--past-shown-text cols))
    moved))

(unless (fboundp 'vertical-motion)
  (defun vertical-motion (&rest args)
    "Move point by LINES screen lines and return the number traversed."
    (unless (and (<= 1 (length args)) (<= (length args) 3))
      (signal 'wrong-number-of-arguments (list 'vertical-motion (length args))))
    (let* ((lines (car args))
           (window (or (cadr args) (selected-window)))
           (count (if (consp lines) (cdr lines) lines)))
      ;; A column motion to a painted row uses the matrix below.
      (or (and (integerp count)
               (not (and (consp lines) (/= count 0)
                         (bound-and-true-p line-move-visual)))
               (fboundp 'emacs-window-builtins--gui-rows-p)
               (eq (window-buffer window) (current-buffer))
               (emacs-window-builtins--gui-rows-p window)
               (emacs-cc-indent-1--gui-vertical-motion lines window))
          (emacs-cc-indent-1--vertical-motion lines (nth 2 args) window)))))

(provide 'emacs-cc-indent-1)
