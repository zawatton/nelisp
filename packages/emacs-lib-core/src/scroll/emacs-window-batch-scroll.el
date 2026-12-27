;;; emacs-window-batch-scroll.el --- Screen-line scrolling -*- lexical-binding: t; -*-

(defun emacs-window-builtins--batch-scroll-width (window)
  "Return WINDOW's continuation width, or nil for truncated lines."
  (unless (or truncate-lines (> (window-hscroll window) 0)
              (let ((threshold (and (boundp 'truncate-partial-width-windows)
                                    truncate-partial-width-windows))
                    (width (emacs-window-total-cols window)))
                (and threshold (or (not (integerp threshold)) (< width threshold))
                     (< width (frame-width)))))
    ;; GNU's noninteractive vmotion removes the margins and continuation
    ;; cell.  Word wrapping and line numbers belong to the redisplay iterator.
    (max 1 (- (emacs-window--text-cols window) 1
              (if (and emacs-window-builtins--terminal-word-wrap
                       display-line-numbers)
                  (+ 2 (max 2 (if (integerp display-line-numbers-width)
                                  display-line-numbers-width 0)
                            (if (or (not (memq display-line-numbers '(relative visual)))
                                    display-line-numbers-current-absolute)
                                (length (number-to-string (line-number-at-pos)))
                              0)))
                0)))))

(defun emacs-window-builtins--line-scroll-height (window)
  "Count text rows for line scrolling in WINDOW."
  (let* ((height (emacs-window-total-lines window))
         (parameters (emacs-window-parameters window))
         (mode (assq 'mode-line-format parameters))
         (header (assq 'header-line-format parameters))
         (tab (assq 'tab-line-format parameters)))
    (when (and (> height 1) (not (eq window (minibuffer-window)))
               (not (eq (cdr mode) 'none)) (or (cdr mode) mode-line-format))
      (setq height (1- height)))
    (when (and (> height 1) (not (eq (cdr header) 'none))
               (or (cdr header) header-line-format))
      (setq height (1- height)))
    (when (and (> height 1) (not (eq (cdr tab) 'none))
               (or (cdr tab) tab-line-format))
      (setq height (1- height)))
    height))

(defun emacs-window-builtins--line-scroll-margin (height)
  "Return the effective scroll margin for a text area HEIGHT rows tall."
  (if (and (boundp 'scroll-margin) (> scroll-margin 0))
      (min scroll-margin (/ (1- height) 2)
           (truncate (* height
                        (if (and (boundp 'maximum-scroll-margin)
                                 (floatp maximum-scroll-margin))
                            (max 0.0 (min 0.5 maximum-scroll-margin))
                          0.25))))
    0))

(defun emacs-window-builtins--batch-glyph-width (char column tabs)
  "Return CHAR's advance from COLUMN, with TABS columns per tab stop."
  (cond ((eq char ?\t) (- tabs (% column tabs)))
        ((<= 32 char 126) 1)
        ((or (< char 32) (= char 127)) (if ctl-arrow 2 4))
        (t (char-width char))))

;; indent.c compute_motion skips invisible text and adds the width of the
;; overlay strings, without breaking lines inside them.
(defun emacs-window-builtins--batch-shown-bol (position buffer)
  "Return the start of the screen line group of POSITION in BUFFER.
A line whose preceding newline is invisible continues the line before it."
  (let ((start (nelisp--motion-bol position buffer)))
    (while (and (> start (point-min))
                (invisible-p (get-char-property (1- start) 'invisible)))
      (setq start (nelisp--motion-bol (1- start) buffer)))
    start))

(defun emacs-window-builtins--batch-shown-eol (position buffer)
  "Return the first shown newline or the end from POSITION in BUFFER."
  (let ((end (nelisp--motion-eol position buffer)))
    (while (and (< end (point-max))
                (invisible-p (get-char-property end 'invisible)))
      (setq end (nelisp--motion-eol (1+ end) buffer)))
    end))

(defun emacs-window-builtins--batch-overlay-widths (start end)
  "Return (POSITION . COLUMNS) for the overlay strings of START..END."
  (let (found)
    (dolist (overlay (overlays-in start (min (point-max) (1+ end))))
      (let ((window (overlay-get overlay 'window)))
        (unless (and window (not (eq window (selected-window))))
          (dolist (entry (list (cons (overlay-start overlay)
                                     (overlay-get overlay 'before-string))
                               (cons (overlay-end overlay)
                                     (overlay-get overlay 'after-string))))
            (when (and (stringp (cdr entry)) (<= start (car entry))
                       (<= (car entry) end))
              (let ((cell (assq (car entry) found))
                    (width (string-width
                            (string-replace "\n" "" (cdr entry)))))
                (if cell
                    (setcdr cell (+ (cdr cell) width))
                  (push (cons (car entry) width) found))))))))
    found))

(defun emacs-window-builtins--batch-shown-p (start end)
  "Non-nil if START..END holds invisible text or overlay strings."
  (let ((pos start) found)
    (while (and (not found) (< pos end))
      (let ((plist (text-properties-at pos)))
        (setq found (and plist (or (plist-get plist 'invisible)
                                   (plist-get plist 'category)))))
      (unless found
        (setq pos (or (next-property-change pos nil end) end))))
    (or found
        (let ((overlays (overlays-in start (min (point-max) (1+ end)))))
          (while (and overlays (not found))
            (let ((overlay (car overlays)))
              (setq found (or (overlay-get overlay 'invisible)
                              (overlay-get overlay 'before-string)
                              (overlay-get overlay 'after-string))
                    overlays (cdr overlays))))
          found))))

(defun emacs-window-builtins--batch-shown-layout (start end width column)
  "Return (FINAL-COLUMN . CONTINUATIONS) for a line with hidden or extra text."
  (let ((pos start)
        (next start)
        (strings (emacs-window-builtins--batch-overlay-widths start end))
        (tab-offset 0)
        (tabs (if (<= 1 tab-width 1000) tab-width 8))
        rows done)
    (while (not done)
      (while (and (>= pos next) (not done))
        (let ((cell (assq pos strings)))
          (when cell (setq column (+ column (cdr cell)))))
        (if (>= pos end)
            (setq done t)
          (setq next (next-single-char-property-change pos 'invisible nil end))
          (dolist (cell strings)
            (when (< pos (car cell) next) (setq next (car cell))))
          (if (invisible-p (get-char-property pos 'invisible))
              (setq pos next)
            (when (= next pos) (setq next (1+ pos)))
            ;; Leave the loop with NEXT ahead of POS.
            (setq next (max next (1+ pos)))))
        (when (>= pos next) nil))
      (when (and width (> column width))
        (push pos rows)
        (setq tab-offset (+ tab-offset width)
              column (- column width)))
      (unless done
        (if (>= pos end)
            (setq done t)
          (let* ((char (char-after pos))
                 (cells (emacs-window-builtins--batch-glyph-width
                         char (+ tab-offset column) tabs)))
            (when (and width (> column 0) (> (+ column cells) width))
              (if (and (< column width) (or (< char 32) (= char 127)))
                  (progn
                    (push (1+ pos) rows)
                    (setq tab-offset (+ tab-offset width)
                          column (- column width)))
                (push pos rows)
                (setq tab-offset (+ tab-offset column)
                      column 0)))
            (setq column (+ column cells)
                  pos (1+ pos))))))
    (cons column (nreverse rows))))

(defun emacs-window-builtins--batch-line-layout (start end width &optional column)
  "Return (FINAL-COLUMN . CONTINUATIONS) for START..END at screen WIDTH.
COLUMN starts a fresh motion partway through a logical line."
  (setq column (or column 0))
  (let (rows)
    (cond
     ((and width (emacs-window-builtins--batch-shown-p start end))
      (let ((shown (emacs-window-builtins--batch-shown-layout
                    start end width column)))
        (setq column (car shown)
              rows (nreverse (cdr shown)))))
     ((and width (< start end))
      (let* ((text (buffer-substring-no-properties start end))
             (plain (nelisp--string-width-fast text nelisp--format-width-ranges t)))
        (cond
         ((and plain emacs-window-builtins--terminal-word-wrap)
          (let ((index 0) (limit (max 0 (- width column))))
            (while (< limit plain)
              (let ((next limit))
                ;; With printable ASCII, every character is one cell.
                ;; Only the last word can affect the row boundary.
                (while (and (> next index) (/= (aref text (1- next)) ?\s))
                  (setq next (1- next)))
                (setq index (if (> next index) next limit)
                      limit (+ index width))
                (push (+ start index) rows)))
            (setq column (if rows (- plain index) (+ column plain)))))
         ((and emacs-window-builtins--terminal-word-wrap
               (null plain))
          (let ((index 0)
                (row-start 0)
                (break-at nil)
                (tabs (if (<= 1 tab-width 1000) tab-width 8)))
            (while (< index (length text))
              (let* ((char (aref text index))
                     (cells (emacs-window-builtins--batch-glyph-width char column tabs)))
                (if (and (> column 0) (> (+ column cells) width))
                    (let ((next (or break-at index)))
                      (when (> next row-start) (push (+ start next) rows))
                      (setq index next row-start next break-at nil column 0))
                  (setq column (+ column cells)
                        index (1+ index))
                  (when (memq char '(?\s ?\t)) (setq break-at index)))))))
         (plain
            (let ((next (+ start (- width column))))
              (while (< next end)
                (push next rows)
                (setq next (+ next width)))
              (setq column (if rows (- end (car rows)) (+ column plain)))))
         (t
          (let ((index 0)
                (tab-offset 0)
                (tabs (if (<= 1 tab-width 1000) tab-width 8)))
            (while (< index (length text))
              (let* ((char (aref text index))
                     (cells (emacs-window-builtins--batch-glyph-width
                             char (+ tab-offset column) tabs)))
                (when (and (> column 0) (> (+ column cells) width))
                  ;; Tabs and caret/octal escapes may cross the right edge.
                  ;; Their continuation is at the position after the glyph.
                  (if (and (< column width) (or (< char 32) (= char 127)))
                      (progn
                        (push (+ start index 1) rows)
                        (setq tab-offset (+ tab-offset width)
                              column (- column width)))
                    (push (+ start index) rows)
                    (setq tab-offset (+ tab-offset column)
                          column 0)))
                (setq column (+ column cells)
                      index (1+ index))))))))))
    (cons column (nreverse rows))))

(defun emacs-window-builtins--batch-continued-motion-p (position end buffer width)
  "Return non-nil if starting at POSITION can change tab stops on this line."
  (and width (< position end)
       (>= (nelisp--gb-find-char buffer ?\t (1- position) (1- end) 1) 0)))

(defun emacs-window-builtins--batch-suffix-rows (start position end width)
  "Return GNU's continuation positions for fresh motion from POSITION."
  (let* ((column (car (emacs-window-builtins--batch-line-layout start position width)))
         (char (char-after position))
         (tabs (if (<= 1 tab-width 1000) tab-width 8)))
    ;; compute_motion peeks at the following glyph when finding the
    ;; starting column.  A tab split across rows still starts in this row.
    (when (and (> column 0)
               (> (+ column (emacs-window-builtins--batch-glyph-width char column tabs)) width)
               (or (= column width) (and (>= char 32) (/= char 127))))
      (setq column 0))
    ;; vmotion then scans with a fresh tab offset, even on a continuation.
    (cdr (emacs-window-builtins--batch-line-layout position end width column))))

(defun emacs-window-builtins--batch-motion-scan (position lines width)
  "Return (POSITION . ROWS-MOVED) after moving LINES screen rows."
  (let* ((buffer (current-buffer))
         (minimum (point-min))
         (maximum (point-max))
         (start (emacs-window-builtins--batch-shown-bol position buffer))
         (end (emacs-window-builtins--batch-shown-eol position buffer))
         (suffix (and (> lines 0) (> position start)
                      (emacs-window-builtins--batch-continued-motion-p position end buffer width)))
         (after (if suffix
                    (emacs-window-builtins--batch-suffix-rows start position end width)
                  (cdr (emacs-window-builtins--batch-line-layout start end width))))
         (here start)
         before
         (moved 0))
    (while (and (not suffix) after (<= (car after) position))
      (when (< lines 0) (push here before))
      (setq here (pop after)))
    (if (< lines 0)
        (while (and (> moved lines) (or before (> start minimum)))
          (unless before
            (setq end (1- start)
                  start (emacs-window-builtins--batch-shown-bol end buffer)
                  before (nreverse (cons start (cdr (emacs-window-builtins--batch-line-layout
                                                    start end width))))))
          (setq here (pop before)
                moved (1- moved)))
      (while (and (< moved lines) (or after (< end maximum)))
        (if after
            (setq here (pop after))
          (setq here (1+ end)
                end (emacs-window-builtins--batch-shown-eol here buffer)
                after (cdr (emacs-window-builtins--batch-line-layout here end width))))
        (setq moved (1+ moved)))
      (when (< moved lines) (setq here maximum)))
    (cons here moved)))

(defvar-local emacs-window-builtins--batch-row-cache nil
  "Recent batches of screen row starts keyed by the accessible text and layout.")

(defconst emacs-window-builtins--batch-chunk-size 8192
  "Number of character positions per cache key for line scrolling.")

(defun emacs-window-builtins--batch-row-chunk (buffer start end width)
  "Return (HAS-TAB . ROWS) for an ASCII range, or nil for general motion."
  ;; Align the chunk to complete lines.  One very long source line can
  ;; extend beyond the bounds of an otherwise small cache chunk.
  (when (<= (- end start) (* 4 emacs-window-builtins--batch-chunk-size))
    (let* ((text (buffer-substring-no-properties start end))
           (case-fold-search nil)
           (special (and width (string-match-p "[^\n -~]" text))))
      ;; ASCII layout depends only on the cached width, tab and control
      ;; settings.  Character-width tables may change in place.
      (unless (or (and special (string-match-p "[^\0-\177]" text special))
                  (emacs-window-builtins--batch-shown-p start end))
        (let ((line start) rows)
          (while (< line end)
            (let ((eol (nelisp--motion-eol line buffer)))
              (push line rows)
              (when width
                (if (and special (< (+ start special) eol))
                    (progn
                      (dolist (row (cdr (emacs-window-builtins--batch-line-layout line eol width)))
                        (push row rows))
                      (setq special (string-match-p "[^\n -~]" text
                                                   (min (- end start) (- (1+ eol) start)))))
                  (when (> (- eol line) width)
                    (if emacs-window-builtins--terminal-word-wrap
                        (dolist (row (cdr (emacs-window-builtins--batch-line-layout line eol width)))
                          (push row rows))
                      (let ((row (+ line width)))
                        (while (< row eol)
                          (push row rows)
                          (setq row (+ row width))))))))
              (setq line (1+ eol))))
          (when (= line end) (push end rows))
          (cons (and width (string-search "\t" text)) (vconcat (nreverse rows))))))))

(defun emacs-window-builtins--batch-cache (width)
  "Return the row cache for the current buffer and layout WIDTH."
  (let ((signature (list (buffer-modified-tick) (point-min) (point-max)
                         width tab-width ctl-arrow emacs-window-builtins--terminal-word-wrap)))
    (unless (equal (car emacs-window-builtins--batch-row-cache) signature)
      (setq emacs-window-builtins--batch-row-cache
            (cons signature (make-hash-table :test 'eql))))
    (cdr emacs-window-builtins--batch-row-cache)))

(defun emacs-window-builtins--batch-cached-motion (position lines width table)
  "Return cached screen motion when the requested rows fall within a chunk."
  (let* ((minimum (point-min))
         (size emacs-window-builtins--batch-chunk-size)
         (buffer (current-buffer))
         (chunk (+ minimum (* size (/ (- position minimum) size))))
         (entry (gethash chunk table 'missing)))
    (when (eq entry 'missing)
      (when (>= (hash-table-count table) 8) (clrhash table))
      (let* ((maximum (point-max))
             (start (nelisp--motion-bol (max minimum (- chunk (/ size 2))) buffer))
             (end (nelisp--motion-eol (min maximum (+ chunk size (/ size 2))) buffer)))
        (setq entry (emacs-window-builtins--batch-row-chunk
                     buffer start (if (< end maximum) (1+ end) end) width)))
      (puthash chunk entry table))
    (let ((rows (cdr entry)))
      (when (and rows (> (length rows) 0)
                 (not (and (car entry) (> lines 0) (> position minimum)
                           (not (eq (char-before position) ?\n))
                           (emacs-window-builtins--batch-continued-motion-p
                            position (nelisp--motion-eol position buffer) buffer width))))
        (let ((low 0) (high (length rows)))
          (while (< (1+ low) high)
            (let ((middle (/ (+ low high) 2)))
              (if (<= (aref rows middle) position)
                  (setq low middle)
                (setq high middle))))
          (let ((index (+ low lines)))
            (cond
             ((and (>= index 0) (< index (length rows)))
              (cons (aref rows index) lines))
             ((and (< index 0) (= (aref rows 0) minimum))
              (cons minimum (- low))))))))))

(defun emacs-window-builtins--batch-motion (position lines width cache)
  "Return (POSITION . ROWS-MOVED) for line motion with CACHE when possible."
  ;; Overlays change no tick, so the cached rows are for bare text only.
  (or (and (null (overlays-in (point-min) (point-max)))
           (emacs-window-builtins--batch-cached-motion position lines width cache))
      (emacs-window-builtins--batch-motion-scan position lines width)))

(defvar emacs-window-builtins--batch-scroll-row 0)

(defun emacs-window-builtins--batch-screen-row (start position width height)
  "Return POSITION's screen row from START, capped at HEIGHT."
  (let ((row 0) (buffer (current-buffer)))
    (while (and (< start position) (< row height))
      (let* ((end (emacs-window-builtins--batch-shown-eol start buffer))
             (rows (cdr (emacs-window-builtins--batch-line-layout start end width))))
        (while (and rows (<= (car rows) position) (< row height))
          (setq row (1+ row) rows (cdr rows)))
        (setq start (1+ end))
        (when (<= start position) (setq row (1+ row)))))
    (min row height)))

(defun emacs-window-builtins--batch-scroll (window amount height whole)
  "Apply GNU's line-based scroll to WINDOW."
  (let* ((previous (point))
         (width (emacs-window-builtins--batch-scroll-width window))
         (cache (emacs-window-builtins--batch-cache width))
         (old-start (max (point-min) (min (point-max) (emacs-window-start window))))
         (visible
          (and emacs-window-builtins--terminal-word-wrap (>= previous old-start)
               (let ((bottom (emacs-window-builtins--batch-motion old-start height width cache)))
                 (or (< previous (car bottom)) (< (cdr bottom) height)))))
         ;; GNU's pos_visible_p always returns false on the initial frame.
         (start (if visible old-start
                  (car (emacs-window-builtins--batch-motion previous (- (/ height 2)) width cache))))
         (new-start (car (emacs-window-builtins--batch-motion start amount width cache)))
         (margin (emacs-window-builtins--line-scroll-margin height))
         (preserve scroll-preserve-screen-position))
    (when (and preserve
               (or (<= emacs-window-builtins--batch-scroll-row 0)
                   (not (and (symbolp last-command) (get last-command 'scroll-command)))))
      (setq emacs-window-builtins--batch-scroll-row
            (emacs-window-builtins--batch-screen-row
             old-start previous width height)))
    (when (and (< amount 0) (= start (point-min)))
      (signal 'beginning-of-buffer nil))
    (when (= new-start (point-max))
      (signal 'end-of-buffer nil))
    (setf (emacs-window-start window) new-start)
    (cond
     ((and preserve (zerop margin) (or whole (not (eq preserve t))))
      (goto-char (car (emacs-window-builtins--batch-motion
                       new-start emacs-window-builtins--batch-scroll-row width cache))))
     ((> amount 0)
      (let ((top (if (zerop margin) new-start
                   (car (emacs-window-builtins--batch-motion new-start margin width cache)))))
        (when (< previous top)
          (goto-char
           (if (and preserve (> emacs-window-builtins--batch-scroll-row margin))
               (car (emacs-window-builtins--batch-motion
                     new-start
                     ;; GNU uses total lines for the upper clamp.
                     (min (- (emacs-window-total-lines window) margin 1)
                          emacs-window-builtins--batch-scroll-row)
                     width cache))
             top)))))
     ((< amount 0)
      (let* ((rows (- height margin))
             (bottom (emacs-window-builtins--batch-motion new-start rows width cache)))
        (when (and (= (cdr bottom) rows) (>= previous (car bottom)))
          (goto-char (car (if preserve
                              (emacs-window-builtins--batch-motion
                               new-start (max margin (min (1- rows)
                                                         emacs-window-builtins--batch-scroll-row))
                               width cache)
                            (emacs-window-builtins--batch-motion (car bottom) -1 width cache))))))))
    (setf (emacs-window-point window) (point))
    nil))

(provide 'emacs-window-batch-scroll)
