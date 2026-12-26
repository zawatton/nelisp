;;; emacs-cc-xdisp-1.el --- xdisp C-core compatibility -*- lexical-binding: t; -*-
;;; Code:

(unless (boundp 'glyphless-char-display)
  (put 'glyphless-char-display 'char-table-extra-slots 1)
  (defvar glyphless-char-display (make-char-table 'glyphless-char-display)
    "Character table of glyphless display methods.")
  (set-char-table-extra-slot glyphless-char-display 0 'empty-box))

(defun emacs-cc-xdisp-1--object-string (object)
  (cond ((stringp object) object)
        ((null object) (and (fboundp 'buffer-string) (buffer-string)))
        ((and (fboundp 'bufferp) (bufferp object))
         (with-current-buffer object (buffer-string)))
        ((and (fboundp 'windowp) (windowp object))
         (let ((b (window-buffer object)))
           (when (and (fboundp 'bufferp) (bufferp b))
             (with-current-buffer b (buffer-string)))))
        (t (signal 'wrong-type-argument (list 'buffer-or-string-p object)))))

(unless (fboundp 'bidi-find-overridden-directionality)
  (defun emacs-cc-xdisp-1--bidi-class (character)
    "Return CHARACTER's Unicode bidi class, when the property table is loaded.
Use a small bootstrap fallback for core Latin and formatting characters."
    (if (fboundp 'get-char-code-property)
        (get-char-code-property character 'bidi-class)
      (cond
       ((= character 10) 'B)
       ((= character 9) 'S)
       ((= character 32) 'WS)
       ((and (>= character ?0) (<= character ?9)) 'EN)
       ((or (and (>= character ?A) (<= character ?Z))
            (and (>= character ?a) (<= character ?z))
            (and (>= character #x00c0) (<= character #x024f))
            (>= character #x2e80)) 'L)
       ((and (>= character #x0590) (<= character #x05ff)) 'R)
       ((or (and (>= character #x0600) (<= character #x07bf))
            (and (>= character #x08a0) (<= character #x08ff))) 'AL)
       ((= character #x202a) 'LRE)
       ((= character #x202b) 'RLE)
       ((= character #x202c) 'PDF)
       ((= character #x202d) 'LRO)
       ((= character #x202e) 'RLO)
       ((= character #x2066) 'LRI)
       ((= character #x2067) 'RLI)
       ((= character #x2068) 'FSI)
       ((= character #x2069) 'PDI)
       (t 'ON))))

  (defun emacs-cc-xdisp-1--bidi-fsi-direction (text start)
    "Return the first strong class in the FSI at START, defaulting to L."
    (let ((i (1+ start)) (depth 0) direction)
      (while (and (< i (length text)) (not direction))
        (let ((class (emacs-cc-xdisp-1--bidi-class (aref text i))))
          (cond
           ((memq class '(LRI RLI FSI)) (setq depth (1+ depth)))
           ((eq class 'PDI)
            (if (= depth 0)
                (setq i (length text))
              (setq depth (1- depth))))
           ((and (= depth 0) (eq class 'L)) (setq direction 'L))
           ((and (= depth 0) (memq class '(R AL))) (setq direction 'R))))
        (setq i (1+ i)))
      (or direction 'L)))

  (defun emacs-cc-xdisp-1--bidi-next-level (level direction)
    "Return the next greater even or odd embedding LEVEL for DIRECTION."
    (if (eq direction 'L)
        (if (zerop (% level 2)) (+ level 2) (1+ level))
      (if (= (% level 2) 0) (1+ level) (+ level 2))))

  (defun emacs-cc-xdisp-1--bidi-scan-overrides
      (text start end offset base)
    "Scan TEXT from START to END for bidi overrides, returning a position."
    (let* ((base-level (if (eq base 'R) 1 0))
           (stack (list (list base-level nil nil)))
           (i 0) found)
      (while (and (< i end) (not found))
        (let* ((character (aref text i))
               (class (emacs-cc-xdisp-1--bidi-class character))
               (top (car stack))
               (level (car top))
               (override (cadr top))
               (resolved (if (and override
                                  (not (memq class '(BN B LRE LRO RLE RLO PDF
                                                     LRI RLI FSI PDI))))
                             override class)))
          (cond
           ((= character 10)
            (setq stack (list (list base-level nil nil))))
           ((memq class '(LRE RLE LRO RLO LRI RLI FSI))
            (let* ((direction (cond ((memq class '(RLE RLO RLI)) 'R)
                                    ((eq class 'FSI)
                                     (emacs-cc-xdisp-1--bidi-fsi-direction text i))
                                    (t 'L)))
                   (next (emacs-cc-xdisp-1--bidi-next-level level direction)))
              (when (<= next 125)
                (setq stack
                      (cons (list next
                                  (cond ((eq class 'LRO) 'L)
                                        ((eq class 'RLO) 'R)
                                        (t override))
                                  (memq class '(LRI RLI FSI)))
                            stack)))))
           ((eq class 'PDF)
            (when (and (cdr stack) (not (nth 2 top)))
              (setq stack (cdr stack))))
           ((eq class 'PDI)
            (while (and (cdr stack) (not (nth 2 (car stack))))
              (setq stack (cdr stack)))
            (when (and (cdr stack) (nth 2 (car stack)))
              (setq stack (cdr stack))))
           ((and (>= i start)
                 (or (and (eq class 'L) (eq resolved 'R))
                     (and (memq class '(R AL)) (eq resolved 'L))
                     (and (memq class '(L EN))
                          (> level (if (eq base 'L) 0 2)))
                     (and (memq class '(R AL)) (> level 1))
                     (and (memq class '(EN ES ET AN CS NSM BN ON))
                          (> level (if (eq base 'L) 1 2)))))
            (setq found (+ offset i))))
        (setq i (1+ i))))
      found))

  (defun emacs-cc-xdisp-1--subarray-index (value size default)
    "Return VALUE normalized as a string subarray index of SIZE."
    (cond
     ((null value) default)
     ((and (integerp value) (fixnump value))
      (if (< value 0) (+ value size) value))
     (t (signal 'wrong-type-argument (list 'integerp value)))))

  (defun emacs-cc-xdisp-1--buffer-position (value)
    "Return VALUE's Emacs buffer position, resolving markers and bignums."
    (cond
     ((and (fboundp 'markerp) (markerp value)) (marker-position value))
     ((integerp value) (max most-negative-fixnum
                            (min most-positive-fixnum value)))
     (t (signal 'wrong-type-argument (list 'integer-or-marker-p value)))))

  (defun bidi-find-overridden-directionality (from to object &optional base-dir)
    "Return position between FROM and TO where directionality was overridden."
    (let* ((buffer (cond ((and (fboundp 'bufferp) (bufferp object)) object)
                         ((and (fboundp 'windowp) (windowp object))
                          (window-buffer object))
                         ((null object) (current-buffer))))
           (string-object (stringp object))
           (text (emacs-cc-xdisp-1--object-string object))
           (offset (if (and buffer (not string-object))
                       (with-current-buffer buffer (point-min))
                     0))
           (base (if (eq base-dir 'right-to-left) 'R 'L)))
      (if string-object
          (if (and (fboundp 'multibyte-string-p)
                   (not (multibyte-string-p text)))
              nil
            (let* ((size (length text))
                   (start (emacs-cc-xdisp-1--subarray-index from size 0))
                   (end (emacs-cc-xdisp-1--subarray-index to size size)))
              (unless (and (<= 0 start) (<= start end) (<= end size))
                (signal 'args-out-of-range (list text from to)))
              (if (>= start size)
                  nil
                (emacs-cc-xdisp-1--bidi-scan-overrides text start end 0 base))))
        (let* ((bounds (with-current-buffer buffer (cons (point-min) (point-max))))
               (min-pos (car bounds)) (max-pos (cdr bounds)))
          (if (or (and (boundp 'bidi-display-reordering)
                       (with-current-buffer buffer (not bidi-display-reordering)))
                  (and (boundp 'enable-multibyte-characters)
                       (with-current-buffer buffer
                         (not enable-multibyte-characters))))
              nil
            (let ((start-pos (emacs-cc-xdisp-1--buffer-position from))
                  (end-pos (emacs-cc-xdisp-1--buffer-position to)))
              (when (> start-pos end-pos)
                (let ((old start-pos)) (setq start-pos end-pos end-pos old)))
              (unless (and (<= min-pos start-pos) (<= end-pos max-pos))
                (signal 'args-out-of-range (list buffer from to)))
              (if (>= start-pos max-pos)
                  nil
                (emacs-cc-xdisp-1--bidi-scan-overrides
                 text (- start-pos offset) (- end-pos offset) offset base)))))))))

(unless (fboundp 'bidi-resolved-levels)
  (defun bidi-resolved-levels (&optional vpos)
    "Return the resolved bidirectional levels of characters at VPOS."
    (when (and vpos
               (not (and (integerp vpos)
                         (or (not (fboundp 'fixnump)) (fixnump vpos)))))
      (signal 'wrong-type-argument (list 'fixnump vpos)))
    (when (fboundp 'emacs-redisplay-bidi-resolved-levels)
      (emacs-redisplay-bidi-resolved-levels vpos))))

(unless (fboundp 'emacs-cc-xdisp-1--visible-string)
  (defun emacs-cc-xdisp-1--visible-string ()
    "Return the accessible text of the current buffer that is displayed.
Text made invisible per `buffer-invisibility-spec' is left out, and an
invisible run with an ellipsis contributes \"...\", as GNU measures it."
    (let ((pos (point-min)) (end (point-max)) (parts nil) (hidden nil))
      (if (not (next-char-property-change pos end))
          (buffer-string)
        (while (< pos end)
          (let ((next (next-char-property-change pos end))
                (inv (invisible-p pos)))
            (cond ((not inv)
                   (setq hidden nil)
                   (push (buffer-substring pos next) parts))
                  ((and (not (eq inv t)) (not hidden))
                   (setq hidden t)
                   (push "..." parts)))
            (setq pos next)))
        (apply #'concat (nreverse parts))))))

(unless (fboundp 'buffer-text-pixel-size)
  (defun buffer-text-pixel-size (&optional buffer-or-name window x-limit y-limit)
    "Return the dimensions of whole text of BUFFER-OR-NAME in WINDOW."
    (ignore window)
    (let* ((b (cond ((null buffer-or-name) (current-buffer))
                    ((and (fboundp 'bufferp) (bufferp buffer-or-name)) buffer-or-name)
                    ((stringp buffer-or-name) (get-buffer buffer-or-name))
                    (t nil))))
      (unless (and b (buffer-live-p b))
        (signal 'wrong-type-argument (list 'buffer-live-p buffer-or-name)))
      (let* ((s (with-current-buffer b (emacs-cc-xdisp-1--visible-string)))
             (lines (split-string s "\n" nil)) (wid 0))
        ;; A text terminal measures in columns and lines, as GNU does in
        ;; batch.  A zero width made width-filling loops such as
        ;; `tab-bar-auto-width' (through `string-pixel-width') never end.
        (dolist (line lines)
          (setq wid (max wid (if (fboundp 'string-width) (string-width line)
                               (length line)))))
        (let ((height (if (string-empty-p s) 0 (length lines))))
          ;; GNU batch: a negative Y-LIMIT measures nothing and a negative
          ;; X-LIMIT does not limit.
          ;; GNU batch: a negative Y-LIMIT measures no lines; the width is
          ;; then kept only when X-LIMIT is negative (no cap) as well.
          (if (and (integerp y-limit) (< y-limit 0))
              (cons (if (and (integerp x-limit) (< x-limit 0)) wid 0) 0)
            (cons (if (and (integerp x-limit) (>= x-limit 0)) (min wid x-limit) wid)
                  (if (integerp y-limit) (min height y-limit) height))))))))

(unless (fboundp 'current-bidi-paragraph-direction)
  (defun emacs-cc-xdisp-1--paragraph-bidi-class (character)
    "Return the Unicode bidi class of CHARACTER when its property is known."
    (let ((class (and (fboundp 'get-char-code-property)
                      (get-char-code-property character 'bidi-class))))
      (or (and (memq class '(L R AL)) class)
          ;; The character property table is the source of truth.  These
          ;; ranges are a bootstrap fallback for images loaded before it.
          (cond
           ((or (and (>= character #x0590) (<= character #x05ff))
                (and (>= character #xfb1d) (<= character #xfb4f))) 'R)
           ((or (and (>= character #x0600) (<= character #x07bf))
                (and (>= character #x08a0) (<= character #x08ff))
                (and (>= character #xfb50) (<= character #xfdff))
                (and (>= character #xfe70) (<= character #xfeff))) 'AL)
           ((and (fboundp 'get-char-code-property)
                 (memq (get-char-code-property character 'general-category)
                       '(Lu Ll Lt Lm Lo))) 'L)
           (t class)))))

  (defun emacs-cc-xdisp-1--bidi-paragraph-start (position regexp)
    "Return the preceding bidi paragraph start at POSITION using REGEXP."
    (save-excursion
      (goto-char position)
      (beginning-of-line)
      (if (looking-at regexp)
          (point)
        (let (found)
          ;; Search backward in the regex engine instead of calling
          ;; `forward-line' and `looking-at' once per line.  Redisplay asks
          ;; for this boundary repeatedly while laying out long buffers.
          (while (and (not found)
                      (> (point) (point-min))
                      (re-search-backward regexp nil t))
            (if (= (match-beginning 0) (line-beginning-position))
                (setq found (line-beginning-position))
              ;; `looking-at' in the old loop tested only line beginnings, so
              ;; skip any unanchored match elsewhere on its line.
              (goto-char (line-beginning-position))
              (when (> (point) (point-min))
                (backward-char 1))))
          (or found (point-min))))))

  (defun emacs-cc-xdisp-1--bidi-paragraph-boundary-p
      (position start-regexp separate-regexp)
    "Return non-nil if POSITION starts a bidi paragraph boundary."
    (save-excursion
      (goto-char position)
      (or (looking-at separate-regexp)
          (looking-at start-regexp))))

  (defun current-bidi-paragraph-direction (&optional buffer)
    "Return the base direction of the paragraph at point in BUFFER.
An explicit `bidi-paragraph-direction' takes precedence.  Otherwise,
direction comes from the first strong bidi character in the paragraph;
neutral paragraphs inherit the nearest preceding paragraph's direction."
    (when (and buffer
               (not (and (bufferp buffer) (buffer-live-p buffer))))
      (signal 'wrong-type-argument (list 'bufferp buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (cond
       ((or (not (bound-and-true-p bidi-display-reordering))
            (and (boundp 'enable-multibyte-characters)
                 (not enable-multibyte-characters))
            (bound-and-true-p redisplay--inhibit-bidi))
        'left-to-right)
       ((and (boundp 'bidi-paragraph-direction)
             bidi-paragraph-direction)
        bidi-paragraph-direction)
       (t
        (let* ((start-regexp
                (if (and (boundp 'bidi-paragraph-start-re)
                         (stringp bidi-paragraph-start-re))
                    bidi-paragraph-start-re
                  "^\\(\f\\|[ \t]*\\)$"))
               (separate-regexp
                (if (and (boundp 'bidi-paragraph-separate-re)
                         (stringp bidi-paragraph-separate-re))
                    bidi-paragraph-separate-re
                  "^[ \t\f]*$"))
               (position (point))
               paragraph-start
               direction)
          ;; Match xdisp.c's point-at-EOB and trailing-whitespace handling:
          ;; paragraph separators have the direction of the preceding text.
          (when (and (>= position (point-max)) (> position (point-min)))
            (setq position (1- position)))
          (save-excursion
            (goto-char position)
            (when (looking-at "[\f\t ]*\n")
              (while (and (> position (point-min))
                          (memq (char-after position) '(?\n ?\f ?\t ?\s)))
                (setq position (1- position)))))
          (setq paragraph-start
                (emacs-cc-xdisp-1--bidi-paragraph-start
                 position start-regexp))
          (while (and (not direction) paragraph-start)
            (let ((scan paragraph-start)
                  (isolate-depth 0)
                  (stop nil))
              (while (and (< scan (point-max)) (not direction) (not stop))
                (let* ((character (char-after scan))
                       (class (emacs-cc-xdisp-1--paragraph-bidi-class
                               character)))
                  (if (= character ?\n)
                      (let ((next (1+ scan)))
                        (if (and (< next (point-max))
                                 (emacs-cc-xdisp-1--bidi-paragraph-boundary-p
                                  next start-regexp separate-regexp))
                            (setq stop t)
                          (setq scan next)))
                    (cond
                     ((memq class '(LRI RLI FSI))
                      (setq isolate-depth (1+ isolate-depth)))
                     ((eq class 'PDI)
                      (when (> isolate-depth 0)
                        (setq isolate-depth (1- isolate-depth))))
                     ((and (= isolate-depth 0) (eq class 'L))
                      (setq direction 'left-to-right))
                     ((and (= isolate-depth 0) (memq class '(R AL)))
                      (setq direction 'right-to-left)))
                    (setq scan (1+ scan)))))
            (unless direction
              (if (<= paragraph-start (point-min))
                  (setq paragraph-start nil)
                (let ((previous
                       (emacs-cc-xdisp-1--bidi-paragraph-start
                        (1- paragraph-start) start-regexp)))
                  (setq paragraph-start
                        (and (< previous paragraph-start) previous)))))))
          (or direction 'left-to-right)))))))

(unless (fboundp 'display--line-is-continued-p)
  (defun display--line-is-continued-p ()
    "Return non-nil if the current screen line is continued on display."
    (and (fboundp 'emacs-redisplay-line-is-continued-p)
         (emacs-redisplay-line-is-continued-p))))

(unless (fboundp 'format-mode-line)
  (defun format-mode-line (format &optional face window buffer)
    "Return FORMAT rendered as a mode-line string."
    (if (fboundp 'emacs-redisplay-format-mode-line)
        (emacs-redisplay-format-mode-line format face window buffer)
      "")))

(unless (fboundp 'get-display-property)
  (defun get-display-property (position spec &optional object properties)
    "Get the value of the display specification SPEC at POSITION."
    (when properties
      (unless (listp properties)
        (signal 'wrong-type-argument (list 'listp properties))))
    (let ((display (if properties
                       properties
                     (get-text-property position 'display object)))
          entry)
      (cond
       ((vectorp display)
        (let ((i 0))
          (while (and (< i (length display)) (not entry))
            (let ((candidate (aref display i)))
              (when (and (consp candidate) (consp (cdr candidate))
                         (eq (car candidate) spec))
                (setq entry candidate)))
            (setq i (1+ i)))))
       ((and (consp display) (consp (car display)))
        (while (and (consp display) (not entry))
          (let ((candidate (car display)))
            (when (and (consp candidate) (consp (cdr candidate))
                       (eq (car candidate) spec))
              (setq entry candidate)))
          (setq display (cdr display))))
       ((and (consp display) (consp (cdr display))
             (eq (car display) spec))
        (setq entry display)))
      (when entry
        (if (null (cddr entry)) (cadr entry) (cdr entry))))))

(unless (fboundp 'line-pixel-height)
  (defun line-pixel-height ()
    "Return height in pixels of text line in the selected window."
    1))

(defvar long-line-threshold 50000
  "Minimum displayed line length that enables long-line optimizations.
Nil disables detection, matching GNU Emacs.")

(defun emacs-cc-xdisp-1--fixnum-p (value)
  "Return non-nil when VALUE is a fixnum."
  (and (integerp value) (fixnump value)))

(defun emacs-cc-xdisp-1--c-int (value)
  "Convert fixnum VALUE as an assignment to GNU Emacs' C `int'."
  (let ((unsigned (logand value #xffffffff)))
    (if (>= unsigned #x80000000) (- unsigned #x100000000) unsigned)))

(defun emacs-cc-xdisp-1--c-trunc-div (numerator denominator)
  "Divide integers like C, truncating the quotient toward zero."
  (let ((quotient (/ (abs numerator) (abs denominator))))
    (if (eq (< numerator 0) (< denominator 0)) quotient (- quotient))))

(defun emacs-cc-xdisp-1--image-hot-spot-p (area x y)
  "Return non-nil when AREA contains pixel X,Y, following xdisp.c."
  (when (consp area)
    (let ((kind (car area)) (data (cdr area)))
      (cond
       ((eq kind 'rect)
        (let ((top-left (car-safe data)) (bottom-right (cdr-safe data)))
          (and (consp top-left) (consp bottom-right)
               (emacs-cc-xdisp-1--fixnum-p (car top-left))
               (emacs-cc-xdisp-1--fixnum-p (cdr top-left))
               (emacs-cc-xdisp-1--fixnum-p (car bottom-right))
               (emacs-cc-xdisp-1--fixnum-p (cdr bottom-right))
               (>= x (car top-left)) (>= y (cdr top-left))
               (<= x (car bottom-right)) (<= y (cdr bottom-right)))))
       ((eq kind 'circle)
        (let ((center (car-safe data)) (radius (cdr-safe data)))
          (and (consp center)
               (emacs-cc-xdisp-1--fixnum-p (car center))
               (emacs-cc-xdisp-1--fixnum-p (cdr center))
               (numberp radius)
               (let ((dx (- (car center) x)) (dy (- (cdr center) y)))
                 (<= (+ (* dx dx) (* dy dy)) (* radius radius))))))
       ((eq kind 'poly)
        (let ((points data) (inside nil)
              (count (and (vectorp data) (length data))))
          (when (and count (>= count 6) (= (% count 2) 0)
                     (let ((i 0) (valid t))
                       (while (and (< i count) valid)
                         (unless (emacs-cc-xdisp-1--fixnum-p (aref points i))
                           (setq valid nil))
                         (setq i (1+ i)))
                       valid))
            (let* ((x1 (emacs-cc-xdisp-1--c-int (aref points (- count 2))))
                   (y1 (emacs-cc-xdisp-1--c-int (aref points (1- count))))
                   (i 0))
              (while (< i count)
                (let* ((x0 (emacs-cc-xdisp-1--c-int (aref points i)))
                       (y0 (emacs-cc-xdisp-1--c-int (aref points (1+ i))))
                       (crosses (if (>= x0 x) (< x1 x) (>= x1 x))))
                  (when (and crosses (not (and (> y y0) (> y y1))))
                    (let* ((numerator (* (- y1 y0) (- x x0)))
                           (denominator (- x1 x0))
                           (intersection
                            (+ y0 (emacs-cc-xdisp-1--c-trunc-div
                                   numerator denominator))))
                      (when (< y intersection)
                        (setq inside (not inside)))))
                  (setq x1 x0 y1 y0 i (+ i 2))))
            inside))))))))

(defun emacs-cc-xdisp-1--long-line-clip (buffer)
  "Return BUFFER's current narrowing bounds when available."
  (when (and (fboundp 'nelisp-ec-buffer-narrow-start)
             (fboundp 'nelisp-ec-buffer-narrow-end))
    (cons (nelisp-ec-buffer-narrow-start buffer)
          (nelisp-ec-buffer-narrow-end buffer))))

(defun emacs-cc-xdisp-1--long-line-found-p (text threshold)
  "Return non-nil when TEXT has a line longer than THRESHOLD."
  (let ((index 0)
        (line-start 0)
        (length (length text))
        found)
    (while (and (< index length) (not found))
      (if (= (aref text index) ?\n)
          (progn
            (when (> (1+ (- index line-start)) threshold)
              (setq found t))
            (setq line-start (1+ index)))
        (when (> (1+ (- index line-start)) threshold)
          (setq found t)))
      (setq index (1+ index)))
    (or found (> (- length line-start) threshold))))

(defun emacs-cc-xdisp-1--update-long-line-state (buffer text-tick text-function)
  "Update BUFFER's long-line state during a redisplay pass.
TEXT-FUNCTION is called only when GNU's change trigger requests a scan."
  (when (and buffer
             (fboundp 'emacs-buffer-buffer-local-variables)
             (fboundp 'emacs-buffer-set-buffer-local-value))
    (let* ((previous
            (cdr (assq 'emacs-cc-xdisp-1--long-line-state
                       (emacs-buffer-buffer-local-variables buffer))))
           (clip (emacs-cc-xdisp-1--long-line-clip buffer))
           (old-tick (car-safe previous))
           (latched (nth 2 previous))
           (scan-p (or (null previous)
                       (not (equal clip (nth 1 previous)))
                       (and text-tick old-tick
                            (> (- text-tick old-tick) 8))))
           (threshold long-line-threshold))
      (when (and scan-p (not latched) threshold (integerp threshold))
        (setq latched
              (emacs-cc-xdisp-1--long-line-found-p
               (funcall text-function) threshold)))
      (emacs-buffer-set-buffer-local-value
       'emacs-cc-xdisp-1--long-line-state buffer (list text-tick clip latched))
      latched)))

(unless (fboundp 'long-line-optimizations-p)
  (defun long-line-optimizations-p ()
    "Return non-nil if long-line optimizations are in effect in current buffer."
    (let ((buffer (cond
                   ((fboundp 'emacs-buffer--property-current-buffer)
                    (emacs-buffer--property-current-buffer))
                   ((and (boundp 'nelisp-ec--current-buffer)
                         nelisp-ec--current-buffer)
                    nelisp-ec--current-buffer)
                   ((fboundp 'emacs-buffer--current)
                    (emacs-buffer--current))
                   (t nil))))
      (and buffer
           (fboundp 'emacs-buffer-buffer-local-variables)
           (nth 2 (cdr (assq 'emacs-cc-xdisp-1--long-line-state
                             (emacs-buffer-buffer-local-variables buffer))))))))

(unless (fboundp 'lookup-image-map)
  (defun lookup-image-map (map x y)
    "Lookup in image map MAP coordinates X and Y."
    (if (null map)
        nil
      (unless (and (integerp x) (fixnump x))
        (signal 'wrong-type-argument (list 'fixnump x)))
      (unless (and (integerp y) (fixnump y))
        (signal 'wrong-type-argument (list 'fixnump y)))
      (let ((x (max -2147483648 (min 2147483647 x)))
            (y (max -2147483648 (min 2147483647 y))))
        (catch 'hit
          (while (consp map)
            (let ((item (car map)))
              (when (and (consp item)
                         (emacs-cc-xdisp-1--image-hot-spot-p (car item) x y))
                (throw 'hit item)))
            (setq map (cdr map)))
          nil)))))

(unless (fboundp 'move-point-visually)
  (defun move-point-visually (direction)
    "Move point in the visual order in the specified DIRECTION."
    (unless (and (integerp direction) (fixnump direction))
      (signal 'wrong-type-argument (list 'fixnump direction)))
    (if (fboundp 'emacs-redisplay-move-point-visually)
        (emacs-redisplay-move-point-visually direction)
      (signal 'args-out-of-range (list (point) (point))))))

(when (fboundp 'nelisp--write-stdout-bytes)
  (defun remember-mouse-glyph (frame x y)
    "Return the extents of glyph in FRAME for mouse event generation."
    (unless (fboundp 'emacs-frame-pixels-remember-mouse-glyph)
      (require 'emacs-frame-pixels))
    (emacs-frame-pixels-remember-mouse-glyph frame x y)))

(provide 'emacs-cc-xdisp-1)
