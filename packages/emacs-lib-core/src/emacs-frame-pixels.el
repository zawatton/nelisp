;;; emacs-frame-pixels.el --- Backend-neutral realized pixel geometry -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'emacs-frame)
(require 'emacs-window)
(defvar tty-defined-color-alist nil
  "Terminal palette, initially empty before a terminal driver registers it.")

(defun emacs-frame-pixels--preserved-mini-height (frame-lines)
  "Return the current mini-window height to preserve in FRAME-LINES, or nil.
Only preserve an expanded mini-window while a minibuffer or echo message is
active and automatic mini-window resizing is enabled."
  (let* ((mini (and (boundp 'emacs-minibuffer--window)
                    emacs-minibuffer--window))
         (active (and (boundp 'emacs-minibuffer--depth)
                      (> emacs-minibuffer--depth 0)))
         (message (and (not active)
                       (boundp 'emacs-special-buffers-echo-message)
                       (stringp emacs-special-buffers-echo-message)
                       (> (length emacs-special-buffers-echo-message) 0)))
         (policy (and (boundp 'resize-mini-windows) resize-mini-windows)))
    (when (and mini policy (> (emacs-window-total-lines mini) 1)
               (or active message))
      (let* ((maximum (if (and (boundp 'max-mini-window-height)
                               (integerp max-mini-window-height))
                          max-mini-window-height
                        (if (and (boundp 'max-mini-window-height)
                                 (floatp max-mini-window-height))
                            (floor (* max-mini-window-height frame-lines))
                          (floor frame-lines 4))))
             (maximum (max 1 (min (max 1 (1- frame-lines)) maximum))))
        (min maximum (max 1 (emacs-window-total-lines mini)))))))

(defun emacs-frame-pixels-menu-bar-height (&optional frame)
  "Return FRAME's menu bar height in realized pixels.
A GUI backend may publish a measured `menu-bar-pixel-height' (a toolkit
menu bar is not a text line); otherwise the menu bar is whole cell rows."
  (let* ((frame (or frame (emacs-frame-selected-frame)))
         (lines (max 0 (emacs-frame-menu-bar-lines frame)))
         (pixels (emacs-frame-frame-parameter frame 'menu-bar-pixel-height)))
    (cond ((= lines 0) 0)
          ((and (integerp pixels) (> pixels 0)) pixels)
          (t (* lines (emacs-frame-frame-char-height frame))))))

(defun emacs-frame-pixels-top-chrome-height (&optional frame)
  "Return FRAME's reserved top chrome height in realized pixels."
  (let* ((frame (or frame (emacs-frame-selected-frame))))
    (+ (emacs-frame-pixels-menu-bar-height frame)
       (if (> (emacs-frame-tool-bar-lines frame) 0)
           (max 0 (emacs-frame-tool-bar-pixel-height frame))
         0))))

(defun emacs-frame-pixels-top-chrome-lines (&optional frame)
  "Return FRAME's reserved top chrome origin rounded up to cell rows."
  (let* ((frame (or frame (emacs-frame-selected-frame)))
         (height (emacs-frame-frame-char-height frame))
         (pixels (emacs-frame-pixels-top-chrome-height frame)))
    (/ (+ pixels (1- height)) height)))

(defvar emacs-window--layout-tick)

(defvar emacs-frame-pixels--top-offset-cache nil
  "Last `emacs-frame-pixels-window-top-offset' answer with its inputs.")

(defun emacs-frame-pixels-window-top-offset (&optional frame)
  "Return the cell rows above FRAME's windows that GNU Emacs leaves out.
See `emacs-frame-pixels--window-top-offset'.  Window edge functions ask
for this several times a cursor key; the answer is kept with every input
it reads and the layout tick, which frame parameter changes advance."
  (let* ((selected (selected-frame))
         (shared (if (and frame (emacs-frame-p frame)) frame
                   (emacs-frame-selected-frame)))
         (parameters (and shared (emacs-frame-parameters shared)))
         (cache emacs-frame-pixels--top-offset-cache))
    (if (and shared cache
             (eq (aref cache 0) (bound-and-true-p emacs-window--layout-tick))
             (eq (aref cache 1) selected)
             (eq (aref cache 2) shared)
             (eq (aref cache 3) parameters)
             (eql (aref cache 4) (emacs-frame-menu-bar-lines shared))
             (eql (aref cache 5) (emacs-frame-tool-bar-lines shared))
             (eql (aref cache 6) (emacs-frame-tool-bar-pixel-height shared))
             (eql (aref cache 7) emacs-frame--char-height)
             (eql (aref cache 8) (cdr (assq 'char-height parameters)))
             (eql (aref cache 9) (cdr (assq 'menu-bar-pixel-height parameters))))
        (aref cache 10)
      (let ((value (emacs-frame-pixels--window-top-offset frame)))
        (when shared
          (setq emacs-frame-pixels--top-offset-cache
                (vector (bound-and-true-p emacs-window--layout-tick)
                        selected shared parameters
                        (emacs-frame-menu-bar-lines shared)
                        (emacs-frame-tool-bar-lines shared)
                        (emacs-frame-tool-bar-pixel-height shared)
                        emacs-frame--char-height
                        (cdr (assq 'char-height parameters))
                        (cdr (assq 'menu-bar-pixel-height parameters))
                        value)))
        value))))

(defun emacs-frame-pixels--window-top-offset (&optional frame)
  "Return the cell rows above FRAME's windows that GNU Emacs leaves out.
On a graphic frame GNU Emacs draws the menu bar and the tool bar outside
the frame's native area, so its windows start at row 0; this frame keeps
them on its top rows.  Window coordinates subtract these rows.  On a
terminal the menu bar is a frame row in GNU Emacs too, so this is 0."
  (if (and (fboundp 'display-graphic-p) (display-graphic-p))
      (let* ((frame (if (and frame (emacs-frame-p frame)) frame
                      ;; A public frame object stands for the shared selected
                      ;; frame.
                      (emacs-frame-selected-frame)))
             (menu (max 0 (emacs-frame-menu-bar-lines frame)))
             (tool (emacs-frame-tool-bar-lines frame)))
        ;; As `emacs-frame-pixels-top-chrome-lines', reading the frame's own
        ;; fields: this runs for every window edge asked for, several times
        ;; a key.
        (if (and (= menu 0) (<= tool 0))
            0
          (let* ((parameters (emacs-frame-parameters frame))
                 (height (or (cdr (assq 'char-height parameters))
                             emacs-frame--char-height))
                 (menu-pixels (cdr (assq 'menu-bar-pixel-height parameters)))
                 (pixels (+ (cond ((= menu 0) 0)
                                  ((and (integerp menu-pixels) (> menu-pixels 0))
                                   menu-pixels)
                                  (t (* menu height)))
                            (if (> tool 0)
                                (max 0 (emacs-frame-tool-bar-pixel-height frame))
                              0))))
            (/ (+ pixels (1- height)) height))))
    0))

(defun emacs-frame-pixels-body-y (row &optional frame)
  "Translate logical body ROW to exact frame pixels for FRAME."
  (let* ((frame (or frame (emacs-frame-selected-frame)))
         (height (emacs-frame-frame-char-height frame))
         (chrome (emacs-frame-pixels-top-chrome-height frame))
         ;; `emacs-frame-pixels-top-chrome-lines' in pixels, from one
         ;; reading of the chrome height.
         (rounded (* (/ (+ chrome (1- height)) height) height))
         (border (if (emacs-frame-frame-parameter frame 'parent-frame)
                     (max 0
                          (or (emacs-frame-frame-parameter
                               frame 'child-frame-border-width)
                              (emacs-frame-frame-parameter
                               frame 'internal-border-width)
                              0))
                   0)))
    (+ border (- (* row height)
                 (- rounded chrome)))))

(defun emacs-frame-pixels-install (frame width height provider)
  "Attach measured cell WIDTH/HEIGHT and a pixel PROVIDER to FRAME.
PROVIDER accepts an operation followed by its arguments.  :measure returns
the logical (WIDTH . HEIGHT) of a string; :cells returns visible glyph boxes
as (WINDOW POSITION X Y WIDTH HEIGHT COLUMN ROW TEXT ACTUAL-COLUMN).  Coordinates are
frame pixels and positions are character positions, never UTF-8 byte indices.
This contract belongs to the editor; native shaping belongs to the backend."
  (unless (and (integerp width) (> width 0) (integerp height) (> height 0))
    (signal 'wrong-type-argument (list 'positive-cell-metrics width height)))
  (emacs-frame-set-frame-parameter frame 'char-width width)
  (emacs-frame-set-frame-parameter frame 'char-height height)
  (emacs-frame-set-frame-parameter frame 'pixel-provider provider)
  (setf (emacs-frame-pixel-width frame)
        (+ (* (emacs-frame-width frame) width)
           (max 0 (or (emacs-frame-frame-parameter frame 'pixel-extra-width) 0)))
        (emacs-frame-pixel-height frame) (* (emacs-frame-height frame) height)))

(defun emacs-frame-pixels-resize (frame pixel-width pixel-height
                                  &optional window-tree-lines)
  "Resize FRAME and its shared window layout to realized physical pixels.
Keep fractional-cell remainder pixels in the frame's public dimensions.
WINDOW-TREE-LINES lets a frontend report a native root/minibuffer allocation
that is smaller than the frame's text grid."
  (let* ((cell-height (emacs-frame-frame-char-height frame))
         (horizontal-insets (max 0 (or (emacs-frame-frame-parameter
                                        frame 'pixel-extra-width) 0)))
         (cols (max 2 (/ (max 0 (- pixel-width horizontal-insets))
                         (emacs-frame-frame-char-width frame))))
         (top-pixels (emacs-frame-pixels-top-chrome-height frame))
         (top (emacs-frame-pixels-top-chrome-lines frame))
         (body-lines (max 2 (/ (max 0 (- pixel-height top-pixels)) cell-height)))
         (minibuffer-lines
          (or (emacs-frame-pixels--preserved-mini-height body-lines)
              1))
         ;; GUI frame height is the text grid.  Menu and tool bars occupy
         ;; physical chrome above that grid; they are not extra frame lines.
         (frame-lines body-lines)
         (layout-lines (max 2 (min frame-lines
                                   (or window-tree-lines frame-lines)))))
    (emacs-frame-set-frame-size frame cols frame-lines)
    (setf (emacs-frame-pixel-width frame) pixel-width
          (emacs-frame-pixel-height frame)
          (max 0 (- pixel-height top-pixels)))
    ;; As in GNU, a graphic window's total width includes its fringes and
    ;; scroll bar, so the root covers the native width, not the text grid.
    (let* ((cw (emacs-frame-frame-char-width frame))
           (total (if (> horizontal-insets 0)
                      (max cols (/ (+ pixel-width cw -1) cw))
                    cols)))
      (emacs-window-layout-frame
       total layout-lines top minibuffer-lines pixel-width cw)
      ;; The frame keeps a minibuffer window of its own beside the one the
      ;; layout above sized.
      (let ((own (cdr (assq 'minibuffer-window (emacs-frame-parameters frame)))))
        (when (emacs-window-p own)
          (setf (emacs-window-total-cols own) total))
        (dolist (window (cons own (cons (and (boundp 'emacs-minibuffer--window)
                                             emacs-minibuffer--window)
                                        (emacs-window--all-leaves))))
          (when (emacs-window-p window)
            (setf (emacs-window-decoration-cols window) (- total cols))))))
    (cons cols frame-lines)))

(defun emacs-frame-pixels-query (operation &rest args)
  "Query the selected frame's realized pixel provider."
  (let ((provider (emacs-frame-frame-parameter nil 'pixel-provider)))
    (unless provider (error "Frame has no realized pixel provider"))
    (apply provider operation args)))

(defun emacs-frame-pixels-default-font-width ()
  (emacs-frame-frame-char-width))
(defun emacs-frame-pixels-default-font-height ()
  (emacs-frame-frame-char-height))
(defun emacs-frame-pixels-default-line-height ()
  "Return the remapped default row height plus the active line spacing."
  (let* ((buffer (current-buffer))
         (remapping (and (boundp 'face-remapping-alist)
                         (assq 'default
                               (condition-case nil
                                   (buffer-local-value 'face-remapping-alist buffer)
                                 (error nil)))))
         ;; Unscaled buffers take the same constant-height path as before.
         ;; Text-scale and explicit default-face remaps use the renderer's
         ;; realized row metrics, matching `line-pixel-height'.
         (remapped (and remapping
                        (fboundp 'emacs-redisplay--pixel-face-metrics)
                        (let ((emacs-redisplay--pixel-variable-row-height-p t))
                          (nth 2 (emacs-redisplay--pixel-face-metrics 'default buffer)))))
         (height (or remapped (emacs-frame-frame-char-height)))
         (spacing (or (and (local-variable-p 'line-spacing) line-spacing)
                      (and (boundp 'line-spacing) (default-value 'line-spacing))
                      (emacs-frame-frame-parameter nil 'line-spacing) 0)))
    (+ height (if (floatp spacing)
                  (truncate (* (emacs-frame-frame-char-height) spacing))
                spacing))))
(defun emacs-frame-pixels-line-height ()
  (let ((window (and (fboundp 'emacs-window-selected-window)
                     (emacs-window-selected-window)))
        (position (and (fboundp 'point) (point))))
    (or (and window
             (condition-case nil
                 (emacs-frame-pixels-query :line-height window position)
               (error nil)))
        (emacs-frame-frame-char-height))))

(defvar emacs-frame-input-focused nil
  "Non-nil after the window system gave a frame input focus.
`select-frame' also records the selected frame as focused, but as in GNU
a frame's cursor shows focus only once the window system has given it:
under a display without a window manager no frame ever gets it.")

(defun emacs-frame-input-focus-in ()
  "Publish shared focus state after a frontend focus-in event."
  (interactive)
  (setq emacs-frame-input-focused t
        emacs-frame--focus (emacs-frame-selected-frame)))
(defun emacs-frame-input-focus-out ()
  "Clear shared focus state after a frontend focus-out event."
  (interactive)
  (setq emacs-frame-input-focused nil
        emacs-frame--focus nil))
(defun emacs-frame-pixels-string-columns (string &optional tab-size)
  "Return STRING's logical grid advance using shared character semantics.
Tabs advance to a tab stop; nonspacing/enclosing marks compose with their
base. This is the same fixed cell contract as editor glyph matrices. Native
backends shape and align font runs to those cells, including fallback fonts."
  (let ((column 0) (maximum 0) (index 0) (tab-size (or tab-size 8)))
    (while (< index (length string))
      (let ((char (aref string index)))
        (cond ((= char ?\n) (setq maximum (max maximum column) column 0))
              ((= char ?\t) (setq column (+ column (- tab-size (% column tab-size)))))
              ;; Printable ASCII is always one logical cell. Avoid a Unicode
              ;; category lookup and a char-width call for every mode-line character.
              ((and (>= char 32) (< char 127)) (setq column (1+ column)))
              (t (let ((category (and (fboundp 'get-char-code-property)
                                      (get-char-code-property char 'general-category))))
                   (unless (memq category '(Mn Me))
                     (setq column (+ column (max 0 (char-width char))))))))
      (setq index (1+ index))))
    (max maximum column)))

(defun emacs-frame-pixels-string-width (string)
  (car (emacs-frame-pixels-query :measure string)))

(defun emacs-frame-pixels--measure-line (line)
  "Measure LINE in realized natural pixels, with a grid-provider fallback."
  (when (emacs-frame-frame-parameter nil 'pixel-provider)
    (condition-case nil
        (emacs-frame-pixels-query :measure-natural line)
      (error
       (condition-case nil
           (emacs-frame-pixels-query :measure line)
         (error nil))))))

(defun emacs-frame-pixels--text-size (text x-limit y-limit &optional ignore-line-at-end)
  "Measure TEXT's accessible lines with the realized frame provider."
  (let ((lines (split-string text "\n" nil)) (width 0) (height 0))
    (when (and ignore-line-at-end lines (equal (car (last lines)) ""))
      (setq lines (butlast lines)))
    (dolist (line lines)
      (let ((size (or (emacs-frame-pixels--measure-line line)
                      (cons (* (emacs-frame-pixels-string-columns
                                line (if (boundp 'emacs-redisplay-default-tab-width)
                                         emacs-redisplay-default-tab-width 8))
                               (emacs-frame-frame-char-width))
                            (emacs-frame-frame-char-height)))))
        (setq width (max width (car size))
              height (+ height (emacs-frame-frame-char-height))))
      (when (and (numberp y-limit) (> height y-limit))
        (setq height y-limit)))
    (cons (if (numberp x-limit) (min x-limit width) width)
          (if (numberp y-limit) (min y-limit height) height))))

(defun emacs-frame-pixels-window-text-size
    (&optional window from to x-limit y-limit mode-lines ignore-line-at-end)
  "Measure WINDOW's text using its frame's shaping provider."
  (let* ((window (or window (emacs-window-selected-window)))
         (_live (unless (emacs-window-windowp window)
                  (signal 'wrong-type-argument (list 'window-live-p window))))
         (buffer (emacs-window-buffer window))
         (text (if (nelisp-ec-buffer-p buffer)
                   (nelisp-ec-with-current-buffer buffer (nelisp-ec-buffer-string))
                 (with-current-buffer buffer (buffer-string))))
         (start (if (integerp from) (max 0 (1- from)) 0))
         (end (if (integerp to) (min (length text) (1- to)) (length text)))
         (size (emacs-frame-pixels--text-size
                (substring text start end) x-limit y-limit
                (or ignore-line-at-end (eq to t))))
         (height (+ (cdr size)
                    (if mode-lines (emacs-frame-pixels-line-height) 0))))
    (cons (car size) (if (numberp y-limit) (min y-limit height) height))))

(defun emacs-frame-pixels-buffer-text-size
    (&optional buffer-or-name window x-limit y-limit)
  "Measure all accessible text in BUFFER-OR-NAME using WINDOW's frame.
The buffer and window are queried directly; no window contents, history,
selection, or buffer-local state is changed."
  (let* ((window (or window (emacs-window-selected-window)))
         (_live (unless (emacs-window-windowp window)
                  (signal 'wrong-type-argument (list 'window-live-p window))))
         (candidate (cond ((null buffer-or-name) (current-buffer))
                          ((and (fboundp 'bufferp) (bufferp buffer-or-name)) buffer-or-name)
                          ((stringp buffer-or-name) (get-buffer buffer-or-name))))
         (buffer (and candidate
                      (or (and (buffer-live-p candidate) candidate)
                          (and (fboundp 'nelisp-ec-buffer-p)
                               (nelisp-ec-buffer-p candidate) candidate)))))
    (unless buffer
      (signal 'wrong-type-argument (list 'buffer-live-p buffer-or-name)))
    (if (fboundp 'emacs-window-text-pixel-size)
        ;; Reuse window sizing's range, wrapping, and Y-limit behavior while
        ;; supplying BUFFER directly; this does not install it in WINDOW.
        (emacs-window-text-pixel-size window nil nil x-limit y-limit nil nil buffer)
      (let ((text (if (and (fboundp 'nelisp-ec-buffer-p)
                           (nelisp-ec-buffer-p buffer))
                      (nelisp-ec-with-current-buffer buffer (nelisp-ec-buffer-string))
                    (with-current-buffer buffer (buffer-string)))))
        (emacs-frame-pixels--text-size text x-limit y-limit t)))))

(defun emacs-frame-pixels--provided-window-geometry (window frame)
  "Return provider geometry for WINDOW, or nil when unsupported."
  (let ((provider (emacs-frame-frame-parameter frame 'pixel-provider)))
    (and provider
         (condition-case nil
             (funcall provider :window-geometry window frame)
           (error nil)))))

(defun emacs-frame-pixels--window-geometry (window frame)
  "Return realized geometry for WINDOW, with a grid fallback."
  (or (emacs-frame-pixels--provided-window-geometry window frame)
      (let* ((edges (emacs-window-window-edges window))
               (cw (emacs-frame-frame-char-width frame))
               (left (* (nth 0 edges) cw))
               (top (emacs-frame-pixels-body-y (nth 1 edges) frame))
               (right (* (nth 2 edges) cw))
               (bottom (emacs-frame-pixels-body-y (nth 3 edges) frame))
               (inset (or (emacs-window-window-parameter
                           window 'text-pixel-inset) 0)))
        (list :left left :right right :box-left left :box-right right
              :top top :bottom bottom
              :text-left (+ left inset) :text-right right))))

(defun emacs-frame-pixels--position
    (window point xy &optional area cell timestamp raw-x raw-y object)
  "Build a standard position for WINDOW at POINT, XY, and AREA."
  (let ((col-row (and cell
                      (cons (or (nth 9 cell) (nth 6 cell)) (nth 7 cell))))
        (width (and cell (nth 4 cell)))
        (height (and cell (nth 5 cell))))
    (list window (or area point) xy (or timestamp 0) object point col-row nil
          (and cell (cons (- (or raw-x (nth 2 cell)) (nth 2 cell))
                          (- (or raw-y (nth 3 cell)) (nth 3 cell))))
          (and width height (cons width height)))))

(defun emacs-frame-pixels--line-format (window area)
  "Return WINDOW's format variable for line AREA."
  (let* ((buffer (emacs-window-window-buffer window))
         (variable (pcase area
                     ('mode-line 'mode-line-format)
                     ('header-line 'header-line-format)
                     ('tab-line 'tab-line-format))))
    (cond
     ((and (eq area 'mode-line)
           (fboundp 'emacs-redisplay--mode-line-format))
      (emacs-redisplay--mode-line-format buffer window))
     ((and (eq area 'header-line)
           (fboundp 'emacs-redisplay--header-line-format))
      (emacs-redisplay--header-line-format buffer window))
     ((and variable buffer (fboundp 'nelisp-ec-buffer-p)
           (nelisp-ec-buffer-p buffer)
           (fboundp 'nelisp-ec-with-current-buffer))
      (nelisp-ec-with-current-buffer buffer
        (and (boundp variable) (symbol-value variable))))
     ((and variable buffer (bufferp buffer))
      (buffer-local-value variable buffer))
     ((and variable (boundp variable)) (symbol-value variable)))))

(defun emacs-frame-pixels--line-string (window area)
  "Format WINDOW's line AREA while retaining its text properties."
  (let* ((buffer (emacs-window-window-buffer window))
         (format (emacs-frame-pixels--line-format window area)))
    (when (and format (fboundp 'format-mode-line))
      (cond
       ((and (fboundp 'nelisp-ec-buffer-p)
             (nelisp-ec-buffer-p buffer)
             (fboundp 'nelisp-ec-with-current-buffer))
        (nelisp-ec-with-current-buffer buffer
          (format-mode-line format nil window buffer)))
       ((and buffer (bufferp buffer))
        (with-current-buffer buffer
          (format-mode-line format nil window buffer)))
       (t (format-mode-line format nil window buffer))))))

(defun emacs-frame-pixels--line-charpos (string x window)
  "Return the character index in STRING at line-relative pixel X."
  (ignore window)
  ;; `emacs-window-window-frame' still returns the Phase-1 placeholder
  ;; symbol, which `emacs-frame-frame-char-width' rejects; use the
  ;; selected frame like `emacs-frame-pixels-cell-posn'.
  (let* ((cell-width (max 1 (emacs-frame-frame-char-width)))
         (column (/ (max 0 x) cell-width))
         (index 0) (used 0) found)
    (while (and (< index (length string)) (not found))
      (let ((advance (max 0 (char-width (aref string index)))))
        (if (and (> advance 0) (< column (+ used advance)))
            (setq found index)
          (setq used (+ used advance)
                index (1+ index)))))
    found))

(defun emacs-frame-pixels--line-object (window area x)
  "Return the formatted line string and character index at pixel X."
  (let* ((string (emacs-frame-pixels--line-string window area))
         (charpos (and (stringp string)
                       (emacs-frame-pixels--line-charpos string x window))))
    (and charpos (cons string charpos))))

(defun emacs-frame-pixels--header-line-p (window)
  "Return non-nil when WINDOW displays a header line."
  (and (emacs-frame-pixels--line-format window 'header-line) t))

(defun emacs-frame-pixels--text-area-top (window)
  "Return the pixels above WINDOW's text area: its tab line and header line."
  (+ (if (fboundp 'window-tab-line-height) (window-tab-line-height window) 0)
     (if (fboundp 'window-header-line-height) (window-header-line-height window) 0)))

(defun emacs-frame-pixels-cell-posn (cell &optional timestamp x y text-area)
  "Make the standard Emacs position list for a visible CELL.
TEXT-AREA non-nil measures Y from the top of the text area, below the tab
line and the header line, as GNU's `posn-at-point' does."
  (let* ((window (nth 0 cell))
         (frame (emacs-frame-selected-frame))
         (px (or x (nth 2 cell))) (py (or y (nth 3 cell)))
         (provided (emacs-frame-pixels--provided-window-geometry window frame))
         (xy (if provided
                 (cons (- px (plist-get provided :text-left))
                       (- py (plist-get provided :top)))
               (let ((edges (emacs-window-window-edges window)))
                 (cons (- px (* (car edges) (emacs-frame-frame-char-width)))
                       (- py (* (cadr edges) (emacs-frame-frame-char-height)))))))
         (xy (if text-area
                 (cons (car xy) (- (cdr xy) (emacs-frame-pixels--text-area-top window)))
               xy)))
    (emacs-frame-pixels--position
     window (nth 1 cell) xy nil cell timestamp px py)))

(defun emacs-frame-pixels--cell-with-y-correction (cell correction)
  "Return CELL with its pixel Y shifted by CORRECTION."
  (if (and (numberp correction) (/= correction 0))
      (let ((copy (copy-sequence cell)))
        (setcar (nthcdr 3 copy) (+ (nth 3 copy) correction))
        copy)
    cell))

(defun emacs-frame-pixels--cell-at-position (window position cells)
  "Return the first visible cell for WINDOW containing POSITION in CELLS."
  (catch 'found
    (dolist (cell cells)
      (let ((text (nth 8 cell)))
        (when (and (eq window (car cell))
                   (integerp (nth 1 cell))
                   (stringp text)
                   (>= position (nth 1 cell))
                   (< position (+ (nth 1 cell) (length text))))
          (throw 'found cell))))
    nil))

(declare-function emacs-redisplay-posn-from-rows "emacs-redisplay")
(declare-function emacs-redisplay-position-cell "emacs-redisplay")
(declare-function emacs-window-builtins--empty-row-point "emacs-window-builtins")

(defvar emacs-redisplay--ignore-cursor-property)

(defun emacs-frame-pixels-posn-at-point (&optional position window)
  "Return the position list of POSITION in WINDOW, or nil when not visible.
A position without a glyph, such as the end of a line, is answered from the
rows around it."
  (let* ((window (or window (emacs-window-selected-window)))
         ;; As in GNU, the selected window's point is its buffer's point;
         ;; the stored window point is only brought up to date by redisplay.
         (position (or position
                       (let ((buffer (emacs-window-window-buffer window)))
                         (cond ((not (eq window (emacs-window-selected-window)))
                                (emacs-window-window-point window))
                               ((eq buffer (current-buffer)) (point))
                               (t (with-current-buffer buffer (point)))))))
         (live-gui-handle
          (and (boundp 'nelisp-gui-frontend--redisplay)
               nelisp-gui-frontend--redisplay))
         ;; GNU places POSITION at its own glyph; a `cursor' property in an
         ;; overlay string moves only the drawn cursor.
         (emacs-redisplay--ignore-cursor-property t)
         (fresh-cell
          (and live-gui-handle
               (condition-case nil
                   (or (emacs-frame-pixels-query :cell-at-point window position)
                       ;; The map of painted runs is the last resort: a run
                       ;; counts every cell of a tab as one position.
                       (and (null (emacs-redisplay-position-cell position window))
                            (emacs-frame-pixels--cell-at-position
                             window position (emacs-frame-pixels-query :cells))))
                 (error nil)))))
    (if live-gui-handle
        (if (null fresh-cell)
            (emacs-redisplay-posn-from-rows position window)
          (let* ((correction
                  (condition-case nil
                      (emacs-frame-pixels-query :row-y-correction
                                                window (nth 7 fresh-cell)
                                                (nth 3 fresh-cell))
                    (error nil)))
                 (cell (emacs-frame-pixels--cell-with-y-correction
                        fresh-cell correction)))
            (emacs-frame-pixels-cell-posn cell nil nil nil t)))
      (catch 'found
        (dolist (cell (emacs-frame-pixels-query :cells))
          (when (and (eq window (car cell)) (>= position (nth 1 cell))
                     (< position (+ (nth 1 cell) (length (nth 8 cell)))))
            (let* ((correction
                    (condition-case nil
                        (emacs-frame-pixels-query :row-y-correction
                                                  window (nth 7 cell) (nth 3 cell))
                      (error nil)))
                   (cell (emacs-frame-pixels--cell-with-y-correction cell correction)))
              (throw 'found (emacs-frame-pixels-cell-posn cell nil nil nil t)))))))))

(defun emacs-frame-pixels--nearest-cell (window x y cells)
  "Find WINDOW's nearest text cell to frame pixel X,Y."
  (let ((best nil) (best-row-distance nil) (best-x-distance nil))
    (dolist (cell cells)
      (when (eq window (car cell))
        (let* ((left (nth 2 cell)) (top (nth 3 cell))
               (right (+ left (nth 4 cell))) (bottom (+ top (nth 5 cell)))
               (dx (cond ((< x left) (- left x))
                         ((>= x right) (1+ (- x right))) (t 0)))
               (dy (cond ((< y top) (- top y))
                         ((>= y bottom) (1+ (- y bottom))) (t 0))))
          ;; Pick the visual row from Y first.  A far-right x must not make
          ;; the next line's closer horizontal edge win over this row's EOL.
          (when (or (null best-row-distance)
                    (< dy best-row-distance)
                    (and (= dy best-row-distance) (< dx best-x-distance)))
            (setq best cell best-row-distance dy best-x-distance dx)))))
    best))

(defun emacs-frame-pixels--buffer-end (window)
  "Return WINDOW buffer's accessible end position."
  (let ((buffer (emacs-window-window-buffer window)))
    (if (and (fboundp 'nelisp-ec-buffer-p)
             (nelisp-ec-buffer-p buffer))
        (nelisp-ec-with-current-buffer buffer (nelisp-ec-point-max))
      (with-current-buffer buffer (point-max)))))

(defun emacs-frame-pixels--posn-for-window (window geometry x y timestamp)
  "Build a point or area position for WINDOW at absolute pixels X,Y."
  (let* ((left (or (plist-get geometry :box-left) (plist-get geometry :left)))
         (right (or (plist-get geometry :box-right) (plist-get geometry :right)))
         (top (plist-get geometry :top))
         (bottom (plist-get geometry :bottom))
         (text-left (plist-get geometry :text-left))
         (text-right (plist-get geometry :text-right))
         (cell-height (emacs-frame-frame-char-height))
         (cells (condition-case nil (emacs-frame-pixels-query :cells)
                  (error nil)))
         (rows (condition-case nil (emacs-frame-pixels-query :rows)
                 (error nil)))
         (mode-top (- bottom cell-height))
         (header-line-p (and (numberp top)
                             (<= top y) (< y (+ top cell-height))
                             (emacs-frame-pixels--header-line-p window)))
         (scrollbar-x (plist-get geometry :scrollbar-x))
         (scrollbar-width (or (plist-get geometry :scrollbar-width) 0))
         (area (cond (header-line-p 'header-line)
                     ((and (numberp mode-top) (>= y mode-top)) 'mode-line)
                     ((and (> scrollbar-width 0) (>= x scrollbar-x)
                           (< x (+ scrollbar-x scrollbar-width)))
                      'vertical-scroll-bar)
                     ((< x text-left) 'left-fringe)
                     ((>= x text-right) 'right-fringe)))
         (empty-row (catch 'found
                      (dolist (row rows)
                        (when (and (eq (nth 0 row) window)
                                   (or (= (or (nth 5 row) -1) 0)
                                       (nth 8 row))
                                   (>= y (nth 2 row))
                                   (< y (+ (nth 2 row) (nth 3 row))))
                          (throw 'found row)))))
         (cell (if empty-row
                   (let* ((row-left (nth 6 empty-row))
                          (row-right (nth 7 empty-row))
                          (cw (max 1 (emacs-frame-frame-char-width)))
                          (col (max 0 (floor (- x row-left) cw))))
                     (list window (nth 1 empty-row) row-left (nth 2 empty-row)
                           (max 1 (- row-right row-left)) (nth 3 empty-row)
                           col (nth 4 empty-row) "" col))
                 (emacs-frame-pixels--nearest-cell window x y cells)))
         (first-cell nil) (row-end nil) (last-bottom 0))
    (dolist (candidate cells)
      (when (eq window (car candidate))
        (when (and cell (equal (nth 7 candidate) (nth 7 cell)))
          (unless first-cell (setq first-cell candidate))
          (setq row-end (max (or row-end 0)
                             (+ (nth 1 candidate) (length (nth 8 candidate))))))
        (setq last-bottom (max last-bottom (+ (nth 3 candidate) (nth 5 candidate))))))
    (let* ((after-text (and cell
                            (or (eq area 'right-fringe)
                                (and (>= x text-right)
                                     (or (eq area 'vertical-scroll-bar)
                                         (eq area 'right-fringe)))
                                (and (null area)
                                     (>= x (+ (nth 2 cell) (nth 4 cell)))))))
           (point (cond ((memq area '(mode-line header-line tab-line)) nil)
                        (empty-row (emacs-window-builtins--empty-row-point
                                    window (nth 1 empty-row)))
                        ((or (null cell) (and (> last-bottom 0) (>= y last-bottom)))
                         (emacs-frame-pixels--buffer-end window))
                        ((and (< x text-left) first-cell) (nth 1 first-cell))
                        (after-text row-end)
                        (t (nth 1 cell))))
           (xy (cons (- x (if area left text-left)) (- y top)))
           (object (and (memq area '(mode-line header-line tab-line))
                        (emacs-frame-pixels--line-object
                         window area (- x left)))))
      (emacs-frame-pixels--position
       window point xy area cell timestamp x y object))))

(defun emacs-frame-pixels--hit-span (geometry y frame)
  "Return the (LEFT . RIGHT) pixels of GEOMETRY that accept a hit at row Y.
The mode line is drawn across the scroll bar column too, as in GNU, so its
row accepts that column; other rows stop at the text box."
  (let* ((left (plist-get geometry :left))
         (right (plist-get geometry :right))
         (bar-x (plist-get geometry :scrollbar-x))
         (bar-width (or (plist-get geometry :scrollbar-width) 0))
         (bottom (plist-get geometry :bottom))
         (cell-height (emacs-frame-frame-char-height frame)))
    (if (and bar-x (> bar-width 0) (numberp bottom)
             (>= y (- bottom cell-height)))
        (cons (min left bar-x) (max right (+ bar-x bar-width)))
      (cons left right))))

(defun emacs-frame-pixels-hit (x y &optional timestamp)
  "Hit realized window geometry, using glyph boxes as the text fast path."
  (let* ((frame (emacs-frame-selected-frame))
         (cells (condition-case nil (emacs-frame-pixels-query :cells)
                  (error nil)))
         (glyph (catch 'found
                  (dolist (cell cells)
                    (when (and (>= x (nth 2 cell)) (< x (+ (nth 2 cell) (nth 4 cell)))
                               (>= y (nth 3 cell)) (< y (+ (nth 3 cell) (nth 5 cell))))
                      (throw 'found cell))))))
    (if glyph
        (emacs-frame-pixels-cell-posn glyph timestamp x y)
      (catch 'found
        (dolist (window (emacs-frame-frame-windows frame))
          (let* ((geometry (emacs-frame-pixels--provided-window-geometry window frame))
                 (span (and geometry
                            (emacs-frame-pixels--hit-span geometry y frame))))
            (when (and geometry
                       (<= (car span) x)
                       (< x (cdr span))
                       (<= (plist-get geometry :top) y)
                       (< y (plist-get geometry :bottom)))
              (throw 'found
                     (emacs-frame-pixels--posn-for-window
                      window geometry x y timestamp)))))))))

(defun emacs-frame-pixels--grid-origin (pixel extent)
  "Return the lower EXTENT-aligned grid coordinate containing PIXEL."
  (* extent (floor pixel extent)))

(defun emacs-frame-pixels-remember-mouse-glyph (frame x y)
  "Return FRAME glyph rectangle at pixel X,Y using realized XCB cells.
This is the Lisp counterpart of GNU's `remember_mouse_glyph': painted
text uses the same boxes as hit-testing; uncovered pixels use the nominal
frame cell grid."
  ;; C decodes a live frame and checks for a window system before checking
  ;; X and Y.  Preserve both the condition types and their order.
  (let* ((frame (or frame (selected-frame)))
         (kind (framep frame)))
    (unless (and kind (frame-live-p frame))
      (signal 'wrong-type-argument (list 'frame-live-p frame)))
    (when (memq kind '(stub tui t))
      (error "Window system frame should be used"))
    (unless (fixnump x)
      (signal 'wrong-type-argument (list 'fixnump x)))
    (unless (fixnump y)
      (signal 'wrong-type-argument (list 'fixnump y)))
    (if mouse-fine-grained-tracking
        (list x y 1 1)
      (let* ((cells (and (not window-resize-pixelwise)
                         (eq frame (selected-frame))
                         (condition-case nil (emacs-frame-pixels-query :cells)
                           (error nil))))
             (hit (catch 'found
                    (dolist (cell cells)
                      (let ((left (nth 2 cell)) (top (nth 3 cell))
                            (width (nth 4 cell)) (height (nth 5 cell)))
                        (when (and (integerp left) (integerp top)
                                   (integerp width) (> width 0)
                                   (integerp height) (> height 0)
                                   (<= left x) (< x (+ left width))
                                   (<= top y) (< y (+ top height)))
                          (throw 'found cell))))))
             (cell-width (if window-resize-pixelwise 1
                           (max 1 (emacs-frame-pixels-default-font-width))))
             (line-height (if window-resize-pixelwise 1
                            (max 1 (emacs-frame-pixels-default-font-height))))
             (rect (if hit
                       (list (nth 2 hit) (nth 3 hit) (nth 4 hit) (nth 5 hit))
                     (list (emacs-frame-pixels--grid-origin x cell-width)
                           (emacs-frame-pixels--grid-origin y line-height)
                           cell-width line-height)))
             (left (nth 0 rect)) (top (nth 1 rect))
             (width (nth 2 rect)) (height (nth 3 rect)))
        (if mouse-prefer-closest-glyph
            (let ((half (/ width 2)))
              (list (if (> x (+ left half)) (+ left half) left)
                    top half height))
          rect)))))

(defun emacs-frame-pixels-posn-at-x-y (x y &optional frame-or-window whole)
  "Return a position using realized window and text-area origins."
  (let* ((target (or frame-or-window (emacs-window-selected-window)))
         (frame (if (emacs-window-windowp target)
                    (emacs-frame-selected-frame) target)))
    (if (emacs-window-windowp target)
        (let ((geometry (emacs-frame-pixels--provided-window-geometry target frame)))
          (if geometry
              (let ((left (if whole
                              (or (plist-get geometry :box-left)
                                  (plist-get geometry :left))
                            (plist-get geometry :text-left))))
                (emacs-frame-pixels--posn-for-window
                 target geometry (+ left x) (+ (plist-get geometry :top) y) nil))
            (let ((edges (emacs-window-window-edges target)))
              (emacs-frame-pixels-hit
               (+ x (* (car edges) (emacs-frame-frame-char-width))
                  (if whole 0 (or (emacs-window-window-parameter
                                   target 'text-pixel-inset) 0)))
               (+ y (* (cadr edges) (emacs-frame-frame-char-height)))))))
      (let* ((frame (if (or (null frame-or-window)
                            (not (emacs-frame-p frame-or-window)))
                        (emacs-frame-selected-frame) frame-or-window))
             (found nil) (geometry-supported nil))
        (dolist (window (emacs-frame-frame-windows frame))
          (let ((geometry (emacs-frame-pixels--provided-window-geometry
                           window frame)))
            (when geometry
              (setq geometry-supported t)
              (when (and (<= (or (plist-get geometry :box-left)
                                  (plist-get geometry :left)) x)
                         (< x (or (plist-get geometry :box-right)
                                  (plist-get geometry :right)))
                         (<= (plist-get geometry :top) y)
                         (< y (plist-get geometry :bottom)))
                (setq found (emacs-frame-pixels--posn-for-window
                             window geometry x y nil))))))
        (or found (unless geometry-supported
                    (emacs-frame-pixels-hit x y)))))))

(defun emacs-frame-pixels-install-builtins ()
  "Install explicit GUI compatibility shims only in standalone NeLisp."
  (when (fboundp 'nelisp--write-stdout-bytes)
    ;; These fallback C primitives may have been present as startup stubs
    ;; before the standalone marker was installed.  Replace them only now,
    ;; after the GUI frontend has initialized the shared frame substrate.
    (when (fboundp 'emacs-frame--fallback-define-fringe-bitmap)
      (defalias 'define-fringe-bitmap
        #'emacs-frame--fallback-define-fringe-bitmap)
      (defalias 'destroy-fringe-bitmap
        #'emacs-frame--fallback-destroy-fringe-bitmap)
      (defalias 'fringe-bitmap-p #'emacs-frame--fallback-fringe-bitmap-p)
      (defalias 'set-fringe-bitmap-face
        #'emacs-frame--fallback-set-fringe-bitmap-face))
    (defalias 'frame-char-width #'emacs-frame-frame-char-width)
    (defalias 'frame-char-height #'emacs-frame-frame-char-height)
    (defalias 'default-line-height #'emacs-frame-pixels-default-line-height)
    (defalias 'frame-pixel-width #'emacs-frame-frame-pixel-width)
    (defalias 'frame-pixel-height #'emacs-frame-frame-pixel-height)
    (dolist (entry '((default-font-width . emacs-frame-pixels-default-font-width)
                     (default-font-height . emacs-frame-pixels-default-font-height)
                     (line-pixel-height . emacs-frame-pixels-line-height)
                     (string-pixel-width . emacs-frame-pixels-string-width)
                     (window-text-pixel-size . emacs-frame-pixels-window-text-size)
                     (buffer-text-pixel-size . emacs-frame-pixels-buffer-text-size)
                     (posn-at-point . emacs-frame-pixels-posn-at-point)
                     (posn-at-x-y . emacs-frame-pixels-posn-at-x-y)))
      (defalias (car entry) (cdr entry)))))

(defvar emacs-frame-pixels--native-display-color-cells
  (and (fboundp 'display-color-cells) (symbol-function 'display-color-cells)))

(defun emacs-frame-display-color-cells (&optional display)
  "Return color capacity for shared frame records or delegate to GNU."
  (let ((frame (or display (and (fboundp 'emacs-frame-selected-frame)
                                (emacs-frame-selected-frame)))))
    (if (and (fboundp 'emacs-frame-p) (emacs-frame-p frame))
        (expt 2 (or (emacs-frame-frame-parameter frame 'display-depth) 1))
      (if (and (functionp emacs-frame-pixels--native-display-color-cells)
               (not (eq emacs-frame-pixels--native-display-color-cells
                        #'emacs-frame-display-color-cells)))
          (funcall emacs-frame-pixels--native-display-color-cells display)
        (expt 2 (or (emacs-frame-frame-parameter frame 'display-depth) 1))))))
(when (or (not (fboundp 'display-color-cells))
          (fboundp 'nelisp--write-stdout-bytes))
  (defalias 'display-color-cells #'emacs-frame-display-color-cells))

(provide 'emacs-frame-pixels)
