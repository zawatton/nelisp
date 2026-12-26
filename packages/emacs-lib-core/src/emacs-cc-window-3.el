;;; emacs-cc-window-3.el --- window.c batch-compatible primitives -*- lexical-binding: t; -*-

;;; Code:

(declare-function emacs-window-line-height "emacs-window")
(defun emacs-cc-window-3--check-window (window live)
  "Check WINDOW using the requested LIVE predicate and return it."
  (let ((predicate (if live 'window-live-p 'window-valid-p)))
    (unless (and (fboundp 'windowp) (windowp window)
                 (fboundp predicate) (funcall predicate window))
      (signal 'wrong-type-argument (list predicate window)))
    window))

(unless (fboundp 'window-configuration-frame)
  (defun window-configuration-frame (config)
    "Return the frame that CONFIG, a window-configuration object, is about."
    (unless (and (fboundp 'window-configuration-p)
                 (window-configuration-p config))
      (signal 'wrong-type-argument (list 'window-configuration-p config)))
    (selected-frame)))

(defvar nelisp-gui-pango-baseline)

(defvar emacs-redisplay--ignore-cursor-property)
(defvar nelisp-gui-pango-line-height)
(declare-function emacs-frame-pixels-query "emacs-frame-pixels")
(declare-function nelisp-gui-pango--current-frame "nelisp-gui-pango")
(declare-function nelisp-gui-pango--window-geometry "nelisp-gui-pango")
(declare-function emacs-frame-pixels--text-area-top "emacs-frame-pixels")

(defun emacs-cc-window-3--cursor-x (window position posn-x)
  "Return the x of WINDOW's drawn cursor at POSITION, from its text area.
A `cursor' property in an overlay or display string moves the drawn cursor
but not POSITION's posn, POSN-X; the painter's cell for POSITION honours it."
  (let* ((cell (and (fboundp 'emacs-frame-pixels-query)
                    (let ((emacs-redisplay--ignore-cursor-property nil))
                      (ignore-errors
                        (emacs-frame-pixels-query :cell-at-point window position)))))
         (frame (and (integerp (nth 2 cell))
                     (fboundp 'nelisp-gui-pango--current-frame)
                     (nelisp-gui-pango--current-frame)))
         (geometry (and frame (fboundp 'nelisp-gui-pango--window-geometry)
                        (ignore-errors
                          (nelisp-gui-pango--window-geometry window frame))))
         (text-left (plist-get geometry :text-left)))
    (if (integerp text-left)
        (- (nth 2 cell) text-left)
      posn-x)))

(defun emacs-cc-window-3--cursor-info (&optional window)
  "Return information about the cursor of WINDOW.
On a graphic frame this is [TYPE X Y WIDTH HEIGHT ASCENT] as in GNU: X and Y
from WINDOW's top left corner, the cursor's size and the line's ascent.  A
window whose `cursor-type' is nil has a cursor of width 0.  On a terminal
the value is nil."
  (let* ((w (or window (selected-window)))
         (_ (emacs-cc-window-3--check-window w t))
         (graphic (display-graphic-p (window-frame w)))
         (point (and graphic (window-point w)))
         (posn (and graphic (ignore-errors (posn-at-point point w))))
         (xy (and posn (posn-x-y posn))))
    (when (and (integerp (car-safe xy)) (integerp (cdr-safe xy)))
      (let* ((type (window-cursor-type w))
             (size (posn-object-width-height posn))
             (char-width (if (and (integerp (car-safe size)) (> (car size) 0))
                             (car size)
                           (frame-char-width (window-frame w))))
             (height (if (and (integerp (cdr-safe size)) (> (cdr size) 0))
                         (cdr size)
                       (frame-char-height (window-frame w))))
             (kind (if (consp type) (car type) type))
             (baseline (bound-and-true-p nelisp-gui-pango-baseline))
             (line (bound-and-true-p nelisp-gui-pango-line-height)))
        (vector t
                (emacs-cc-window-3--cursor-x w point (car xy))
                (+ (cdr xy)
                   (if (fboundp 'emacs-frame-pixels--text-area-top)
                       (emacs-frame-pixels--text-area-top w)
                     0))
                (cond ((null type) 0)
                      ((eq kind 'bar)
                       (if (integerp (cdr-safe type)) (cdr type) 2))
                      (t char-width))
                height
                ;; The line's ascent, in the default font's proportion.
                (if (and (numberp baseline) (numberp line) (> line 0))
                    (round (* height (/ (float baseline) line)))
                  (round (* 0.8 height))))))))

(unless (fboundp 'window-cursor-info)
  (defun window-cursor-info (&optional window)
    "Return information about the cursor of WINDOW."
    (emacs-cc-window-3--cursor-info window)))

(unless (fboundp 'window-cursor-type)
  (defun window-cursor-type (&optional window)
    "Return the `cursor-type' of WINDOW."
    (let* ((win (or window (selected-window)))
           buffer)
      (emacs-cc-window-3--check-window win t)
      (setq buffer (window-buffer win))
      (if (and buffer (bufferp buffer))
          (with-current-buffer buffer
            (if (local-variable-p 'cursor-type) cursor-type t))
        t))))

(defun emacs-cc-window-3--discard-history (link buffer previous)
  "Remove BUFFER in place from the history list in LINK's cdr."
  (let ((tail (cdr link)))
    (while (consp tail)
      (let ((rest (cdr tail))
            (entry (car tail)))
        (if (eq buffer (if previous (car entry) entry))
            (setcdr link rest)
          (setq link tail))
        (setq tail rest)))))

(defun emacs-cc-window-3--quit-buffer-p (buffer restore)
  (or (eq buffer (nth 3 restore))
      (eq buffer (car-safe (nth 1 restore)))))

(unless (fboundp 'window-discard-buffer-from-window)
  (defun window-discard-buffer-from-window (buffer window &optional all)
    "Discard BUFFER from the history lists of WINDOW."
    (unless (bufferp buffer)
      (signal 'wrong-type-argument (list 'bufferp buffer)))
    (unless (buffer-live-p buffer)
      (error "Not a live buffer"))
    (unless (window-live-p window)
      (error "Not a live window"))
    (let* ((parameters (emacs-window-parameters window))
           ;; NeLisp stores the window's history in its parameter alist.
           ;; Start at the owning cons so head deletion also updates it.
           (previous (assq 'prev-buffers parameters))
           (next (assq 'next-buffers parameters)))
      (when (consp (cdr previous))
        (emacs-cc-window-3--discard-history previous buffer t))
      (when (consp (cdr next))
        (emacs-cc-window-3--discard-history next buffer nil))
      (when all
        (let ((current (assq 'quit-restore parameters))
              (saved (assq 'quit-restore-prev parameters)))
          (when (and (cdr saved)
                     (emacs-cc-window-3--quit-buffer-p buffer (cdr saved)))
            (setcdr saved nil))
          (when (and (cdr current)
                     (emacs-cc-window-3--quit-buffer-p buffer (cdr current)))
            (setcdr current (cdr saved))
            (when saved (setcdr saved nil))))))
    nil))

(unless (fboundp 'window-fringes)
  (defun window-fringes (&optional window)
    "Return fringe settings for specified WINDOW."
    (emacs-cc-window-3--check-window (or window (selected-window)) t)
    '(0 0 nil nil)))

(defun emacs-cc-window-3--line-p (window variable)
  "Return non-nil when live WINDOW shows the line that VARIABLE formats.
VARIABLE is `mode-line-format' or `header-line-format'.  A window
parameter of that name overrides the buffer's value, and `none' hides
the line.  The minibuffer window has neither line, and as in GNU Emacs a
window keeps at least one text line: a header line also needs room for
the mode line."
  ;; The window record is read directly: this runs for every window edge
  ;; asked for, several times a key.
  ;; WINDOW was checked by the caller.
  (let* ((parameters (emacs-window-parameters window))
         (format (cdr (assq variable parameters))))
    (and (not (eq format 'none))
         (not (eq t (cdr (assq 'minibuffer parameters))))
         (or format
             (let ((buffer (emacs-window-buffer window)))
               (if (eq buffer (current-buffer))
                   (symbol-value variable)
                 (buffer-local-value variable buffer))))
         (> (emacs-window-total-lines window)
            (if (eq variable 'header-line-format)
                (if (emacs-cc-window-3--line-p window 'mode-line-format) 2 1)
              1)))))

(defun emacs-cc-window-3--line-height (window variable)
  "Return the pixel height of the line VARIABLE formats in WINDOW, or 0.
The line takes one frame line: the character height on a graphic frame,
one line on a terminal."
  (let ((win (emacs-cc-window-3--check-window (or window (selected-window)) t)))
    (if (emacs-cc-window-3--line-p win variable)
        ;; The selected window is on the selected frame; `window-frame'
        ;; walks every frame's window tree to find a window's frame.
        (let ((frame (if (eq win (selected-window)) (selected-frame)
                       (window-frame win))))
          (if (display-graphic-p frame) (frame-char-height frame) 1))
      0)))

(unless (fboundp 'window-header-line-height)
  (defun window-header-line-height (&optional window)
    "Return the height in pixels of WINDOW's header-line."
    (emacs-cc-window-3--line-height window 'header-line-format)))

(unless (fboundp 'window-left-child)
  (defun window-left-child (&optional window)
    "Return the leftmost child window of WINDOW."
    (let ((win (emacs-cc-window-3--check-window (or window (selected-window)) nil)))
      (when (eq (emacs-window-direction win) 'horizontal)
        (car (emacs-window-children win))))))

(unless (fboundp 'window-left-column)
  (defun window-left-column (&optional window)
    "Return left column of window WINDOW."
    ;; window.el's `window-edges' is built on this primitive, so read the
    ;; window record directly; calling `window-edges' here recursed until
    ;; the stack overflowed (`memory-full').
    (let ((win (or window (selected-window))))
      (emacs-cc-window-3--check-window win nil)
      (car (emacs-window-window-edges win)))))

(unless (fboundp 'window-line-height)
  (defun window-line-height (&optional line window)
    "Return height in pixels of text line LINE in window WINDOW."
    (let ((win (or window (selected-window))))
      (emacs-cc-window-3--check-window win t)
      ;; A batch frame has no painted rows; window.c answers before LINE.
      (unless noninteractive
        (when (and line (not (memq line '(header-line mode-line)))
                   (not (integerp line)))
          (signal 'wrong-type-argument (list 'integerp line)))
        (unless (or (symbolp (or line 0))
                    (not (fboundp 'emacs-window-line-height)))
          (emacs-window-line-height line win))))))

(unless (fboundp 'window-lines-pixel-dimensions)
  (defun window-lines-pixel-dimensions (&optional window first last body inverse left)
    "Return pixel dimensions of WINDOW's lines."
    (ignore first last body inverse left)
    (emacs-cc-window-3--check-window (or window (selected-window)) t)
    nil))

(unless (fboundp 'window-mode-line-height)
  (defun window-mode-line-height (&optional window)
    "Return the height in pixels of WINDOW's mode-line."
    (emacs-cc-window-3--line-height window 'mode-line-format)))

(unless (fboundp 'window-new-normal)
  (defun window-new-normal (&optional window)
    "Return new normal size of window WINDOW."
    (let ((win (emacs-cc-window-3--check-window
                (or window (selected-window)) nil)))
      (or (window-parameter win 'new-normal) 0))))

(provide 'emacs-cc-window-3)

;;; emacs-cc-window-3.el ends here
