;;; emacs-cc-window-5.el --- window.c primitives -*- lexical-binding: t; -*-

;;; Code:

(declare-function emacs-frame-pixels-window-top-offset "emacs-frame-pixels")

(defvar emacs-frame--registry)

(defun emacs-cc-window-5--top-offset (window)
  "Return the rows of the menu and tool bars above live WINDOW's frame.
This runs for every `window-pixel-top' and `window-top-line', several times
a cursor key.  Finding WINDOW's frame walks every frame's window tree, so
when no frame record has either bar the answer is 0 without it; otherwise
`emacs-frame-pixels-window-top-offset' computes the rows."
  (let ((frames (and (boundp 'emacs-frame--registry) emacs-frame--registry))
        (bars nil))
    (while (and frames (not bars))
      (let ((frame (car frames)))
        (setq bars (not (and (eql (emacs-frame-menu-bar-lines frame) 0)
                             (let ((tool (emacs-frame-tool-bar-lines frame)))
                               (and (integerp tool) (<= tool 0)))))
              frames (cdr frames))))
    (if (and bars (fboundp 'emacs-frame-pixels-window-top-offset))
        (emacs-frame-pixels-window-top-offset
         ;; The selected window is on the selected frame; `window-frame'
         ;; walks every frame's window tree to find a window's frame.
         (if (eq window (selected-window)) (selected-frame)
           (window-frame window)))
      0)))

(unless (fboundp 'window-pixel-height)
  (defun window-pixel-height (&optional window)
    "Return the height of window WINDOW in pixels."
    (let ((win (or window (selected-window))))
      (unless (window-valid-p win)
        (signal 'wrong-type-argument (list 'window-valid-p win)))
      (* (emacs-window-total-lines win) (frame-char-height (window-frame win))))))
(defvar emacs-window--layout-tick)
(defun emacs-cc-window-5--band (window)
  "Return (LEFT . WIDTH) in pixels of WINDOW, or nil off a graphic frame.
The painter's geometry is computed once per layout and stored in WINDOW:
redisplay and motion read these values many times between layout changes."
  (let ((cache (emacs-window-pixel-band window)))
    (if (eq (car cache) emacs-window--layout-tick)
        (cdr cache)
      (let ((band (emacs-cc-window-5--layout-band window)))
        (setf (emacs-window-pixel-band window)
              (cons emacs-window--layout-tick band))
        band))))
(defun emacs-cc-window-5--layout-band (window)
  "Return (LEFT . WIDTH) in pixels of WINDOW as the XCB painter lays it out.
Return nil for a window of another kind of frame.  An internal window spans
from its first leaf to its last one."
  (when (and (fboundp 'nelisp-gui-pango--window-geometry)
             (fboundp 'emacs-redisplay--window-xcb-p))
    (let ((first window) (last window))
      (while (emacs-window-children first)
        (setq first (car (emacs-window-children first))))
      (while (emacs-window-children last)
        (setq last (car (last (emacs-window-children last)))))
      (when (emacs-redisplay--window-xcb-p first)
        (let* ((frame (nelisp-gui-pango--current-frame))
               (start (nelisp-gui-pango--window-geometry first frame))
               (end (if (eq first last) start
                      (nelisp-gui-pango--window-geometry last frame)))
               (border (nelisp-gui-pango--frame-internal-border-width frame)))
          (cons (- (plist-get start :box-left) border)
                (- (plist-get end :box-right) (plist-get start :box-left))))))))
(unless (fboundp 'window-pixel-left)
  (defun window-pixel-left (&optional window)
    "Return left pixel edge of window WINDOW."
    (let ((win (or window (selected-window))))
      (unless (window-valid-p win)
        (signal 'wrong-type-argument (list 'window-valid-p win)))
      (or (car (emacs-cc-window-5--band win))
          (* (car (emacs-window-window-edges win))
             (frame-char-width (window-frame win)))))))
(unless (fboundp 'window-pixel-top)
  (defun window-pixel-top (&optional window)
    "Return top pixel edge of window WINDOW."
    (let ((win (or window (selected-window))))
      (unless (window-valid-p win)
        (signal 'wrong-type-argument (list 'window-valid-p win)))
      (* (- (cadr (emacs-window-window-edges win))
            (emacs-cc-window-5--top-offset win))
         ;; The selected window is on the selected frame; `window-frame'
         ;; walks every frame's window tree to find a window's frame.
         (frame-char-height (if (eq win (selected-window)) (selected-frame)
                              (window-frame win)))))))
(unless (fboundp 'window-pixel-width)
  (defun window-pixel-width (&optional window)
    "Return the width of window WINDOW in pixels."
    (let ((win (or window (selected-window))))
      (unless (window-valid-p win)
        (signal 'wrong-type-argument (list 'window-valid-p win)))
      (or (cdr (emacs-cc-window-5--band win))
          (* (emacs-window-total-cols win)
             (frame-char-width (window-frame win)))))))
(unless (fboundp 'window-prev-sibling)
  (defun window-prev-sibling (&optional window)
    "Return the previous sibling window of window WINDOW."
    (let* ((win (or window (selected-window)))
           (siblings (and (window-valid-p win) (window-list))))
      (unless (window-valid-p win)
        (signal 'wrong-type-argument (list 'window-valid-p win)))
      (let ((before (memq win siblings)))
        (and before (not (eq before siblings)) (nth (1- (- (length siblings) (length before))) siblings))))))
(defun emacs-cc-window-5--balance-cols (node)
  "Make the columns of NODE's descendants add up to NODE's columns.
Pixel widths that add up to the parent's need not do so once each is rounded
to columns: in a side-by-side combination the last child takes the rest."
  (let ((rest (emacs-window-children node))
        (left (emacs-window-total-cols node))
        (beside (eq (emacs-window-direction node) 'horizontal)))
    (while rest
      (let ((child (car rest)))
        (cond ((not beside)
               (setf (emacs-window-total-cols child) left))
              ((cdr rest)
               (setq left (- left (emacs-window-total-cols child))))
              (t (setf (emacs-window-total-cols child) (max 1 left))))
        (emacs-cc-window-5--balance-cols child))
      (setq rest (cdr rest)))))
(defun emacs-cc-window-5--apply-new-sizes (frame horizontal parameter unit)
  "Give every window of FRAME's tree the size its PARAMETER asks for.
PARAMETER is `new-pixel' or `new-total'; UNIT is the size of a cell in its
units.  Windows without a requested size keep theirs.  Return t."
  (let ((f (or frame (selected-frame))))
    (unless (frame-live-p f) (signal 'wrong-type-argument (list 'frame-live-p f)))
    (emacs-window--layout-changed)
    (let ((nodes (list (frame-root-window f))))
      (while nodes
        (let* ((node (pop nodes))
               (size (window-parameter node parameter)))
          (when (and (integerp size) (> size 0))
            (let ((cells (max 1 (round size unit))))
              (if horizontal
                  (setf (emacs-window-total-cols node) cells)
                (setf (emacs-window-total-lines node) cells))))
          (setq nodes (append (emacs-window-children node) nodes)))))
    (when horizontal
      (emacs-cc-window-5--balance-cols (frame-root-window f)))
    t))

(unless (fboundp 'window-resize-apply)
  (defun window-resize-apply (&optional frame horizontal)
    "Apply requested size values for window-tree of FRAME.
The sizes come from `set-window-new-pixel'; windows here are sized in
cells, so each new pixel size becomes the nearest number of cells."
    (let ((f (or frame (selected-frame))))
      (unless (frame-live-p f) (signal 'wrong-type-argument (list 'frame-live-p f)))
      (emacs-cc-window-5--apply-new-sizes
       f horizontal 'new-pixel
       (max 1 (if horizontal (frame-char-width f) (frame-char-height f)))))))
(unless (fboundp 'window-resize-apply-total)
  (defun window-resize-apply-total (&optional frame horizontal)
    "Apply requested total size values for window-tree of FRAME."
    (emacs-cc-window-5--apply-new-sizes frame horizontal 'new-total 1)))
(unless (fboundp 'window-right-divider-width)
  (defun window-right-divider-width (&optional window)
    "Return the width in pixels of WINDOW's right divider."
    (let ((win (or window (selected-window))))
      (unless (window-live-p win) (signal 'wrong-type-argument (list 'window-live-p win)))
      0)))
(unless (fboundp 'window-scroll-bar-height)
  (defun window-scroll-bar-height (&optional window)
    "Return the height in pixels of WINDOW's horizontal scrollbar."
    ;; GNU 31.1 signals `window-live-p' for a non-window here (par-window-argument).
    (when (and window (not (window-live-p window)))
      (signal 'wrong-type-argument (list 'window-live-p window)))
    0))
(unless (fboundp 'window-scroll-bars)
  (defun window-scroll-bars (&optional window)
    "Get width and type of scroll bars of window WINDOW."
    (let ((win (or window (selected-window))))
      (unless (window-live-p win) (signal 'wrong-type-argument (list 'window-live-p win)))
      (list nil 0 t nil 0 t nil))))
(unless (fboundp 'window-scroll-bar-width)
  (defun window-scroll-bar-width (&optional window)
    "Return the width in pixels of WINDOW's vertical scrollbar."
    (let ((win (or window (selected-window))))
      (unless (window-live-p win) (signal 'wrong-type-argument (list 'window-live-p win)))
      0)))
(unless (fboundp 'window-tab-line-height)
  (defun window-tab-line-height (&optional window)
    "Return the height in pixels of WINDOW's tab-line."
    (let ((win (or window (selected-window))))
      (unless (window-live-p win) (signal 'wrong-type-argument (list 'window-live-p win)))
      (if (zerop (emacs-window--tab-line-rows win))
          0
        (let* ((frame (window-frame win))
               (row (if (display-graphic-p frame) (frame-char-height frame) 1))
               ;; The painter records (ROW-HEIGHT . PIXELS) for the tab line
               ;; it drew, whose height comes from the tab faces' fonts.
               (painted (cdr (assq 'emacs-redisplay-tab-line-height
                                   (emacs-window-parameters win)))))
          (if (and (consp painted) (eql (car painted) row)
                   (integerp (cdr painted)))
              (cdr painted)
            row))))))

(provide 'emacs-cc-window-5)
;;; emacs-cc-window-5.el ends here
