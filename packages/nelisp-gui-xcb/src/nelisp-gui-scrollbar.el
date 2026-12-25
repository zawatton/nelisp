;;; nelisp-gui-scrollbar.el --- GTK scroll bars for the XCB frontend -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-gui-xcb)
(require 'nelisp-gui-toolbar)
(require 'emacs-frame)
(require 'emacs-frame-pixels)
(require 'emacs-window)
(require 'emacs-command-loop)
(require 'emacs-mouse)
(require 'scroll-bar)
(require 'cl-lib)

(defvar emacs-window--any-decoration)
(declare-function ptr-read-u32 "ext:nelisp" (address &optional offset))
(declare-function ptr-write-u64 "ext:nelisp" (address offset value))

;; Unknown to an Emacs built without a window system.
(defvar scroll-bar-mode)

(defvar nelisp-gui-scrollbar--width 0)
(defvar nelisp-gui-scrollbar--scale 1)
(defvar nelisp-gui-scrollbar--widgets (make-hash-table :test 'eql))
(defvar nelisp-gui-scrollbar--boxes nil)
(defvar nelisp-gui-scrollbar--drag nil)
(defvar nelisp-gui-scrollbar--pending-drag nil)
(defvar nelisp-gui-scrollbar--last-drag-flush nil)
(defvar nelisp-gui-scrollbar--pending-drag-force nil)

(defun nelisp-gui-scrollbar--fringe-size (frame side scale)
  "Return FRAME's explicit SIDE fringe width or the scaled GTK default."
  (let* ((parameter (assq side (emacs-frame-frame-parameters frame)))
         (initial (assq side initial-frame-alist))
         (default (assq side default-frame-alist))
         (value (or (and parameter (cdr parameter))
                    (and initial (cdr initial))
                    (and default (cdr default)))))
    (if (and (integerp value) (>= value 0)) value (round (* 8 scale)))))

(defun nelisp-gui-scrollbar--configure-fringes (frame dpi)
  "Set GTK default and explicit per-side fringe widths for FRAME."
  (let ((scale (if dpi (/ (float dpi) 96.0) 1.0)))
    (setq nelisp-gui-pango-left-fringe
          (nelisp-gui-scrollbar--fringe-size frame 'left-fringe scale)
          nelisp-gui-pango-right-fringe
          (nelisp-gui-scrollbar--fringe-size frame 'right-fringe scale))
    (setq nelisp-gui-pango-fringe nelisp-gui-pango-left-fringe)
    ;; Publish the realized widths as GNU frame parameters.
    (when (emacs-frame-p frame)
      (emacs-frame-set-frame-parameter frame 'left-fringe nelisp-gui-pango-left-fringe)
      (emacs-frame-set-frame-parameter frame 'right-fringe nelisp-gui-pango-right-fringe))
    (+ nelisp-gui-pango-left-fringe nelisp-gui-pango-right-fringe)))

(defun nelisp-gui-scrollbar--initial-side (frame)
  "Return FRAME's explicit GNU side or PGTK's native default."
  (let* ((frame-side (emacs-frame-frame-parameter frame 'vertical-scroll-bars))
         (configured (or (assq 'vertical-scroll-bars initial-frame-alist)
                         (assq 'vertical-scroll-bars default-frame-alist))))
    (cond
     ((memq frame-side '(left right)) frame-side)
     (configured (cdr configured))
     ((memq scroll-bar-mode '(left right)) scroll-bar-mode)
     ((memq default-frame-scroll-bars '(left right)) default-frame-scroll-bars)
     (t 'right))))

(defun nelisp-gui-scrollbar--new-widget ()
  "Create an offscreen themed GTK scrollbar and its adjustment."
  (let* ((root (nelisp-gui-xcb-call "gtk_offscreen_window_new" [:pointer]))
         (adjustment
          (nl-ffi-libffi-call "libgtk-3.so.0" "gtk_adjustment_new" :pointer
                              '(:double :double :double :double :double :double)
                              0.0 0.0 1.0 1.0 1.0 1.0))
         (bar (nelisp-gui-xcb-call "gtk_scrollbar_new" [:pointer :sint32 :pointer]
                                   1 adjustment))
         (minimum (nl-ffi-memory-allocate 8))
         (natural (nl-ffi-memory-allocate 8))
         (slider-width (nl-ffi-memory-allocate 4))
         (trough-border (nl-ffi-memory-allocate 4))
         (slider-name (nl-ffi-memory-cstring "slider-width"))
         (border-name (nl-ffi-memory-cstring "trough-border"))
         (state nil))
    (unless (and (> root 0) (> adjustment 0) (> bar 0))
      (error "GTK3 could not create the native vertical scrollbar"))
    (unwind-protect
        (let ((name (nl-ffi-memory-cstring "verticalScrollBar")))
          (unwind-protect
              (nelisp-gui-xcb-call "gtk_widget_set_name" [:void :pointer :pointer]
                                   bar (nl-ffi-memory-address name))
            (nl-ffi-memory-release name))
          (nelisp-gui-xcb-call "gtk_container_add" [:void :pointer :pointer] root bar)
          (nelisp-gui-xcb-call "gtk_widget_show_all" [:void :pointer] root)
          (nelisp-gui-xcb-call "gtk_widget_get_preferred_size" [:void :pointer :pointer :pointer]
                               bar (nl-ffi-memory-address minimum)
                               (nl-ffi-memory-address natural))
          ;; Match GNU PGTK's gtkutil.c theme metric: slider-width plus both
          ;; trough borders, scaled by the realized GTK widget.
          (nelisp-gui-xcb-call
           "gtk_widget_style_get" [:void :pointer :pointer :pointer :pointer :pointer :pointer]
           bar (nl-ffi-memory-address slider-name) (nl-ffi-memory-address slider-width)
           (nl-ffi-memory-address border-name) (nl-ffi-memory-address trough-border) 0)
          (let* ((scale (max 1 (nelisp-gui-xcb-call "gtk_widget_get_scale_factor"
                                                    [:sint32 :pointer] bar)))
                 (theme-width (+ (ptr-read-u32 (nl-ffi-memory-address slider-width) 0)
                                 (* 2 (ptr-read-u32 (nl-ffi-memory-address trough-border) 0))))
                 (width (* scale (if (> theme-width 0) theme-width
                                   (ptr-read-u32 (nl-ffi-memory-address natural) 0)))))
            (unless (> width 0) (error "GTK3 returned an empty scrollbar width"))
            ;; [root bar adjustment native-width scale height model slider-range]
            (setq state (vector root bar adjustment width scale 1 nil nil))))
      (nl-ffi-memory-release minimum)
      (nl-ffi-memory-release natural)
      (nl-ffi-memory-release slider-width)
      (nl-ffi-memory-release trough-border)
      (nl-ffi-memory-release slider-name)
      (nl-ffi-memory-release border-name))
    state))

(defvar nelisp-gui-scrollbar--trace-enabled
  (getenv "NELISP_GUI_SCROLLBAR_TRACE")
  "Whether scrollbar tracing was enabled when the GUI package loaded.")

(defun nelisp-gui-scrollbar-open (frame fringe-width)
  "Initialize GTK scrollbar theme metrics for FRAME and return its native width."
  (nelisp-gui-toolbar--gtk-init)
  (emacs-frame-set-frame-parameter frame 'vertical-scroll-bars
                                   (nelisp-gui-scrollbar--initial-side frame))
  (let ((state (nelisp-gui-scrollbar--new-widget)))
    (puthash :metric state nelisp-gui-scrollbar--widgets)
    (setq nelisp-gui-scrollbar--width (aref state 3)
          nelisp-gui-scrollbar--scale (aref state 4))
    (emacs-frame-set-frame-parameter frame 'scroll-bar-width
                                     nelisp-gui-scrollbar--width)
    (emacs-frame-set-frame-parameter
     frame 'pixel-extra-width
     (+ (or (and (boundp 'nelisp-gui-pango-left-fringe)
                 nelisp-gui-pango-left-fringe) fringe-width)
        (or (and (boundp 'nelisp-gui-pango-right-fringe)
                 nelisp-gui-pango-right-fringe) fringe-width)
        (if (nelisp-gui-scrollbar--enabled-p frame)
            nelisp-gui-scrollbar--width 0)))
    (when nelisp-gui-scrollbar--trace-enabled
      (princ (format "GUI-SCROLLBAR-NATIVE|side=%S|frame-parameter=%S|default=%S|mode=%S|width=%d|extra=%d|\n"
                     (emacs-frame-frame-parameter frame 'vertical-scroll-bars)
                     (assq 'vertical-scroll-bars (emacs-frame-frame-parameters frame))
                     default-frame-scroll-bars scroll-bar-mode
                     nelisp-gui-scrollbar--width
                     (emacs-frame-frame-parameter frame 'pixel-extra-width))))
    nelisp-gui-scrollbar--width))

(defun nelisp-gui-scrollbar-width ()
  "Return the current GTK theme's vertical scrollbar width in pixels."
  nelisp-gui-scrollbar--width)

(defun nelisp-gui-scrollbar--enabled-p (frame)
  (memq (emacs-frame-frame-parameter frame 'vertical-scroll-bars) '(left right)))

(defun nelisp-gui-scrollbar-extra-width (frame fringe-width)
  "Return FRAME's physical horizontal insets and active scrollbar width."
  (+ (or (and (boundp 'nelisp-gui-pango-left-fringe)
              nelisp-gui-pango-left-fringe) fringe-width)
     (or (and (boundp 'nelisp-gui-pango-right-fringe)
              nelisp-gui-pango-right-fringe) fringe-width)
     (if (nelisp-gui-scrollbar--enabled-p frame)
         nelisp-gui-scrollbar--width 0)))

(defun nelisp-gui-scrollbar--widget (window)
  (or (gethash (emacs-window-id window) nelisp-gui-scrollbar--widgets)
      (let ((state (nelisp-gui-scrollbar--new-widget)))
        (puthash (emacs-window-id window) state nelisp-gui-scrollbar--widgets)
        state)))

(defun nelisp-gui-scrollbar--bounds (window)
  "Return visible and accessible buffer bounds for WINDOW."
  (let* ((buffer (emacs-window-buffer window))
         (minimum (if (nelisp-ec-buffer-p buffer)
                      1
                    (with-current-buffer buffer (point-min))))
         (maximum (if (nelisp-ec-buffer-p buffer)
                      (1+ (nelisp-ec-buffer-size buffer))
                    (with-current-buffer buffer (point-max))))
         (start (max minimum (min maximum (emacs-window-window-start window))))
         (end (max start (min maximum (emacs-window-window-end window)))))
    (list minimum maximum start end)))

(defvar nelisp-gui-scrollbar--configure-call nil
  "Prepared [CIF CELLS ARGV RET] for `gtk_adjustment_configure'.")

(defun nelisp-gui-scrollbar--adjustment-configure
    (adjustment value lower upper step-increment page-increment page-size)
  "Configure GTK ADJUSTMENT through one prepared libffi call.
The six double arguments exceed the scalar call ABI, so this reuses one
argument block per prepared CIF instead of allocating one on every call."
  (let* ((cif (nl-ffi-libffi-prepare
               "libgtk-3.so.0" "gtk_adjustment_configure" :void
               '(:pointer :double :double :double :double :double :double)))
         (call nelisp-gui-scrollbar--configure-call))
    ;; A new CIF (for example after `nl-ffi-libffi-release') gets new blocks.
    (unless (and call (eq (aref call 0) cif))
      (let* ((cells (nl-ffi-memory-allocate 56))
             (argv (nl-ffi-memory-allocate 56))
             (ret (nl-ffi-memory-allocate 32))
             (cells-address (nl-ffi-memory-address cells)))
        (dotimes (i 7)
          (ptr-write-u64 (nl-ffi-memory-address argv) (* 8 i)
                         (+ cells-address (* 8 i))))
        (setq call (vector cif cells argv ret)
              nelisp-gui-scrollbar--configure-call call)))
    (let ((cells (nl-ffi-memory-address (aref call 1)))
          (offset 8))
      (ptr-write-u64 cells 0 adjustment)
      (dolist (number (list value lower upper step-increment page-increment page-size))
        (nl-ffi-libffi--write-double cells offset number)
        (setq offset (+ offset 8)))
      (nelisp-gui-xcb-call "ffi_call" [:void :pointer :pointer :pointer :pointer]
                           (aref cif 0) (aref cif 1)
                           (nl-ffi-memory-address (aref call 3))
                           (nl-ffi-memory-address (aref call 2))))))

(defun nelisp-gui-scrollbar--configure (state window height)
  "Update native STATE from WINDOW's real accessible and displayed range."
  (let* ((bounds (nelisp-gui-scrollbar--bounds window))
         (minimum (nth 0 bounds)) (maximum (nth 1 bounds))
         (start (nth 2 bounds)) (end (nth 3 bounds))
         (upper (max 1 (- maximum minimum)))
         (page (max 1 (min upper (- end start))))
         (value (max 0 (min (- upper page) (- start minimum))))
         (window-width (max 1 (window-body-width window)))
         (window-lines (max 1 (window-body-height window)))
         (buffer-lines (max window-lines (/ (+ upper window-width -1) window-width)))
         (scale (aref state 4))
         (logical-width (max 1 (/ (aref state 3) scale)))
         (logical-height (max 1 (/ height scale)))
         ;; GtkAllocation (16 bytes), then the slider start and end ints.
         (block (nl-ffi-memory-allocate 24))
         (address (nl-ffi-memory-address block)))
    (unwind-protect
        (progn
          (nelisp-gui-scrollbar--adjustment-configure
           (aref state 2) (float value) 0.0 (float upper) 1.0
           (float page) (float page))
          (setf (aref state 6)
                (list minimum maximum start end value page upper buffer-lines window-lines))
          (setf (aref state 5) logical-height)
          (nelisp-gui-xcb-call "gtk_widget_set_size_request"
                               [:void :pointer :sint32 :sint32]
                               (aref state 0) logical-width logical-height)
          (nelisp-gui-xcb-call "gtk_widget_set_size_request"
                               [:void :pointer :sint32 :sint32]
                               (aref state 1) logical-width logical-height)
          (nelisp-gui-xcb-call "gtk_window_resize" [:void :pointer :sint32 :sint32]
                               (aref state 0) logical-width logical-height)
          (let ((count 0))
            (while (and (< count 32)
                        (= 1 (nelisp-gui-xcb-call "gtk_events_pending" [:sint32])))
              (nelisp-gui-xcb-call "gtk_main_iteration_do" [:sint32 :sint32] 0)
              (setq count (1+ count))))
          (nelisp-gui-xcb-call "gtk_widget_get_allocation" [:void :pointer :pointer]
                               (aref state 1) address)
          (nelisp-gui-xcb-call "gtk_range_get_slider_range"
                               [:void :pointer :pointer :pointer]
                               (aref state 1) (+ address 16) (+ address 20))
          (setf (aref state 7)
                (cons (ptr-read-u32 address 16)
                      (ptr-read-u32 address 20))))
      (nl-ffi-memory-release block))))

(defun nelisp-gui-scrollbar-layout (frame)
  "Allocate one themed GTK scrollbar per visible text window in FRAME."
  (setq nelisp-gui-scrollbar--boxes nil)
  (when (or (nelisp-gui-scrollbar--enabled-p frame)
            (cl-some (lambda (window)
                       (assq 'emacs-window--scroll-bars
                             (emacs-window-parameters window)))
                     (emacs-window-window-list)))
    (let* ((cell-width (emacs-frame-frame-char-width frame))
           (line-height (emacs-frame-frame-char-height frame))
           (windows (emacs-window-window-list))
           (live nil))
      (dolist (window windows)
        (when (and (emacs-window-leaf-p window)
                   (not (emacs-window-window-parameter window 'minibuffer)))
          (let* ((edges (emacs-window-window-edges window))
                 (height (* line-height (window-body-height window)))
                 (top (emacs-frame-pixels-body-y (nth 1 edges) frame))
                 (geometry (and (fboundp 'nelisp-gui-pango--window-geometry)
                                (nelisp-gui-pango--window-geometry
                                 window frame)))
                 (width (if geometry
                            (plist-get geometry :scrollbar-width)
                          nelisp-gui-scrollbar--width))
                 (x (if geometry
                        (plist-get geometry :scrollbar-x)
                      (+ nelisp-gui-pango-left-fringe
                         (* (nth 2 edges) cell-width)
                         nelisp-gui-pango-right-fringe)))
                 (state (nelisp-gui-scrollbar--widget window)))
            (when (and (> height 0) (> width 0))
              (nelisp-gui-scrollbar--configure state window height)
              (when nelisp-gui-scrollbar--trace-enabled
                (princ (format "GUI-SCROLLBAR-MODEL|window=%d|rect=(%d %d %d %d)|range=%S|slider=%S|\n"
                               (emacs-window-id window) x top
                               width height
                               (aref state 6) (aref state 7))))
              (push (list window x top width height state)
                    nelisp-gui-scrollbar--boxes)
              (push (emacs-window-id window) live)))))
      (maphash (lambda (id state)
                 (unless (or (eq id :metric) (memq id live))
                   (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer]
                                        (aref state 0))
                   (remhash id nelisp-gui-scrollbar--widgets)))
               nelisp-gui-scrollbar--widgets)))
  (nreverse nelisp-gui-scrollbar--boxes))

(defun nelisp-gui-scrollbar-paint (renderer frame)
  "Draw live GTK scrollbar widgets into RENDERER's native Cairo surface."
  (dolist (box (nelisp-gui-scrollbar-layout frame))
    (let ((cr (aref renderer 1)) (state (nth 5 box)))
      (nelisp-gui-xcb-call "cairo_save" [:void :pointer] cr)
      (nelisp-gui-xcb-call "cairo_translate" [:void :pointer :double :double]
                           cr (float (nth 1 box)) (float (nth 2 box)))
      (nelisp-gui-xcb-widget-draw (aref state 1) cr)
      (nelisp-gui-xcb-call "cairo_restore" [:void :pointer] cr)))
  nelisp-gui-scrollbar--boxes)

(defun nelisp-gui-scrollbar--dispatch-wheel (window direction count timestamp)
  "Dispatch COUNT normal wheel commands for WINDOW in DIRECTION."
  (let ((posn (list window nil '(0 . 0) timestamp nil)))
    (when nelisp-gui-scrollbar--trace-enabled
      (princ (format "GUI-SCROLLBAR-DISPATCH|window=%d|direction=%S|count=%d|\n"
                     (emacs-window-id window) direction count)))
    (dotimes (_ (max 0 count))
      (emacs-command-loop-feed-events (list direction posn))))
  t)

(defun nelisp-gui-scrollbar--box-at (x y)
  (cl-find-if (lambda (box)
                (and (>= x (nth 1 box)) (< x (+ (nth 1 box) (nth 3 box)))
                     (>= y (nth 2 box)) (< y (+ (nth 2 box) (nth 4 box)))))
              nelisp-gui-scrollbar--boxes))

(defun nelisp-gui-scrollbar-flush-drag ()
  "Apply the latest absolute thumb position at display cadence or release."
  (when (and nelisp-gui-scrollbar--pending-drag
             (or nelisp-gui-scrollbar--pending-drag-force
                 (null nelisp-gui-scrollbar--last-drag-flush)
                 (>= (- (float-time) nelisp-gui-scrollbar--last-drag-flush) 0.016)))
    (let* ((pending (prog1 nelisp-gui-scrollbar--pending-drag
                     (setq nelisp-gui-scrollbar--pending-drag nil
                           nelisp-gui-scrollbar--pending-drag-force nil
                           nelisp-gui-scrollbar--last-drag-flush (float-time))))
           (window (car pending))
           (ratio (cdr pending))
           (buffer (emacs-window-window-buffer window))
           (old-point (emacs-window-window-point window))
           (bounds (nelisp-gui-scrollbar--bounds window))
           (minimum (nth 0 bounds))
           (maximum (nth 1 bounds))
           (page (max 1 (- (nth 3 bounds) (nth 2 bounds))))
           (scrollable (max 0 (- maximum minimum page))))
      ;; Match GNU's scroll-bar-drag-1: map the thumb's absolute ratio over
      ;; the accessible buffer, then align to the visual line in WINDOW.
      (with-current-buffer buffer
        (let ((start (save-excursion
                       ;; GTK's thumb moves over BUFFER-SIZE minus PAGE.
                       ;; Its lower endpoint therefore maps to the last
                       ;; viewport, matching GNU's scroll-bar event ratio.
                       (goto-char (+ minimum
                                     (scroll-bar-scale ratio scrollable)))
                       (beginning-of-line)
                       (point))))
          (emacs-window-set-window-start window start)
          ;; Keep the target window's point on screen without selecting it.
          (let ((last (min maximum (+ start page))))
            (unless (and (>= old-point start) (<= old-point last))
              (emacs-window-set-window-point window start)
              ;; Redisplay takes the selected window's point from its buffer
              ;; and would scroll back to a point left off screen.
              (when (eq window (emacs-window-selected-window))
                (goto-char start))))))
      (when nelisp-gui-scrollbar--trace-enabled
        (princ (format "GUI-SCROLLBAR-DRAG-SET|window=%d|ratio=%d/%d|start=%d|point=%d|time=%.6f|\n"
                       (emacs-window-id window) (car ratio) (cdr ratio)
                       (emacs-window-window-start window)
                       (emacs-window-window-point window) (float-time))))
    t)))

(defun nelisp-gui-scrollbar-pointer (raw)
  "Handle XCB RAW pointer input over a native bar, through normal wheel dispatch."
  (let* ((type (nth 0 raw)) (button (nth 1 raw))
         (x (nth 2 raw)) (y (nth 3 raw)) (timestamp (nth 4 raw))
         (box (or (and nelisp-gui-scrollbar--drag
                       (cl-find-if (lambda (entry)
                                     (= (emacs-window-id (car entry))
                                        (nth 0 nelisp-gui-scrollbar--drag)))
                                   nelisp-gui-scrollbar--boxes))
                  (nelisp-gui-scrollbar--box-at x y))))
    (when (and nelisp-gui-scrollbar--trace-enabled
               (or (>= x 620) nelisp-gui-scrollbar--drag))
      (princ (format "GUI-SCROLLBAR-POINTER|raw=%S|box=%S|\n"
                     raw (and box (emacs-window-id (car box))))))
    (cond
     ((and nelisp-gui-scrollbar--drag (= type 6) box)
      (let* ((range (aref (nth 5 box) 7))
             (thumb (max 1 (- (cdr range) (car range))))
             (track (max 0 (- (nth 4 box) thumb)))
             (grab-offset (nth 1 nelisp-gui-scrollbar--drag))
             (position (max 0 (min track
                                   (- y (nth 2 box) grab-offset)))))
        (setq nelisp-gui-scrollbar--pending-drag
              (cons (car box) (cons position (max 1 track))))
        t))
     ((and nelisp-gui-scrollbar--drag (= type 5))
      (setq nelisp-gui-scrollbar--drag nil
            nelisp-gui-scrollbar--pending-drag-force t)
      t)
     ((and box (= type 4) (memq button '(4 5)))
      (nelisp-gui-scrollbar--dispatch-wheel (car box)
                                             (if (= button 4) 'wheel-up 'wheel-down)
                                             1 timestamp))
     ((and box (= type 4) (= button 1))
      (let* ((state (nth 5 box)) (range (aref state 7))
             (local-y (- y (nth 2 box)))
             (thumb-start (car range)) (thumb-end (cdr range))
             (model (aref state 6)) (visible (nth 8 model)))
        (cond
         ((< local-y thumb-start)
          (nelisp-gui-scrollbar--dispatch-wheel
           (car box) 'wheel-up (max 1 (/ (max 1 (- visible 2)) 3)) timestamp))
         ((>= local-y thumb-end)
          (nelisp-gui-scrollbar--dispatch-wheel
           (car box) 'wheel-down (max 1 (/ (max 1 (- visible 2)) 3)) timestamp))
         (t (setq nelisp-gui-scrollbar--drag
                  (list (emacs-window-id (car box))
                        (- local-y thumb-start) (nth 2 box))
                  nelisp-gui-scrollbar--last-drag-flush nil)
            t))))
     (t nil))))

(defun nelisp-gui-scrollbar-close ()
  "Destroy the process-local offscreen GTK scrollbar widgets."
  (maphash (lambda (_key state)
             (when (and (vectorp state) (> (aref state 0) 0))
               (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer]
                                    (aref state 0))))
           nelisp-gui-scrollbar--widgets)
  (clrhash nelisp-gui-scrollbar--widgets)
  (setq nelisp-gui-scrollbar--boxes nil
        nelisp-gui-scrollbar--drag nil
        nelisp-gui-scrollbar--pending-drag nil
        nelisp-gui-scrollbar--last-drag-flush nil
        nelisp-gui-scrollbar--pending-drag-force nil))

(defun nelisp-gui-scrollbar-frame-width (&optional frame)
  "Return the realized vertical scrollbar width for FRAME in pixels."
  (if (nelisp-gui-scrollbar--enabled-p (or frame (emacs-frame-selected-frame)))
      nelisp-gui-scrollbar--width 0))

(defun nelisp-gui-scrollbar-window-width (&optional window)
  "Return the realized scrollbar width for WINDOW in pixels.
A window outside the shared window model has no settings of its own."
  ;; Several width queries follow each key: without per-window settings the
  ;; frame's bar is the answer.
  (if (or (not emacs-window--any-decoration)
          (and window (not (emacs-window-p window))))
      (nelisp-gui-scrollbar-frame-width)
    (plist-get (nelisp-gui-pango--window-decorations
                (or window (emacs-window-selected-window))
                (emacs-frame-selected-frame))
               :scrollbar-width)))

(defun nelisp-gui-scrollbar-window-bars (&optional window)
  "Return WINDOW's public scrollbar metrics using the measured GTK width."
  (if (not emacs-window--any-decoration)
      ;; No window has settings of its own.
      (if (nelisp-gui-scrollbar--enabled-p (emacs-frame-selected-frame))
          (list nil (ceiling nelisp-gui-scrollbar--width
                             (emacs-frame-frame-char-width))
                t nil 0 t nil)
        (list nil 0 nil nil 0 t nil))
    (let* ((window (or window (emacs-window-selected-window)))
           (settings (emacs-window--scroll-bar-settings window))
           (width (nelisp-gui-scrollbar-window-width window))
           (cell (emacs-frame-frame-char-width))
           (frame-bars (nelisp-gui-scrollbar--enabled-p
                        (emacs-frame-selected-frame))))
      (list (nth 0 settings)
            (/ (+ width cell -1) cell)
            (if (eq (nth 1 settings) t) (and frame-bars t) (nth 1 settings))
            (nth 2 settings) 0 (nth 3 settings) (nth 4 settings)))))

(when (fboundp 'frame-scroll-bar-width)
  (defalias 'frame-scroll-bar-width #'nelisp-gui-scrollbar-frame-width))
(when (fboundp 'window-scroll-bar-width)
  (defalias 'window-scroll-bar-width #'nelisp-gui-scrollbar-window-width))
(when (fboundp 'window-scroll-bars)
  (defalias 'window-scroll-bars #'nelisp-gui-scrollbar-window-bars))

(provide 'nelisp-gui-scrollbar)
;;; nelisp-gui-scrollbar.el ends here
