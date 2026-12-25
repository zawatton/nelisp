;;; nelisp-gui-frontend.el --- Shared-command-loop XCB frontend -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-gui-pango)
(require 'emacs-frame)
(require 'emacs-keymap)
(require 'emacs-command-loop)
(require 'emacs-edit-builtins)
(require 'emacs-mouse)
(require 'nelisp-gui-menu)
(require 'nelisp-gui-toolbar)
(require 'nelisp-gui-scrollbar)
(require 'nelisp-gui-selection)
(require 'tool-bar)
(declare-function ptr-read-u8 "ext:nelisp-runtime")
(declare-function nelisp-gui-display-install "nelisp-gui-display" ())
(declare-function nelisp-gui-dialog-install "nelisp-gui-dialog" ())
(declare-function nelisp-gui-tooltip-hide "nelisp-gui-tooltip" ())
(declare-function json-encode "json" (object))
(declare-function emacs-frame-builtins--modify-frame-parameters
                  "emacs-frame-builtins" (frame alist))
(declare-function emacs-frame-builtins--set-frame-position
                  "emacs-frame-builtins" (frame x y))
(declare-function emacs-frame-builtins--set-frame-size
                  "emacs-frame-builtins" (frame width height &optional pixelwise))
(declare-function emacs-frame-builtins--window-frame
                  "emacs-frame-builtins" (&optional window))
(defvar emacs-timer--defer-pending)
(defvar emacs-help-gui-backend)
(declare-function emacs-help-gui-register-backend
  "emacs-help-gui" (&rest backend))
(defvar nelisp-gui-frontend--xcb nil)
(defvar nelisp-gui-frontend--renderer nil)
(defvar nelisp-gui-frontend--native-modify-frame-parameters nil)
(defvar nelisp-gui-frontend--native-set-frame-size nil)
(defvar nelisp-gui-frontend--native-set-frame-width nil)
(defvar nelisp-gui-frontend--native-set-frame-height nil)
(defvar nelisp-gui-frontend--native-set-frame-position nil)
(defvar nelisp-gui-frontend--native-make-frame-visible nil)
(defvar nelisp-gui-frontend--native-make-frame-invisible nil)
(defvar nelisp-gui-frontend--native-delete-frame nil)
(defvar nelisp-gui-frontend--native-frame-list nil)
(defvar nelisp-gui-frontend--native-frame-parent nil)
(defvar nelisp-gui-frontend--native-frame-position nil)
(defvar nelisp-gui-frontend--child-frames (make-hash-table :test #'eq)
  "Map shared child frames to (XID RENDERER PARENT) native state.")
(defvar nelisp-gui-frontend--suppress-initial-tool-bar-mode nil)
(defvar nelisp-gui-frontend--pending-native-resize nil
  "The most recent requested native XCB size and when it was sent.")
(defvar nelisp-gui-frontend--suppress-initial-toolbar-layout nil
  "Whether the initial default toolbar is enabled but has no allocated X height.")
(defvar nelisp-gui-frontend--initial-toolbar-deadline nil
  "Deadline for realizing the default toolbar after startup frame sizing.")
(defvar nelisp-gui-frontend--saved-default-frame-scroll-bars nil)
(defvar nelisp-gui-frontend--changed-default-frame-scroll-bars nil)

(defun nelisp-gui-frontend--install-scroll-bar-default ()
  "Publish GTK's right-side default for an explicit later toggle-on."
  (when (and (boundp 'default-frame-scroll-bars)
             (null default-frame-scroll-bars))
    (setq nelisp-gui-frontend--saved-default-frame-scroll-bars
          default-frame-scroll-bars
          nelisp-gui-frontend--changed-default-frame-scroll-bars t
          default-frame-scroll-bars 'right)))

(defun nelisp-gui-frontend--restore-scroll-bar-default ()
  "Restore a backend default changed by this XCB frontend."
  (when (and nelisp-gui-frontend--changed-default-frame-scroll-bars
             (eq default-frame-scroll-bars 'right))
    (setq default-frame-scroll-bars
          nelisp-gui-frontend--saved-default-frame-scroll-bars))
  (setq nelisp-gui-frontend--changed-default-frame-scroll-bars nil))
(defvar nelisp-gui-frontend--redisplay nil)
(declare-function nelisp-gui-selections-fixture "nelisp-gui-selections-fixture" ())
(declare-function nelisp--arena-stats "ext:nelisp-runtime")
(declare-function nelisp-gui-metrics-snapshot "nelisp-gui-metrics")
(declare-function gui-daily-state-snapshot "ext:nelisp-runtime")
(defvar nemacs-main--quit-flag)
(defvar nemacs-main--global-keymap)
(defvar emacs-minibuffer-use-gnu-completion)
(defvar nemacs-main--single-key-cache nil)
(defvar nemacs-main--single-key-cache-map nil)
(defvar nelisp-gui-frontend--paint-needed t)
(defvar nelisp-gui-frontend--startup-paint-complete nil
  "Whether the first full GUI paint has returned from Pango.")
(defvar nelisp-gui-frontend--startup-face-pass-complete nil
  "Whether the full XCB face-spec pass ran after the first event-loop paint.")
(defvar nelisp-gui-frontend--tool-bar-cache-dirty nil)
(defvar nelisp-gui-frontend--logged-echo nil
  "Echo-area text last reported on the GUI diagnostic stream.")
(defvar nelisp-gui-frontend--paint-deadline nil)
(defvar nelisp-gui-frontend--painting nil
  "Non-nil while the renderer is synchronously painting a frame.")
(defvar nelisp-gui-frontend--transport-pending nil)
(defvar nelisp-gui-frontend-maximum-pump-time 0.025
  "Maximum time to decode one X transport batch before returning to commands.")
(defvar nelisp-gui-frontend-maximum-frame-delay 0.5
  "Maximum time to defer a dirty frame while more input is queued.
Commands and their hooks still run in order; a continuous input stream
must not starve screen updates indefinitely.")
(defvar nelisp-gui-frontend--prefix [])
(defvar nelisp-gui-frontend--timing nil)
(defvar nelisp-gui-frontend--timing-keys 0)
(defvar nelisp-gui-frontend--timing-decode 0.0)
(defvar nelisp-gui-frontend--timing-command 0.0)
(defvar nelisp-gui-frontend--timing-redisplay 0.0)
(defvar nelisp-gui-frontend--timing-gc-start nil)
(defvar nelisp-gui-frontend--timing-collections 0)
(defvar nelisp-gui-frontend--redisplay-trace-enabled nil)
(defvar nelisp-gui-frontend--redisplay-trace-pre-function nil)
(defvar nelisp-gui-frontend--redisplay-trace-pre-ms 0.0)
(defvar nelisp-gui-frontend--redisplay-trace-paint-start nil)
(defvar nelisp-gui-frontend--redisplay-trace-before-pango-ms 0.0)
(defvar nelisp-gui-frontend--redisplay-trace-pango-end nil)
(defvar nelisp-gui-frontend--redisplay-trace-title-ms 0.0)
(defvar nelisp-gui-frontend--redisplay-trace-point-sync-ms 0.0)
(defvar nelisp-gui-frontend--trace-text nil)
(defvar nelisp-gui-frontend--metrics-fixture
  (equal (getenv "NELISP_GUI_FIXTURE") "metrics")
  "Whether metrics snapshots are enabled for this GUI process.")
(defvar nelisp-gui-frontend--state-log
  (equal (getenv "NELISP_GUI_STATE_LOG") "1")
  "Whether daily-state snapshots are enabled for this GUI process.")
(defvar nelisp-gui-frontend--latency-check nil)
(defvar nelisp-gui-frontend--profile nil)
(defvar nelisp-gui-frontend--profile-saved nil)
(defvar nelisp-gui-frontend--profile-spans nil)
(defvar nelisp-gui-frontend--soak-interval nil)
(defvar nelisp-gui-frontend--soak-keys 0)
(defvar nelisp-gui-frontend--soak-next nil)

(defun nelisp-gui-frontend--shared-frame (frame)
  "Resolve public FRAME to the shared frame record for this XCB session."
  (let ((candidate (or frame (emacs-frame-selected-frame))))
    (cond ((emacs-frame-p candidate) candidate)
          ((and (fboundp 'emacs-frame-shared-twin)
                (emacs-frame-shared-twin candidate)))
          ((eq candidate (selected-frame)) (emacs-frame-selected-frame))
          (t candidate))))

(defun nelisp-gui-frontend--child-frame-p (frame)
  "Return non-nil when FRAME is a shared XCB child frame."
  (let ((frame (nelisp-gui-frontend--shared-frame frame)))
    (and (emacs-frame-p frame)
         (emacs-frame-frame-parameter frame 'parent-frame))))

(defun nelisp-gui-frontend--child-native-state (frame)
  (gethash (nelisp-gui-frontend--shared-frame frame)
           nelisp-gui-frontend--child-frames))

(defun nelisp-gui-frontend--native-window-id (frame)
  "Return FRAME's X window ID, using the main window for the root frame."
  (let* ((shared (nelisp-gui-frontend--shared-frame frame))
         (child (and shared (nelisp-gui-frontend--child-native-state shared))))
    (cond (child (aref child 0))
          ((and nelisp-gui-frontend--xcb
                (eq shared (emacs-frame-selected-frame)))
           (aref nelisp-gui-frontend--xcb 1))
          (t (error "No XCB window for frame %S" frame)))))

(defun nelisp-gui-frontend--child-border-width (frame)
  (max 0
       (or (and (emacs-frame-frame-parameter frame 'parent-frame)
                (emacs-frame-frame-parameter frame 'child-frame-border-width))
           (emacs-frame-frame-parameter frame 'internal-border-width)
           0)))

(defun nelisp-gui-frontend--child-size-pixels (frame)
  (let ((border (nelisp-gui-frontend--child-border-width frame)))
    (cons (+ (* (emacs-frame-frame-width frame)
                (emacs-frame-frame-char-width frame))
             (max 0 (or (emacs-frame-frame-parameter frame 'pixel-extra-width) 0))
             (* 2 border))
          (+ (* (emacs-frame-frame-height frame)
                (emacs-frame-frame-char-height frame))
             (nelisp-gui-frontend--drawn-top-chrome-pixels frame)
             (* 2 border)))))

(defun nelisp-gui-frontend--child-background (frame)
  (let* ((value (emacs-frame-frame-parameter frame 'background-color))
         (rgb (and (stringp value)
                   (condition-case nil
                       (nelisp-gui-pango-color-values value)
                     (error nil)))))
    (or (and rgb (mapcar (lambda (channel) (/ (+ channel 128) 257)) rgb))
        nelisp-gui-pango-background)))

(defun nelisp-gui-frontend--child-parent-offset (frame)
  "Return the parent's drawable-origin offset for child FRAME coordinates."
  (let* ((state (nelisp-gui-frontend--child-native-state frame))
         (parent (or (and state (aref state 2))
                     (nelisp-gui-frontend--shared-frame
                      (emacs-frame-frame-parameter frame 'parent-frame))))
         (border (if (and parent (nelisp-gui-frontend--child-frame-p parent))
                     (nelisp-gui-frontend--child-border-width parent)
                   0)))
    (cons border (+ border
                    (if parent
                        (nelisp-gui-frontend--drawn-top-chrome-pixels parent)
                      0)))))

(defun nelisp-gui-frontend--paint-child-frame (frame)
  "Paint FRAME's own root window to its native child surface."
  (let* ((frame (nelisp-gui-frontend--shared-frame frame))
         (state (nelisp-gui-frontend--child-native-state frame))
         (root (and (emacs-frame-p frame) (emacs-frame-root-window frame)))
         (renderer (and state (aref state 1)))
         (background (nelisp-gui-frontend--child-background frame)))
    (when (and root renderer nelisp-gui-frontend--redisplay)
      (let* ((left-fringe
              (let ((value (emacs-frame-frame-parameter frame 'left-fringe)))
                (if (and (integerp value) (>= value 0))
                    value nelisp-gui-pango-left-fringe)))
             (right-fringe
              (let ((value (emacs-frame-frame-parameter frame 'right-fringe)))
                (if (and (integerp value) (>= value 0))
                    value nelisp-gui-pango-right-fringe)))
             (emacs-window--root root)
             (emacs-window--selected root)
             (emacs-window--frame frame)
             (emacs-minibuffer--window nil)
             (nelisp-gui-pango--painting-frame frame)
             (nelisp-gui-frontend--renderer renderer)
             (nelisp-gui-pango-background background)
             (nelisp-gui-pango--default-background background)
             (nelisp-gui-pango-left-fringe left-fringe)
             (nelisp-gui-pango-right-fringe right-fringe)
             (nelisp-gui-pango-fringe left-fringe)
             (nelisp-gui-pango-force-paint t)
             (nelisp-gui-pango--cells-dirty t))
        (nelisp-gui-pango-paint renderer nelisp-gui-frontend--redisplay)))))

(defun nelisp-gui-frontend--paint-visible-child-frames ()
  "Refresh each visible XCB child after its parent's redisplay."
  (when (and (hash-table-p nelisp-gui-frontend--child-frames)
             nelisp-gui-frontend--redisplay)
    (maphash (lambda (frame _state)
               (when (and (not (emacs-frame-dead-p frame))
                          (emacs-frame-visible frame))
                 (nelisp-gui-frontend--paint-child-frame frame)))
             nelisp-gui-frontend--child-frames)))

(defun nelisp-gui-frontend--realize-child-frame (frame)
  "Apply FRAME's current position and size to its X child window."
  (let* ((frame (nelisp-gui-frontend--shared-frame frame))
         (state (nelisp-gui-frontend--child-native-state frame)))
    (when state
      (let* ((size (nelisp-gui-frontend--child-size-pixels frame))
             (offset (nelisp-gui-frontend--child-parent-offset frame))
             (width (car size)) (height (cdr size))
             (renderer (aref state 1)))
        (setf (emacs-frame-pixel-width frame) width
              (emacs-frame-pixel-height frame) height)
        (nelisp-gui-xcb-configure-child-window
         nelisp-gui-frontend--xcb (aref state 0)
         (+ (emacs-frame-left frame) (car offset))
         (+ (emacs-frame-top frame) (cdr offset)) width height)
        (nelisp-gui-xcb-call "cairo_xcb_surface_set_size" [:void :pointer :sint32 :sint32]
                             (aref renderer 0) width height)
        (setq nelisp-gui-pango-force-paint t
              nelisp-gui-frontend--paint-needed t)
        (nelisp-gui-frontend--paint-child-frame frame)))))

(defun nelisp-gui-frontend--child-frame-created (params)
  "Create a shared frame, independent root window and native X child."
  (let* ((parent-public (cdr (assq 'parent-frame params)))
         (parent (nelisp-gui-frontend--shared-frame parent-public))
         (parent-window (nelisp-gui-frontend--native-window-id parent))
         (frame (emacs-frame-make-frame params))
         (root-parent (or (emacs-frame-root-window parent)
                          (emacs-window-selected-window)))
         (width (emacs-frame-frame-width frame))
         (height (emacs-frame-frame-height frame))
         (window (emacs-window--make
                  :id (emacs-window--next-id) :leaf-p t
                  :buffer (and root-parent (emacs-window-window-buffer root-parent))
                  :total-cols width :total-lines height
                  :use-time (cl-incf emacs-window--use-time-counter)))
         (proxy (copy-sequence nelisp-gui-frontend--xcb))
         (native-window nil) (renderer nil) (offset nil))
    (unless (and (emacs-frame-p parent) (eq (emacs-frame-backend parent) 'xcb))
      (error "Invalid XCB parent frame %S" parent-public))
    (setf (emacs-frame-backend frame) 'xcb
          (emacs-frame-root-window frame) window)
    (emacs-frame-set-frame-parameter
     frame 'char-width (emacs-frame-frame-char-width parent))
    (emacs-frame-set-frame-parameter
     frame 'char-height (emacs-frame-frame-char-height parent))
    (emacs-frame-set-frame-parameter frame 'pixel-provider
                                     #'nelisp-gui-pango-provider)
    ;; Creation parameters are applied while the frame can still have the
    ;; stub backend, so realize the XCB chrome slots after assigning backend.
    (emacs-frame-set-frame-parameter
     frame 'menu-bar-lines (or (emacs-frame-frame-parameter frame 'menu-bar-lines) 0))
    (emacs-frame-set-frame-parameter
     frame 'tool-bar-lines (or (emacs-frame-frame-parameter frame 'tool-bar-lines) 0))
    (let ((size (nelisp-gui-frontend--child-size-pixels frame)))
      (setf (emacs-frame-pixel-width frame) (car size)
            (emacs-frame-pixel-height frame) (cdr size)))
    (setq offset (nelisp-gui-frontend--child-parent-offset frame))
    (setq native-window
          (nelisp-gui-xcb-create-child-window
           nelisp-gui-frontend--xcb parent-window
           (+ (emacs-frame-left frame) (car offset))
           (+ (emacs-frame-top frame) (cdr offset))
           (max 1 (car (nelisp-gui-frontend--child-size-pixels frame)))
           (max 1 (cdr (nelisp-gui-frontend--child-size-pixels frame)))))
    (aset proxy 1 native-window)
    (setq renderer
          (nelisp-gui-pango-open proxy width height frame))
    (puthash frame (vector native-window renderer parent) 
             nelisp-gui-frontend--child-frames)
    (nelisp-gui-frontend--realize-child-frame frame)
    (when (emacs-frame-visible frame)
      (nelisp-gui-xcb-map-child-window nelisp-gui-frontend--xcb native-window t))
    (setq nelisp-gui-pango-force-paint t
          nelisp-gui-frontend--paint-needed t)
    frame))

(cl-defmethod frame-creation-function (params &context (window-system x))
  "Create XCB child frames; preserve the unsupported top-level behavior."
  (if (assq 'parent-frame params)
      (nelisp-gui-frontend--child-frame-created params)
    (error "XCB top-level frame creation is unavailable")))

(defun nelisp-gui-frontend--child-frame-positioned (frame _x _y &rest _)
  (when (nelisp-gui-frontend--child-frame-p frame)
    (nelisp-gui-frontend--realize-child-frame frame)))

(defun nelisp-gui-frontend--child-frame-visibility (frame visible &rest _)
  (let ((state (nelisp-gui-frontend--child-native-state frame)))
    (when state
      (nelisp-gui-xcb-map-child-window nelisp-gui-frontend--xcb
                                       (aref state 0) visible)
      (setq nelisp-gui-pango-force-paint t
            nelisp-gui-frontend--paint-needed t))))

(defun nelisp-gui-frontend--make-frame-visible (&optional frame)
  "Show child FRAME through XCB and delegate other frames to GNU."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (if (nelisp-gui-frontend--child-frame-p shared)
        (prog1 (emacs-frame-make-frame-visible shared)
          (nelisp-gui-frontend--child-frame-visibility shared t))
      (when (functionp nelisp-gui-frontend--native-make-frame-visible)
        (funcall nelisp-gui-frontend--native-make-frame-visible frame)))))

(defun nelisp-gui-frontend--make-frame-invisible (&optional frame force)
  "Hide child FRAME through XCB and delegate other frames to GNU."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (if (nelisp-gui-frontend--child-frame-p shared)
        (progn
          (emacs-frame-make-frame-invisible shared force)
          (nelisp-gui-frontend--child-frame-visibility shared nil)
          nil)
      (when (functionp nelisp-gui-frontend--native-make-frame-invisible)
        (funcall nelisp-gui-frontend--native-make-frame-invisible frame force)))))

(defun nelisp-gui-frontend--child-frame-destroying (frame &rest _)
  (let ((frame (nelisp-gui-frontend--shared-frame frame)))
    (when (emacs-frame-p frame)
      (dolist (child (copy-sequence (emacs-frame-frame-list)))
        (when (and (not (eq child frame))
                   (eq (nelisp-gui-frontend--shared-frame
                        (emacs-frame-frame-parameter child 'parent-frame))
                       frame))
          (nelisp-gui-frontend--child-frame-destroying child)
          (emacs-frame-delete-frame child t)))
      (let ((state (gethash frame nelisp-gui-frontend--child-frames)))
        (when state
          (nelisp-gui-pango-close (aref state 1))
          (nelisp-gui-xcb-destroy-child-window nelisp-gui-frontend--xcb
                                               (aref state 0))
          (remhash frame nelisp-gui-frontend--child-frames)
          (setq nelisp-gui-pango-force-paint t
                nelisp-gui-frontend--paint-needed t))))))

(defun nelisp-gui-frontend--delete-frame (&optional frame force)
  "Delete child FRAME's X window and shared record; delegate other frames."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (if (nelisp-gui-frontend--child-frame-p shared)
        (progn
          (nelisp-gui-frontend--child-frame-destroying shared)
          (emacs-frame-delete-frame shared force)
          nil)
      (progn
        (when (emacs-frame-p shared)
          (nelisp-gui-frontend--child-frame-destroying shared))
        (when (functionp nelisp-gui-frontend--native-delete-frame)
          (funcall nelisp-gui-frontend--native-delete-frame frame force))))))

(defun nelisp-gui-frontend--child-frame-parameters-changed (frame parameters &rest _)
  (let ((frame (nelisp-gui-frontend--shared-frame frame)))
    (when (nelisp-gui-frontend--child-frame-p frame)
      (cond
       ((or (assq 'visibility parameters))
        (nelisp-gui-frontend--child-frame-visibility
         frame (emacs-frame-visible frame)))
       ((or (assq 'left parameters) (assq 'top parameters)
            (assq 'width parameters) (assq 'height parameters)
            (assq 'internal-border-width parameters)
            (assq 'child-frame-border-width parameters))
        (nelisp-gui-frontend--realize-child-frame frame))
       (t
        (setq nelisp-gui-pango-force-paint t
              nelisp-gui-frontend--paint-needed t)
        (nelisp-gui-frontend--paint-child-frame frame))))))

(defun nelisp-gui-frontend--child-buffer-changed (window &rest _)
  (when (and (emacs-window-p window)
             (nelisp-gui-frontend--child-frame-p
              (emacs-frame-builtins--window-frame window)))
    (let ((buffer (emacs-window-window-buffer window)))
      (when (bufferp buffer)
        (with-current-buffer buffer
          (add-hook 'after-change-functions
                    #'nelisp-gui-frontend--child-buffer-after-change nil t))))
    (setq nelisp-gui-pango-force-paint t
          nelisp-gui-frontend--paint-needed t)))

(defun nelisp-gui-frontend--child-buffer-after-change (&rest _)
  (setq nelisp-gui-pango-force-paint t
        nelisp-gui-frontend--paint-needed t))

(defun nelisp-gui-frontend--frame-list (&rest arguments)
  "Return native frames plus registered XCB child frame records."
  (let ((frames (if (functionp nelisp-gui-frontend--native-frame-list)
                    (apply nelisp-gui-frontend--native-frame-list arguments)
                  (emacs-frame-frame-list))))
    (maphash (lambda (frame _state)
               (when (and (not (emacs-frame-dead-p frame))
                          (not (memq frame frames)))
                 (setq frames (append frames (list frame)))))
             nelisp-gui-frontend--child-frames)
    frames))

(defun nelisp-gui-frontend--frame-parent (frame)
  "Return shared child FRAME's public parent, preserving native frames."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (if (nelisp-gui-frontend--child-frame-p shared)
        (emacs-frame-frame-parameter shared 'parent-frame)
      (when (functionp nelisp-gui-frontend--native-frame-parent)
        (funcall nelisp-gui-frontend--native-frame-parent frame)))))

(defun nelisp-gui-frontend--frame-position (frame)
  "Return shared child FRAME's parent-relative position."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (if (nelisp-gui-frontend--child-frame-p shared)
        (cons (emacs-frame-left shared) (emacs-frame-top shared))
      (when (functionp nelisp-gui-frontend--native-frame-position)
        (funcall nelisp-gui-frontend--native-frame-position frame)))))

(defun nelisp-gui-frontend--drawn-top-chrome-pixels (frame)
  "Return FRAME's physically realized menu and tool bar pixel height."
  (+ (emacs-frame-pixels-menu-bar-height frame)
     (if (> (emacs-frame-tool-bar-lines frame) 0)
         (max 0 (emacs-frame-tool-bar-pixel-height frame))
       0)))

(defun nelisp-gui-frontend--window-tree-lines (frame-lines &optional _frame)
  "Return the logical text-grid rows for FRAME-LINES.
Menu and tool bars occupy native pixels above the text grid, so they do not
reduce the logical frame height passed to the shared window tree."
  (max 2 frame-lines))

(defun nelisp-gui-frontend--window-tree-lines-for-pixel-height (frame pixel-height)
  "Return XCB's shared window-tree rows for FRAME at PIXEL-HEIGHT."
  (let* ((cell-height (max 1 (emacs-frame-frame-char-height frame)))
         (chrome (nelisp-gui-frontend--drawn-top-chrome-pixels frame))
         (frame-lines (max 2 (/ (max 0 (- pixel-height chrome)) cell-height))))
    (nelisp-gui-frontend--window-tree-lines frame-lines frame)))

(defun nelisp-gui-frontend--native-size-matches-frame-p (frame width height)
  "Return non-nil if native XCB size WIDTH by HEIGHT matches FRAME."
  (and (= width (emacs-frame-frame-pixel-width frame))
       (= height (+ (emacs-frame-frame-pixel-height frame)
                    (nelisp-gui-frontend--drawn-top-chrome-pixels frame)))))

(defun nelisp-gui-frontend--remember-native-resize (width height)
  "Record WIDTH by HEIGHT before requesting that XCB resize."
  (setq nelisp-gui-frontend--pending-native-resize
        (cons (cons width height) (float-time))))

(defun nelisp-gui-frontend--native-resize-event-action (frame width height)
  "Classify native WIDTH by HEIGHT as an expected, stale, or external resize."
  (let ((pending nelisp-gui-frontend--pending-native-resize)
        (size (cons width height)))
    (cond
     ((and pending (equal size (car pending)))
      (setq nelisp-gui-frontend--pending-native-resize nil)
      'matched)
     ((and pending (< (- (float-time) (cdr pending)) 1.0))
      'stale)
     (t
      (setq nelisp-gui-frontend--pending-native-resize nil)
      (if (nelisp-gui-frontend--native-size-matches-frame-p frame width height)
          'matched
        'external)))))

(defun nelisp-gui-frontend--toolbar-pixel-height (frame)
  "Return FRAME's physically allocated toolbar height."
  (if (and (not nelisp-gui-frontend--suppress-initial-toolbar-layout)
           (eq (emacs-frame-backend frame) 'xcb)
           (> (emacs-frame-tool-bar-lines frame) 0))
      (nelisp-gui-toolbar-pixel-height)
    0))

(defun nelisp-gui-frontend--realize-toolbar (frame)
  "Apply the physical toolbar height before an explicit frame resize."
  (setf (emacs-frame-tool-bar-pixel-height frame)
        (if (and (eq (emacs-frame-backend frame) 'xcb)
                 (> (emacs-frame-tool-bar-lines frame) 0))
            (nelisp-gui-toolbar-pixel-height)
          0)))

(defun nelisp-gui-frontend--resize-frame (&optional frame)
  "Relayout the shared frame and realize its XCB size and position."
  (let ((frame (or frame (emacs-frame-selected-frame))))
    (when (and (eq (emacs-frame-backend frame) 'xcb)
               nelisp-gui-frontend--xcb nelisp-gui-frontend--renderer)
      (let* ((width (+ (* (emacs-frame-frame-width frame)
                          (emacs-frame-frame-char-width frame))
                       (max 0 (or (emacs-frame-frame-parameter
                                   frame 'pixel-extra-width) 0))))
             (height (+ (* (emacs-frame-frame-height frame)
                           (emacs-frame-frame-char-height frame))
                        (nelisp-gui-frontend--drawn-top-chrome-pixels frame)))
             (left (emacs-frame-left frame))
             (top (emacs-frame-top frame)))
        (if (nelisp-gui-frontend--native-size-matches-frame-p
             frame width height)
            (setq nelisp-gui-frontend--pending-native-resize nil)
          (nelisp-gui-frontend--remember-native-resize width height))
        (emacs-frame-pixels-resize
         frame width height
         (nelisp-gui-frontend--window-tree-lines
          (emacs-frame-frame-height frame) frame))
        (nelisp-gui-xcb-resize-width nelisp-gui-frontend--xcb width)
        (nelisp-gui-xcb-resize-height nelisp-gui-frontend--xcb height)
        (nelisp-gui-xcb-set-position nelisp-gui-frontend--xcb left top)
        (nelisp-gui-xcb-call "cairo_xcb_surface_set_size" [:void :pointer :sint32 :sint32]
                             (aref nelisp-gui-frontend--renderer 0) width height)
        (setq nelisp-gui-frontend--paint-needed t
              nelisp-gui-pango-force-paint t)
        (princ (format "GUI-RESIZE|width=%d|height=%d|cols=%d|lines=%d|left=%d|top=%d|\n"
                       width height (emacs-frame-frame-width frame)
                       (emacs-frame-frame-height frame) left top))))))

(defun nelisp-gui-frontend--realize-initial-toolbar (frame)
  "Realize an unconfigured GNU-style toolbar after initial frame sizing."
  (when (and (emacs-frame-p frame)
             (eq (emacs-frame-backend frame) 'xcb)
             (> (emacs-frame-tool-bar-lines frame) 0)
             (= (emacs-frame-tool-bar-pixel-height frame) 0)
             nelisp-gui-frontend--xcb nelisp-gui-frontend--renderer)
    (nelisp-gui-frontend--realize-toolbar frame)
    (nelisp-gui-frontend--resize-frame frame)))

(defun nelisp-gui-frontend--realize-initial-toolbar-if-due (frame)
  "Realize FRAME's default toolbar when its GNU-compatible deadline arrives."
  (when (and nelisp-gui-frontend--initial-toolbar-deadline
             (>= (float-time) nelisp-gui-frontend--initial-toolbar-deadline))
    (setq nelisp-gui-frontend--initial-toolbar-deadline nil)
    (nelisp-gui-frontend--realize-initial-toolbar frame)))

(defun nelisp-gui-frontend--initial-frame-position ()
  "Return initial (LEFT . TOP), with INITIAL-FRAME-ALIST taking precedence."
  (let ((lookup (lambda (key)
                  (cdr (or (assq key initial-frame-alist)
                           (assq key default-frame-alist))))))
    (cons (let ((value (funcall lookup 'left)))
            (if (integerp value) value 0))
          (let ((value (funcall lookup 'top)))
            (if (integerp value) value 0)))))

(defun nelisp-gui-frontend--set-frame-size (frame width height &optional pixelwise)
  "Set FRAME's shared dimensions and immediately resize its XCB window."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (if (emacs-frame-p shared)
        (prog1 (emacs-frame-builtins--set-frame-size shared width height pixelwise)
          (if (nelisp-gui-frontend--child-frame-p shared)
              (nelisp-gui-frontend--realize-child-frame shared)
            (nelisp-gui-frontend--realize-toolbar shared)
            (nelisp-gui-frontend--resize-frame shared)))
      (when (functionp nelisp-gui-frontend--native-set-frame-size)
        (funcall nelisp-gui-frontend--native-set-frame-size
                 frame width height pixelwise)))))

(defun nelisp-gui-frontend--set-frame-position (frame x y)
  "Set FRAME position through the shared model and realize child windows."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (if (emacs-frame-p shared)
        (prog1 (emacs-frame-builtins--set-frame-position shared x y)
          (if (nelisp-gui-frontend--child-frame-p shared)
              (nelisp-gui-frontend--realize-child-frame shared)
            (nelisp-gui-frontend--resize-frame shared)))
      (when (functionp nelisp-gui-frontend--native-set-frame-position)
        (funcall nelisp-gui-frontend--native-set-frame-position frame x y)))))

(defun nelisp-gui-frontend--set-frame-width (frame width &optional pixelwise)
  "Set FRAME's width while preserving its height."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (nelisp-gui-frontend--set-frame-size
     shared width (emacs-frame-frame-height shared) pixelwise)))

(defun nelisp-gui-frontend--set-frame-height (frame height &optional pixelwise)
  "Set FRAME's height while preserving its width."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (nelisp-gui-frontend--set-frame-size
     shared (emacs-frame-frame-width shared) height pixelwise)))

(defun nelisp-gui-frontend--sync-menu-bar-layout (&optional frame)
  "Reserve active XCB top chrome and repaint after mode or size changes."
  (let* ((frame (or frame (emacs-frame-selected-frame)))
         (enabled (emacs-frame-frame-parameter frame 'menu-bar-lines))
         (menu (if (numberp enabled) (max 0 enabled) (if enabled 1 0)))
         (toolbar-enabled (emacs-frame-frame-parameter frame 'tool-bar-lines))
         (toolbar-lines (if (numberp toolbar-enabled) (max 0 toolbar-enabled)
                          (if toolbar-enabled 1 0)))
         (toolbar (nelisp-gui-frontend--toolbar-pixel-height frame))
         (menu-height (and (> menu 0) (eq (emacs-frame-backend frame) 'xcb)
                           (nelisp-gui-menu-bar-pixel-height))))
    ;; Window edges below the bars depend on these rows.
    (when (boundp 'emacs-window--layout-tick)
      (setq emacs-window--layout-tick (1+ emacs-window--layout-tick)))
    (setf (emacs-frame-menu-bar-lines frame) menu
          (emacs-frame-tool-bar-lines frame) toolbar-lines
          (emacs-frame-tool-bar-pixel-height frame) toolbar)
    ;; A GTK menu bar is a toolkit widget, not a text line: use its GTK
    ;; preferred height; without GTK fall back to GNU PGTK's default-font
    ;; measurement, 9 pixels taller than one line (27 for 18).
    (emacs-frame-set-frame-parameter
     frame 'menu-bar-pixel-height
     (and (> menu 0) (eq (emacs-frame-backend frame) 'xcb)
          (if (numberp menu-height) menu-height
            (+ (emacs-frame-frame-char-height frame) 9))))
    (when (and (eq (emacs-frame-backend frame) 'xcb)
               (emacs-keymap-keymapp nemacs-main--global-keymap))
      ;; Route physical toolbar events through the active GNU item map while
      ;; keeping native image parsing out of the generic keymap resolver.
      (emacs-keymap-define-key
       nemacs-main--global-keymap [tool-bar]
       (and (> toolbar-lines 0) (nelisp-gui-toolbar-keymap))))
    (when (eq (emacs-frame-backend frame) 'xcb)
      (nelisp-gui-frontend--resize-frame frame)
      (princ (format "GUI-MENU-LAYOUT|lines=%d|window-top=%d|labels=%S|\n"
                     menu (nth 1 (emacs-window-window-edges
                                  (emacs-window-selected-window)))
                     (mapcar #'car (nelisp-gui-menu--top-level-items))))
      (princ (format "GUI-CHROME-LAYOUT|menu-px=%d|toolbar-lines=%d|toolbar-px=%d|body-lines=%d|\n"
                     (emacs-frame-pixels-menu-bar-height frame)
                     (emacs-frame-tool-bar-lines frame) toolbar
                     (emacs-window-total-lines (emacs-window-selected-window)))))))

(defun nelisp-gui-frontend--sync-scrollbar-layout (&optional frame)
  "Resize the XCB surface when FRAME's native scrollbar mode changes."
  (let* ((frame (or frame (emacs-frame-selected-frame)))
         (old-extra (or (emacs-frame-frame-parameter frame 'pixel-extra-width) 0))
         (extra (nelisp-gui-scrollbar-extra-width frame nelisp-gui-pango-fringe))
         (delta (- extra old-extra)))
    (emacs-frame-set-frame-parameter frame 'pixel-extra-width extra)
    (when (and (/= delta 0) (eq (emacs-frame-backend frame) 'xcb)
               nelisp-gui-frontend--xcb nelisp-gui-frontend--renderer)
      (nelisp-gui-frontend--resize-frame frame))
    (setq nelisp-gui-frontend--paint-needed t
          nelisp-gui-pango-force-paint t)
    (princ (format "GUI-SCROLLBAR-MODE|side=%S|native-width=%d|extra-width=%d|frame-width=%d|cols=%d|\n"
                   (emacs-frame-frame-parameter frame 'vertical-scroll-bars)
                   (nelisp-gui-scrollbar-width) extra
                   (emacs-frame-frame-pixel-width frame)
                   (emacs-frame-width frame)))))

(defun nelisp-gui-frontend--frame-parameter-changed (frame parameter &rest _)
  "Reflow an XCB frame when GNU changes its menu-bar-lines parameter."
  (if (nelisp-gui-frontend--child-frame-p frame)
      (nelisp-gui-frontend--child-frame-parameters-changed
       frame (list (cons parameter t)))
    (when (memq parameter '(menu-bar-lines tool-bar-lines))
      (nelisp-gui-frontend--sync-menu-bar-layout frame))
    (when (memq parameter '(width height))
      (nelisp-gui-frontend--realize-toolbar frame)
      (nelisp-gui-frontend--resize-frame frame))
    (when (memq parameter '(left top))
      (nelisp-gui-frontend--resize-frame frame))
    (when (memq parameter '(vertical-scroll-bars scroll-bar-width))
      (nelisp-gui-frontend--sync-scrollbar-layout frame))))

(defun nelisp-gui-frontend--frame-parameters-changed (frame parameters &rest _)
  "Sync native scrollbar geometry after bulk GNU frame parameter changes."
  (setq frame (nelisp-gui-frontend--shared-frame frame))
  (if (nelisp-gui-frontend--child-frame-p frame)
      (nelisp-gui-frontend--child-frame-parameters-changed frame parameters)
    (when (and frame (or (assq 'width parameters) (assq 'height parameters)))
      (nelisp-gui-frontend--realize-toolbar frame)
      (nelisp-gui-frontend--resize-frame frame))
    (when (and frame (or (assq 'left parameters) (assq 'top parameters)))
      (nelisp-gui-frontend--resize-frame frame))
    (when (and frame
               (or (assq 'vertical-scroll-bars parameters)
                   (assq 'scroll-bar-width parameters)))
      (nelisp-gui-frontend--sync-scrollbar-layout frame))))

(defun nelisp-gui-frontend--modify-frame-parameters (frame parameters)
  "Apply bulk PARAMETERS to shared FRAME, mapping GNU's native frame handle.
The XCB bridge has one live shared frame; GNU commands may pass the native
frame handle returned by `selected-frame', which is a separate record."
  (let ((shared (nelisp-gui-frontend--shared-frame frame)))
    (emacs-frame-builtins--modify-frame-parameters shared parameters)))

(defun nelisp-gui-frontend--scroll-bar-command-changed (&rest _)
  "Sync XCB dimensions after GNU's vertical scrollbar mode commands."
  (nelisp-gui-frontend--sync-scrollbar-layout (emacs-frame-selected-frame)))

(defun nelisp-gui-frontend--menu-bar-mode-changed (&rest _)
  "Reflow the selected XCB frame after GNU's global mode command."
  (let ((frame (emacs-frame-selected-frame)))
    ;; `menu-bar-mode' can see an empty native frame list in the shared
    ;; standalone bridge.  Its global mode value is authoritative for the
    ;; active XCB frame, so mirror it into the public frame record here.
    (emacs-frame-set-frame-parameter
     frame 'menu-bar-lines (if (and (boundp 'menu-bar-mode) menu-bar-mode) 1 0))
    (nelisp-gui-frontend--sync-menu-bar-layout frame)))

(defun nelisp-gui-frontend--tool-bar-mode-changed (&rest _)
  "Reflow XCB chrome after GNU's global tool-bar mode command."
  (let* ((frame (emacs-frame-selected-frame))
         (configured (or (assq 'tool-bar-lines initial-frame-alist)
                         (assq 'tool-bar-lines default-frame-alist)))
         (suppress-initial (and (null configured)
                                nelisp-gui-frontend--suppress-initial-tool-bar-mode)))
    (setq nelisp-gui-frontend--suppress-initial-tool-bar-mode nil)
    (emacs-frame-set-frame-parameter
     frame 'tool-bar-lines
     (cond (configured (cdr configured))
           (suppress-initial 0)
           ((and (boundp 'tool-bar-mode) tool-bar-mode) 1)
           (t 0)))
    (nelisp-gui-frontend--realize-toolbar frame)
    (nelisp-gui-frontend--sync-menu-bar-layout frame)))

(defun nelisp-gui-frontend--tool-bar-cache-flushed (&rest _)
  "Record GNU toolbar cache changes without reentering its setup path."
  (setq nelisp-gui-frontend--tool-bar-cache-dirty t
        nelisp-gui-frontend--paint-needed t))

(defun nelisp-gui-frontend--ensure-full-redisplay ()
  "Ensure the XCB frontend uses the full redisplay implementation.

The bootstrap may load `emacs-redisplay' and then replace its public
functions with the lightweight TUI core.  XCB needs the full record
accessors used by Pango; reload the full module only when it is not active."
  (let ((owner (symbol-file 'emacs-redisplay-init 'defun)))
    (unless (and (stringp owner)
                 (equal (file-name-sans-extension (file-name-nondirectory owner))
                        "emacs-redisplay"))
      ;; The runtime dump already holds the full module's byte code; its
      ;; file loads in a fraction of the source's time and needs no
      ;; first-call compilation.  Take its path relative to the tree the
      ;; source is found in, so a relocated package reads its own copy, and
      ;; use it only when it is not older than that source.
      (let* ((baked (symbol-file 'emacs-redisplay--token-rows 'defun))
             (src (locate-library "emacs-redisplay.el"))
             (root (and (stringp src)
                        (string-match
                         "/packages/emacs-lib-core/src/emacs-redisplay\\.el\\'" src)
                        (substring src 0 (1+ (match-beginning 0)))))
             (rel (and (stringp baked)
                       (string-match
                        "/\\(build/nemacs-bootstrap[^/]*/packages/emacs-lib-core/src/emacs-redisplay\\.elc\\)\\'"
                        baked)
                       (match-string 1 baked)))
             (elc (and root rel (expand-file-name rel root))))
        (if (and elc (file-exists-p elc) (file-newer-than-file-p elc src))
            (progn
              (load elc nil t t)
              (when (fboundp 'nemacs-main--startup-trace)
                (nemacs-main--startup-trace 'RB)))
          (load "emacs-redisplay" nil t)
          (when (fboundp 'nemacs-main--startup-trace)
            (nemacs-main--startup-trace 'RS))))
      (setq owner (symbol-file 'emacs-redisplay-init 'defun)))
    (unless (and (stringp owner)
                 (equal (file-name-sans-extension (file-name-nondirectory owner))
                        "emacs-redisplay"))
      (error "XCB frontend requires full redisplay; active owner is %S" owner))))

(defun nelisp-gui-frontend--soak-collect ()
  "Opt-in collection census after a completed, drained soak batch.
The ordinary latency/production run never enables this diagnostic: explicit
collection pauses must not be hidden in send-to-visible measurements."
  (when (and nelisp-gui-frontend--soak-next
             (>= nelisp-gui-frontend--soak-keys nelisp-gui-frontend--soak-next)
             (not (emacs-command-loop-pending-p))
             (not nelisp-gui-frontend--transport-pending)
             (not (nelisp-gui-selection-input-pending-p))
             (not nelisp-gui-frontend--paint-needed))
    (let ((start (float-time))
          (before (and (fboundp 'nelisp--arena-stats) (nelisp--arena-stats))))
      (princ (format "GUI-SOAK-GC-BEGIN|keys=%d|\n" nelisp-gui-frontend--soak-keys))
      (let ((stats (garbage-collect)))
        (princ (format "GUI-SOAK-GC|keys=%d|point=%d|seconds=%.6f|stats=%S|before=%S|after=%S|layouts=%d|\n"
                       nelisp-gui-frontend--soak-keys (nelisp-gui-frontend--point)
                       (- (float-time) start) stats before
                       (and before (nelisp--arena-stats))
                       (length (aref nelisp-gui-frontend--renderer 10)))))
      (setq nelisp-gui-frontend--soak-next
            (+ nelisp-gui-frontend--soak-keys nelisp-gui-frontend--soak-interval)))))

(defun nelisp-gui-frontend--profile-install ()
  "Opt-in inclusive phase timings; never alter the evaluator or collector."
  (dolist (name '(emacs-redisplay--snapshot-fingerprint emacs-redisplay--snapshot-line-spans
                 emacs-redisplay--viewport-text emacs-redisplay--source-entries
                 emacs-redisplay--display-tokens emacs-redisplay--token-rows
                 emacs-redisplay--fill-row emacs-redisplay--cursor-for-point
                 emacs-redisplay--redisplay-window-rebuild
                 nelisp-gui-pango-row nelisp-gui-pango--layout
                 nelisp-gui-pango--families nelisp-gui-menu-paint
                 nelisp-gui-xcb-call nelisp-gui-frontend--service))
    (let ((original (symbol-function name)) (phase name))
      (push (cons name original) nelisp-gui-frontend--profile-saved)
      (fset name
            (lambda (&rest args)
              (let ((start (float-time)))
                (prog1 (apply original args)
                  (let* ((elapsed (- (float-time) start))
                         (cell (assq phase nelisp-gui-frontend--profile-spans)))
                    (if cell
                        (setcdr cell (cons (1+ (cadr cell)) (+ elapsed (cddr cell))))
                      (push (cons phase (cons 1 elapsed)) nelisp-gui-frontend--profile-spans))))))))))

(defun nelisp-gui-frontend--profile-report ()
  (dolist (span nelisp-gui-frontend--profile-spans)
    (princ (format "GUI-PROFILE|phase=%S|calls=%d|seconds=%.6f|\n"
                   (car span) (cadr span) (cddr span))))
  (setq nelisp-gui-frontend--profile-spans nil))

(defun nelisp-gui-frontend--gc-counter ()
  "Read the existing reader collection counter without changing the collector."
  (when (fboundp 'nelisp--debug-switch) (nth 7 (nelisp--debug-switch 0))))

(defvar emacs-frame-input-focused)

(defun nelisp-gui-frontend--timing-dispatch ()
  "Dispatch one shared command, optionally recording execution and hooks."
  (let ((collections (and nelisp-gui-frontend--timing (nelisp-gui-frontend--gc-counter)))
        (start (and nelisp-gui-frontend--timing (float-time)))
        (focused emacs-frame-input-focused))
    (nelisp-gui-frontend--dispatch)
    ;; A focus change is no command, but it switches the box cursor between
    ;; filled and hollow (xterm.c x_frame_rehighlight).
    (unless (eq focused emacs-frame-input-focused)
      (setq nelisp-gui-frontend--paint-needed t))
    (when (and nelisp-gui-frontend--soak-interval
               (not (memq last-input-event '(focus-in focus-out))))
      (setq nelisp-gui-frontend--soak-keys (1+ nelisp-gui-frontend--soak-keys)))
    (when start
      (let ((elapsed (- (float-time) start))
            (collected (and collections (- (nelisp-gui-frontend--gc-counter) collections))))
        (when collected (setq nelisp-gui-frontend--timing-collections
                              (+ nelisp-gui-frontend--timing-collections collected)))
        (setq nelisp-gui-frontend--timing-keys (1+ nelisp-gui-frontend--timing-keys)
              nelisp-gui-frontend--timing-command (+ nelisp-gui-frontend--timing-command elapsed))
        (princ (format "GUI-KEY-TIME|event=%S|command=%.6f|collections=%S|\n" last-input-event elapsed collected))))))

(defun nelisp-gui-frontend--pure-buffer-p ()
  (nelisp-ec-buffer-p (emacs-window-window-buffer (emacs-window-selected-window))))
(defun nelisp-gui-frontend--point ()
  (if (nelisp-gui-frontend--pure-buffer-p) (nelisp-ec-point) (point)))
(defun nelisp-gui-frontend--text ()
  (if (nelisp-gui-frontend--pure-buffer-p) (nelisp-ec-buffer-string) (buffer-string)))
(defconst nelisp-gui-frontend--motion-adapters
  '((forward-char . nelisp-ec-forward-char) (backward-char . nelisp-ec-backward-char))
  "Shared pure-buffer equivalents of the reader's native-buffer commands.
Only adaptation is done here; bounds, motion and edits stay in libraries.")

(defun nelisp-gui-frontend-request-close ()
  "Request frontend teardown without terminating the shared runtime."
  (interactive)
  (set 'nemacs-main--quit-flag t))

(defun nelisp-gui-frontend--pump ()
  "Drain a bounded transport batch and feed canonical events to the shared loop."
  ;; Ready INCR acknowledgements beat idle expiry after a scheduling/GC
  ;; pause.  Enforce the independent total cap even under continuous input.
  (nelisp-gui-selection-expire t)
  (let ((n 0) (go t) (deadline (+ (float-time) nelisp-gui-frontend-maximum-pump-time))
        (collections (and nelisp-gui-frontend--timing (nelisp-gui-frontend--gc-counter)))
        (start (and nelisp-gui-frontend--timing (float-time))))
    (while (and go (< n 64) (< (float-time) deadline))
      (let ((event (nelisp-gui-selection-poll)))
        (cond
         ((null event)
          (nelisp-gui-selection-expire)
          (setq go nil))
         ((plist-get event :key)
          ;; An open menu grabs the keyboard, as GTK menus do in GNU.
          (unless (and (fboundp 'nelisp-gui-menu-key)
                       (nelisp-gui-menu-key (plist-get event :key)))
            ;; A typed key ends any mouse invocation: the direct GUI
            ;; dispatch does not report every command (e.g. prefix
            ;; sequences) through `emacs-command-loop-note-command-event'.
            (setq nelisp-gui-menu--menu-invocation nil
                  emacs-command-loop--in-menu-sequence nil)
            (emacs-command-loop-note-command-event (plist-get event :key))
            (emacs-command-loop-feed-events (plist-get event :key))))
         ((plist-get event :focus) (emacs-command-loop-feed-events (plist-get event :focus)))
         ((plist-get event :pointer)
          (nelisp-gui-frontend--track-hover (plist-get event :pointer))
          (let* ((raw (plist-get event :pointer))
                 ;; An open menu popup overlays the toolbar strip in the
                 ;; shared surface; give its hit map precedence in that area.
                 (handled (if (and (boundp 'nelisp-gui-menu--popup)
                                   nelisp-gui-menu--popup)
                              (or (nelisp-gui-menu-pointer raw)
                                  (nelisp-gui-toolbar-pointer raw)
                                  (nelisp-gui-scrollbar-pointer raw))
                            (or (nelisp-gui-toolbar-pointer raw)
                                (nelisp-gui-menu-pointer raw)
                                (nelisp-gui-scrollbar-pointer raw))))
                 (ev (unless handled
                       (apply #'emacs-mouse-transport-event
                              (append (list (cdr (assq (car raw) '((4 . press) (5 . release) (6 . motion)))))
                                      (cdr raw))))))
            (when ev
              (princ (format "GUI-MOUSE|type=%S|pos=%S|xy=%S|\n" (car ev) (nth 1 (nth 1 ev))
                             (nth 2 (nth 1 ev))))
              (emacs-command-loop-feed-events ev))))
         ((plist-get event :resize)
          (let* ((size (plist-get event :resize)) (frame (emacs-frame-selected-frame))
                 (action (nelisp-gui-frontend--native-resize-event-action
                          frame (car size) (cdr size))))
            (when (eq action 'external)
              (let ((shape
                     (emacs-frame-pixels-resize
                      frame (car size) (cdr size)
                      (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                       frame (cdr size)))))
                (nelisp-gui-xcb-call "cairo_xcb_surface_set_size" [:void :pointer :sint32 :sint32]
                                     (aref nelisp-gui-frontend--renderer 0) (car size) (cdr size))
                (setq nelisp-gui-frontend--paint-needed t nelisp-gui-pango-force-paint t)
                (princ (format "GUI-RESIZE|width=%d|height=%d|cols=%d|lines=%d|\n"
                               (car size) (cdr size) (car shape) (cdr shape)))))))
         ((plist-get event :expose)
          (setq nelisp-gui-frontend--paint-needed t nelisp-gui-pango-force-paint t))))
      (setq n (1+ n)))
    ;; Coalesce thumb motion received in this bounded input batch into one
    ;; absolute window-start update, matching GNU's drag position mapping.
    (when (nelisp-gui-scrollbar-flush-drag)
      (setq nelisp-gui-frontend--paint-needed t
            nelisp-gui-pango-force-paint t)
      (unless nelisp-gui-frontend--paint-deadline
        (setq nelisp-gui-frontend--paint-deadline
              (+ (float-time) nelisp-gui-frontend-maximum-frame-delay))))
    ;; XCB can already hold unread events even when the socket is quiet.
    ;; A truncated batch must return here again before entering poll(2).
    (setq nelisp-gui-frontend--transport-pending go)
    (when start
      (setq nelisp-gui-frontend--timing-decode
            (+ nelisp-gui-frontend--timing-decode (- (float-time) start)))
      (when collections (setq nelisp-gui-frontend--timing-collections
                              (+ nelisp-gui-frontend--timing-collections
                                 (- (nelisp-gui-frontend--gc-counter) collections)))))))

(defun nelisp-gui-frontend--pending ()
  (nelisp-gui-frontend--pump)
  (emacs-command-loop-pending-p))

(defun nelisp-gui-frontend--input (timeout-ms)
  "Supply a canonical event; nil TIMEOUT-MS means nonblocking."
  (let ((deadline (and timeout-ms (+ (float-time) (/ timeout-ms 1000.0)))))
    (nelisp-gui-frontend--pump)
    (while (and deadline (not (emacs-command-loop-pending-p))
                (< (float-time) deadline))
      (nelisp-gui-frontend--service)
      (unless (or (emacs-command-loop-pending-p)
                  (nelisp-gui-selection-input-pending-p)
                  nelisp-gui-frontend--transport-pending)
        (nelisp-gui-xcb-wait nelisp-gui-frontend--xcb
                             (min (nelisp-gui-frontend--wait-ms)
                                  (* 1000 (max 0 (- deadline (float-time)))))))
      (nelisp-gui-frontend--pump))
    ;; Pumping transport already queued events in their original order.  Do
    ;; not pop one here: the shared wait observes pending input after this
    ;; provider returns, while returning a popped event would append it to
    ;; the queue tail and rotate a multi-event batch.
    nil))

(defun nelisp-gui-frontend--in-selected-buffer (function)
  "Call FUNCTION with the selected window's buffer current.
A timer or process filter can show another buffer and leave the old one
current.  As in GNU redisplay, point, the mode line and the menu bar are
those of the buffer in the selected window."
  (let ((buffer (emacs-window-window-buffer (emacs-window-selected-window))))
    (if (or (eq buffer (current-buffer)) (not (buffer-live-p buffer)))
        (funcall function)
      (with-current-buffer buffer (funcall function)))))

(defun nelisp-gui-frontend--timer-paint-unneeded-p ()
  "Whether timers left the completely painted frame unchanged.
Only the selected frame without visible child frames qualifies; the
renderer then compares the selected window's inputs with its last paint."
  (and nelisp-gui-frontend--renderer nelisp-gui-frontend--redisplay
       (not nelisp-gui-frontend--redisplay-trace-enabled)
       (not (and (hash-table-p nelisp-gui-frontend--child-frames)
                 (catch 'visible
                   (maphash (lambda (frame _state)
                              (when (and (not (emacs-frame-dead-p frame))
                                         (emacs-frame-visible frame))
                                (throw 'visible t)))
                            nelisp-gui-frontend--child-frames)
                   nil)))
       (nelisp-gui-frontend--in-selected-buffer
        (lambda ()
          (nelisp-gui-pango-retained-current-p
           nelisp-gui-frontend--renderer nelisp-gui-frontend--redisplay)))))

(defun nelisp-gui-frontend--service ()
  "Service shared callbacks between bounded OS waits, without dispatching keys."
  (let ((changed nil) (timers nil)
        (painted (not nelisp-gui-frontend--paint-needed)))
    (when (fboundp 'emacs-process-dispatch-pending)
      (when (emacs-process-dispatch-pending) (setq changed t)))
    (when (and (fboundp 'emacs-timer-run-pending)
               (or (not (boundp 'timer-list)) timer-list))
      (when (> (emacs-timer-run-pending) 0) (setq timers t)))
    (when (and (fboundp 'emacs-timer-run-idle) (fboundp 'emacs-timer-idle-seconds)
               (or (not (boundp 'timer-idle-list)) timer-idle-list))
      (when (> (emacs-timer-run-idle (emacs-timer-idle-seconds)) 0) (setq timers t)))
    ;; Like GNU redisplay after timers, skip a frame that would draw nothing.
    ;; Process output and paint requests made elsewhere still paint.
    (when (or changed
              (and timers
                   (not (and painted (not nelisp-gui-frontend--paint-needed)
                             (nelisp-gui-frontend--timer-paint-unneeded-p)))))
      (setq nelisp-gui-frontend--paint-needed t))))

(defun nelisp-gui-frontend--wait-ms ()
  "Use the shared timer deadline; periodically service active process callbacks."
  (let ((maximum (if (and (fboundp 'emacs-process-wait-source-p)
                          (emacs-process-wait-source-p)) 0.05 1.0)))
    (when (fboundp 'nelisp-gui-selection-next-delay)
      (setq maximum (nelisp-gui-selection-next-delay maximum)))
    (* 1000 (if (fboundp 'emacs-timer-next-delay)
                (emacs-timer-next-delay maximum) maximum))))

(defvar nelisp-gui-frontend--title nil "Window title last sent to X.")

(defvar nelisp-gui-frontend--explicit-names nil
  "Frames whose `name' Lisp code set explicitly, as (FRAME . NAME).
xfns.c x_set_name: an explicit name wins over `frame-title-format' until
it is set back to nil.")

(defvar nelisp-gui-frontend--title-dirty t
  "Non-nil when a frame-title input changed outside redisplay.")

(defconst nelisp-gui-frontend--default-frame-title-format
  '(multiple-frames "%b" ("" "%b - GNU Emacs at " system-name)))
(defvar nelisp-gui-frontend--default-title-inputs nil)

(defun nelisp-gui-frontend--simple-buffer-name-title-format-p (format)
  "Whether FORMAT is nil or a string containing only literals and `%b'."
  (or (null format)
      (equal format nelisp-gui-frontend--default-frame-title-format)
      (and (stringp format)
           (let ((index 0) (length (length format)) (safe t))
             (while (and safe (< index length))
               (if (eq (aref format index) ?%)
                   (if (and (< (1+ index) length)
                            (memq (aref format (1+ index)) '(?% ?b)))
                       (setq index (+ index 2))
                     (setq safe nil))
                 (setq index (1+ index))))
             safe))))

(defun nelisp-gui-frontend--frame-title-format-cacheable-p ()
  "Whether `frame-title-format' has only buffer-name or literal inputs."
  (nelisp-gui-frontend--simple-buffer-name-title-format-p
   (and (boundp 'frame-title-format) frame-title-format)))

(defvar emacs-redisplay-window-branch-hook nil)

;; Refresh the title from redisplay's invalidation state before Pango paints.
(defun nelisp-gui-frontend--mark-title-dirty (&rest _ignored)
  "Schedule a title update after the next redisplay paint."
  (setq nelisp-gui-frontend--title-dirty t
        nelisp-gui-frontend--paint-needed t)
  t)

(defun nelisp-gui-frontend--frame-title-format-changed
    (_symbol _new-value _operation _where)
  "Mark titles dirty when `frame-title-format' changes."
  (nelisp-gui-frontend--mark-title-dirty))

(when (and (boundp 'frame-title-format) (fboundp 'add-variable-watcher))
  (unless (memq #'nelisp-gui-frontend--frame-title-format-changed
                (get-variable-watchers 'frame-title-format))
    (add-variable-watcher 'frame-title-format
                          #'nelisp-gui-frontend--frame-title-format-changed)))

(advice-add 'emacs-frame-make-frame :after
            #'nelisp-gui-frontend--mark-title-dirty)

(defvar emacs-frame-builtins--implicit-name)

(defvar nelisp-gui-frontend--implicit-name nil
  "Non-nil while the title code sets a frame's name from its title.")

(defun nelisp-gui-frontend--note-explicit-name (frame name)
  "Record FRAME's explicit NAME, or forget it when NAME is not a string.
Called from `emacs-frame-builtins-explicit-name-functions'."
  (let ((f (or frame (selected-frame))))
    (setq nelisp-gui-frontend--explicit-names
          (assq-delete-all f nelisp-gui-frontend--explicit-names))
    (when (stringp name)
      (push (cons f name) nelisp-gui-frontend--explicit-names)))
  (nelisp-gui-frontend--mark-title-dirty))

(defun nelisp-gui-frontend--note-frame-parameters (frame alist)
  "Record an explicit `name' in ALIST for FRAME (xfns.c x_explicitly_set_name)."
  (when (and (not nelisp-gui-frontend--implicit-name)
             (or (assq 'name alist) (assq 'title alist)))
    (nelisp-gui-frontend--mark-title-dirty))
  (let ((cell (and (not nelisp-gui-frontend--implicit-name) (assq 'name alist))))
    (when cell
      (let ((f (or frame (selected-frame))))
        (setq nelisp-gui-frontend--explicit-names
              (assq-delete-all f nelisp-gui-frontend--explicit-names))
        (when (stringp (cdr cell))
          (push (cons f (cdr cell)) nelisp-gui-frontend--explicit-names))))))

(defun nelisp-gui-frontend--note-frame-parameter (frame parameter value)
  "Record direct FRAME PARAMETER updates that affect the title."
  (nelisp-gui-frontend--note-frame-parameters
   frame (list (cons parameter value))))

(advice-add 'emacs-frame-set-frame-parameter :before
            #'nelisp-gui-frontend--note-frame-parameter)

(defun nelisp-gui-frontend--update-title ()
  "Keep the X title as GNU's redisplay does (xdisp.c
gui_consider_frame_title, xfns.c x_set_name and x_set_title): the frame's
`title' parameter, else an explicit name, else `frame-title-format'."
  (let* ((frame (selected-frame))
         ;; The setters see the shared record, older callers the native frame.
         (explicit (or (cdr (assq frame nelisp-gui-frontend--explicit-names))
                       (cdr (assq (nelisp-gui-frontend--shared-frame frame)
                                  nelisp-gui-frontend--explicit-names))))
         (param-title (condition-case nil (frame-parameter frame 'title) (error nil)))
         (title (cond ((stringp param-title) param-title)
                      ((stringp explicit) explicit)
                      (t (condition-case nil
                             (format-mode-line (if (and (boundp 'frame-title-format) frame-title-format)
                                                   frame-title-format "%b")
                                               nil (selected-window))
                           (error nil))))))
    (when (and (stringp title) (not (equal title nelisp-gui-frontend--title)))
      (setq nelisp-gui-frontend--title title)
      ;; xfns.c x_implicitly_set_name: without an explicit name the frame's
      ;; `name' follows the title computed from `frame-title-format'.
      (unless (or (stringp param-title) (stringp explicit))
        (let ((nelisp-gui-frontend--implicit-name t)
              (emacs-frame-builtins--implicit-name t))
          (condition-case nil
              (modify-frame-parameters
               frame (list (cons 'name (substring-no-properties title))))
            (error nil))))
      (condition-case nil
          (nelisp-gui-xcb-set-title nelisp-gui-frontend--xcb (substring-no-properties title))
        (error nil)))))

(defun nelisp-gui-frontend--title-buffer-name (buffer)
  (cond ((and (fboundp 'nelisp-ec-buffer-p)
              (nelisp-ec-buffer-p buffer))
         (nelisp-ec-buffer-name buffer))
        ((and (fboundp 'bufferp) (bufferp buffer))
         (buffer-name buffer))))

(defun nelisp-gui-frontend--remember-default-title-inputs (&optional window)
  "Snapshot inputs used by GNU's default frame title for selected WINDOW."
  (condition-case nil
      (let* ((window (or window (emacs-window-selected-window)))
             (buffer (and window (emacs-window-window-buffer window)))
             (name (and buffer
                        (nelisp-gui-frontend--title-buffer-name buffer)))
             (frame (and (boundp 'emacs-frame--selected)
                         emacs-frame--selected)))
        (when (and window buffer (stringp name) frame
                   (boundp 'emacs-frame--registry)
                   (fboundp 'emacs-frame-id)
                   (fboundp 'emacs-frame-dead-p)
                   (fboundp 'emacs-frame-visible))
          (vector frame buffer name
                  (and (boundp 'system-name) system-name)
                  (and (boundp 'frame-title-format) frame-title-format)
                  (mapcar (lambda (item)
                            (list item (emacs-frame-dead-p item)
                                  (emacs-frame-visible item)))
                          emacs-frame--registry))))
    (error nil)))

(defun nelisp-gui-frontend--default-title-inputs-unchanged-p
    (&optional window)
  "Whether GNU's default title inputs for WINDOW match the saved snapshot."
  (condition-case nil
      (let* ((saved nelisp-gui-frontend--default-title-inputs)
             (window (or window (emacs-window-selected-window)))
             (buffer (and window (emacs-window-window-buffer window)))
             (name (and buffer
                        (nelisp-gui-frontend--title-buffer-name buffer)))
             (frame (and (boundp 'emacs-frame--selected)
                         emacs-frame--selected))
             (frames (and (boundp 'emacs-frame--registry)
                          emacs-frame--registry))
             (saved-frames (and (vectorp saved) (> (length saved) 5)
                                (aref saved 5)))
             (same t))
        (and (vectorp saved) (= (length saved) 6)
             window buffer (stringp name) frame
             (eq frame (aref saved 0))
             (eq buffer (aref saved 1))
             (equal name (aref saved 2))
             (equal (and (boundp 'system-name) system-name)
                    (aref saved 3))
             (equal (and (boundp 'frame-title-format) frame-title-format)
                    (aref saved 4))
             (progn
               (while (and same frames saved-frames)
                 (let ((item (car frames))
                       (old (car saved-frames)))
                   (setq same
                         (and (eq item (car old))
                              (eq (emacs-frame-dead-p item) (cadr old))
                              (eq (emacs-frame-visible item) (caddr old)))))
                 (setq frames (cdr frames)
                       saved-frames (cdr saved-frames)))
               (and same (null frames) (null saved-frames)))))
    (error nil)))

(defun nelisp-gui-frontend--maybe-update-title (&optional window)
  "Update the X title only after redisplay or a title input was invalidated."
  (let ((redisplay-needed
         (and (boundp 'emacs-redisplay--frame-title-update-needed)
              emacs-redisplay--frame-title-update-needed))
        (cacheable-format-p
         (nelisp-gui-frontend--frame-title-format-cacheable-p)))
    (when (or nelisp-gui-frontend--title-dirty redisplay-needed)
      (if (and (not nelisp-gui-frontend--title-dirty)
               redisplay-needed cacheable-format-p
               (nelisp-gui-frontend--default-title-inputs-unchanged-p window))
          nil
        (nelisp-gui-frontend--update-title)
        (setq nelisp-gui-frontend--default-title-inputs
              (and cacheable-format-p
                   (nelisp-gui-frontend--remember-default-title-inputs window))))
      (setq nelisp-gui-frontend--title-dirty nil)
      (when (boundp 'emacs-redisplay--frame-title-update-needed)
        (setq emacs-redisplay--frame-title-update-needed nil)))))

(defun nelisp-gui-frontend--maybe-update-simple-title-before-pango
    (&optional window)
  "Refresh cacheable title formats before Pango paints the selected window.
These formats depend only on buffer name, system name, and frame visibility,
whose current values are already available before redisplay builds the matrix."
  (when (nelisp-gui-frontend--frame-title-format-cacheable-p)
    (unless (and (not nelisp-gui-frontend--title-dirty)
                 (nelisp-gui-frontend--default-title-inputs-unchanged-p window))
      (nelisp-gui-frontend--update-title)
      (setq nelisp-gui-frontend--default-title-inputs
            (nelisp-gui-frontend--remember-default-title-inputs window)))
    (setq nelisp-gui-frontend--title-dirty nil)
    (when (boundp 'emacs-redisplay--frame-title-update-needed)
      (setq emacs-redisplay--frame-title-update-needed nil))))

(defun nelisp-gui-frontend--redisplay-window-branch (&optional window _branch)
  "Update the frame title after selected WINDOW's redisplay branch."
  (when (or (null window)
            (eq window (emacs-window-selected-window)))
    (let ((started (and nelisp-gui-frontend--redisplay-trace-enabled
                        (float-time))))
      (nelisp-gui-frontend--maybe-update-title window)
      (when started
        (setq nelisp-gui-frontend--redisplay-trace-title-ms
              (+ nelisp-gui-frontend--redisplay-trace-title-ms
                 (* 1000.0 (- (float-time) started))))))))

(defun nelisp-gui-frontend--startup-trace (code)
  "Forward fixed startup event CODE to the opt-in stderr timeline."
  (when (fboundp 'nemacs-main--startup-trace)
    (nemacs-main--startup-trace code)))

(defun nelisp-gui-frontend--paint ()
  (nelisp-gui-frontend--in-selected-buffer
   #'nelisp-gui-frontend--paint-selected))

(defun nelisp-gui-frontend--paint-selected ()
  (when nelisp-gui-frontend--redisplay-trace-enabled
    (setq nelisp-gui-frontend--redisplay-trace-paint-start (float-time)
          nelisp-gui-frontend--redisplay-trace-before-pango-ms 0.0
          nelisp-gui-frontend--redisplay-trace-pango-end nil
          nelisp-gui-frontend--redisplay-trace-title-ms 0.0
          nelisp-gui-frontend--redisplay-trace-point-sync-ms 0.0))
  (nelisp-gui-frontend--startup-trace 'PA)
  (let ((collections (and nelisp-gui-frontend--timing (nelisp-gui-frontend--gc-counter)))
        (start (and nelisp-gui-frontend--timing (float-time)))
        (redisplay-before nelisp-gui-frontend--timing-redisplay)
        (first-display-paint (not nelisp-gui-frontend--startup-paint-complete)))
    (let* ((w (emacs-window-selected-window)) (buf (emacs-window-window-buffer w)))
      ;; Public window API synchronizes its cached point with the shared buffer.
      (let ((started (and nelisp-gui-frontend--redisplay-trace-enabled
                          (float-time))))
        (when (eq buf (nelisp-ec-current-buffer))
          (emacs-window-set-window-point w (nelisp-ec-point)))
        (when (eq buf (current-buffer)) (set-window-point w (point)))
        (when started
          (setq nelisp-gui-frontend--redisplay-trace-point-sync-ms
                (* 1000.0 (- (float-time) started)))))
      (let ((started (and nelisp-gui-frontend--redisplay-trace-enabled
                          (float-time))))
        (nelisp-gui-frontend--maybe-update-simple-title-before-pango w)
        (when started
          (setq nelisp-gui-frontend--redisplay-trace-title-ms
                (+ nelisp-gui-frontend--redisplay-trace-title-ms
                   (* 1000.0 (- (float-time) started))))))
      (when nelisp-gui-frontend--redisplay-trace-enabled
        (setq nelisp-gui-frontend--redisplay-trace-before-pango-ms
              (* 1000.0 (- (float-time)
                           nelisp-gui-frontend--redisplay-trace-paint-start))))
      (let* ((families
              (let ((emacs-redisplay--ml-defer-cold-count nil)
                    (emacs-redisplay-window-branch-hook
                     (cons #'nelisp-gui-frontend--redisplay-window-branch
                           (if (listp emacs-redisplay-window-branch-hook)
                               emacs-redisplay-window-branch-hook
                             (list emacs-redisplay-window-branch-hook)))))
                (nelisp-gui-pango-paint nelisp-gui-frontend--renderer
                                        nelisp-gui-frontend--redisplay)))
             (_trace-pango-end
              (when nelisp-gui-frontend--redisplay-trace-enabled
                (setq nelisp-gui-frontend--redisplay-trace-pango-end (float-time))))
             (m (or (emacs-redisplay-glyph-matrix
                     nelisp-gui-frontend--redisplay w)
                    (nelisp-gui-pango--redisplay-window-matrix
                     nelisp-gui-frontend--redisplay w))))
        (nelisp-gui-frontend--paint-visible-child-frames)
        ;; Also consume external title inputs when redisplay short-circuits.
        (nelisp-gui-frontend--redisplay-window-branch)
        (when nelisp-gui-frontend--latency-check
          (let ((cursor (and m (emacs-redisplay-glyph-matrix-cursor m))))
            (when cursor
              (princ (format "GUI-MATRIX-TEXT|row=%d|text=%S|\n" (car cursor)
                             (emacs-redisplay-glyph-row-text
                              (aref (emacs-redisplay-glyph-matrix-rows m) (car cursor))))))))
        (when nelisp-gui-frontend--metrics-fixture
          (nelisp-gui-pango--ensure-cells nelisp-gui-frontend--renderer)
          (nelisp-gui-metrics-snapshot))
        (when first-display-paint
          (setq nelisp-gui-frontend--startup-paint-complete t)
          (nelisp-gui-frontend--startup-trace 'P)
          (let* ((frame (emacs-frame-selected-frame))
                 (chrome (or (> (emacs-frame-menu-bar-lines frame) 0)
                             (> (emacs-frame-tool-bar-pixel-height frame) 0))))
            (nelisp-gui-frontend--startup-trace (if chrome 'C 'N))))
        (princ (format "GUI-PAINT|window=%d|point=%d|cursor=%S|families=%S|cairo=0|start=%d|popup=%S|\n"
                       (aref nelisp-gui-frontend--xcb 1) (nelisp-gui-frontend--point)
                       (and m (emacs-redisplay-glyph-matrix-cursor m)) families
                       (emacs-window-window-start w) (and nelisp-gui-menu--popup t)))
        ;; A live session shows `message' text in the echo area, not on
        ;; stderr (as GNU's GUI does).  Report each painted change.
        (let ((echo (and (boundp 'emacs-special-buffers-echo-message)
                         emacs-special-buffers-echo-message)))
          (unless (equal echo nelisp-gui-frontend--logged-echo)
            (setq nelisp-gui-frontend--logged-echo echo)
            (princ (format "GUI-ECHO|text=%S|\n" (or echo ""))))))
      (setq nelisp-gui-frontend--paint-needed nil
            nelisp-gui-frontend--paint-deadline nil)
      (when (and first-display-paint
                 (fboundp 'emacs-redisplay--ml-complete-deferred-line-counts)
                 (emacs-redisplay--ml-complete-deferred-line-counts))
        ;; This exact count runs after Cairo/XCB flushed the first frame. The
        ;; normal startup repaint below picks up the corrected mode-line text.
        (setq nelisp-gui-frontend--paint-needed t
              nelisp-gui-pango-force-paint t)))
    (when start
      (when collections (setq nelisp-gui-frontend--timing-collections
                              (+ nelisp-gui-frontend--timing-collections
                                 (- (nelisp-gui-frontend--gc-counter) collections))))
      (princ (format "GUI-BATCH-TIME|keys=%d|decode=%.6f|command=%.6f|redisplay=%.6f|paint=%.6f|gc=%S|collections=%S|\n"
                     nelisp-gui-frontend--timing-keys nelisp-gui-frontend--timing-decode
                     nelisp-gui-frontend--timing-command
                     (- nelisp-gui-frontend--timing-redisplay redisplay-before)
                     (- (- (float-time) start) (- nelisp-gui-frontend--timing-redisplay redisplay-before))
                     (if (and (boundp 'gc-elapsed) nelisp-gui-frontend--timing-gc-start)
                         (- gc-elapsed nelisp-gui-frontend--timing-gc-start)
                       (if (and collections (= nelisp-gui-frontend--timing-collections 0)) 0.0 'unavailable))
                     (and collections nelisp-gui-frontend--timing-collections)))
      (setq nelisp-gui-frontend--timing-keys 0 nelisp-gui-frontend--timing-collections 0
            nelisp-gui-frontend--timing-decode 0.0
            nelisp-gui-frontend--timing-command 0.0
            nelisp-gui-frontend--timing-gc-start (and (boundp 'gc-elapsed) gc-elapsed))))
  (when nelisp-gui-frontend--state-log
    (princ (concat "GUI-DAILY-STATE|" (json-encode (gui-daily-state-snapshot)) "\n")))
  (when nelisp-gui-frontend--profile (nelisp-gui-frontend--profile-report))
  (nelisp-gui-frontend--write-redisplay-stage-trace)
  (when (or nelisp-gui-frontend--timing nelisp-gui-frontend--latency-check)
    (princ (format "GUI-FRAME-DONE|point=%d|\n" (nelisp-gui-frontend--point)))))

(defun nelisp-gui-frontend--paint-reentrant-guard (original &rest arguments)
  "Suppress a nested frame paint while ORIGINAL is already painting."
  (unless nelisp-gui-frontend--painting
    (let ((nelisp-gui-frontend--painting t))
      (apply original arguments))))

(advice-add 'nelisp-gui-frontend--paint :around
            #'nelisp-gui-frontend--paint-reentrant-guard)

(defvar nelisp-gui-frontend--self-insert-event nil)
(defun nelisp-gui-frontend--set-prefix (prefix)
  (setq nelisp-gui-frontend--prefix prefix))
(defun nelisp-gui-frontend--set-command-event (value)
  (set 'last-command-event value) (set 'last-input-event value)
  ;; keyboard.c: a key (not a menu or focus event) is also the last non-menu
  ;; event; `read-file-name' and `y-or-n-p' pick a dialog only after a mouse
  ;; or menu invocation.
  (if (and (boundp 'nelisp-gui-menu--menu-invocation) nelisp-gui-menu--menu-invocation)
      ;; The item symbol of a mouse-selected menu/tool-bar entry is a menu
      ;; event: keep the recorded mouse invocation, and end the menu state.
      (setq nelisp-gui-menu--menu-invocation nil
            emacs-command-loop--in-menu-sequence nil)
    (emacs-command-loop-note-command-event value)))
(defun nelisp-gui-frontend--self-insert-edit ()
  (if (nelisp-gui-frontend--pure-buffer-p)
      (emacs-edit-self-insert-direct nelisp-gui-frontend--self-insert-event)
    (emacs-command-loop-command-execute 'self-insert-command)))
(defun nelisp-gui-frontend--self-insert-point (_edit)
  (nelisp-gui-frontend--point))
(defun nelisp-gui-frontend--run-self-insert (event _plan)
  (let ((nelisp-gui-frontend--self-insert-event event))
    (emacs-command-loop-key-dispatch-run-self-insert
     event #'nelisp-gui-frontend--self-insert-edit #'nelisp-gui-frontend--self-insert-point)))
(defun nelisp-gui-frontend--direct-command-p (command)
  (and (nelisp-gui-frontend--pure-buffer-p)
       (assq command nelisp-gui-frontend--motion-adapters)))
(defun nelisp-gui-frontend--run-direct-command (command _plan)
  (emacs-command-loop-key-dispatch-direct-funcall
   (cdr (assq command nelisp-gui-frontend--motion-adapters))))
(defun nelisp-gui-frontend--command-error (command condition)
  "Show CONDITION in the echo area as GNU does; keep the diagnostic line."
  (princ (format "GUI-COMMAND-ERROR|command=%S|error=%S\n" command condition))
  (when (fboundp 'message)
    (message "%s" (if (fboundp 'error-message-string)
                      (error-message-string condition)
                    (format "%S" condition)))))
(defconst nelisp-gui-frontend--dispatch-adapters
  '(:set-prefix nelisp-gui-frontend--set-prefix
    :set-last-command-event nelisp-gui-frontend--set-command-event
    :run-self-insert nelisp-gui-frontend--run-self-insert
    :direct-command-p nelisp-gui-frontend--direct-command-p
    :run-direct-command nelisp-gui-frontend--run-direct-command
    :command-execute emacs-command-loop-command-execute
    :on-error nelisp-gui-frontend--command-error))
(defun nelisp-gui-frontend--dispatch-pure ()
  "Run the existing shared GUI dispatcher with shared pure-buffer adapters.
The native reader's unprefixed editing commands target its separate scratch
  buffer. This is the same public dispatch/edit adapter seam used by the TUI."
  (let* ((event (emacs-command-loop-read-event))
         ;; The legacy plan callback only publishes integer command events.
         ;; Retain canonical symbol/positioned events for shared commands too.
         (_publish (set 'last-command-event event))
         (plan (emacs-command-loop-key-dispatch-plan
                :events (vector event) :prefix nelisp-gui-frontend--prefix
                :lookup-sequence #'emacs-keymap-menu-binding))
         (result
          (apply #'emacs-command-loop-key-dispatch-run-plan
           plan
           :source-event event nelisp-gui-frontend--dispatch-adapters)))
    ;; error/direct-error: the command loop already reported the error in
    ;; the echo area, as GNU's cmd_error does; the session continues.
    (unless (memq (plist-get result :status)
                  '(prefix self-insert command error direct-error))
      (error "Shared GUI dispatch failed: %S" result))
    (princ (format "GUI-COMMAND|command=%S|status=%S|point=%d|mark=%S|start=%d|focus=%S|text=%S\n"
                   (plist-get plan :binding) (plist-get result :status)
                   (nelisp-gui-frontend--point) (emacs-mouse-mark) (emacs-window-window-start) (and (emacs-frame-frame-focus) t)
                   (if nelisp-gui-frontend--trace-text (nelisp-gui-frontend--text) "")))))

(defun nelisp-gui-frontend--dispatch ()
  "Use the ordinary shared loop for native buffer consumers such as ddskk."
  (if (nelisp-gui-frontend--pure-buffer-p)
      (nelisp-gui-frontend--dispatch-pure)
    (emacs-command-loop-step)
    ;; GNU's stock toggle mutates the native frame parameter through a
    ;; primitive path that bypasses the shared frame setter advice.
    (when (memq emacs-command-loop--last-command
                '(toggle-scroll-bar scroll-bar-mode))
      (nelisp-gui-frontend--sync-scrollbar-layout))
    (princ (format "GUI-COMMAND|command=%S|status=command|point=%d|mark=%S|start=%d|focus=%S|text=%S\n"
                   emacs-command-loop--last-command (point) (mark t) (emacs-window-window-start)
                   (and (emacs-frame-frame-focus) t) (if nelisp-gui-frontend--trace-text (buffer-string) "")))))

(defun nelisp-gui-frontend--initial-text-size ()
  "Return (COLUMNS . LINES) for the initial XCB text grid, as in GNU.
Menu and tool bars are physical chrome outside these logical frame lines."
  (let* ((lookup (lambda (key)
                   (cdr (or (assq key initial-frame-alist)
                            (assq key default-frame-alist)))))
         (width (funcall lookup 'width))
         (height (funcall lookup 'height)))
    (cons (if (and (integerp width) (> width 0)) width 80)
          (if (and (integerp height) (> height 0)) height 36))))

(defvar nelisp-gui-frontend--state nil
  "Plist recorded by `nelisp-gui-frontend-open' while the XCB frame is open.
It holds the providers to restore when `nelisp-gui-frontend-run' returns,
and :failure when opening signaled.")

(defun nelisp-gui-frontend--mode-line-row-at (y)
  "Return the window whose mode line covers pixel Y, or nil."
  (let ((frame (emacs-frame-selected-frame)) found)
    (dolist (w (emacs-window-window-list))
      (unless found
        (let* ((edges (emacs-window-window-edges w))
               (top (emacs-frame-pixels-body-y (1- (nth 3 edges)) frame)))
          (when (and (>= y top) (< y (+ top nelisp-gui-pango-line-height)))
            (setq found w)))))
    found))

(defun nelisp-gui-frontend--mode-line-help (window x)
  "Return (KEY . TEXT) for the `help-echo' of WINDOW's mode-line element at
pixel X, or (nil . nil).  A function help-echo is called with WINDOW, the
element string and the position, as GNU's tooltip code does."
  (condition-case nil
      (let* ((frame (emacs-frame-selected-frame))
             (left (car (nelisp-gui-pango--window-band
                         (nelisp-gui-pango--window-geometry window frame))))
             (col (/ (- x left) nelisp-gui-pango-cell-width))
             (buffer (emacs-window-window-buffer window))
             (width (window-total-width window))
             (spans (emacs-redisplay--ml-spans
                     (emacs-redisplay--mode-line-format buffer window) buffer 'mode-line width 0))
             (pos 0) (index 0) found)
        (dolist (span spans)
          (let* ((text (car span)) (w (string-width text)))
            (when (and (not found) (>= col pos) (< col (+ pos w)))
              (let* ((i (min (1- (length text)) (max 0 (- col pos))))
                     (help (get-text-property i 'help-echo text)))
                (setq found
                      (cons (list window index)
                            (cond ((stringp help) help)
                                  ((functionp help)
                                   (condition-case nil (funcall help window text i)
                                     (error nil)))
                                  ((and help (symbolp help) (boundp help)
                                        (stringp (symbol-value help)))
                                   (symbol-value help)))))))
            (setq pos (+ pos w) index (1+ index))))
        (or found (cons nil nil)))
    (error (cons nil nil))))

(defun nelisp-gui-frontend--track-hover (raw)
  "Record pointer position RAW for mouse-face highlighting; repaint when the
pointer moves over, along or off a mode line."
  (when (memq (nth 0 raw) '(4 5 6))
    (let* ((old nelisp-gui-pango--hover)
           (x (nth 2 raw)) (y (nth 3 raw))
           (cell (/ x nelisp-gui-pango-cell-width))
           (was (and old (nelisp-gui-frontend--mode-line-row-at (cdr old))))
           (now (nelisp-gui-frontend--mode-line-row-at y)))
      (setq nelisp-gui-pango--hover (cons x y))
      ;; tooltip-mode: help-echo of the mode-line element under the pointer;
      ;; a press, or leaving the mode line, hides it.
      (when (fboundp 'nelisp-gui-tooltip-request)
        (if (and now (= (nth 0 raw) 6))
            (let ((help (nelisp-gui-frontend--mode-line-help now x)))
              (nelisp-gui-tooltip-request (car help) (cdr help) x y))
          (when (or was (memq (nth 0 raw) '(4 5)))
            (nelisp-gui-tooltip-hide))))
      (when (or now was)
        (unless (and old (eq was now)
                     (= cell (/ (car old) nelisp-gui-pango-cell-width)))
          (setq nelisp-gui-frontend--paint-needed t
                nelisp-gui-pango-force-paint t))))))

(defvar nelisp-gui-frontend--in-loop nil
  "Non-nil once `nelisp-gui-frontend-run' has entered its event loop.")
(defvar nelisp-gui-frontend--startup-paint-time 0.0
  "Time of the last paint done for a redisplay request before the loop.")
(defvar nelisp-gui-frontend--redisplay-warmup-timer nil
  "Idle timer scheduled after the first successful startup paint.")
(defvar nelisp-gui-frontend--redisplay-warmup-done nil
  "Whether startup redisplay functions were re-registered during idle time.")

(defun nelisp-gui-frontend--idle-redisplay-warmup ()
  "Register loaded redisplay paths after startup paint when input is idle."
  (setq nelisp-gui-frontend--redisplay-warmup-timer nil)
  (when (and nelisp-gui-frontend--state
             (not nelisp-gui-frontend--redisplay-warmup-done)
             (fboundp 'emacs-redisplay--precompile-hot-path-functions))
    (if (and (fboundp 'input-pending-p)
             (condition-case nil (input-pending-p) (error nil)))
        (setq nelisp-gui-frontend--redisplay-warmup-timer
              (run-with-idle-timer 5.0 nil
                                   #'nelisp-gui-frontend--idle-redisplay-warmup))
      (condition-case nil
          (emacs-redisplay--precompile-hot-path-functions)
        (error nil))
      (setq nelisp-gui-frontend--redisplay-warmup-done t))))

(defun nelisp-gui-frontend--schedule-redisplay-warmup ()
  "Queue redisplay path registration after the GUI has painted once."
  (unless (or nelisp-gui-frontend--redisplay-warmup-done
              nelisp-gui-frontend--redisplay-warmup-timer)
    ;; The first frame is already flushed.  Wait for a quiet idle interval;
    ;; the callback checks pending input again before registering any paths.
    (setq nelisp-gui-frontend--redisplay-warmup-timer
          (run-with-idle-timer 5.0 nil
                               #'nelisp-gui-frontend--idle-redisplay-warmup))))

(defun nelisp-gui-frontend--startup-redisplay (&rest _)
  "Paint for `redisplay'/`message' while startup (user init) runs.
GNU redisplays its frame on these requests from the moment
`frame-initialize' created it; before the event loop starts nothing else
paints here.  Echo-area messages repaint at most every 0.2 s."
  (when (and nelisp-gui-frontend--state
             (not nelisp-gui-frontend--in-loop)
             ;; xdisp.c: no redisplay while `inhibit-redisplay' is set.
             (not (bound-and-true-p inhibit-redisplay))
             (not (plist-get nelisp-gui-frontend--state :failure))
             nelisp-gui-frontend--renderer)
    (nelisp-gui-frontend--startup-trace 'SR)
    (let ((now (float-time)))
      ;; Echo-area messages repaint at most once a second, without forcing a
      ;; full repaint (GNU redraws only the echo area for `message').
      (when (> (- now nelisp-gui-frontend--startup-paint-time) 1.0)
        (setq nelisp-gui-frontend--startup-paint-time now)
        (condition-case nil
            (progn
              (nelisp-gui-frontend--paint)
              (nelisp-gui-frontend--schedule-redisplay-warmup))
          (error nil))))))

(defun nelisp-gui-frontend--startup-redisplay-now (&rest _)
  "Paint an explicit `redisplay' synchronously unless already painting."
  (unless (or nelisp-gui-frontend--painting
              (bound-and-true-p inhibit-redisplay)
              (plist-get nelisp-gui-frontend--state :failure))
    (when (and nelisp-gui-frontend--redisplay-trace-enabled
               (not (eq pre-redisplay-function
                        #'nelisp-gui-frontend--trace-pre-redisplay-function)))
      (setq nelisp-gui-frontend--redisplay-trace-pre-function
            pre-redisplay-function
            pre-redisplay-function
            #'nelisp-gui-frontend--trace-pre-redisplay-function))
    (nelisp-gui-frontend--startup-trace 'RN)
    (if nelisp-gui-frontend--in-loop
        ;; redisplay_internal is also called from timers and process filters.
        ;; The Pango painter consumes row damage, so an unchanged follow-up
        ;; loop paint does not repaint unchanged rows.
        (nelisp-gui-frontend--paint)
      ;; If startup work passed the default toolbar deadline before requesting
      ;; redisplay, fold its geometry change into the upcoming initial paint.
      (nelisp-gui-frontend--realize-initial-toolbar-if-due
       (emacs-frame-selected-frame))
      ;; Startup redisplays consume matrix damage without forcing a full frame.
      (let ((nelisp-gui-frontend--startup-paint-time 0.0))
        (nelisp-gui-frontend--startup-redisplay)))))

(defun nelisp-gui-frontend--trace-pre-redisplay-function (&rest arguments)
  "Call the saved pre-redisplay function and time it in trace mode."
  (let ((started (float-time)))
    (unwind-protect
        (when (functionp nelisp-gui-frontend--redisplay-trace-pre-function)
          (apply nelisp-gui-frontend--redisplay-trace-pre-function arguments))
      (setq nelisp-gui-frontend--redisplay-trace-pre-ms
            (+ nelisp-gui-frontend--redisplay-trace-pre-ms
               (* 1000.0 (- (float-time) started)))))))

(defun nelisp-gui-frontend--write-redisplay-stage-trace ()
  "Append timing around Pango paint when redisplay tracing is enabled."
  (when nelisp-gui-frontend--redisplay-trace-enabled
    (let* ((now (float-time))
           (path (getenv-internal "NELISP_REDISPLAY_TRACE"))
           (before nelisp-gui-frontend--redisplay-trace-before-pango-ms)
           (after (if nelisp-gui-frontend--redisplay-trace-pango-end
                      (* 1000.0 (- now nelisp-gui-frontend--redisplay-trace-pango-end))
                    0.0))
           (total (if nelisp-gui-frontend--redisplay-trace-paint-start
                      (* 1000.0 (- now nelisp-gui-frontend--redisplay-trace-paint-start))
                    0.0))
           (pre-function nelisp-gui-frontend--redisplay-trace-pre-ms))
      (setq nelisp-gui-frontend--redisplay-trace-pre-ms 0.0)
      (when path
        (condition-case nil
            (write-region
             (format "redisplay-stage pre_redisplay_function_ms=%.3f frontend_before_pango_ms=%.3f frontend_after_pango_ms=%.3f frontend_total_ms=%.3f title_ms=%.3f point_sync_ms=%.3f frontend_other_before_pango_ms=%.3f\n"
                     pre-function before after total
                     nelisp-gui-frontend--redisplay-trace-title-ms
                     nelisp-gui-frontend--redisplay-trace-point-sync-ms
                     (max 0.0 (- before
                                nelisp-gui-frontend--redisplay-trace-point-sync-ms)))
             nil path t 'silent)
          (error nil))))))

(defun nelisp-gui-frontend--prepare-redisplay ()
  "Load the full redisplay engine, then compile its startup hot paths."
  (nelisp-gui-frontend--ensure-full-redisplay)
  (when (fboundp 'emacs-redisplay--precompile-hot-path-functions)
    (emacs-redisplay--precompile-hot-path-functions)))

(defun nelisp-gui-frontend-open ()
  "Create the XCB frame and install the GUI providers.
This is NeLisp's counterpart of GNU `frame-initialize': startup calls it
after early-init and before the user init file, so init code runs with the
window-system frame it will be displayed in (prompts, fonts, frame size).
`nelisp-gui-frontend-run' calls it when startup did not.  Idempotent.
Return non-nil when the frame is open."
  (unless nelisp-gui-frontend--state
    (setq nelisp-gui-frontend--startup-paint-complete nil
          nelisp-gui-frontend--startup-face-pass-complete nil)
    (nelisp-gui-frontend--prepare-redisplay)
    (let* ((frame (emacs-frame-selected-frame))
           (cols (emacs-frame-width frame)) (lines (emacs-frame-height frame))
           (old-help-backend-bound (boundp 'emacs-help-gui-backend))
           (help-reader-installed nil))
      (setq nelisp-gui-frontend--state
            (list :old-poll emacs-command-loop-input-poll-function
                  :old-pending emacs-command-loop-input-pending-function
                  :old-fd emacs-command-loop-input-file-descriptor
                  :old-mini-paint emacs-minibuffer-redisplay-function
                  :old-mini-key emacs-minibuffer--key-fn
                  :old-help-backend-bound old-help-backend-bound
                  :old-help-backend (and old-help-backend-bound
                                         emacs-help-gui-backend)
                  :help-reader-installed nil
                  :failure nil))
      (condition-case err
          (progn
            (setq nelisp-gui-frontend--timing (equal (getenv "NELISP_GUI_TIMING") "1")
                  nelisp-gui-frontend--profile (equal (getenv "NELISP_GUI_PROFILE") "1")
                  nelisp-gui-xcb-trace-events (equal (getenv "NELISP_GUI_XEVENTS") "1")
                  nelisp-gui-frontend--timing-gc-start (and (boundp 'gc-elapsed) gc-elapsed)
                  nelisp-gui-frontend--latency-check (equal (getenv "NELISP_GUI_LATENCY_CHECK") "1")
                  nelisp-gui-frontend--redisplay-trace-enabled
                  (and (getenv-internal "NELISP_REDISPLAY_TRACE") t)
                  nelisp-gui-frontend--trace-text
                  (or (getenv "NELISP_GUI_FIXTURE") (equal (getenv "NELISP_GUI_TRACE_TEXT") "1")))
            (setq nelisp-gui-frontend--soak-interval
                  (and (getenv "NELISP_GUI_SOAK_GC")
                       (string-to-number (getenv "NELISP_GUI_SOAK_GC")))
                  nelisp-gui-frontend--soak-keys 0
                  nelisp-gui-frontend--soak-next nelisp-gui-frontend--soak-interval)
            (when (and nelisp-gui-frontend--soak-interval
                       (<= nelisp-gui-frontend--soak-interval 0))
              (error "GUI soak collection interval must be positive"))
            (let ((dpi (getenv "NELISP_GUI_DPI")))
              (nelisp-gui-pango-configure
               (and dpi (string-to-number dpi)))
              (nelisp-gui-pango-install-font-queries)
              (nelisp-gui-scrollbar--configure-fringes
               frame (and dpi nelisp-gui-pango-dpi)))
            (when nelisp-gui-frontend--profile (nelisp-gui-frontend--profile-install))
            (setq nelisp-gui-pango-force-paint t)
            ;; GNU `gui_figure_window_size': a window-system frame without
            ;; a requested size has 80 columns and 36 text lines, menu and
            ;; tool bars excluded.  Top chrome is added only to the physical
            ;; X window after the shared logical frame is initialized.
            (let ((size (nelisp-gui-frontend--initial-text-size))
                  (position (nelisp-gui-frontend--initial-frame-position)))
              (setf (emacs-frame-width frame) (car size)
                    (emacs-frame-height frame) (cdr size)
                    (emacs-frame-left frame) (car position)
                    (emacs-frame-top frame) (cdr position))
              (setq cols (car size) lines (cdr size)))
            (setq nelisp-gui-frontend--xcb
                  (nelisp-gui-xcb-open (or (bound-and-true-p invocation-name) "emacs") (* cols nelisp-gui-pango-cell-width)
                                       (* lines nelisp-gui-pango-line-height)))
            (nelisp-gui-xcb-set-position
             nelisp-gui-frontend--xcb (emacs-frame-left frame) (emacs-frame-top frame))
            (nelisp-gui-frontend--install-scroll-bar-default)
            (nelisp-gui-scrollbar-open frame nelisp-gui-pango-fringe)
            ;; GNU startup may have restored its native public query cells
            ;; after the standalone frame bridge loaded.  Reinstall the
            ;; shared-record dispatch now, before publishing XCB display
            ;; properties used by GNU face-spec selection.
            (when (fboundp 'emacs-frame-builtins-install-public-frame-queries)
              (emacs-frame-builtins-install-public-frame-queries))
            ;; Public frame setters may have been restored with the native
            ;; query functions; attach font-change hooks to those final cells.
            (nelisp-gui-pango-install-font-queries)
            ;; Use GNU's normal minibuffer reader for Help prompts while
            ;; preserving any unrelated GUI Help backend operations.
            (when (and old-help-backend-bound
                       (fboundp 'emacs-help-gui-register-backend)
                       (fboundp 'read-from-minibuffer)
                       (not (plist-get emacs-help-gui-backend
                                       :read-symbol-name)))
              (apply #'emacs-help-gui-register-backend
                     (plist-put (copy-sequence emacs-help-gui-backend)
                                :read-symbol-name
                                #'read-from-minibuffer))
              (setq help-reader-installed t))
            (setf (emacs-frame-backend frame) 'xcb)
            ;; GNU's public frame object for this session is the native
            ;; selected frame; tie it to the shared record explicitly.
            (let ((native (selected-frame)))
              (unless (emacs-frame-p native)
                (emacs-frame-register-native-twin frame native)))
            ;; GNU face specs select on these display characteristics.
            ;; Publish them as soon as the X connection reveals its depth,
            ;; before face resolution or the first redisplay matrix build.
            (let* ((depth (ptr-read-u8 (aref nelisp-gui-frontend--xcb 3) 38))
                   (background (or (emacs-frame-frame-parameter
                                    frame 'background-color)
                                   nelisp-gui-pango-background))
                   (background-rgb
                    (or (and (listp background) background)
                        (and (stringp background)
                             (condition-case nil
                                 (nelisp-gui-pango-color-values background)
                               (error nil)))))
                   (rgb-scale (if (and background-rgb
                                       (cl-some (lambda (v) (> v 255))
                                                background-rgb))
                                  256 1))
                   (background-mode
                    (or (emacs-frame-frame-parameter frame 'background-mode)
                        (if (and background-rgb
                                 (> (+ (* 299 (/ (nth 0 background-rgb) rgb-scale))
                                       (* 587 (/ (nth 1 background-rgb) rgb-scale))
                                       (* 114 (/ (nth 2 background-rgb) rgb-scale)))
                                    (* 1000 128)))
                            'light 'dark))))
              (emacs-frame-set-frame-parameter frame 'display-depth depth)
              (emacs-frame-set-frame-parameter frame 'display-color-cells
                                               (ash 1 depth))
              (emacs-frame-set-frame-parameter frame 'display-type
                                               (or (emacs-frame-frame-parameter
                                                    frame 'display-type)
                                                   'color))
              (emacs-frame-set-frame-parameter frame 'background-mode
                                               background-mode))
            ;; Match GNU PGTK startup: install the upstream default fontset
            ;; only after this XCB frame and its display capabilities exist.
            (require 'fontset)
            (when (fboundp 'create-default-fontset)
              (create-default-fontset))
            (nelisp-gui-selection-open nelisp-gui-frontend--xcb)
            (when (getenv "NELISP_GUI_SELECTION_FIXTURE") (nelisp-gui-selections-fixture))
            (setq nelisp-gui-frontend--renderer (nelisp-gui-pango-open nelisp-gui-frontend--xcb cols lines)
                  nelisp-gui-frontend--redisplay (emacs-redisplay-init)
                  emacs-command-loop-input-poll-function #'nelisp-gui-frontend--input
                  emacs-command-loop-input-pending-function #'nelisp-gui-frontend--pending
                  emacs-command-loop-input-file-descriptor
                  (nelisp-gui-xcb-file-descriptor nelisp-gui-frontend--xcb)
                  nelisp-gui-frontend--paint-needed t
                  emacs-minibuffer-redisplay-function #'nelisp-gui-frontend--paint
                  emacs-minibuffer--key-fn
                  (lambda (prompt)
                    (nelisp-gui-frontend--paint)
                    (emacs-command-loop-read-event prompt t)))
            ;; Keep NeLisp's owned editing and C-x bindings first, with
            ;; GNU's global map as the fallback for the rest of the GUI.
            ;; The single-character cache contains only the owned map's
            ;; direct slots, so invalidate it after changing inheritance.
            (let ((parent (emacs-keymap-current-global-map)))
              (when (and (emacs-keymap-keymapp nemacs-main--global-keymap)
                         (emacs-keymap-keymapp parent)
                         (not (eq parent nemacs-main--global-keymap)))
                (when (fboundp 'nemacs-main--defer-to-gnu-bindings)
                  (nemacs-main--defer-to-gnu-bindings
                   nemacs-main--global-keymap parent)
                  ;; GNU's commands read through minibuffer.el completion.
                  (setq emacs-minibuffer-use-gnu-completion t))
                (emacs-keymap-set-keymap-parent nemacs-main--global-keymap parent)))
            (setq nemacs-main--single-key-cache nil
                  nemacs-main--single-key-cache-map nil)
            (when (and (boundp 'global-map)
                       (eq global-map (emacs-keymap-keymap-parent
                                       nemacs-main--global-keymap)))
              ;; As in GNU, `global-map' names the current global map.
              (setq global-map nemacs-main--global-keymap))
            (emacs-keymap-use-global-map nemacs-main--global-keymap)
            (emacs-frame-pixels-install frame nelisp-gui-pango-cell-width nelisp-gui-pango-line-height
                                        #'nelisp-gui-pango-provider)
            ;; The host primitive mutates a separate frame cell. Route the
            ;; public bulk setter through the shared record so native GNU
            ;; commands and direct Lisp parameter writes share one state.
            (when (and (fboundp 'emacs-frame-builtins--modify-frame-parameters)
                       (not (eq (and (fboundp 'modify-frame-parameters)
                                     (symbol-function 'modify-frame-parameters))
                                #'nelisp-gui-frontend--modify-frame-parameters)))
              (setq nelisp-gui-frontend--native-modify-frame-parameters
                    (symbol-function 'modify-frame-parameters))
              (defalias 'modify-frame-parameters
                #'nelisp-gui-frontend--modify-frame-parameters))
            (when (and (fboundp 'emacs-frame-builtins--set-frame-size)
                       (not (eq (and (fboundp 'set-frame-size)
                                     (symbol-function 'set-frame-size))
                                #'nelisp-gui-frontend--set-frame-size)))
              (setq nelisp-gui-frontend--native-set-frame-size
                    (and (fboundp 'set-frame-size)
                         (symbol-function 'set-frame-size)))
              (defalias 'set-frame-size #'nelisp-gui-frontend--set-frame-size))
            (when (and (fboundp 'emacs-frame-builtins--set-frame-position)
                       (not (eq (and (fboundp 'set-frame-position)
                                     (symbol-function 'set-frame-position))
                                #'nelisp-gui-frontend--set-frame-position)))
              (setq nelisp-gui-frontend--native-set-frame-position
                    (and (fboundp 'set-frame-position)
                         (symbol-function 'set-frame-position)))
              (defalias 'set-frame-position
                #'nelisp-gui-frontend--set-frame-position))
            (when (not (eq (and (fboundp 'make-frame-visible)
                                (symbol-function 'make-frame-visible))
                           #'nelisp-gui-frontend--make-frame-visible))
              (setq nelisp-gui-frontend--native-make-frame-visible
                    (and (fboundp 'make-frame-visible)
                         (symbol-function 'make-frame-visible)))
              (defalias 'make-frame-visible
                #'nelisp-gui-frontend--make-frame-visible))
            (when (not (eq (and (fboundp 'make-frame-invisible)
                                (symbol-function 'make-frame-invisible))
                           #'nelisp-gui-frontend--make-frame-invisible))
              (setq nelisp-gui-frontend--native-make-frame-invisible
                    (and (fboundp 'make-frame-invisible)
                         (symbol-function 'make-frame-invisible)))
              (defalias 'make-frame-invisible
                #'nelisp-gui-frontend--make-frame-invisible))
            (when (not (eq (and (fboundp 'delete-frame)
                                (symbol-function 'delete-frame))
                           #'nelisp-gui-frontend--delete-frame))
              (setq nelisp-gui-frontend--native-delete-frame
                    (and (fboundp 'delete-frame)
                         (symbol-function 'delete-frame)))
              (defalias 'delete-frame #'nelisp-gui-frontend--delete-frame))
            (when (not (eq (and (fboundp 'frame-list)
                                (symbol-function 'frame-list))
                           #'nelisp-gui-frontend--frame-list))
              (setq nelisp-gui-frontend--native-frame-list
                    (and (fboundp 'frame-list)
                         (symbol-function 'frame-list)))
              (defalias 'frame-list #'nelisp-gui-frontend--frame-list))
            (when (not (eq (and (fboundp 'frame-parent)
                                (symbol-function 'frame-parent))
                           #'nelisp-gui-frontend--frame-parent))
              (setq nelisp-gui-frontend--native-frame-parent
                    (and (fboundp 'frame-parent)
                         (symbol-function 'frame-parent)))
              (defalias 'frame-parent #'nelisp-gui-frontend--frame-parent))
            (when (not (eq (and (fboundp 'frame-position)
                                (symbol-function 'frame-position))
                           #'nelisp-gui-frontend--frame-position))
              (setq nelisp-gui-frontend--native-frame-position
                    (and (fboundp 'frame-position)
                         (symbol-function 'frame-position)))
              (defalias 'frame-position #'nelisp-gui-frontend--frame-position))
            (when (not (eq (and (fboundp 'set-frame-width)
                                (symbol-function 'set-frame-width))
                           #'nelisp-gui-frontend--set-frame-width))
              (setq nelisp-gui-frontend--native-set-frame-width
                    (and (fboundp 'set-frame-width)
                         (symbol-function 'set-frame-width)))
              (defalias 'set-frame-width #'nelisp-gui-frontend--set-frame-width))
            (when (not (eq (and (fboundp 'set-frame-height)
                                (symbol-function 'set-frame-height))
                           #'nelisp-gui-frontend--set-frame-height))
              (setq nelisp-gui-frontend--native-set-frame-height
                    (and (fboundp 'set-frame-height)
                         (symbol-function 'set-frame-height)))
              (defalias 'set-frame-height #'nelisp-gui-frontend--set-frame-height))
            ;; The logical cell grid omits GTK's measured outer insets.
            (nelisp-gui-xcb-resize-width
             nelisp-gui-frontend--xcb (emacs-frame-frame-pixel-width frame))
            (advice-add 'emacs-frame-set-frame-parameter :after
                        #'nelisp-gui-frontend--frame-parameter-changed)
            (advice-add 'emacs-frame-modify-frame-parameters :after
                        #'nelisp-gui-frontend--frame-parameters-changed)
            (advice-add 'emacs-frame-set-frame-position :after
                        #'nelisp-gui-frontend--child-frame-positioned)
            (advice-add 'emacs-window-set-window-buffer :after
                        #'nelisp-gui-frontend--child-buffer-changed)
            (advice-add 'emacs-window-set-window-parameter :after
                        #'nelisp-gui-frontend--child-buffer-changed)
            (advice-add 'modify-frame-parameters :after
                        #'nelisp-gui-frontend--frame-parameters-changed)
            ;; GNU's setters reach `emacs-frame-builtins--modify-frame-parameters',
            ;; which reports explicit names.
            (add-hook 'emacs-frame-builtins-explicit-name-functions
                      #'nelisp-gui-frontend--note-explicit-name)
            (advice-add 'scroll-bar-mode :after
                        #'nelisp-gui-frontend--scroll-bar-command-changed)
            (advice-add 'toggle-scroll-bar :after
                        #'nelisp-gui-frontend--scroll-bar-command-changed)
            (advice-add 'menu-bar-mode :after
                        #'nelisp-gui-frontend--menu-bar-mode-changed)
            (advice-add 'tool-bar-mode :after
                        #'nelisp-gui-frontend--tool-bar-mode-changed)
            (advice-add 'tool-bar--flush-cache :after
                        #'nelisp-gui-frontend--tool-bar-cache-flushed)
            ;; GNU's public menu-bar-mode owns the menu keymaps and frame
            ;; parameter.  Mirror that parameter into the shared frame
            ;; geometry before the first paint, then follow later toggles.
            (unless (assq 'menu-bar-lines (emacs-frame-frame-parameters frame))
              (let* ((initial (assq 'menu-bar-lines initial-frame-alist))
                     (default (assq 'menu-bar-lines default-frame-alist))
                     (configured (or initial default))
                     (lines (if configured (cdr configured) 1)))
                (unless configured (setq menu-bar-mode t))
                (emacs-frame-set-frame-parameter frame 'menu-bar-lines lines)))
            (when (and (boundp 'tool-bar-map)
                       (= 1 (length (default-value 'tool-bar-map)))
                       (fboundp 'tool-bar-setup))
              (tool-bar-setup))
            (let* ((initial (assq 'tool-bar-lines initial-frame-alist))
                   (default (assq 'tool-bar-lines default-frame-alist))
                   (configured (or initial default))
                   (default-lines (if (and (boundp 'tool-bar-mode) tool-bar-mode)
                                      1 0)))
              ;; Keep GNU's public mode and line parameter, while leaving the
              ;; unconfigured -Q toolbar outside the initial X geometry until
              ;; an explicit size or toolbar change realizes it.
              (setq nelisp-gui-frontend--suppress-initial-tool-bar-mode
                    (and (null configured) (= default-lines 0)))
              (emacs-frame-set-frame-parameter
               frame 'tool-bar-lines (if configured (cdr configured) default-lines))
              (when (null configured)
                (run-at-time 1 nil
                             (lambda ()
                               (setq nelisp-gui-frontend--suppress-initial-tool-bar-mode
                                     nil)))))
            (let ((nelisp-gui-frontend--suppress-initial-toolbar-layout
                   (not (or (assq 'tool-bar-lines initial-frame-alist)
                            (assq 'tool-bar-lines default-frame-alist)
                            (assq 'width initial-frame-alist)
                            (assq 'height initial-frame-alist)
                            (assq 'width default-frame-alist)
                            (assq 'height default-frame-alist)))))
              (nelisp-gui-frontend--sync-menu-bar-layout))
            ;; GNU's -Q frame initially has no physical toolbar allocation,
            ;; then realizes the default toolbar once startup has settled.
            (when (and (null (assq 'tool-bar-lines initial-frame-alist))
                       (null (assq 'tool-bar-lines default-frame-alist))
                       (null (assq 'width initial-frame-alist))
                       (null (assq 'height initial-frame-alist))
                       (null (assq 'width default-frame-alist))
                       (null (assq 'height default-frame-alist)))
              (setq nelisp-gui-frontend--initial-toolbar-deadline
                    (+ (float-time) 0.2))
              (run-at-time 0.2 nil
                           #'nelisp-gui-frontend--realize-initial-toolbar-if-due
                           frame))
            ;; GNU's GTK build answers `x-file-dialog' with a GTK file chooser.
            (require 'nelisp-gui-dialog)
            (nelisp-gui-dialog-install)
            ;; Display geometry/monitor queries answer from this connection.
            (require 'nelisp-gui-display)
            (require 'nelisp-gui-tooltip)
            (nelisp-gui-display-install)
            ;; Until the loop runs, redisplay requests paint here (GNU
            ;; redisplays the frame during init on these requests).
            (advice-add 'redisplay :after #'nelisp-gui-frontend--startup-redisplay-now)
            ;; Not on `message': GNU redraws only the echo area for it, while a
            ;; full paint here re-renders (and fontifies) every window.
            (emacs-frame-pixels-install-builtins)
            (emacs-mouse-install-bindings nemacs-main--global-keymap)
            ;; keyboard.c binds focus events in `special-event-map': they
            ;; run without becoming a command, so they leave the echo area,
            ;; `last-command' and the command hooks alone.
            (let ((map (if (and (boundp 'special-event-map)
                                (keymapp special-event-map))
                           special-event-map
                         nemacs-main--global-keymap)))
              (emacs-keymap-define-key map [focus-in] 'emacs-frame-input-focus-in)
              (emacs-keymap-define-key map [focus-out] 'emacs-frame-input-focus-out))
            ;; Test-only lifecycle hook. Real C-x C-c still uses production quit.
            (when (getenv "NELISP_GUI_TEST_EXIT_GROUP")
              (emacs-keymap-define-key nemacs-main--global-keymap [f12]
                                       'nelisp-gui-frontend-request-close))
            (when (equal (getenv-internal "NELISP_GUI_FAULT") "bad-window")
              (nelisp-gui-xcb-bad-window nelisp-gui-frontend--xcb)))
        (error
         (setq nelisp-gui-frontend--state
               (plist-put nelisp-gui-frontend--state :failure err))
         (princ (format "GUI-ERROR|%S\n" err))))
      (setq nelisp-gui-frontend--state
            (plist-put nelisp-gui-frontend--state
                       :help-reader-installed help-reader-installed))))
  (not (plist-get nelisp-gui-frontend--state :failure)))

(defun nelisp-gui-frontend-run ()
  "Run XCB input/painting around the existing shared GUI command dispatcher.
Command lookup, execution, hooks, buffer editing and point stay in libraries.
Open the frame first unless startup already did (`nelisp-gui-frontend-open')."
  (let ((failure nil))
    (unwind-protect
        (condition-case err
            (progn
              (nelisp-gui-frontend-open)
              (setq failure (plist-get nelisp-gui-frontend--state :failure))
              (unless failure
                ;; E marks entry to the startup pump/paint loop.  D marks
                ;; when read-char-style dispatch becomes eligible below.
                (nelisp-gui-frontend--startup-trace 'E)
                (let ((collect (equal (getenv "NELISP_GUI_STARTUP_GC") "1")))
                  ;; Mapping and the toolbar resize queue Expose/Focus events.
                  ;; Drain only a short setup batch; queued keys remain
                  ;; undispatched until after the complete startup frame.
                  (let ((emacs-timer--defer-pending t))
                    ;; Resolve the default toolbar's deferred geometry before
                    ;; the first frame.  Its timer must not decide whether the
                    ;; initial paint contains the toolbar.
                    (nelisp-gui-frontend--realize-initial-toolbar
                     (emacs-frame-selected-frame))
                    (nelisp-gui-frontend--startup-trace 'B0)
                    (let ((nelisp-gui-frontend-maximum-pump-time 0.05))
                      (nelisp-gui-frontend--pump))
                    (nelisp-gui-frontend--startup-trace 'B1)
                    ;; GNU paints before read-char services due timers.  Keep
                    ;; them pending through the first paint and its face fixup.
                    (nelisp-gui-frontend--startup-trace 'LP)
                    (nelisp-gui-frontend--paint)
                    (unless nelisp-gui-frontend--startup-face-pass-complete
                      (setq nelisp-gui-frontend--startup-face-pass-complete t)
                      (when (and (fboundp 'nemacs-main--recalc-xcb-frame-face-specs)
                                 (fboundp 'selected-frame)
                                 (fboundp 'emacs-frame-selected-frame))
                        (nelisp-gui-frontend--startup-trace 'FS)
                        (nemacs-main--recalc-xcb-frame-face-specs
                         (selected-frame) (emacs-frame-selected-frame))
                        (nelisp-gui-frontend--startup-trace 'FE)
                        (setq nelisp-gui-frontend--paint-needed t
                              nelisp-gui-pango-force-paint t)))
                    (let ((buffer (emacs-window-window-buffer
                                   (emacs-window-selected-window))))
                      (princ (format "GUI-STARTUP|buffer=%S|major=%S|mode=%S|\n"
                                     (if (nelisp-ec-buffer-p buffer)
                                         (nelisp-ec-buffer-name buffer)
                                       (buffer-name buffer))
                                     major-mode mode-name)))
                    (when collect
                      ;; Exercise external pointer lifetimes after the frame
                      ;; is visible; this probe can collect for several seconds.
                      (let ((start (and nelisp-gui-frontend--timing (float-time))))
                        (garbage-collect)
                        (when start
                          (princ (format "GUI-GC-TIME|explicit=%.6f|\n"
                                         (- (float-time) start))))))
                    (nelisp-gui-frontend--paint))
                  ;; E is the point where read-char-style dispatch begins:
                  ;; the first complete frame is already flushed.
                  (setq nelisp-gui-frontend--in-loop t)
                  (advice-remove 'message #'nelisp-gui-frontend--startup-redisplay)
                  (nelisp-gui-frontend--startup-trace 'D)
                  (while (emacs-command-loop-pending-p)
                    (nelisp-gui-frontend--timing-dispatch))
                  (princ (format "GUI-READY|backend=xcb|shared-loop=%S|gc=%d\n"
                                 (if (nelisp-gui-frontend--pure-buffer-p)
                                     'emacs-command-loop-key-dispatch-run-plan
                                   'emacs-command-loop-step)
                                 (if collect 1 0))))
                (while (not (symbol-value 'nemacs-main--quit-flag))
                  (when (and nelisp-gui-frontend--paint-needed
                             (not nelisp-gui-frontend--paint-deadline))
                    (setq nelisp-gui-frontend--paint-deadline
                          (+ (float-time) nelisp-gui-frontend-maximum-frame-delay)))
                  (nelisp-gui-frontend--pump)
                  ;; Coalesce queued commands, but bound frame starvation at
                  ;; human typing pace. A burst keeps its normal command/hook
                  ;; order and continuous input still gets completed frames.
                  (while (and (emacs-command-loop-pending-p)
                              (or (not nelisp-gui-frontend--paint-deadline)
                                  (< (float-time) nelisp-gui-frontend--paint-deadline))
                              (not (symbol-value 'nemacs-main--quit-flag)))
                    (let ((start (float-time)))
                      (when (fboundp 'emacs-timer-reset-idle) (emacs-timer-reset-idle))
                      (nelisp-gui-frontend--timing-dispatch)
                      (unless (memq last-input-event '(focus-in focus-out))
                        (unless nelisp-gui-frontend--paint-needed
                          (setq nelisp-gui-frontend--paint-deadline
                                (+ start nelisp-gui-frontend-maximum-frame-delay)))
                        (setq nelisp-gui-frontend--paint-needed t))))
                  (nelisp-gui-frontend--pump)
                  (when (and nelisp-gui-frontend--paint-needed
                             (or (not (emacs-command-loop-pending-p))
                                 (and nelisp-gui-frontend--paint-deadline
                                      (>= (float-time) nelisp-gui-frontend--paint-deadline)))
                             (not (symbol-value 'nemacs-main--quit-flag)))
                    (nelisp-gui-frontend--paint))
                  (nelisp-gui-frontend--service)
                  (when (and nelisp-gui-frontend--soak-interval
                             (not (symbol-value 'nemacs-main--quit-flag)))
                    (nelisp-gui-frontend--soak-collect))
                  (unless (or (emacs-command-loop-pending-p)
                              (nelisp-gui-selection-input-pending-p)
                              nelisp-gui-frontend--transport-pending
                              nelisp-gui-frontend--paint-needed
                              (symbol-value 'nemacs-main--quit-flag))
                    (nelisp-gui-xcb-wait nelisp-gui-frontend--xcb
                                         (nelisp-gui-frontend--wait-ms))))))
          (error (setq failure err) (princ (format "GUI-ERROR|%S\n" err))))
      (let* ((state nelisp-gui-frontend--state)
             (old-poll (plist-get state :old-poll))
             (old-pending (plist-get state :old-pending))
             (old-fd (plist-get state :old-fd))
             (old-mini-paint (plist-get state :old-mini-paint))
             (old-mini-key (plist-get state :old-mini-key))
             (old-help-backend-bound (plist-get state :old-help-backend-bound))
             (old-help-backend (plist-get state :old-help-backend))
             (help-reader-installed (plist-get state :help-reader-installed)))
        (setq emacs-minibuffer-redisplay-function old-mini-paint
              emacs-minibuffer--key-fn old-mini-key
              emacs-command-loop-input-poll-function old-poll
              emacs-command-loop-input-pending-function old-pending
              emacs-command-loop-input-file-descriptor old-fd)
        (when (and help-reader-installed old-help-backend-bound
                   (boundp 'emacs-help-gui-backend))
          (setq emacs-help-gui-backend old-help-backend))
        (advice-remove 'emacs-frame-set-frame-parameter
                       #'nelisp-gui-frontend--frame-parameter-changed)
        (advice-remove 'emacs-frame-modify-frame-parameters
                       #'nelisp-gui-frontend--frame-parameters-changed)
        (advice-remove 'emacs-frame-set-frame-position
                       #'nelisp-gui-frontend--child-frame-positioned)
        (advice-remove 'emacs-window-set-window-buffer
                       #'nelisp-gui-frontend--child-buffer-changed)
        (advice-remove 'emacs-window-set-window-parameter
                       #'nelisp-gui-frontend--child-buffer-changed)
        (advice-remove 'modify-frame-parameters
                       #'nelisp-gui-frontend--frame-parameters-changed)
        (advice-remove 'scroll-bar-mode
                       #'nelisp-gui-frontend--scroll-bar-command-changed)
        (advice-remove 'toggle-scroll-bar
                       #'nelisp-gui-frontend--scroll-bar-command-changed)
        (advice-remove 'menu-bar-mode
                       #'nelisp-gui-frontend--menu-bar-mode-changed)
        (advice-remove 'tool-bar-mode
                       #'nelisp-gui-frontend--tool-bar-mode-changed)
        (advice-remove 'tool-bar--flush-cache
                       #'nelisp-gui-frontend--tool-bar-cache-flushed)
        (when (and nelisp-gui-frontend--native-modify-frame-parameters
                   (eq (symbol-function 'modify-frame-parameters)
                       #'nelisp-gui-frontend--modify-frame-parameters))
          (fset 'modify-frame-parameters
                nelisp-gui-frontend--native-modify-frame-parameters)
          (setq nelisp-gui-frontend--native-modify-frame-parameters nil))
        (when (and nelisp-gui-frontend--native-set-frame-size
                   (eq (symbol-function 'set-frame-size)
                       #'nelisp-gui-frontend--set-frame-size))
          (fset 'set-frame-size nelisp-gui-frontend--native-set-frame-size)
          (setq nelisp-gui-frontend--native-set-frame-size nil))
        (when (and nelisp-gui-frontend--native-set-frame-position
                   (eq (symbol-function 'set-frame-position)
                       #'nelisp-gui-frontend--set-frame-position))
          (fset 'set-frame-position
                nelisp-gui-frontend--native-set-frame-position)
          (setq nelisp-gui-frontend--native-set-frame-position nil))
        (when (and nelisp-gui-frontend--native-make-frame-visible
                   (eq (symbol-function 'make-frame-visible)
                       #'nelisp-gui-frontend--make-frame-visible))
          (fset 'make-frame-visible
                nelisp-gui-frontend--native-make-frame-visible)
          (setq nelisp-gui-frontend--native-make-frame-visible nil))
        (when (and nelisp-gui-frontend--native-make-frame-invisible
                   (eq (symbol-function 'make-frame-invisible)
                       #'nelisp-gui-frontend--make-frame-invisible))
          (fset 'make-frame-invisible
                nelisp-gui-frontend--native-make-frame-invisible)
          (setq nelisp-gui-frontend--native-make-frame-invisible nil))
        (when (and nelisp-gui-frontend--native-delete-frame
                   (eq (symbol-function 'delete-frame)
                       #'nelisp-gui-frontend--delete-frame))
          (fset 'delete-frame nelisp-gui-frontend--native-delete-frame)
          (setq nelisp-gui-frontend--native-delete-frame nil))
        (when (and nelisp-gui-frontend--native-frame-list
                   (eq (symbol-function 'frame-list)
                       #'nelisp-gui-frontend--frame-list))
          (fset 'frame-list nelisp-gui-frontend--native-frame-list)
          (setq nelisp-gui-frontend--native-frame-list nil))
        (when (and nelisp-gui-frontend--native-frame-parent
                   (eq (symbol-function 'frame-parent)
                       #'nelisp-gui-frontend--frame-parent))
          (fset 'frame-parent nelisp-gui-frontend--native-frame-parent)
          (setq nelisp-gui-frontend--native-frame-parent nil))
        (when (and nelisp-gui-frontend--native-frame-position
                   (eq (symbol-function 'frame-position)
                       #'nelisp-gui-frontend--frame-position))
          (fset 'frame-position
                nelisp-gui-frontend--native-frame-position)
          (setq nelisp-gui-frontend--native-frame-position nil))
        (when (and nelisp-gui-frontend--native-set-frame-width
                   (eq (symbol-function 'set-frame-width)
                       #'nelisp-gui-frontend--set-frame-width))
          (fset 'set-frame-width nelisp-gui-frontend--native-set-frame-width)
          (setq nelisp-gui-frontend--native-set-frame-width nil))
        (when (and nelisp-gui-frontend--native-set-frame-height
                   (eq (symbol-function 'set-frame-height)
                       #'nelisp-gui-frontend--set-frame-height))
          (fset 'set-frame-height nelisp-gui-frontend--native-set-frame-height)
          (setq nelisp-gui-frontend--native-set-frame-height nil))
        (nelisp-gui-frontend--restore-scroll-bar-default)
        (dolist (entry nelisp-gui-frontend--profile-saved) (fset (car entry) (cdr entry)))
        (setq nelisp-gui-frontend--profile-saved nil)
        (when nelisp-gui-frontend--renderer (nelisp-gui-pango-close nelisp-gui-frontend--renderer))
        (nelisp-gui-scrollbar-close)
        (nelisp-gui-menu-bar-close)
        (nelisp-gui-toolbar-close)
        (when (nelisp-gui-selection-active-p) (nelisp-gui-selection-close))
        (when nelisp-gui-frontend--xcb (nelisp-gui-xcb-close nelisp-gui-frontend--xcb))
        (nl-ffi-libffi-release)
        (setq nelisp-gui-frontend--xcb nil nelisp-gui-frontend--renderer nil))
      (setq nelisp-gui-frontend--state nil))
    (princ (format "GUI-CLOSED|error=%S\n" failure))
    (when failure (kill-emacs 1))
    'ok))

(provide 'nelisp-gui-frontend)
