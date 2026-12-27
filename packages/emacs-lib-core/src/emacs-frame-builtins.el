;;; emacs-frame-builtins.el --- Unprefixed frame.c builtin bridges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Phase 11.C'' — Layer 2.
;;
;; Bridges the Emacs C-core *unprefixed* frame builtins (= `make-frame',
;; `framep', `selected-frame', `frame-parameter', ...) to the existing
;; `emacs-frame-*' prefixed implementations in `emacs-frame.el',
;; mirroring the Phase 11.B' `emacs-search-builtins.el' pattern.
;;
;; Why this exists: until Phase 11.C'' the unprefixed names lived as
;; nil-stubs inside `emacs-stub.el', so consumers calling `make-frame'
;; got a `(cons 'frame nil)' sentinel even though `emacs-frame.el'
;; provides a real frame model with parameters / size / backend
;; dispatch.  Bridging unifies the two namespaces.
;;
;; Loading inside a host Emacs is a cheap no-op (= host's C builtins
;; win).  Standalone NeLisp deliberately overwrites the earlier
;; `emacs-stub.el' no-op shims.
;;
;; Bridgeable today (= covered by `emacs-frame.el'):
;;
;;   - `make-frame' / `framep' / `frame-live-p' / `frame-list'
;;   - `selected-frame' / `window-frame'
;;   - `delete-frame' / `delete-other-frames'
;;   - `frame-width' / `frame-height' / `frame-char-width' /
;;     `frame-char-height' / `frame-pixel-width' / `frame-pixel-height'
;;   - `set-frame-size' / `set-frame-position'
;;   - `frame-parameter' / `frame-parameters'
;;   - `set-frame-parameter' / `modify-frame-parameters'
;;   - `frame-visible-p' / `make-frame-visible' /
;;     `make-frame-invisible' / `raise-frame' / `lower-frame'
;;   - `select-frame' / `frame-focus'
;;   - `frame-windows' / `display-pixel-width' / `display-pixel-height'

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- frames are the nemacs headless frame model.
;;; Code:

(require 'emacs-frame)

;; GNU's `frame-edges' dispatches the X window system case to this helper.
;; The standalone XCB frame model already tracks its inner rectangle, so
;; expose that geometry instead of leaving the GNU dispatcher unresolved.
(defun emacs-frame-builtins--xcb-frame-edges (&optional frame type)
  "Return XCB FRAME edges from its shared pixel geometry."
  (unless (memq type '(nil native-edges outer-edges inner-edges))
    (signal 'error (list "Invalid frame edge type" type)))
  (let* ((f (emacs-frame--get frame))
         (left (emacs-frame-left f))
         (top (emacs-frame-top f)))
    (list left top
          (+ left (emacs-frame-frame-pixel-width f))
          (+ top (emacs-frame-frame-pixel-height f)))))

(when (and (fboundp 'nelisp--write-stdout-bytes) (not (fboundp 'x-frame-edges)))
  (defalias 'x-frame-edges #'emacs-frame-builtins--xcb-frame-edges))

;; GNU's `frame-geometry' dispatches the X window system case to this helper.
;; The XCB frame draws its menu bar and tool bar inside its own window.
(defun emacs-frame-builtins--xcb-frame-geometry (&optional frame)
  "Return XCB FRAME geometry in the form of GNU's `x-frame-geometry'."
  (let* ((f (emacs-frame--get frame))
         (width (emacs-frame-frame-pixel-width f))
         (menu (emacs-frame-frame-parameter f 'menu-bar-pixel-height))
         (tool (emacs-frame-tool-bar-pixel-height f))
         (border (emacs-frame-frame-parameter f 'internal-border-width)))
    (list (cons 'outer-position (cons (emacs-frame-left f) (emacs-frame-top f)))
          (cons 'outer-size (cons width (emacs-frame-frame-pixel-height f)))
          (cons 'external-border-size (cons 0 0))
          (cons 'title-bar-size (cons 0 0))
          (cons 'menu-bar-external nil)
          (cons 'menu-bar-size (cons (if (and (integerp menu) (> menu 0)) width 0)
                                     (if (integerp menu) (max 0 menu) 0)))
          (cons 'tab-bar-size (cons 0 0))
          (cons 'tool-bar-external nil)
          (cons 'tool-bar-position
                (or (emacs-frame-frame-parameter f 'tool-bar-position) 'top))
          (cons 'tool-bar-size (cons (if (and (integerp tool) (> tool 0)) width 0)
                                     (if (integerp tool) (max 0 tool) 0)))
          (cons 'internal-border-width (if (integerp border) border 0)))))

(when (and (fboundp 'nelisp--write-stdout-bytes) (not (fboundp 'x-frame-geometry)))
  (defalias 'x-frame-geometry #'emacs-frame-builtins--xcb-frame-geometry))

;; Retain host frame queries when standalone `emacs-frame' records are
;; published.  Public wrappers dispatch shared records through the existing
;; model and native GNU frames through these saved function cells.
(defvar emacs-frame-builtins--native-frame-parameter
  (and (fboundp 'frame-parameter) (symbol-function 'frame-parameter)))
(defvar emacs-frame-builtins--native-frame-parameters
  (and (fboundp 'frame-parameters) (symbol-function 'frame-parameters)))
(defvar emacs-frame-builtins--native-window-frame
  (and (fboundp 'window-frame) (symbol-function 'window-frame)))
(defvar emacs-frame-builtins--native-framep
  (and (fboundp 'framep) (symbol-function 'framep)))
(defvar emacs-frame-builtins--native-frame-live-p
  (and (fboundp 'frame-live-p) (symbol-function 'frame-live-p)))
(defvar emacs-frame-builtins--native-frame-width
  (and (fboundp 'frame-width) (symbol-function 'frame-width)))
(defvar emacs-frame-builtins--native-frame-height
  (and (fboundp 'frame-height) (symbol-function 'frame-height)))
(defvar emacs-frame-builtins--native-frame-pixel-width
  (and (fboundp 'frame-pixel-width) (symbol-function 'frame-pixel-width)))
(defvar emacs-frame-builtins--native-frame-pixel-height
  (and (fboundp 'frame-pixel-height) (symbol-function 'frame-pixel-height)))


;; T62: `tool-bar-local-item' had an fboundp-guarded on-demand loader
;; (the magit bridge tool-bar-runtime helper) only inside
;; `src/nelisp-emacs-magit-bridge.el', which is not on the default boot
;; path.  The load matrix hit `(void-function tool-bar-local-item)' for
;; `geiser-guile', which is not magit at all.  The vendored
;; `vendor/emacs-lisp/tool-bar.el' loads cleanly on the standalone
;; runtime and defines `tool-bar-local-item' with no further unresolved
;; dependency, so force-load the real vendor module here instead of
;; duplicating its logic as a local stub -- this file is already loaded
;; ahead of every vendor/user package, same reasoning as
;; `coding-system-get' / `button-buffer-map' (T52).
;;
;; A plain `(require 'tool-bar)' fails here with "Cannot open load
;; file" specifically because this form runs while the concatenated
;; bootstrap bundle itself is being replayed, and the bundle's own
;; contract deliberately sets `load-file-name' to nil throughout (see
;; `build/nemacs-bootstrap.el''s header comment) -- `default-directory'
;; (set to the repo root by `bin/nemacs' before the bundle loads) is the
;; bundle-safe way to resolve a sibling path, the same fallback
;; `emacs-stub--load-directory' already relies on.  Loading the vendor
;; file directly by that absolute path, bypassing `require''s
;; `load-path' search, is robust to the bundle-replay context; a bare
;; `(require 'tool-bar)' after the bundle has fully loaded (i.e. once
;; `load-path' driven lookups are safe again) works fine too, but this
;; form runs before that point.
;; `default-directory' is the repo root under `bin/nemacs', but under a
;; byte-compile or a host `load' it is the compiled file's directory; fall
;; back to the nearest ancestor of this file holding the vendor tree.
(unless (featurep 'tool-bar)
  (let ((file (expand-file-name "vendor/emacs-lisp/tool-bar.el"
                                default-directory)))
    (when (and (not (file-readable-p file)) load-file-name)
      (let ((dir (file-name-directory load-file-name)) (found nil))
        (while (and dir (not found))
          (let ((cand (expand-file-name "vendor/emacs-lisp/tool-bar.el" dir))
                (parent (file-name-directory (directory-file-name dir))))
            (if (file-readable-p cand)
                (setq found cand)
              (setq dir (and parent (not (equal parent dir)) parent)))))
        (when found (setq file found))))
    (let ((compiled (concat file "c")))
      (cond
       ((not (file-readable-p compiled)) (load file nil 'no-message t t))
       ((fboundp 'nelisp--load-vendor-bytecode) (nelisp--load-vendor-bytecode compiled))
       (t (load compiled nil 'no-message t t))))))

(defvar emacs-frame-builtins--adopt-blank-frame-owner
  (and (fboundp 'nelisp--write-stdout-bytes)
       (or (not (fboundp 'selected-frame)) (null (selected-frame))))
  "Non-nil when standalone prelude frame accessors have no initial frame.
Use the shared frame model for the compatibility family.")

(defvar emacs-frame-builtins--initial-geometry
  (and emacs-frame-builtins--adopt-blank-frame-owner
       (list (frame-width) (frame-height)))
  "Existing standalone terminal dimensions before frame owner adoption.")
(defvar emacs-frame-builtins--owner-initialized nil)
(when (and emacs-frame-builtins--adopt-blank-frame-owner
           (not emacs-frame-builtins--owner-initialized))
  (setq emacs-frame-builtins--owner-initialized t)
  (unless emacs-frame--backend-dispatch
    (let ((frame (emacs-frame-selected-frame)))
      (setf (emacs-frame-width frame) (car emacs-frame-builtins--initial-geometry)
            (emacs-frame-height frame) (cadr emacs-frame-builtins--initial-geometry)
            (emacs-frame-pixel-width frame)
            (* (emacs-frame-width frame) emacs-frame--char-width)
            (emacs-frame-pixel-height frame)
            (* (emacs-frame-height frame) emacs-frame--char-height)))))

(defun emacs-frame-builtins--kind (kind)
  "Map shared terminal backend KIND to GNU's terminal frame marker."
  (if (memq kind '(stub tui t)) t kind))
(defun emacs-frame-builtins--framep (object)
  (emacs-frame-builtins--kind (emacs-frame-framep object)))
(defun emacs-frame-builtins--frame-live-p (object)
  (emacs-frame-builtins--kind (emacs-frame-frame-live-p object)))
(defun emacs-frame-builtins--check-live-frame (frame)
  "Validate shared FRAME for standalone face operations."
  (unless (emacs-frame-builtins--frame-live-p frame)
    (signal 'wrong-type-argument (list 'frame-live-p frame))))
(when emacs-frame-builtins--adopt-blank-frame-owner
  ;; The prelude's headless validator rejects every non-nil frame.  Face
  ;; creation during bootstrap must accept the same owner as frame-list.
  (defalias 'nelisp--check-live-frame
    #'emacs-frame-builtins--check-live-frame))
(defun emacs-frame-builtins--terminal-p (frame)
  (eq (emacs-frame-builtins--framep frame) t))
(defun emacs-frame-builtins--frame-char-width (&optional frame)
  (let ((frame (emacs-frame--get frame)))
    (if (emacs-frame-builtins--terminal-p frame) 1
      (emacs-frame-frame-char-width frame))))
(defun emacs-frame-builtins--frame-char-height (&optional frame)
  (let ((frame (emacs-frame--get frame)))
    (if (emacs-frame-builtins--terminal-p frame) 1
      (emacs-frame-frame-char-height frame))))
(defun emacs-frame-builtins--frame-pixel-width (&optional frame)
  (let ((frame (emacs-frame--get frame)))
    (if (emacs-frame-builtins--terminal-p frame)
        (/ (emacs-frame-pixel-width frame) emacs-frame--char-width)
      (emacs-frame-frame-pixel-width frame))))
(defun emacs-frame-builtins--frame-pixel-height (&optional frame)
  (let ((frame (emacs-frame--get frame)))
    (if (emacs-frame-builtins--terminal-p frame)
        (/ (emacs-frame-pixel-height frame) emacs-frame--char-height)
      (emacs-frame-frame-pixel-height frame))))

(defun emacs-frame-builtins-layout-terminal (frame width height)
  "Realize FRAME's menu bar and text area at WIDTH by HEIGHT cells.
The initial terminal size is reconciled on the first event wait, as in
GNU batch Emacs; text and window geometry change before cached dimensions."
  (unless (emacs-frame-terminal-size-ready frame)
    (unless (emacs-frame-terminal-size-pending frame)
      (setf (emacs-frame-terminal-size-pending frame)
            (cons (emacs-frame-builtins--frame-pixel-width frame)
                  (emacs-frame-builtins--frame-pixel-height frame)))))
  (let* ((menu (max 0 (or (frame-parameter frame 'menu-bar-lines) 1)))
         (width (max 10 width))
         (height (max 4 height)))
    (setf (emacs-frame-menu-bar-lines frame) menu
          (emacs-frame-pixel-width frame) (* width emacs-frame--char-width)
          (emacs-frame-pixel-height frame)
          (* (+ height menu) emacs-frame--char-height))
    (when (emacs-frame-terminal-size-ready frame)
      (setf (emacs-frame-width frame) width
            (emacs-frame-height frame) height))
    (emacs-window-layout-frame width height menu)))

(defun emacs-frame-builtins-reconcile-terminal-sizes ()
  "Apply pending initial terminal dimensions at an event wait."
  (dolist (frame emacs-frame--registry)
    (let ((pending (emacs-frame-terminal-size-pending frame)))
      (when pending
        (setf (emacs-frame-terminal-size-pending frame) nil
              (emacs-frame-terminal-size-ready frame) t)
        (emacs-frame-builtins-layout-terminal
         frame (car pending) (- (cdr pending) (emacs-frame-menu-bar-lines frame)))))))
(defun emacs-frame-builtins--set-frame-position (frame x y)
  (if (assq 'set-frame-position (bound-and-true-p emacs-frame-backend-alist))
      (emacs-frame-backend-call 'set-frame-position frame x y)
    (let ((frame (emacs-frame-builtins--get-live-frame frame)))
      (unless (integerp x) (signal 'wrong-type-argument (list 'integerp x)))
      (unless (integerp y) (signal 'wrong-type-argument (list 'integerp y)))
      (unless (emacs-frame-builtins--terminal-p frame)
        (emacs-frame-set-frame-position frame x y))
      t)))
(defun emacs-frame-builtins--get-frame (frame)
  "Return FRAME or the selected frame, checking the frame object type."
  (let ((frame (or frame (emacs-frame-selected-frame))))
    (unless (emacs-frame-p frame)
      (signal 'wrong-type-argument (list 'framep frame)))
    frame))
(defun emacs-frame-builtins--get-live-frame (frame)
  "Return FRAME or the selected frame, requiring a live frame."
  (let ((frame (or frame (emacs-frame-selected-frame))))
    (emacs-frame-builtins--check-live-frame frame)
    frame))
(defun emacs-frame-builtins--window-frame (&optional window)
  "Return the frame owning valid WINDOW, defaulting to the selected window."
  (let ((window (or window (selected-window))))
    (unless (window-valid-p window)
      (signal 'wrong-type-argument (list 'window-valid-p window)))
    (let ((root window) (frames emacs-frame--registry) owner)
      (while (and frames (not owner))
        (when (eq window
                  (cdr (assq 'minibuffer-window
                             (emacs-frame-parameters (car frames)))))
          (setq owner (car frames)))
        (setq frames (cdr frames)))
      (setq frames emacs-frame--registry)
      (while (emacs-window-parent root)
        (setq root (emacs-window-parent root)))
      (while (and frames (not owner))
        (when (eq root (emacs-frame-root-window (car frames)))
          (setq owner (car frames)))
        (setq frames (cdr frames)))
      (or owner
          ;; The window module has one implicit frame until a backend
          ;; attaches its tree to a frame's root-window slot.
          (and (or (eq root emacs-window--root)
                   (and (boundp 'emacs-minibuffer--window)
                        (eq window emacs-minibuffer--window)))
               (if (emacs-frame-p emacs-window--frame)
                   emacs-window--frame
                 (emacs-frame-selected-frame)))))))
(defun emacs-frame-builtins--delete-frame (&optional frame force)
  "Delete FRAME, preserving GNU's last-frame errors and dead-frame no-op."
  (if (assq 'delete-frame (bound-and-true-p emacs-frame-backend-alist))
      (emacs-frame-backend-call 'delete-frame frame force)
    (let ((frame (emacs-frame-builtins--get-frame frame)))
      (unless (emacs-frame-dead-p frame)
        (let ((others (delq frame (copy-sequence (emacs-frame-frame-list))))
              visible)
          (dolist (other others)
            (when (emacs-frame-visible other) (setq visible t)))
          (unless (or force visible)
            (error "Attempt to delete the sole visible or iconified frame"))
          (unless others (error "Attempt to delete the only frame"))
          (emacs-frame-delete-frame frame force))))))
(defun emacs-frame-builtins--set-frame-size (frame width height &optional pixelwise)
  "Set FRAME's text size after validating WIDTH and HEIGHT as integers."
  (if (assq 'set-frame-size (bound-and-true-p emacs-frame-backend-alist))
      (emacs-frame-backend-call 'set-frame-size frame width height pixelwise)
    (let ((frame (emacs-frame-builtins--get-live-frame frame)))
      (unless (integerp width)
        (signal 'wrong-type-argument (list 'integerp width)))
      (unless (integerp height)
        (signal 'wrong-type-argument (list 'integerp height)))
      (if (and noninteractive (emacs-frame-builtins--terminal-p frame))
          (emacs-frame-builtins-layout-terminal frame width height)
        (emacs-frame-set-frame-size frame (max 2 width) (max 1 height) pixelwise))
      nil)))
(defun emacs-frame-builtins--frame-parameters (&optional frame)
  "Return a fresh parameter alist for FRAME, or nil for a deleted frame."
  (let ((frame (emacs-frame-builtins--get-frame frame)))
    (unless (emacs-frame-dead-p frame)
      (mapcar (lambda (entry) (cons (car entry) (cdr entry)))
              (emacs-frame-frame-parameters frame)))))
(defun emacs-frame-builtins--shared-parameter (frame parameter)
  "Return shared FRAME's PARAMETER as `emacs-frame-frame-parameters' has it.
That alist copies every parameter to answer one; window edge functions ask
for scroll-bar parameters several times a cursor key.  As there, a stored
parameter wins over the frame's own fields."
  (let ((entry (assq parameter (emacs-frame-parameters frame))))
    (if entry
        (cdr entry)
      (pcase parameter
        ('width (emacs-frame-width frame))
        ('height (emacs-frame-height frame))
        ('pixel-width (emacs-frame-pixel-width frame))
        ('pixel-height (emacs-frame-pixel-height frame))
        ('left (emacs-frame-left frame))
        ('top (emacs-frame-top frame))
        ('name (emacs-frame-name frame))
        ('visibility (emacs-frame-visible frame))
        ('tab-bar-lines 0)))))

(defun emacs-frame-builtins--frame-parameter (frame parameter)
  "Return FRAME's PARAMETER, checking the frame before the symbol.
Reads the parameter alist itself rather than the fresh copy
`emacs-frame-builtins--frame-parameters' makes for its caller: only the
value is returned, and the copy shares it."
  (let ((frame (emacs-frame-builtins--get-frame frame)))
    (unless (symbolp parameter)
      (signal 'wrong-type-argument (list 'symbolp parameter)))
    (unless (emacs-frame-dead-p frame)
      (emacs-frame-builtins--shared-parameter frame parameter))))

(defun emacs-frame-builtins--public-shared-frame (&optional frame)
  "Return FRAME's shared record, resolving a registered native twin."
  (let* ((candidate (or frame (and (fboundp 'selected-frame) (selected-frame))))
         (shared (cond ((and (fboundp 'emacs-frame-p)
                             (emacs-frame-p candidate))
                        candidate)
                       ((and (fboundp 'emacs-frame-shared-twin)
                             candidate)
                        (emacs-frame-shared-twin candidate)))))
    shared))

(defun emacs-frame-builtins--shared-frame-geometry (frame parameter)
  "Return the authoritative geometry value PARAMETER from shared FRAME."
  (pcase parameter
    ('width (emacs-frame-frame-width frame))
    ('height (emacs-frame-frame-height frame))
    ('left (emacs-frame-left frame))
    ('top (emacs-frame-top frame))
    ('menu-bar-lines (emacs-frame-menu-bar-lines frame))
    ('tool-bar-lines (emacs-frame-tool-bar-lines frame))
    ('pixel-width (emacs-frame-frame-pixel-width frame))
    ('pixel-height (emacs-frame-frame-pixel-height frame))
    (_ nil)))

(defun emacs-frame-builtins--public-frame-width (&optional frame)
  "Dispatch FRAME-WIDTH to its shared frame record when one exists."
  (let ((shared (emacs-frame-builtins--public-shared-frame frame)))
    (if shared (emacs-frame-frame-width shared)
      (when (functionp emacs-frame-builtins--native-frame-width)
        (funcall emacs-frame-builtins--native-frame-width frame)))))

(defun emacs-frame-builtins--public-frame-height (&optional frame)
  "Dispatch FRAME-HEIGHT to its shared frame record when one exists."
  (let ((shared (emacs-frame-builtins--public-shared-frame frame)))
    (if shared (emacs-frame-frame-height shared)
      (when (functionp emacs-frame-builtins--native-frame-height)
        (funcall emacs-frame-builtins--native-frame-height frame)))))

(defun emacs-frame-builtins--public-frame-pixel-width (&optional frame)
  "Dispatch FRAME-PIXEL-WIDTH to its shared frame record when one exists."
  (let ((shared (emacs-frame-builtins--public-shared-frame frame)))
    (if shared (emacs-frame-frame-pixel-width shared)
      (when (functionp emacs-frame-builtins--native-frame-pixel-width)
        (funcall emacs-frame-builtins--native-frame-pixel-width frame)))))

(defun emacs-frame-builtins--public-frame-pixel-height (&optional frame)
  "Dispatch FRAME-PIXEL-HEIGHT to its shared frame record when one exists."
  (let ((shared (emacs-frame-builtins--public-shared-frame frame)))
    (if shared (emacs-frame-frame-pixel-height shared)
      (when (functionp emacs-frame-builtins--native-frame-pixel-height)
        (funcall emacs-frame-builtins--native-frame-pixel-height frame)))))

(defun emacs-frame-builtins--merge-shared-frame-geometry (parameters frame)
  "Overlay FRAME's authoritative geometry and chrome on PARAMETERS."
  (let ((result parameters))
    (dolist (parameter '(width height left top menu-bar-lines tool-bar-lines))
      (let ((entry (assq parameter result))
            (value (emacs-frame-builtins--shared-frame-geometry frame parameter)))
        (if entry (setcdr entry value)
          (push (cons parameter value) result))))
    ;; GNU reports these parameter keys with nil values; callers obtain actual
    ;; dimensions through `frame-pixel-width' and `frame-pixel-height'.
    (dolist (parameter '(pixel-width pixel-height))
      (let ((entry (assq parameter result)))
        (if entry (setcdr entry nil)
          (push (cons parameter nil) result))))
    result))

(defconst emacs-frame-builtins--private-parameters
  '(minibuffer-window char-width char-height pixel-width pixel-height
    pixel-extra-width pixel-provider menu-bar-pixel-height
    display-color-cells display-depth)
  "Shared frame record entries that GNU frames do not have as parameters.
Internal code reads them with `emacs-frame-parameters'; the public
`frame-parameter' and `frame-parameters' leave them out.")

(defun emacs-frame-builtins--public-frame-parameters (&optional frame)
  "Dispatch public FRAME-PARAMETERS to shared records or native GNU frames."
  (let ((parameters (emacs-frame-builtins--public-frame-parameters-0 frame)))
    (if (catch 'private
          (dolist (entry parameters)
            (when (memq (car-safe entry) emacs-frame-builtins--private-parameters)
              (throw 'private t))))
        (let ((kept nil))
          (dolist (entry parameters)
            (unless (memq (car-safe entry) emacs-frame-builtins--private-parameters)
              (push entry kept)))
          (nreverse kept))
      parameters)))

(defun emacs-frame-builtins--public-frame-parameters-0 (&optional frame)
  "Return FRAME's parameters for `emacs-frame-builtins--public-frame-parameters'."
  (let* ((candidate (or frame (and (fboundp 'emacs-frame-selected-frame)
                                   (emacs-frame-selected-frame))))
         (shared (emacs-frame-builtins--public-shared-frame candidate))
         (parameters (and (functionp emacs-frame-builtins--native-frame-parameters)
                          (not (and (fboundp 'emacs-frame-p)
                                    (emacs-frame-p candidate)))
                          (funcall emacs-frame-builtins--native-frame-parameters
                                   frame))))
    (cond
     ((and (fboundp 'emacs-frame-p) (emacs-frame-p candidate))
      (emacs-frame-builtins--merge-shared-frame-geometry
       (emacs-frame-builtins--frame-parameters candidate) candidate))
     (shared
      (emacs-frame-builtins--merge-shared-frame-geometry
       (or parameters (emacs-frame-builtins--frame-parameters shared)) shared))
     (t parameters))))

(defun emacs-frame-builtins--graphic-parameter-default (frame parameter)
  "Return GNU's value of PARAMETER on graphic FRAME when nothing set it.
A GNU window-system frame always has an internal border width, 0 by
default, and a horizontal scroll bar height equal to the toolkit's
scroll bar thickness.  Return nil for other parameters and text frames."
  (when (and (memq parameter '(internal-border-width scroll-bar-height))
             (memq (emacs-frame-builtins--public-frame-parameter
                    frame 'window-system)
                   '(x pgtk w32 ns haiku android)))
    (if (eq parameter 'internal-border-width)
        0
      (emacs-frame-builtins--public-frame-parameter frame 'scroll-bar-width))))

(defun emacs-frame-builtins--public-frame-parameter (frame parameter)
  "Dispatch public FRAME-PARAMETER to shared records or native GNU frames."
  (or (and (not (memq parameter emacs-frame-builtins--private-parameters))
           (emacs-frame-builtins--public-frame-parameter-0 frame parameter))
      (and (memq parameter '(internal-border-width scroll-bar-height))
           (emacs-frame-builtins--graphic-parameter-default
            (or frame (selected-frame)) parameter))))

(defun emacs-frame-builtins--public-frame-parameter-0 (frame parameter)
  "Return FRAME's PARAMETER for `emacs-frame-builtins--public-frame-parameter'."
  ;; As in GNU, nil means the selected frame: both must answer the same.
  ;; The shared record alone lacks parameters the native frame holds, such
  ;; as `display' and `window-system', and holds its own pixel sizes.
  (unless frame (setq frame (selected-frame)))
  (let ((candidate (or frame (and (fboundp 'emacs-frame-selected-frame)
                                  (emacs-frame-selected-frame)))))
    ;; A live shared frame answers a parameter other than its geometry and
    ;; the display ones from its own alist, as the general path below does;
    ;; window edge functions ask for scroll-bar parameters several times a
    ;; cursor key.
    (if (and (fboundp 'emacs-frame-p) (emacs-frame-p candidate)
             (symbolp parameter)
             (not (memq parameter '(width height left top menu-bar-lines
                                    tool-bar-lines)))
             (not (emacs-frame-dead-p candidate)))
        (emacs-frame-builtins--shared-parameter candidate parameter)
      (emacs-frame-builtins--public-frame-parameter-1 candidate frame parameter))))

(defun emacs-frame-builtins--public-frame-parameter-1 (candidate frame parameter)
  "Dispatch FRAME's PARAMETER for `emacs-frame-builtins--public-frame-parameter'.
CANDIDATE is FRAME, or the selected shared frame when FRAME is nil."
  (let* ((candidate candidate)
         (display-characteristic
          (memq parameter '(display-type display-depth
                            display-color-cells background-mode)))
         (geometry-parameter
          (memq parameter '(width height left top menu-bar-lines tool-bar-lines)))
         (owner (or (and geometry-parameter
                         (emacs-frame-builtins--public-shared-frame candidate))
                    (and (or (eq parameter 'tab-bar-lines)
                             display-characteristic)
                     (not (emacs-frame-p candidate))
                     (eq candidate (selected-frame))
                     (fboundp 'emacs-window-p)
                     (let ((window (selected-window)))
                       (when (emacs-window-p window)
                         (let ((owner (emacs-frame-builtins--window-frame window)))
                           (and (emacs-frame-p owner)
                                (not (emacs-frame-builtins--terminal-p owner))
                                (or (not display-characteristic)
                                    (eq (emacs-frame-backend owner) 'xcb))
                                owner)))))))
         (native-parameters
          (and owner (functionp emacs-frame-builtins--native-frame-parameters)
               (funcall emacs-frame-builtins--native-frame-parameters candidate))))
    (cond
     ((and (fboundp 'emacs-frame-p) (emacs-frame-p candidate)
           geometry-parameter)
      (emacs-frame-builtins--shared-frame-geometry candidate parameter))
     ((and (fboundp 'emacs-frame-p) (emacs-frame-p candidate))
      (emacs-frame-builtins--frame-parameter candidate parameter))
     ((and owner geometry-parameter)
      (emacs-frame-builtins--shared-frame-geometry owner parameter))
     (owner
      (let ((shared-value (emacs-frame-builtins--frame-parameter
                           owner parameter)))
        (if (and display-characteristic shared-value)
            shared-value
          (if (assq parameter native-parameters)
              (funcall emacs-frame-builtins--native-frame-parameter
                       candidate parameter)
            shared-value))))
     ((functionp emacs-frame-builtins--native-frame-parameter)
      (let ((value (funcall emacs-frame-builtins--native-frame-parameter
                            frame parameter))
            (shared (and (null frame)
                         (fboundp 'emacs-frame-shared-twin)
                         (emacs-frame-shared-twin (selected-frame)))))
        (unless shared
          (setq shared (and frame (fboundp 'emacs-frame-shared-twin)
                            (emacs-frame-shared-twin frame))))
        ;; A GUI frontend keeps realized state such as fringe widths on the
        ;; shared record registered for this native frame.
        (if (and (null value) shared
                 (assq parameter (emacs-frame-parameters shared)))
            (emacs-frame-builtins--frame-parameter shared parameter)
          value))))))

(defun emacs-frame-builtins--public-window-frame (&optional window)
  "Return shared owner for NeLisp windows; preserve native fallback."
  (if (and window (fboundp 'emacs-window-p) (emacs-window-p window))
      (let ((owner (if (and (eq window (selected-window))
                            (fboundp 'emacs-frame-selected-frame))
                       ;; As in GNU, the selected window is on the selected
                       ;; frame.  Window edge functions ask for it several
                       ;; times a cursor key, and the owner search walks
                       ;; every frame's window tree.
                       (emacs-frame-selected-frame)
                     (emacs-frame-builtins--window-frame window))))
        ;; A GUI frontend registers GNU's native frame object as the public
        ;; identity of the shared record that owns these windows.  Answer
        ;; with it, so `(eq (selected-frame) (window-frame (selected-window)))'
        ;; holds as in GNU and `save-selected-window' can restore the window.
        (or (and (fboundp 'emacs-frame-native-twin)
                 (emacs-frame-native-twin owner))
            owner))
    (if (functionp emacs-frame-builtins--native-window-frame)
        (funcall emacs-frame-builtins--native-window-frame window)
      (emacs-frame-builtins--window-frame window))))

(defun emacs-frame-builtins--public-framep (object)
  "Dispatch `framep' to shared frames and preserve the native provider."
  (if (and (fboundp 'emacs-frame-p) (emacs-frame-p object))
      (emacs-frame-builtins--framep object)
    (when (functionp emacs-frame-builtins--native-framep)
      (funcall emacs-frame-builtins--native-framep object))))

(defun emacs-frame-builtins--public-frame-live-p (object)
  "Dispatch `frame-live-p' to shared frames and preserve the provider."
  (if (and (fboundp 'emacs-frame-p) (emacs-frame-p object))
      (emacs-frame-builtins--frame-live-p object)
    (when (functionp emacs-frame-builtins--native-frame-live-p)
      (funcall emacs-frame-builtins--native-frame-live-p object))))

(defvar emacs-frame-builtins--native-display-supports-face-attributes-p nil
  "The batch `display-supports-face-attributes-p', used off GUI frames.")

(defconst emacs-frame-builtins--gui-face-attributes
  '(:family :foundry :width :height :weight :slant :foreground :distant-foreground
    :background :underline :overline :strike-through :box :inverse-video
    :extend)
  "Face attributes a GUI frame can display distinctly from the default.")

(defun emacs-frame-builtins--display-supports-face-attributes-p
    (attributes &optional display)
  "Answer `display-supports-face-attributes-p' for a color GUI frame.
As GNU's x_supports_face_attributes_p, ATTRIBUTES are supported when each
is a displayable attribute whose value differs from the default face's.
Other frames keep the batch answer."
  (let ((frame (if (or (null display) (stringp display)) (selected-frame) display)))
    (if (not (and (framep frame) (display-graphic-p frame)
                  (memq (frame-parameter frame 'display-type) '(color grayscale))))
        (and emacs-frame-builtins--native-display-supports-face-attributes-p
             (funcall emacs-frame-builtins--native-display-supports-face-attributes-p
                      attributes display))
      (let ((plist (if (and (consp attributes) (consp (car attributes)))
                       (apply #'append
                              (mapcar (lambda (cell) (list (car cell) (cdr cell)))
                                      attributes))
                     attributes))
            (supported t))
        (while (and supported plist)
          (let ((attribute (car plist)) (value (cadr plist)))
            (cond
             ;; GNU merges inherited faces into the tested attributes.
             ((eq attribute :inherit)
              (let (inherited)
                (dolist (face (if (listp value) value (list value)))
                  (when (facep face)
                    (dolist (name emacs-frame-builtins--gui-face-attributes)
                      (let ((v (face-attribute face name frame t)))
                        (unless (or (eq v 'unspecified) (plist-member inherited name))
                          (setq inherited (plist-put inherited name v)))))))
                (unless (and inherited
                             (emacs-frame-builtins--display-supports-face-attributes-p
                              inherited frame))
                  (setq supported nil))))
             ((not (and (memq attribute emacs-frame-builtins--gui-face-attributes)
                        (not (equal value (face-attribute 'default attribute frame t)))))
              (setq supported nil))))
          (setq plist (cddr plist)))
        supported))))

(defun emacs-frame-builtins-install-public-frame-queries ()
  "Install shared frame query wrappers after GNU startup has run.

GNU startup can restore its native public function cells after this bridge
was loaded from the standalone image.  Save any restored native cells, then
reinstall wrappers that dispatch shared frame records while delegating native
frames to GNU.  Repeated calls do not save these wrappers as their own native
fallbacks."
  (when (fboundp 'nelisp--write-stdout-bytes)
    (unless (eq (and (fboundp 'frame-parameter)
                     (symbol-function 'frame-parameter))
                #'emacs-frame-builtins--public-frame-parameter)
      (when (fboundp 'frame-parameter)
        (setq emacs-frame-builtins--native-frame-parameter
              (symbol-function 'frame-parameter))))
    (unless (eq (and (fboundp 'frame-parameters)
                     (symbol-function 'frame-parameters))
                #'emacs-frame-builtins--public-frame-parameters)
      (when (fboundp 'frame-parameters)
        (setq emacs-frame-builtins--native-frame-parameters
              (symbol-function 'frame-parameters))))
    (unless (eq (and (fboundp 'window-frame)
                     (symbol-function 'window-frame))
                #'emacs-frame-builtins--public-window-frame)
      (when (fboundp 'window-frame)
        (setq emacs-frame-builtins--native-window-frame
              (symbol-function 'window-frame))))
    (unless (eq (and (fboundp 'framep) (symbol-function 'framep))
                #'emacs-frame-builtins--public-framep)
      (when (fboundp 'framep)
        (setq emacs-frame-builtins--native-framep (symbol-function 'framep))))
    (unless (eq (and (fboundp 'frame-live-p) (symbol-function 'frame-live-p))
                #'emacs-frame-builtins--public-frame-live-p)
      (when (fboundp 'frame-live-p)
        (setq emacs-frame-builtins--native-frame-live-p
              (symbol-function 'frame-live-p))))
    (dolist (entry '((frame-width . emacs-frame-builtins--public-frame-width)
                     (frame-height . emacs-frame-builtins--public-frame-height)
                     (frame-pixel-width . emacs-frame-builtins--public-frame-pixel-width)
                     (frame-pixel-height . emacs-frame-builtins--public-frame-pixel-height)))
      (let* ((symbol (car entry))
             (wrapper (cdr entry))
             (native-symbol
              (intern (format "emacs-frame-builtins--native-%s" symbol))))
        (unless (eq (and (fboundp symbol) (symbol-function symbol))
                    (symbol-function wrapper))
          (when (fboundp symbol)
            (set native-symbol (symbol-function symbol))))
        (defalias symbol wrapper)))
    (defalias 'frame-parameter #'emacs-frame-builtins--public-frame-parameter)
    (defalias 'frame-parameters #'emacs-frame-builtins--public-frame-parameters)
    (defalias 'window-frame #'emacs-frame-builtins--public-window-frame)
    (defalias 'framep #'emacs-frame-builtins--public-framep)
    (defalias 'frame-live-p #'emacs-frame-builtins--public-frame-live-p)
    (unless (eq (and (fboundp 'display-supports-face-attributes-p)
                     (symbol-function 'display-supports-face-attributes-p))
                #'emacs-frame-builtins--display-supports-face-attributes-p)
      (when (fboundp 'display-supports-face-attributes-p)
        (setq emacs-frame-builtins--native-display-supports-face-attributes-p
              (symbol-function 'display-supports-face-attributes-p)))
      (defalias 'display-supports-face-attributes-p
        #'emacs-frame-builtins--display-supports-face-attributes-p))
    t))

(defvar emacs-frame-builtins--automatic-name-counter 0
  "Last automatically generated frame name number.")
(defun emacs-frame-builtins--reset-frame-name (frame)
  "Restore an automatic name after FRAME had an explicit name."
  (let ((name (assq 'name (emacs-frame-parameters frame))))
    (when (and name (cdr name))
      (setq emacs-frame-builtins--automatic-name-counter
            (1+ (max emacs-frame-builtins--automatic-name-counter
                     emacs-frame--id-counter)))
      (setf (emacs-frame-name frame)
            (format "F%d" emacs-frame-builtins--automatic-name-counter)))
    ;; An absent entry marks an automatic name in the shared model.
    (setf (emacs-frame-parameters frame)
          (assq-delete-all 'name (emacs-frame-parameters frame)))))
(defvar emacs-frame-builtins--syncing-default-color nil
  "Non-nil while a frame color parameter is copied to the default face.")

(defun emacs-frame-builtins-settle-background-mode (frame)
  "Recompute FRAME's background mode when its background color disagrees.
The GUI start calls this before the first visible face pass."
  (let ((background (frame-parameter frame 'background-color)))
    (when (and (stringp background)
               (fboundp 'frame-set-background-mode)
               (fboundp 'color-dark-p) (fboundp 'color-name-to-rgb)
               (not (and (boundp 'inhibit-frame-set-background-mode)
                         inhibit-frame-set-background-mode)))
      (let ((rgb (color-name-to-rgb background frame)))
        (when (and rgb
                   (not (eq (frame-parameter frame 'background-mode)
                            (if (color-dark-p rgb) 'dark 'light))))
          (frame-set-background-mode frame))))))

(defun emacs-frame-builtins--sync-default-color (frame parameter value)
  "Give the DEFAULT face on GUI FRAME the color VALUE of PARAMETER.
GNU's update_face_from_frame_parameter does this, so resetting a frame's
colors (as `disable-theme' does) also resets its default face."
  (when (and (memq parameter '(background-color foreground-color))
             (stringp value) (fboundp 'set-face-attribute)
             (not emacs-frame-builtins--syncing-default-color))
    (let* ((emacs-frame-builtins--syncing-default-color t)
           (selected (selected-frame))
           (target (if (eq (emacs-frame-builtins--public-shared-frame frame)
                           (emacs-frame-builtins--public-shared-frame selected))
                       selected
                     frame))
           (attribute (if (eq parameter 'background-color)
                          :background :foreground)))
      (when (display-graphic-p target)
        (unless (equal (face-attribute 'default attribute target) value)
          (set-face-attribute 'default target attribute value))
        ;; As update_face_from_frame_parameter, a new background can change
        ;; the background mode and so the display-conditioned face specs.
        (when (and (eq parameter 'background-color)
                   (fboundp 'frame-set-background-mode)
                   (fboundp 'color-dark-p) (fboundp 'color-name-to-rgb))
          (let ((rgb (color-name-to-rgb value target)))
            (when (and rgb (not (eq (frame-parameter target 'background-mode)
                                    (if (color-dark-p rgb) 'dark 'light))))
              (frame-set-background-mode target))))))))

(defvar emacs-frame-builtins--implicit-name nil
  "Non-nil while a frontend sets a frame's name from its title.
Such a name is not an explicit one (xfns.c x_implicitly_set_name).")

(defvar emacs-frame-builtins-explicit-name-functions nil
  "Functions called with FRAME and NAME when Lisp sets FRAME's name.
NAME nil means the frame's name follows its title again.")

(defun emacs-frame-builtins--modify-frame-parameters (frame alist)
  "Apply ALIST to live FRAME, checking list structure before modification."
  (if (assq 'modify-frame-parameters (bound-and-true-p emacs-frame-backend-alist))
      (emacs-frame-backend-call 'modify-frame-parameters frame alist)
    (let ((frame (emacs-frame-builtins--get-live-frame frame))
          (tail alist))
      (while (consp tail)
        (unless (listp (car tail))
          (signal 'wrong-type-argument (list 'listp (car tail))))
        (setq tail (cdr tail)))
      (unless (null tail)
        (signal 'wrong-type-argument (list 'listp tail)))
      (unless emacs-frame-builtins--implicit-name
        (let ((name (assq 'name alist)))
          (when name
            (run-hook-with-args 'emacs-frame-builtins-explicit-name-functions
                                frame (cdr name)))))
      (dolist (entry (reverse alist))
        (when (and (eq (car entry) 'name) (cdr entry)
                   (not (stringp (cdr entry))))
          (signal 'wrong-type-argument (list 'stringp (cdr entry))))
        (cond
         ((and (eq (car entry) 'name) (null (cdr entry)))
          (emacs-frame-builtins--reset-frame-name frame))
         ((and noninteractive (emacs-frame-builtins--terminal-p frame)
               (memq (car entry) '(width height visibility))))
         (t (emacs-frame-modify-frame-parameters frame (list entry))
            (emacs-frame-builtins--sync-default-color
             frame (car entry) (cdr entry)))))
      nil)))

(defun emacs-frame-builtins--set-frame-parameter (frame parameter value)
  "Set FRAME PARAMETER and relayout a TTY when its menu height changes."
  (let* ((frame (emacs-frame-builtins--get-live-frame frame))
         (physical-height (emacs-frame-builtins--frame-pixel-height frame))
         (old-width (emacs-frame-frame-width frame)))
    (emacs-frame-set-frame-parameter frame parameter value)
    (emacs-frame-builtins--sync-default-color frame parameter value)
    (when (and (eq parameter 'menu-bar-lines)
               (emacs-frame-builtins--terminal-p frame))
      (let* ((backend-frame
              (and (boundp 'nemacs-main--frame) nemacs-main--frame))
             (width (if (and backend-frame
                             (fboundp 'emacs-tui-backend-frame-width))
                        (emacs-tui-backend-frame-width backend-frame)
                      old-width))
             (height (if (and backend-frame
                              (fboundp 'emacs-tui-backend-frame-height))
                         (emacs-tui-backend-frame-height backend-frame)
                       physical-height))
             (menu (max 0 (if (integerp value) value 0)))
             (body-height (max 4 (- height menu))))
        (if (fboundp 'emacs-frame-builtins-layout-terminal)
            (emacs-frame-builtins-layout-terminal frame width body-height)
          (when (fboundp 'emacs-window-layout-frame)
            (emacs-window-layout-frame width body-height menu)))
        (when (fboundp 'nemacs-main--repaint-tui)
          (ignore-errors (nemacs-main--repaint-tui)))))
    value))
(defun emacs-frame-builtins--frame-visible-p (frame)
  "Return t, icon or nil for the visibility of explicit live FRAME."
  (emacs-frame-builtins--check-live-frame frame)
  (let ((visible (emacs-frame-visible frame)))
    (if (eq visible 'iconified) 'icon visible)))
(defun emacs-frame-builtins--make-frame-visible (&optional frame)
  "Make live FRAME visible, defaulting to the selected frame."
  (if (assq 'make-frame-visible (bound-and-true-p emacs-frame-backend-alist))
      (emacs-frame-backend-call 'make-frame-visible frame)
    (emacs-frame-make-frame-visible
     (emacs-frame-builtins--get-live-frame frame))))
(defun emacs-frame-builtins--raise-frame (&optional frame)
  "Raise live FRAME and return nil."
  (let ((frame (emacs-frame-builtins--get-live-frame frame)))
    (unless (emacs-frame-builtins--terminal-p frame)
      (emacs-frame-raise-frame frame))
    nil))
(defun emacs-frame-builtins--lower-frame (&optional frame)
  "Lower live FRAME and return nil."
  (let ((frame (emacs-frame-builtins--get-live-frame frame)))
    (unless (emacs-frame-builtins--terminal-p frame)
      (emacs-frame-lower-frame frame))
    nil))
(defun emacs-frame-builtins--select-frame (frame &optional norecord)
  "Select explicit live FRAME, returning FRAME."
  (emacs-frame-builtins--check-live-frame frame)
  (emacs-frame-select-frame frame norecord))
(defun emacs-frame-builtins--frame-focus (&optional frame)
  "Return FRAME's focus redirection, or nil when focus is not redirected."
  (emacs-frame-builtins--get-live-frame frame)
  ;; The shared backend currently has no focus-redirection operation.
  nil)
(defun emacs-frame-builtins--make-frame-invisible (&optional frame force)
  (if (assq 'make-frame-invisible (bound-and-true-p emacs-frame-backend-alist))
      (emacs-frame-backend-call 'make-frame-invisible frame force)
    (let ((frame (emacs-frame--get frame)))
      (unless (emacs-frame-builtins--terminal-p frame)
        (emacs-frame-make-frame-invisible frame force))
      nil)))
(defun emacs-frame-builtins--iconify-frame (&optional frame)
  (let ((frame (emacs-frame--get frame)))
    (unless (emacs-frame-builtins--terminal-p frame)
      (setf (emacs-frame-visible frame) 'iconified)
      (emacs-frame--call-backend :frame-visible frame 'iconified))
    nil))

(defun emacs-frame-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed by this bridge."
  (or emacs-frame-builtins--adopt-blank-frame-owner
      (get symbol 'emacs-stub-bulk)
      (not (boundp 'emacs-version))
      (not (stringp emacs-version))
      (not (fboundp symbol))))

;;;; --- constructors / predicates --------------------------------------

(when (emacs-frame-builtins--install-function-p 'make-frame)
  (defalias 'make-frame #'emacs-frame-make-frame))

(when (emacs-frame-builtins--install-function-p 'framep)
  (defalias 'framep #'emacs-frame-builtins--framep))

(when (emacs-frame-builtins--install-function-p 'frame-live-p)
  (defalias 'frame-live-p #'emacs-frame-builtins--frame-live-p))

(when (emacs-frame-builtins--install-function-p 'frame-list)
  (defalias 'frame-list #'emacs-frame-frame-list))

(when (emacs-frame-builtins--install-function-p 'selected-frame)
  (defalias 'selected-frame #'emacs-frame-selected-frame))

(when (emacs-frame-builtins--install-function-p 'window-frame)
  (defalias 'window-frame #'emacs-frame-builtins--window-frame))

;;;; --- lifecycle -------------------------------------------------------

(when (emacs-frame-builtins--install-function-p 'delete-frame)
  (defalias 'delete-frame #'emacs-frame-builtins--delete-frame))

(when (emacs-frame-builtins--install-function-p 'delete-other-frames)
  (defalias 'delete-other-frames #'emacs-frame-delete-other-frames))

;;;; --- size / position -------------------------------------------------

(when (emacs-frame-builtins--install-function-p 'frame-width)
  (defalias 'frame-width #'emacs-frame-frame-width))

(when (emacs-frame-builtins--install-function-p 'frame-height)
  (defalias 'frame-height #'emacs-frame-frame-height))

(when (emacs-frame-builtins--install-function-p 'frame-char-width)
  (defalias 'frame-char-width #'emacs-frame-builtins--frame-char-width))

(when (emacs-frame-builtins--install-function-p 'frame-char-height)
  (defalias 'frame-char-height #'emacs-frame-builtins--frame-char-height))

(when (emacs-frame-builtins--install-function-p 'frame-pixel-width)
  (defalias 'frame-pixel-width #'emacs-frame-builtins--frame-pixel-width))

(when (emacs-frame-builtins--install-function-p 'frame-pixel-height)
  (defalias 'frame-pixel-height #'emacs-frame-builtins--frame-pixel-height))

(when (emacs-frame-builtins--install-function-p 'set-frame-size)
  (defalias 'set-frame-size #'emacs-frame-builtins--set-frame-size))

(when (emacs-frame-builtins--install-function-p 'set-frame-position)
  (defalias 'set-frame-position #'emacs-frame-builtins--set-frame-position))

;;;; --- parameter access ------------------------------------------------

(when (or (emacs-frame-builtins--install-function-p 'frame-parameter)
          (fboundp 'nelisp--write-stdout-bytes))
  (defalias 'frame-parameter #'emacs-frame-builtins--public-frame-parameter))

(when (or (emacs-frame-builtins--install-function-p 'frame-parameters)
          (fboundp 'nelisp--write-stdout-bytes))
  (defalias 'frame-parameters #'emacs-frame-builtins--public-frame-parameters))

(when (emacs-frame-builtins--install-function-p 'set-frame-parameter)
  (defalias 'set-frame-parameter
    #'emacs-frame-builtins--set-frame-parameter))

(when (emacs-frame-builtins--install-function-p 'modify-frame-parameters)
  (defalias 'modify-frame-parameters #'emacs-frame-builtins--modify-frame-parameters))

;;;; --- visibility / z-order -------------------------------------------

(when (emacs-frame-builtins--install-function-p 'frame-visible-p)
  (defalias 'frame-visible-p #'emacs-frame-builtins--frame-visible-p))

(when (emacs-frame-builtins--install-function-p 'make-frame-visible)
  (defalias 'make-frame-visible #'emacs-frame-builtins--make-frame-visible))

(when (emacs-frame-builtins--install-function-p 'make-frame-invisible)
  (defalias 'make-frame-invisible #'emacs-frame-builtins--make-frame-invisible))

(when (emacs-frame-builtins--install-function-p 'iconify-frame)
  (defalias 'iconify-frame #'emacs-frame-builtins--iconify-frame))

(when (emacs-frame-builtins--install-function-p 'raise-frame)
  (defalias 'raise-frame #'emacs-frame-builtins--raise-frame))

(when (emacs-frame-builtins--install-function-p 'lower-frame)
  (defalias 'lower-frame #'emacs-frame-builtins--lower-frame))

;;;; --- selection / focus ----------------------------------------------

(when (emacs-frame-builtins--install-function-p 'select-frame)
  (defalias 'select-frame #'emacs-frame-builtins--select-frame))

(when (emacs-frame-builtins--install-function-p 'frame-focus)
  (defalias 'frame-focus #'emacs-frame-builtins--frame-focus))

;; T87: `with-selected-frame' (GNU `subr.el') was entirely absent from
;; `src/' -- `(fboundp 'with-selected-frame)' was nil, not merely a
;; nil no-op stub -- so `(evil-mode 1)' hit `(void-function
;; with-selected-frame)' via `evil-core.el's `evil-init-esc' /
;; `evil-deinit-esc' (called by `evil-esc-mode', which `evil-mode'
;; enables/disables unconditionally).  Ported verbatim from host
;; `subr.el' (confirmed against a clean `emacs -Q --batch', Emacs
;; 31.1): saves and restores the selected frame (`select-frame' /
;; `frame-live-p', both installed above) and the current buffer
;; (`current-buffer' / `buffer-live-p' / `set-buffer'), then
;; evaluates BODY with FRAME selected.  This runtime's single-frame
;; model (one implicit frame; see `emacs-frame--ensure-initial') does
;; not change the macro shape at all -- `select-frame' and
;; `frame-live-p' already behave correctly for that one frame, so the
;; macroexpansion matches host exactly (verified: identical to
;; `(macroexpand-1 '(with-selected-frame F BODY...))' on host Emacs).
(when (emacs-frame-builtins--install-function-p 'with-selected-frame)
  (defmacro with-selected-frame (frame &rest body)
    "Execute the forms in BODY with FRAME as the selected frame.
The value returned is the value of the last form in BODY.

This macro saves and restores the selected frame, and changes the
order of neither the recently selected windows nor the buffers in
the buffer list."
    (declare (indent 1) (debug t))
    (let ((old-frame (make-symbol "old-frame"))
          (old-buffer (make-symbol "old-buffer")))
      `(let ((,old-frame (selected-frame))
             (,old-buffer (current-buffer)))
         (unwind-protect
             (progn (select-frame ,frame 'norecord)
                    ,@body)
           (when (frame-live-p ,old-frame)
             (select-frame ,old-frame 'norecord))
           (when (buffer-live-p ,old-buffer)
             (set-buffer ,old-buffer)))))))

;;;; --- frame->windows + display ---------------------------------------

(when (emacs-frame-builtins--install-function-p 'frame-windows)
  (defalias 'frame-windows #'emacs-frame-frame-windows))

(when (emacs-frame-builtins--install-function-p 'display-pixel-width)
  (defalias 'display-pixel-width #'emacs-frame-display-pixel-width))

(when (emacs-frame-builtins--install-function-p 'display-pixel-height)
  (defalias 'display-pixel-height #'emacs-frame-display-pixel-height))

(provide 'emacs-frame-builtins)

;;; emacs-frame-builtins.el ends here
