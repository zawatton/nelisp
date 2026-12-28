;;; emacs-window-builtins.el --- Unprefixed window.c builtin bridges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Phase 11.C'' — Layer 2.
;;
;; Bridges the Emacs C-core *unprefixed* window builtins (=
;; `selected-window', `windowp', `window-list', `window-buffer',
;; `set-window-buffer') to the existing `emacs-window-*' prefixed
;; implementations in `emacs-window.el', mirroring the Phase 11.B'
;; `emacs-search-builtins.el' pattern.
;;
;; Why this exists: until Phase 11.C'' the unprefixed names lived as
;; nil-stubs inside `emacs-stub.el', so callers calling
;; `(selected-window)' got a `(cons 'window nil)' sentinel even though
;; `emacs-window.el' provides a real window-tree model rooted on a
;; `nelisp-emacs-compat' buffer.  Bridging unifies the two.
;;
;; Loading inside a host Emacs is a cheap no-op (= host's C builtins
;; win).  Standalone NeLisp deliberately overwrites the earlier
;; `emacs-stub.el' no-op shims.
;;
;; Bridgeable today (= covered by `emacs-window.el'):
;;
;;   - `selected-window' / `windowp'
;;   - `window-live-p' / `window-valid-p'
;;   - `frame-selected-window'
;;   - `window-list' / `window-list-1' / `next-window' / `previous-window'
;;   - `window-buffer' / `set-window-buffer'
;;   - `select-window'
;;   - `split-window' / `split-window-below' / `split-window-right'
;;     + legacy `split-window-vertically' / `split-window-horizontally'
;;   - `delete-window' / `delete-other-windows' / `delete-windows-on'
;;   - `one-window-p' / `balance-windows'
;;   - `get-buffer-window' / `get-buffer-window-list'
;;   - `other-window' (polyfilled — `emacs-window.el' has no direct equivalent)
;;   - `window-start' / `window-end' / `window-point' / `set-window-point'
;;     / `set-window-start' / `window-height' / `window-width'
;;     / `window-body-height' / `window-body-width'
;;     / `window-max-chars-per-line' (Doc 33 §4 item 9 — line-based, see below)
;;   - `recenter' / `scroll-up' / `scroll-down' / `scroll-up-command'
;;     / `scroll-down-command' / `pos-visible-in-window-p' (Doc 33 §4
;;     item 9 — real buffer-line-based semantics via
;;     `emacs-window-recenter' / `emacs-window-scroll-up' /
;;     `emacs-window-scroll-down' / `emacs-window-pos-visible-in-window-p',
;;     replacing the nil no-op stubs that `emacs-stub-bulk.el' would
;;     otherwise install for these names)
;;
;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- windows are the nemacs window model.
;;; Code:

(require 'emacs-window)

(defvar emacs-redisplay-paint-mode-line-p)
(declare-function emacs-redisplay--window-xcb-p "emacs-redisplay" (window))
(declare-function emacs-redisplay--gui-rows-p "emacs-redisplay" (window))
(declare-function emacs-redisplay--screen-row-starts "emacs-redisplay" (window start end))
(declare-function emacs-redisplay--move-by-visible-lines "emacs-redisplay" (buffer position count))
(declare-function emacs-redisplay--mode-line-format "emacs-redisplay" (buffer &optional window))
(declare-function emacs-redisplay--header-line-enabled-p "emacs-redisplay" (buffer &optional window))

;; GNU window.c initializes this before loading window.el.
(defvar window-persistent-parameters (list (cons 'clone-of t))
  "Alist of window parameters saved by window configurations and states.")

(defun emacs-window-builtins--function-cell-live-p (symbol)
  "Return non-nil when SYMBOL has a usable function cell."
  (and (fboundp symbol)
       (condition-case nil
           (symbol-function symbol)
         (error nil))))

(defun emacs-window-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed by this bridge.

`(not (boundp \\='emacs-version))' (with or without the `stringp'
refinement) is not a reliable standalone signal: the NeLisp reader
binds `emacs-version' too, to the real string \"30.1\", so both
disjuncts evaluate to nil there and this gate silently fell through to
`--function-cell-live-p' alone.  That check only asks whether the
*current* binding looks callable, and several names this bridge owns
(`selected-window', `windowp', `window-live-p', `window-list',
`frame-selected-window', `set-window-buffer', `window-buffer' via
`emacs-stub.el''s individually-defined, untagged window.c stubs; also
`next-window', `window-height', `window-width', `window-start',
`window-end', `window-point', `window-parameter', `set-window-point',
`set-window-start', `set-window-parameter',
`current-window-configuration', `set-window-configuration',
`select-window', `display-buffer', `recenter', `scroll-up',
`scroll-down', `scroll-up-command', `scroll-down-command' via
`emacs-stub-bulk.el''s bulk dolist -- tagged with `emacs-stub-bulk' but
this gate never checked the tag) already look \"live\" by the time this
file loads, so the bridge silently declined to override them.  Net
effect verified empirically: `(selected-window)' returned a fresh,
non-`eq'-stable stub object on every call, `(window-live-p ...)' and
`(window-list)' never delegated to the real window model, and
`save-selected-window''s restore half was a no-op.  Force install
unconditionally on standalone via a NeLisp-only primitive, matching
the standalone predicate in `emacs-char-table.el' and the same
fix already applied to `emacs-font-lock-builtins.el' /
`emacs-redisplay-builtins.el' for the identical defect class."
  (or (fboundp 'nl-write-file)
      (fboundp 'nelisp--write-stdout-bytes)
      (not (boundp 'emacs-version))
      (not (stringp emacs-version))
      (not (emacs-window-builtins--function-cell-live-p symbol))))

;;;; --- argument decoding and native buffer support --------------------

(defun emacs-window-builtins--window (window &optional any-window)
  "Decode WINDOW, requiring a live leaf unless ANY-WINDOW is non-nil."
  (let ((w (or window (selected-window))))
    (unless (if any-window (emacs-window-p w) (window-live-p w))
      (signal 'wrong-type-argument
              (list (if any-window 'windowp 'window-live-p) w)))
    w))

(defun emacs-window-builtins--frame-live-p (frame)
  "Return non-nil when FRAME is a live shared or public frame.
Batch sessions keep GNU's native public `frame-live-p', which does not
know the shared frame records this bridge resolves frames to."
  (or (and (emacs-frame-p frame) (not (emacs-frame-dead-p frame)))
      (frame-live-p frame)))

(defun emacs-window-builtins--frame (frame &optional allow-window)
  "Validate FRAME, optionally accepting a valid window."
  (unless (or (null frame)
              (and allow-window (window-valid-p frame))
              ;; A shared frame may reach this bridge before the public
              ;; `frame-live-p' dispatcher has been installed by GUI startup.
              (emacs-window-builtins--frame-live-p frame))
    (signal 'wrong-type-argument (list 'frame-live-p frame)))
  (let ((selected (and (fboundp 'emacs-frame-selected-frame)
                       (condition-case nil
                           (emacs-frame-selected-frame)
                         (error nil)))))
    ;; A GUI frontend registers GNU's native frame as the public identity of
    ;; a shared record; resolve a registered frame through that registry.
    ;; Otherwise the XCB bootstrap's legacy selected-frame value stands for
    ;; the selected record; explicit foreign frames keep their identity.
    (let* ((public (or frame (selected-frame)))
           (twin (and (fboundp 'emacs-frame-shared-twin)
                      (emacs-frame-shared-twin public))))
      (cond (twin twin)
            ((and (emacs-frame-p selected)
                  (or (null frame) (eq frame (selected-frame))))
             selected)
            (t public)))))

(defun emacs-window-builtins--position (position)
  "Decode an integer or marker POSITION."
  (unless (or (integerp position) (markerp position))
    (signal 'wrong-type-argument (list 'integer-or-marker-p position)))
  (if (markerp position) (or (marker-position position) 0) position))

(defun emacs-window-builtins--frame-windows (frame minibuf)
  "Return FRAME's leaves, including its minibuffer as MINIBUF requests."
  (let* ((root (and (emacs-frame-p frame) (emacs-frame-root-window frame)))
         (windows (if root (emacs-window--leaves-of root)
                    (and (eq frame (emacs-window-builtins--frame nil))
                         (emacs-window--all-leaves))))
         (include-mini (or (eq minibuf t)
                           (and (null minibuf) (active-minibuffer-window))))
         (mini (minibuffer-window frame)))
    ;; Allocate only when requested, just as the cyclic window bridge does.
    (when (and include-mini (null mini)
               (eq frame (emacs-window-builtins--frame nil)))
      (setq mini (emacs-window--make
                  :id (emacs-window--next-id)
                  :buffer (get-buffer-create " *Minibuf-0*")
                  :total-cols (emacs-window-total-cols (selected-window))
                  :total-lines 1
                  :top-line (+ (emacs-window-top-line emacs-window--root)
                               (emacs-window-total-lines emacs-window--root))
                  :parameters (list (cons 'minibuffer t))))
      (setq emacs-minibuffer--window mini))
    (setq windows (delq mini windows))
    (if (and include-mini (window-live-p mini))
        (append windows (list mini))
      windows)))

(defun emacs-window-builtins--rotate (windows window)
  "Rotate WINDOWS to begin with WINDOW, if WINDOW occurs in it."
  (let ((tail windows) prefix)
    (while (and tail (not (eq (car tail) window)))
      (setq prefix (cons (car tail) prefix)
            tail (cdr tail)))
    (if (and tail prefix) (append tail (nreverse prefix)) windows)))

(defun emacs-window-builtins--cycle (window minibuf backwards)
  "Find WINDOW's successor or predecessor in the implicit frame."
  (let* ((w (emacs-window-builtins--window window))
         (windows (emacs-window--all-leaves))
         (include-mini (or (eq minibuf t)
                           (and (null minibuf) (active-minibuffer-window))))
         (mini (minibuffer-window)))
    ;; The frame model allocates the minibuffer lazily.  Keep its dedicated
    ;; leaf outside the ordinary window tree, as GNU's cyclic ordering does.
    (when (and include-mini (null mini))
      (setq mini (emacs-window--make
                  :id (emacs-window--next-id)
                  :buffer (get-buffer-create " *Minibuf-0*")
                  :total-cols (emacs-window-total-cols w)
                  :total-lines 1
                  :top-line (+ (emacs-window-top-line emacs-window--root)
                               (emacs-window-total-lines emacs-window--root))
                  :parameters (list (cons 'minibuffer t))))
      (setq emacs-minibuffer--window mini))
    ;; Older minibuffer allocations can be ordinary tree leaves.  Include
    ;; that leaf exactly once, and only when MINIBUF permits it.
    (setq windows (delq mini windows))
    (when (and (window-live-p mini)
               include-mini)
      (setq windows (append windows (list mini))))
    (if backwards
        (let ((previous (car (last windows))) (tail windows))
          (while (and tail (not (eq (car tail) w)))
            (setq previous (car tail) tail (cdr tail)))
          previous)
      (or (cadr (memq w windows)) (car windows)))))

(defun emacs-window-builtins--snapshot (node parent)
  "Copy NODE for a configuration, retaining its original identity."
  (let ((copy (emacs-window--copy-shallow node)))
    (setf (emacs-window-parent copy) parent
          (emacs-window-parameters copy)
          (cons (cons 'emacs-window-builtins--original node)
                (copy-alist (emacs-window-parameters node))))
    (unless (emacs-window-leaf-p node)
      (setf (emacs-window-children copy)
            (mapcar (lambda (child)
                      (emacs-window-builtins--snapshot child copy))
                    (emacs-window-children node))))
    copy))

(defun emacs-window-builtins--restore (copy parent)
  "Restore COPY into its original window with PARENT."
  (let ((node (cdr (assq 'emacs-window-builtins--original
                         (emacs-window-parameters copy)))))
    (if (not node)
        (emacs-window--copy-tree copy parent)
      (setf (emacs-window-buffer node) (emacs-window-buffer copy)
            (emacs-window-point node) (emacs-window-point copy)
            (emacs-window-start node) (emacs-window-start copy)
            (emacs-window-total-cols node) (emacs-window-total-cols copy)
            (emacs-window-total-lines node) (emacs-window-total-lines copy)
            (emacs-window-top-line node) (emacs-window-top-line copy)
            (emacs-window-decoration-cols node) (emacs-window-decoration-cols copy)
            (emacs-window-leaf-p node) (emacs-window-leaf-p copy)
            (emacs-window-direction node) (emacs-window-direction copy)
            (emacs-window-deleted-p node) nil
            (emacs-window-parent node) parent
            (emacs-window-parameters node)
            (copy-alist (cdr (emacs-window-parameters copy)))
            (emacs-window-children node)
            (mapcar (lambda (child)
                      (emacs-window-builtins--restore child node))
                    (emacs-window-children copy)))
      node)))

;; Load screen-row scanning on demand.
(autoload 'emacs-window-builtins--batch-scroll "scroll/emacs-window-batch-scroll")
(autoload 'emacs-window-builtins--batch-motion-scan "scroll/emacs-window-batch-scroll")
(autoload 'emacs-window-builtins--batch-screen-row "scroll/emacs-window-batch-scroll")
(autoload 'emacs-window-builtins--batch-scroll-width "scroll/emacs-window-batch-scroll")

(autoload 'emacs-window-builtins--line-scroll-height "scroll/emacs-window-batch-scroll")
(autoload 'emacs-window-builtins--line-scroll-margin "scroll/emacs-window-batch-scroll")

(defvar scroll-preserve-screen-position nil)
;; An init form makes this a global special instead of adding a lexical
;; declaration to the bootstrap bundle's subsequent closures.
(defvar emacs-window-builtins--terminal-word-wrap nil
  "Non-nil when screen-line motion follows terminal word boundaries.")

(defun emacs-window-builtins--terminal-word-wrap-p (window)
  (and (not noninteractive) (bound-and-true-p word-wrap)
       (not (display-graphic-p (window-frame window)))))

(defun emacs-window-builtins--gui-rows-p (window)
  "Whether the GUI layout can list the screen rows of WINDOW."
  (and (fboundp 'emacs-redisplay--gui-rows-p)
       (emacs-redisplay--gui-rows-p window)))

(defun emacs-window-builtins--gui-rows (window start lines)
  "Return (ROW-STARTS . END) for LINES visible lines from START in WINDOW.
The current buffer must be WINDOW's.  An empty last line is a row too."
  (let* ((end (or (emacs-redisplay--move-by-visible-lines
                   (current-buffer) start lines)
                  (point-max)))
         (rows (and (< start end)
                    (emacs-redisplay--screen-row-starts window start end))))
    (when (and (= end (point-max))
               (or (= start end)
                   (and (eq (char-before end) ?\n) (not (invisible-p (1- end))))))
      (setq rows (nconc rows (list end))))
    (cons rows end)))

(defvar emacs-window-builtins--shared-rows nil
  "The first (ROW-STARTS . END) of the current scroll command, or nil.
Laying out rows costs as much as painting them, so one command does it once.")

(defun emacs-window-builtins--gui-row-motion (position count window)
  "Move POSITION by COUNT screen rows of WINDOW's current buffer.
Return (ROW-START . ROWS-MOVED)."
  (let* ((line (emacs-window-builtins--visible-line-start position t))
         (lines (if (< count 0) 1 (1+ (min count 64))))
         (shared (memql line (car emacs-window-builtins--shared-rows)))
         (chunk (if shared
                    (cons shared (cdr emacs-window-builtins--shared-rows))
                  (emacs-window-builtins--gui-rows window line lines)))
         (rows (car chunk)) (end (cdr chunk))
         (before nil) (here line) (moved 0))
    ;; BEFORE holds the rows above HERE, nearest first.
    (while (and rows (<= (car rows) position))
      (unless (= (car rows) here) (push here before))
      (setq here (pop rows)))
    (if (< count 0)
        (while (and (> moved count) (or before (> line (point-min))))
          (unless before
            (let ((start (or (emacs-redisplay--move-by-visible-lines
                              (current-buffer) line (- (1+ (min 64 (- moved count)))))
                             (point-min))))
              (setq start (emacs-window-builtins--visible-line-start start t))
              (when (>= start line) (setq start (point-min)))
              (dolist (row (and (< start line)
                                (emacs-redisplay--screen-row-starts window start line)))
                (push row before))
              (setq line start)))
          (when before (setq here (pop before) moved (1- moved))))
      (while (and (< moved count) (or rows (< end (point-max))))
        (unless rows
          (setq chunk (emacs-window-builtins--gui-rows window end (min 64 (- count moved)))
                rows (car chunk) end (cdr chunk)))
        (when rows (setq here (pop rows) moved (1+ moved))))
      (when (< moved count) (setq here (point-max))))
    (cons here moved)))

(defun emacs-window-builtins--gui-motion-scan (position rows window)
  "Move POSITION by display ROWS in WINDOW and return (POSITION . ROWS-MOVED)."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (if (emacs-window-builtins--gui-rows-p window)
          (emacs-window-builtins--gui-row-motion position rows window)
        (goto-char position)
        (let ((moved (vertical-motion rows window)))
          (cons (point) moved))))))

(defun emacs-window-builtins--gui-screen-row (start position window limit)
  "Return POSITION's display row from START in WINDOW, bounded by LIMIT."
  (let ((sign (if (< position start) -1 1))
        (from (min position start))
        (target (max position start))
        (count 0))
    (with-current-buffer (window-buffer window)
      (save-excursion
        (if (emacs-window-builtins--gui-rows-p window)
            (let* ((line (emacs-window-builtins--visible-line-start from t))
                   (chunk (emacs-window-builtins--gui-rows window line (1+ limit)))
                   (rows (car chunk)))
              (when (consp emacs-window-builtins--shared-rows)
                (setq emacs-window-builtins--shared-rows chunk))
              (while (and rows (<= (car rows) from)) (setq rows (cdr rows)))
              (while (and rows (< count limit) (<= (car rows) target))
                (setq rows (cdr rows) count (1+ count))))
          (goto-char from)
          (while (and (< count limit) (< (point) target))
            (let ((old (point)))
              (vertical-motion 1 window)
              (if (= old (point)) (setq count limit) (setq count (1+ count))))))
        (* sign count)))))

(defun emacs-window-builtins--visible-line-start (position &optional always)
  "Return POSITION, moved to a visible line start when it is hidden.
A visible position may start a continuation row and stays as it is, unless
ALWAYS is non-nil.  A newline that is hidden does not end a visible line."
  (if (not (or always (invisible-p position)))
      position
    (save-excursion
      (let ((minimum (point-min)) (start nil))
        (while (not start)
          (if (and (< position (point-max)) (invisible-p position))
              (let ((run (previous-single-char-property-change
                          (1+ position) 'invisible nil minimum)))
                (if (<= run minimum)
                    (setq start minimum)
                  (setq position (1- run))))
            (goto-char position)
            (setq position (line-beginning-position))
            (if (and (> position minimum) (invisible-p (1- position)))
                (setq position (1- position))
              (setq start position))))
        start))))

(defun emacs-window-builtins--screen-rows-p (window margin)
  "Whether WINDOW scrolls by GUI screen rows; MARGIN is its scroll margin.
Hidden lines take no row and a long line takes several."
  (and (not noninteractive)
       (display-graphic-p (window-frame window))
       (or (> margin 0) (not (emacs-window--margins window)))))

(defun emacs-window-builtins--scroll-with-margin
    (window amount height margin preserve &optional page)
  "Scroll WINDOW by AMOUNT rows, keeping point inside MARGIN.
With PAGE, AMOUNT stands for that many rows of the default height."
  (let* ((emacs-window-builtins--shared-rows (list nil))
         (old-start (max (point-min) (min (point-max) (emacs-window-start window))))
         (previous (point))
         (row (emacs-window-builtins--gui-screen-row old-start previous window height))
         (start (if (and (<= old-start previous) (< row height))
                    old-start
                  (car (emacs-window-builtins--gui-motion-scan
                        previous (- (/ height 2)) window))))
         (tall (and page (emacs-redisplay--pixel-rows
                          window start (if (< amount 0) (1+ height) 0)
                          (if (< amount 0) 1 (1+ height)))))
         (pixels (* (abs amount) (emacs-frame-frame-char-height)))
         (new-start (emacs-window-builtins--visible-line-start
                     (cond ((null tall)
                            (car (emacs-window-builtins--gui-motion-scan
                                  start amount window)))
                           ((< amount 0)
                            ;; GNU 31.1 gives up a row that overshoots by
                            ;; more than two thirds of a default one.
                            (emacs-redisplay--pixel-start-above
                             tall pixels
                             (/ (* 2 (emacs-frame-frame-char-height)) 3)))
                           (t (emacs-redisplay--pixel-start-below tall pixels)))))
         (height (if (or preserve (< amount 0))
                     (emacs-redisplay--full-row-count window new-start height)
                   height))
         (bottom-row (- height margin 1)))
    (emacs-window--check-scroll-edge start new-start amount (point-max))
    (cond
     (preserve
      (let ((column (- (current-column)
                       (save-excursion
                         (goto-char (car (emacs-window-builtins--gui-motion-scan
                                          previous 0 window)))
                         (current-column)))))
        (goto-char (car (emacs-window-builtins--gui-motion-scan
                         new-start (max margin (min row bottom-row)) window)))
        (move-to-column (+ (current-column) column))))
     ((> amount 0)
      (let ((top (car (emacs-window-builtins--gui-motion-scan new-start margin window))))
        (when (< previous top) (goto-char top))))
     ((< amount 0)
      (let* ((limit (1+ bottom-row))
             (bottom (emacs-window-builtins--gui-motion-scan new-start limit window)))
        (when (and (= (cdr bottom) limit) (>= previous (car bottom)))
          (goto-char (car (emacs-window-builtins--gui-motion-scan
                           (car bottom) -1 window)))))))
    (setf (emacs-window-start window) new-start
          (emacs-window-point window) (point))
    nil))

(defun emacs-window-builtins--scroll-current (window arg direction)
  "Scroll WINDOW, which displays the current buffer."
  (let* ((emacs-window-builtins--terminal-word-wrap
          (emacs-window-builtins--terminal-word-wrap-p window))
         (line-scroll (or noninteractive emacs-window-builtins--terminal-word-wrap))
         (height (if line-scroll
                     (emacs-window-builtins--line-scroll-height window)
                   (window-body-height window)))
         (margin (if (and (not line-scroll)
                          (bound-and-true-p scroll-margin)
                          (display-graphic-p (window-frame window)))
                     (emacs-window-builtins--line-scroll-margin height)
                   0))
         (whole (or (null arg) (eq arg '-)))
         (amount (if whole
                     (* (if arg (- direction) direction)
                        (emacs-window--scroll-page-lines height))
                   (* direction (prefix-numeric-value arg)))))
    (cond
     (line-scroll
      (emacs-window-builtins--batch-scroll window amount height whole))
     ((and (/= amount 0) (emacs-window-builtins--screen-rows-p window margin))
      (emacs-window-builtins--scroll-with-margin
       window amount height margin
       (and scroll-preserve-screen-position
            (or whole (not (eq scroll-preserve-screen-position t))))
       whole))
     (t
      (let* ((start (max (point-min) (min (point-max) (emacs-window-start window))))
             (new-start
              (if (emacs-window--margins window)
                  (car (emacs-window-builtins--batch-motion-scan
                        start amount (emacs-window-builtins--batch-scroll-width window)))
                (save-excursion
                  (goto-char start)
                  (forward-line amount)
                  (point)))))
        (emacs-window--check-scroll-edge start new-start amount (point-max))
        (setf (emacs-window-start window) new-start)
        (when (< (point) new-start) (goto-char new-start))
        (setf (emacs-window-point window) (point))
        nil)))))

(defun emacs-window-builtins--scroll (arg direction)
  "Scroll the selected window by ARG lines in DIRECTION."
  (let* ((window (selected-window))
         (buffer (emacs-window-buffer window)))
    (cond
     ((nelisp-ec-buffer-p buffer) (emacs-window--scroll window arg direction))
     ((eq (current-buffer) buffer)
      (emacs-window-builtins--scroll-current window arg direction))
     (t
      (save-excursion
        (set-buffer buffer)
        (emacs-window-builtins--scroll-current window arg direction))))))

;;;; --- predicates ------------------------------------------------------

(when (emacs-window-builtins--install-function-p 'windowp)
  (defalias 'windowp #'emacs-window-windowp))

(when (emacs-window-builtins--install-function-p 'window-live-p)
  (defalias 'window-live-p #'emacs-window-window-live-p))

(when (emacs-window-builtins--install-function-p 'window-valid-p)
  (defun window-valid-p (window)
    "Return non-nil if WINDOW is a live or internal model window."
    (and (emacs-window-p window)
         (not (emacs-window-deleted-p window)))))

(when (emacs-window-builtins--install-function-p 'window-parent)
  (defun window-parent (&optional window)
    "Return WINDOW's parent window, or nil for a root window."
    (let ((w (or window (selected-window))))
      (unless (window-valid-p w)
        (signal 'wrong-type-argument (list 'window-valid-p w)))
      (emacs-window-parent w))))

;;;; --- accessors -------------------------------------------------------

(when (emacs-window-builtins--install-function-p 'selected-window)
  (defalias 'selected-window #'emacs-window-selected-window))

(when (emacs-window-builtins--install-function-p 'frame-selected-window)
  (defun frame-selected-window (&optional frame-or-window)
    "Return the selected window of FRAME-OR-WINDOW's frame."
    (let* ((target (or frame-or-window (selected-frame)))
           (frame (if (window-valid-p target)
                      (window-frame target)
                    (emacs-window-builtins--frame target))))
      (or (and (emacs-frame-p frame)
               (cdr (assq 'selected-window (emacs-frame-parameters frame))))
          (if (eq frame (selected-frame))
              (emacs-window-selected-window)
            (frame-first-window frame))))))

(when (emacs-window-builtins--install-function-p 'window-list)
  (defun window-list (&optional frame minibuf window)
    "Return FRAME's live windows in cyclic order starting with WINDOW."
    (when (and frame (not (framep frame)))
      (error "Window is on a different frame"))
    (let* ((frame (emacs-window-builtins--frame frame))
           (w (emacs-window-builtins--window
               (or window (and (emacs-window-builtins--frame-live-p frame)
                               (frame-selected-window frame))) t))
           (root (and (emacs-frame-p frame) (emacs-frame-root-window frame))))
      (cond
       ((and (eq w root) (window-live-p w) (not (window-minibuffer-p w))
             (not (or (eq minibuf t) (and (null minibuf) (active-minibuffer-window)))))
        (list w))
       (t
        ;; `window-frame' answers with the public frame object; compare the
        ;; same canonical owner this bridge resolved FRAME to.
        (unless (eq frame (emacs-window-builtins--frame (window-frame w)))
          (error "Window is on a different frame"))
        (emacs-window-builtins--window w)
        (emacs-window-builtins--rotate
         (emacs-window-builtins--frame-windows frame minibuf) w))))))

(when (emacs-window-builtins--install-function-p 'window-list-1)
  (defun window-list-1 (&optional window minibuf all-frames)
    "Return live windows selected by ALL-FRAMES, starting with WINDOW."
    (let* ((w (emacs-window-builtins--window window))
           (frame (emacs-window-builtins--frame (window-frame w)))
           (frames (cond ((or (eq all-frames t)
                              (eq all-frames 'visible)
                              (eq all-frames 0))
                          (mapcar #'emacs-window-builtins--frame
                                  (frame-list)))
                         ((framep all-frames)
                          (list (emacs-window-builtins--frame all-frames)))
                         (t (list frame))))
           windows minibuffers)
      (dolist (f frames)
        (when (and (emacs-window-builtins--frame-live-p f)
                   (or (not (memq all-frames '(visible 0)))
                       (if (eq all-frames 'visible)
                           (eq (frame-visible-p f) t)
                         (frame-visible-p f))))
          (let* ((leaves (emacs-window-builtins--frame-windows f minibuf))
                 (mini (minibuffer-window f)))
            (dolist (leaf leaves)
              (unless (and (eq leaf mini) (memq leaf minibuffers))
                (when (eq leaf mini)
                  (setq minibuffers (cons leaf minibuffers)))
                (setq windows (cons leaf windows)))))))
      (emacs-window-builtins--rotate (nreverse windows) w))))

(when (emacs-window-builtins--install-function-p 'next-window)
  (defun next-window (&optional window minibuf _all-frames)
    "Return the next live window in cyclic order."
    (emacs-window-builtins--cycle window minibuf nil)))

(when (emacs-window-builtins--install-function-p 'previous-window)
  (defun previous-window (&optional window minibuf _all-frames)
    "Return the previous live window in cyclic order."
    (emacs-window-builtins--cycle window minibuf t)))

(when (emacs-window-builtins--install-function-p 'window-buffer)
  (defun window-buffer (&optional window)
    "Return WINDOW's buffer, or nil for an internal or deleted window."
    (let ((w (or window (and emacs-window--root emacs-window--selected))))
      ;; A live leaf record with a buffer: slot 2 is leaf-p, 3 the buffer,
      ;; 12 deleted-p.  Everything else takes the accessor path.
      (or (and (recordp w) (eq (aref w 0) 'emacs-window)
               (aref w 2) (not (aref w 12)) (aref w 3))
          (let ((w (emacs-window-builtins--window window t)))
            (when (window-live-p w)
              (emacs-window-window-buffer w)))))))

(when (emacs-window-builtins--install-function-p 'one-window-p)
  (defalias 'one-window-p #'emacs-window-one-window-p))

(when (emacs-window-builtins--install-function-p 'get-buffer-window)
  (defun get-buffer-window (&optional buffer-or-name _all-frames)
    "Return a window displaying BUFFER-OR-NAME, or nil."
    (let ((buffer (cond
                   ((null buffer-or-name) (current-buffer))
                   ((nelisp-ec-buffer-p buffer-or-name) buffer-or-name)
                   (t (or (get-buffer buffer-or-name)
                          (and (stringp buffer-or-name)
                               (cdr (assoc buffer-or-name nelisp-ec--buffers)))))))
          (windows (emacs-window--all-leaves))
          found)
      (while (and buffer windows (not found))
        (when (eq buffer (emacs-window-buffer (car windows)))
          (setq found (car windows)))
        (setq windows (cdr windows)))
      found)))

(when (emacs-window-builtins--install-function-p 'get-buffer-window-list)
  (defalias 'get-buffer-window-list #'emacs-window-get-buffer-window-list))

(when (emacs-window-builtins--install-function-p 'window-height)
  (defalias 'window-height #'emacs-window-window-height))

(when (emacs-window-builtins--install-function-p 'window-width)
  (defalias 'window-width #'emacs-window-window-width))

(when (emacs-window-builtins--install-function-p 'window-body-height)
  (defun emacs-window-builtins--line-shown-p (window buffer variable)
    "Non-nil if WINDOW on BUFFER shows the line VARIABLE formats."
    (let ((parameter (emacs-window-window-parameter window variable)))
      (and (not (eq parameter 'none))
           (or parameter (buffer-local-value variable buffer))
           t)))

  (defun window-body-height (&optional window pixelwise)
    "Return live WINDOW's body height in lines or pixels."
    (let* ((w (emacs-window-builtins--window window))
           (lines (emacs-window-total-lines w))
           ;; Not `window-minibuffer-p' first: it is nil for the echo area's
           ;; window while startup paints its message, which then got the
           ;; body height of a text window and was not painted.
           (mini (eq w (minibuffer-window)))
           (tab (emacs-window--tab-line-rows w))
           (pixels-p (and pixelwise (not (eq pixelwise 'remap))))
           (frame (window-frame w)))
      ;; Graphic and terminal frames paint the same rows: the text area is
      ;; what the mode line, header line and tab line leave.
      (if (and (not mini) (not noninteractive)
               (fboundp 'emacs-redisplay--header-line-enabled-p)
               ;; The XCB test is the cheaper one.
               (or (and (fboundp 'emacs-redisplay--window-xcb-p)
                        (emacs-redisplay--window-xcb-p w))
                   (not (display-graphic-p frame))))
          (let* ((buffer (emacs-window-window-buffer w))
                 (mode (if (and (> lines 1) emacs-redisplay-paint-mode-line-p
                                (emacs-redisplay--mode-line-format buffer w))
                           1 0))
                 (header (if (and (> lines (+ tab mode 1))
                                  (emacs-redisplay--header-line-enabled-p buffer w))
                             1 0))
                 (row-height (frame-char-height frame))
                 (tab-metric (and (> tab 0)
                                  (emacs-window-window-parameter
                                   w 'emacs-redisplay-tab-line-height)))
                 (extra-tab-pixels (if (eql (car-safe tab-metric) row-height)
                                       (- (cdr tab-metric) row-height) 0))
                 (pixels (max 1 (- (* (max 1 (- lines mode tab header)) row-height)
                                   extra-tab-pixels))))
            (if pixels-p pixels (max 1 (/ pixels row-height))))
        ;; A batch window loses its mode and header lines only if it has them.
        (let* ((buffer (emacs-window-window-buffer w))
               (mode (if (and (not mini) (> lines 1)
                              (emacs-window-builtins--line-shown-p
                               w buffer 'mode-line-format))
                         1 0))
               (header (if (and (not mini) (> lines (+ mode tab 1))
                                (emacs-window-builtins--line-shown-p
                                 w buffer 'header-line-format))
                           1 0))
               (height (max 1 (- lines mode header tab))))
          (if pixels-p (* height (frame-char-height frame)) height))))))

(defvar nelisp-gui-pango-left-fringe)
(defvar nelisp-gui-pango-right-fringe)
(defvar nelisp-gui-pango-margin)
(declare-function emacs-frame-frame-pixel-width "emacs-frame")
(declare-function emacs-frame-frame-char-width "emacs-frame")
(declare-function nelisp-gui-pango--window-geometry "nelisp-gui-pango")
(declare-function nelisp-gui-pango--current-frame "nelisp-gui-pango")
(declare-function nelisp-gui-pango--frame-internal-border-width "nelisp-gui-pango")
(declare-function nelisp-gui-scrollbar-width "nelisp-gui-scrollbar")

(defun emacs-window-builtins--beside-p (w)
  "Whether another window shares W's rows: some split above W is side by side."
  (let ((node (emacs-window-parent w)) (found nil))
    (while (and node (not found))
      (setq found (eq (emacs-window-direction node) 'horizontal)
            node (emacs-window-parent node)))
    found))

(defun emacs-window-builtins--body-width (w)
  "Return (COLUMNS . PIXELS) of live window W's body, computed afresh.
A window as wide as the frame has its columns.  In a side-by-side split a
graphic window has the text width its painter leaves after the fringes and
the scroll bar, and a terminal window left of another gives its last column
to the vertical divider."
  (let ((frame (window-frame w)))
    (if (not (or (emacs-window-builtins--beside-p w)
                 (and emacs-window--any-decoration
                      (not (eql (emacs-window--decoration-excess w) 0)))))
        (let ((cols (emacs-window-window-width w)))
          (cons cols (* cols (frame-char-width frame))))
      (let* ((gui-frame (and (not noninteractive)
                             (fboundp 'nelisp-gui-pango--window-geometry)
                             (fboundp 'nelisp-gui-pango--current-frame)
                             (fboundp 'emacs-redisplay--window-xcb-p)
                             (emacs-redisplay--window-xcb-p w)
                             (nelisp-gui-pango--current-frame)))
             (text-pixels
              (and gui-frame
                   (let ((geometry (ignore-errors
                                     (nelisp-gui-pango--window-geometry
                                      w gui-frame))))
                     (and geometry
                          ;; The display margins are not part of the body.
                          (- (plist-get geometry :text-right)
                             (plist-get geometry :text-left)
                             (* (emacs-frame-frame-char-width gui-frame)
                                (+ (or (car (emacs-window--margins w)) 0)
                                   (or (cdr (emacs-window--margins w)) 0)))))))))
        (if (and (integerp text-pixels) (> text-pixels 0))
            ;; The painter's own cell width, as its rows wrap by it.
            (cons (max 1 (/ text-pixels
                            (max 1 (emacs-frame-frame-char-width gui-frame))))
                  text-pixels)
          (let ((cols (if (and (not noninteractive)
                               (not (display-graphic-p frame))
                               (< (nth 2 (emacs-window-window-edges w))
                                  (frame-width frame)))
                          (max 1 (1- (emacs-window-window-width w)))
                        (emacs-window-window-width w))))
            (cons cols (* cols (frame-char-width frame)))))))))

(defun emacs-window-builtins--body-width-cached (window pixelwise)
  "Return live WINDOW's body width in columns, or pixels when PIXELWISE.
The width is kept in the window with the layout tick
\(`emacs-window--layout-tick'), the window's column count (which
`set-window-margins' changes without a layout tick) and the fringe and
margin settings it was computed under; packages ask for it many times per
command."
  (let* ((w (emacs-window-builtins--window window))
         ;; W is a checked live window: read its parameter directly.
         (cache (cdr (assq 'emacs-window-builtins--body-width
                           (emacs-window-parameters w))))
         (width
          (if (and cache
                   ;; A vector of another shape is from an older build.
                   (eql (length cache) 7)
                   (eq (aref cache 0) emacs-window--layout-tick)
                   (eq (aref cache 1) noninteractive)
                   (eql (aref cache 2) (bound-and-true-p nelisp-gui-pango-left-fringe))
                   (eql (aref cache 3) (bound-and-true-p nelisp-gui-pango-right-fringe))
                   (eql (aref cache 4) (bound-and-true-p nelisp-gui-pango-margin))
                   (eql (aref cache 6) (emacs-window-window-width w)))
              (aref cache 5)
            (let ((fresh (emacs-window-builtins--body-width w)))
              (emacs-window-set-window-parameter
               w 'emacs-window-builtins--body-width
               (vector emacs-window--layout-tick noninteractive
                       (bound-and-true-p nelisp-gui-pango-left-fringe)
                       (bound-and-true-p nelisp-gui-pango-right-fringe)
                       (bound-and-true-p nelisp-gui-pango-margin)
                       fresh
                       (emacs-window-window-width w)))
              fresh))))
    (if (and pixelwise (not (eq pixelwise 'remap)))
        (cdr width)
      (car width))))

(when (emacs-window-builtins--install-function-p 'window-body-width)
  (defun window-body-width (&optional window pixelwise)
    "Return the width of WINDOW's text area."
    (let ((w (emacs-window-builtins--window window)))
      ;; A window no split puts beside another has its columns, as
      ;; `emacs-window-builtins--body-width' computes first; only side by side
      ;; windows need the painter's geometry, which the cache keeps.
      (if (or (emacs-window-builtins--beside-p w)
              (and emacs-window--any-decoration
                      (not (eql (emacs-window--decoration-excess w) 0))))
          (emacs-window-builtins--body-width-cached w pixelwise)
        (let ((cols (emacs-window-window-width w)))
          (if (and pixelwise (not (eq pixelwise 'remap)))
              (* cols (frame-char-width (window-frame w)))
            cols))))))

(when (emacs-window-builtins--install-function-p 'window-max-chars-per-line)
  (defun window-max-chars-per-line (&optional window _face)
    "Phase 11 polyfill: maximum display columns for WINDOW."
    (max 1 (window-body-width window))))

(when (emacs-window-builtins--install-function-p 'window-start)
  (defun window-start (&optional window)
    "Return live WINDOW's cached first displayed buffer position."
    (emacs-window-start (emacs-window-builtins--window window))))

(when (emacs-window-builtins--install-function-p 'window-end)
  (defun window-end (&optional window update)
    "Return the position at which display ends in live WINDOW.
Batch windows have an initial end distance of zero from the buffer end."
    (let* ((w (emacs-window-builtins--window window))
           (buffer (window-buffer w)))
      (if (and noninteractive
               (null (emacs-window-window-parameter w 'emacs-redisplay-window-end)))
          (1+ (if (nelisp-ec-buffer-p buffer)
                  (nelisp-ec-buffer-size buffer)
                (buffer-size buffer)))
        (emacs-window-window-end w update)))))

(when (emacs-window-builtins--install-function-p 'window-point)
  (defun window-point (&optional window)
    "Return live WINDOW's point, using buffer point for the selected window."
    (let ((w (emacs-window-builtins--window window)))
      (if (eq w (selected-window))
          ;; As in GNU, the point of the window's buffer, whichever buffer
          ;; is current.
          (let ((buffer (window-buffer w)))
            (cond ((eq buffer (current-buffer)) (point))
                  ((and (bufferp buffer) (buffer-live-p buffer))
                   (with-current-buffer buffer (point)))
                  (t (emacs-window-point w))))
        (emacs-window-point w)))))

(when (emacs-window-builtins--install-function-p 'window-parameter)
  (defun window-parameter (window parameter)
    "Return WINDOW's PARAMETER, including for internal or deleted windows."
    (cdr (assq parameter
               (emacs-window-parameters
                (emacs-window-builtins--window window t))))))

(when (emacs-window-builtins--install-function-p 'window-prev-buffers)
  (defun window-prev-buffers (&optional window)
    "Return live WINDOW's previous buffer history."
    (window-parameter (emacs-window-builtins--window window) 'prev-buffers)))

(when (emacs-window-builtins--install-function-p 'window-next-buffers)
  (defun window-next-buffers (&optional window)
    "Return live WINDOW's next buffer history."
    (window-parameter (emacs-window-builtins--window window) 'next-buffers)))

;;;; --- mutation --------------------------------------------------------

(when (emacs-window-builtins--install-function-p 'set-window-buffer)
  (defun set-window-buffer (window buffer-or-name &optional keep-margins)
    "Make live WINDOW display BUFFER-OR-NAME and return nil."
    (let* ((w (emacs-window-builtins--window window))
           (buffer (if (nelisp-ec-buffer-p buffer-or-name) buffer-or-name
                     (or (get-buffer buffer-or-name)
                         (and (stringp buffer-or-name)
                              (cdr (assoc buffer-or-name nelisp-ec--buffers)))))))
      (if (nelisp-ec-buffer-p buffer)
          (emacs-window-set-window-buffer w buffer keep-margins)
        (unless (buffer-live-p buffer)
          (signal 'wrong-type-argument (list 'bufferp buffer)))
        (let ((old (emacs-window-buffer w)))
          (when (and (eq (window-dedicated-p w) t)
                     (not (eq old buffer)))
            (error "Window is dedicated to %s"
                   (emacs-window--dedicated-buffer-quote
                    (buffer-name old))))
          (unless (eq old buffer)
            (when (window-dedicated-p w)
              (set-window-dedicated-p w nil))
            (when (buffer-live-p old)
              (set-window-prev-buffers
               w (cons (list old (emacs-window-start w)
                             ;; The selected window's point is the point of
                             ;; its buffer (GNU `record-window-buffer').
                             (if (eq w (emacs-window-selected-window))
                                 (with-current-buffer old (point))
                               (emacs-window-point w)))
                       (assq-delete-all old (window-prev-buffers w)))))
            (set-window-next-buffers w nil)
            (setf (emacs-window-buffer w) buffer
                  (emacs-window-point w) (with-current-buffer buffer (point))
                  (emacs-window-start w) (with-current-buffer buffer (point-min)))))
        (unless keep-margins
          (emacs-window--apply-buffer-margins w buffer)
          (emacs-window--apply-buffer-decorations w buffer))
        nil))))

(when (emacs-window-builtins--install-function-p 'set-window-point)
  (defun set-window-point (window pos)
    "Set WINDOW's point to POS, returning POS before clamping."
    (let* ((w (emacs-window-builtins--window window))
           (position (emacs-window-builtins--position pos))
           (buffer (window-buffer w)))
      (if (nelisp-ec-buffer-p buffer)
          (emacs-window-set-window-point w position)
        (with-current-buffer buffer
          (let ((clamped (max (point-min) (min (point-max) position))))
            (setf (emacs-window-point w) clamped)
            (when (eq w (selected-window)) (goto-char clamped)))))
      pos)))

(when (emacs-window-builtins--install-function-p 'set-window-start)
  (defalias 'set-window-start #'emacs-window-set-window-start))

(when (emacs-window-builtins--install-function-p 'set-window-parameter)
  (defun set-window-parameter (window parameter value)
    "Set WINDOW's PARAMETER to VALUE and return VALUE."
    (let* ((w (emacs-window-builtins--window window t))
           (entry (assq parameter (emacs-window-parameters w))))
      (if entry (setcdr entry value)
        (setf (emacs-window-parameters w)
              (cons (cons parameter value) (emacs-window-parameters w))))
      value)))

(when (emacs-window-builtins--install-function-p 'window-configuration-p)
  (defalias 'window-configuration-p #'emacs-window-configuration-p))

(when (emacs-window-builtins--install-function-p 'current-window-configuration)
  (defun current-window-configuration (&optional frame)
    "Return a snapshot of FRAME's current window configuration."
    (emacs-window-builtins--frame frame)
    (emacs-window--ensure-root)
    (emacs-window-configuration--make
     :root (emacs-window-builtins--snapshot emacs-window--root nil)
     :selected (emacs-window-id emacs-window--selected)
     :current (current-buffer))))

(when (emacs-window-builtins--install-function-p 'set-window-configuration)
  (defun set-window-configuration (configuration &optional _dont-set-frame
                                                 _dont-set-miniwindow)
    "Restore windows from CONFIGURATION and return t for a live frame."
    (unless (window-configuration-p configuration)
      (signal 'wrong-type-argument (list 'window-configuration-p configuration)))
    (emacs-window--layout-changed)
    ;; window.c: the configuration also holds the current buffer, and point
    ;; in it is not restored (`old_point' in Fset_window_configuration).
    (let* ((saved (emacs-window-configuration-current configuration))
           (current (and (buffer-live-p saved) saved))
           (old-point (and current (with-current-buffer current (point)))))
      (setq emacs-window--root
            (emacs-window-builtins--restore
             (emacs-window-configuration-root configuration) nil))
      (setq emacs-window--selected
            (or (emacs-window--find-by-id
                 emacs-window--root
                 (emacs-window-configuration-selected configuration))
                (car (emacs-window--all-leaves))))
      ;; window.c: a window whose saved buffer was killed shows another one.
      (dolist (w (emacs-window--all-leaves))
        (let ((buffer (emacs-window-buffer w)))
          (when (and (bufferp buffer) (not (buffer-live-p buffer)))
            (let ((other (other-buffer (current-buffer))))
              (setf (emacs-window-buffer w) other
                    (emacs-window-point w) (with-current-buffer other (point-min))
                    (emacs-window-start w) (with-current-buffer other (point-min)))))))
      ;; Restoring a configuration realizes terminal decorations even when
      ;; the saved tree is unchanged.  Its text height excludes the menu bar.
      (let ((frame (selected-frame)))
        (when (and noninteractive (emacs-frame-p frame)
                   (emacs-frame-builtins--terminal-p frame))
          (emacs-frame-builtins-layout-terminal
           frame (emacs-frame-builtins--frame-pixel-width frame)
           (- (emacs-frame-builtins--frame-pixel-height frame)
              (max 0 (or (frame-parameter frame 'menu-bar-lines) 1))))))
      ;; Select it as a new selection, so that its buffer takes the
      ;; restored window point.
      (let ((window emacs-window--selected))
        (setq emacs-window--selected nil)
        (emacs-window-select-window window))
      (when current
        (when (eq (emacs-window-window-buffer emacs-window--selected) current)
          (set-window-point emacs-window--selected old-point))
        (set-buffer current)
        (goto-char old-point))
      t)))

(when (emacs-window-builtins--install-function-p 'set-window-prev-buffers)
  (defun set-window-prev-buffers (window prev-buffers)
    "Set live WINDOW's previous buffer history to PREV-BUFFERS."
    (set-window-parameter (emacs-window-builtins--window window)
                          'prev-buffers prev-buffers)))

(when (emacs-window-builtins--install-function-p 'set-window-next-buffers)
  (defun set-window-next-buffers (window next-buffers)
    "Set live WINDOW's next buffer history to NEXT-BUFFERS."
    (set-window-parameter (emacs-window-builtins--window window)
                          'next-buffers next-buffers)))

(when (emacs-window-builtins--install-function-p 'select-window)
  (defun select-window (window &optional norecord)
    "Select live WINDOW and make its buffer current, returning WINDOW."
    (let* ((w (emacs-window-builtins--window window))
           (old (selected-window))
           (buffer (window-buffer w)))
      ;; The points are handed over there; reselecting the selected
      ;; window leaves its buffer's point alone.
      (emacs-window-select-window w norecord)
      (when (buffer-live-p buffer)
        (set-buffer buffer)
        (unless (eq w old)
          (goto-char (emacs-window-point w))))
      w)))

;;;; --- split / delete (Track V, 2026-05-04) ----------------------------

(when (emacs-window-builtins--install-function-p 'split-window)
  (defun split-window (&optional window size side)
    "Split live WINDOW, respecting the Emacs minimum window dimensions."
    (let* ((w (emacs-window-builtins--window window))
           (horizontal (memq side '(left right)))
           (total (if horizontal (emacs-window-total-cols w) (window-height w)))
           (minimum (if horizontal
                        (if (boundp 'window-min-width) window-min-width 10)
                      (if (boundp 'window-min-height) window-min-height 4))))
      (when (< total (* 2 minimum))
        (error "Window #<window %d on %s> too small for splitting"
               (emacs-window-id w) (buffer-name (window-buffer w))))
      (emacs-window-split-window w size side))))

(when (emacs-window-builtins--install-function-p 'split-window-below)
  (defun split-window-below (&optional size)
    "Phase 11 polyfill: split selected window into two stacked windows.
Bound to C-x 2 in `nemacs-main-keymap'."
    (interactive "P")
    (split-window nil size 'below)))

(when (emacs-window-builtins--install-function-p 'split-window-right)
  (defun split-window-right (&optional size)
    "Phase 11 polyfill: split selected window into two side-by-side windows.
Bound to C-x 3 in `nemacs-main-keymap'."
    (interactive "P")
    (split-window nil size 'right)))

(when (emacs-window-builtins--install-function-p 'split-window-vertically)
  (defalias 'split-window-vertically #'emacs-window-split-window-vertically))

(when (emacs-window-builtins--install-function-p 'split-window-horizontally)
  (defalias 'split-window-horizontally #'emacs-window-split-window-horizontally))

(when (emacs-window-builtins--install-function-p 'delete-window)
  (defun delete-window (&optional window)
    "Phase 11 polyfill: delete WINDOW (default = selected).
Bound to C-x 0 in `nemacs-main-keymap'."
    (interactive)
    (emacs-window-delete-window window)))

(when (emacs-window-builtins--install-function-p 'delete-other-windows)
  (defun delete-other-windows (&optional window)
    "Phase 11 polyfill: delete every window except WINDOW (default = selected).
Bound to C-x 1 in `nemacs-main-keymap'."
    (interactive)
    (emacs-window-delete-other-windows window)))

(when (emacs-window-builtins--install-function-p 'delete-windows-on)
  (defalias 'delete-windows-on #'emacs-window-delete-windows-on))

(when (emacs-window-builtins--install-function-p 'balance-windows)
  (defalias 'balance-windows #'emacs-window-balance-windows))

;;;; --- other-window (Track V) -----------------------------------------
;;
;; `emacs-window.el' has no direct `emacs-window-other-window'; we
;; build it from `next-window' + `select-window'.  COUNT is the number
;; of windows to skip (default 1, can be negative for backwards).
;; Wraps around at the ends.  ALL-FRAMES is accepted for API parity.

(defun emacs-window-other-window-impl (&optional count all-frames)
  "Bridge implementation of `other-window'.
COUNT defaults to 1; negative values walk backwards.  ALL-FRAMES is
accepted for API parity and ignored (= single-frame Phase 1)."
  (interactive "p")
  (let* ((n   (or count 1))
         (cur (emacs-window-selected-window))
         (forward-fn (lambda (w) (emacs-window-next-window w nil all-frames)))
         (back-fn    (lambda (w) (emacs-window-previous-window w nil all-frames)))
         (step (if (>= n 0) forward-fn back-fn))
         (steps (abs n))
         (target cur))
    (dotimes (_ steps)
      (setq target (funcall step target)))
    (when target
      (emacs-window-select-window target))
    target))

(when (emacs-window-builtins--install-function-p 'other-window)
  (defalias 'other-window #'emacs-window-other-window-impl))

;;;; --- display-buffer / pop-to-buffer (M3 display policy) --------------

(when (emacs-window-builtins--install-function-p 'display-buffer)
  (defalias 'display-buffer #'emacs-window-display-buffer))

(when (emacs-window-builtins--install-function-p 'pop-to-buffer)
  (defalias 'pop-to-buffer #'emacs-window-pop-to-buffer))

(when (emacs-window-builtins--install-function-p 'pop-to-buffer-same-window)
  (defalias 'pop-to-buffer-same-window #'emacs-window-pop-to-buffer))

(when (emacs-window-builtins--install-function-p 'switch-to-buffer-other-window)
  (defalias 'switch-to-buffer-other-window #'emacs-window-pop-to-buffer))

(when (emacs-window-builtins--install-function-p 'quit-window)
  (defun quit-window (&optional kill window)
    "Phase 11 polyfill: quit WINDOW, closing a popup or burying its buffer.
Bound to `q' in help/special-buffer keymaps."
    (interactive "P")
    (emacs-window-quit-window kill window)))

;;;; --- temp-buffer-window setup/show (T87) ------------------------------
;;
;; Supporting functions for `with-current-buffer-window' /
;; `with-temp-buffer-window' (macro bodies live in
;; `emacs-parity-shims.el', ported verbatim from host `window.el').
;; Ported from host `window.el' (Emacs 31.1) with two documented
;; single-frame-model simplifications:
;;
;;   1. `temp-buffer-window-setup' skips `(delete-all-overlays)' --
;;      that primitive does not exist anywhere on this runtime yet
;;      (neither `fboundp' nor `boundp'), and overlay lifecycle is
;;      outside this file's ownership; buffers this helper targets are
;;      freshly `get-buffer-create'd or reused temp buffers, so a
;;      leftover overlay is a cosmetic edge case, not a correctness
;;      blocker for the callers this closes the gap for.
;;   2. `temp-buffer-window-show' skips the `window-combination-limit'
;;      let-binding trick and the `temp-buffer-resize-mode' resize
;;      step -- both read variables that `emacs-stub-bulk.el' installs
;;      as nil-returning *functions*, not special variables (so
;;      referencing them as variables would signal `void-variable');
;;      the trick and the resize step are opt-in discretionary
;;      behavior that defaults off in real Emacs too, so omitting them
;;      changes nothing for the default configuration this runtime
;;      targets.
;;
;; Both hooks below are real (`run-hooks' is called with them), just
;; empty by default like host Emacs.

(unless (boundp 'temp-buffer-window-setup-hook)
  (defvar temp-buffer-window-setup-hook nil
    "Normal hook run by `with-temp-buffer-window' before buffer display.
This hook is run by `with-temp-buffer-window' with the buffer to be
displayed current."))

(unless (boundp 'temp-buffer-window-show-hook)
  (defvar temp-buffer-window-show-hook nil
    "Normal hook run by `with-temp-buffer-window' after buffer display.
This hook is run by `with-temp-buffer-window' with the buffer
displayed and current and its window selected."))

(when (emacs-window-builtins--install-function-p 'temp-buffer-window-setup)
  (defun temp-buffer-window-setup (buffer-or-name)
    "Set up temporary buffer specified by BUFFER-OR-NAME.
Return the buffer.  (Single-frame-model port -- see file commentary
for the `delete-all-overlays' simplification.)"
    (let ((old-dir default-directory)
          (buffer (get-buffer-create buffer-or-name)))
      (with-current-buffer buffer
        (kill-all-local-variables)
        (setq default-directory old-dir)
        (setq buffer-read-only nil)
        (setq buffer-file-name nil)
        (setq buffer-undo-list t)
        (let ((inhibit-read-only t)
              (inhibit-modification-hooks t))
          (erase-buffer)
          (run-hooks 'temp-buffer-window-setup-hook))
        buffer))))

(when (emacs-window-builtins--install-function-p 'temp-buffer-window-show)
  (defun temp-buffer-window-show (buffer &optional action)
    "Show temporary buffer BUFFER in a window.
Return the window showing BUFFER.  Pass ACTION as action argument to
`display-buffer'.  (Single-frame-model port -- see file commentary
for the `window-combination-limit' / `temp-buffer-resize-mode'
simplification.)"
    (let (window)
      (with-current-buffer buffer
        (set-buffer-modified-p nil)
        (setq buffer-read-only t)
        (goto-char (point-min))
        (setq window (display-buffer buffer action))
        (when window
          (setq minibuffer-scroll-window window)
          (set-window-hscroll window 0)
          (with-selected-window window
            (run-hooks 'temp-buffer-window-show-hook))))
      window)))

;;;; --- scroll / recenter / visibility (Doc 33 §4 item 9) ----------------
;;
;; Real buffer-line-based implementations (see `emacs-window.el').
;; These names are in `emacs-stub-bulk.el's nil-no-op list (or, for
;; `pos-visible-in-window-p', void entirely); this file loads first in
;; the standalone bootstrap, so the `(unless (fboundp ...))' guards
;; there defer to the real definitions installed here.

(defun emacs-window-builtins--recenter-pixel-start (window height margin arg)
  "Return the start for `recenter' with ARG if WINDOW has taller rows, or nil.
Only the middle and the lines from the bottom are measured in pixels; a line
from the top is a count of rows."
  (cond
   ((and (integerp arg) (>= arg 0)) nil)
   ((integerp arg)
    (emacs-redisplay--pixel-bottom-start
     window (point) height (min height (max (1+ margin) (- arg)))))
   (t (let ((rows (emacs-redisplay--pixel-rows window (point) (1+ (/ height 2)) 1)))
        (and rows (emacs-redisplay--pixel-start-above
                   rows (/ (* height (emacs-frame-frame-char-height)) 2)))))))

(when (emacs-window-builtins--install-function-p 'recenter)
  (defun recenter (&optional arg _redisplay)
    "Put point on screen line ARG of the selected window."
    (interactive "P")
    (let* ((w (emacs-window-builtins--window nil))
           (buffer (window-buffer w)))
      (when (and (bufferp buffer) (not (eq buffer (current-buffer))))
        (error "`recenter'ing a window that does not display current-buffer"))
      (if (nelisp-ec-buffer-p buffer)
          (emacs-window-recenter w arg)
        (with-current-buffer buffer
          (let* ((emacs-window-builtins--terminal-word-wrap
                  (emacs-window-builtins--terminal-word-wrap-p w))
                 (line-scroll (or noninteractive emacs-window-builtins--terminal-word-wrap))
                 (height (if line-scroll
                             (emacs-window-builtins--line-scroll-height w)
                           (window-body-height w)))
                 (margin (if (or line-scroll
                                 (and (bound-and-true-p scroll-margin)
                                      (display-graphic-p (window-frame w))))
                             (emacs-window-builtins--line-scroll-margin height)
                           0))
                 (line (if (integerp arg) arg (/ height 2)))
                 (row (max margin (min (- height margin 1)
                                  (if (< line 0) (+ height line) line)))))
            (setf (emacs-window-point w) (point)
                  (emacs-window-start w)
                  (if (or line-scroll (emacs-window--margins w)
                          (emacs-window-builtins--screen-rows-p w margin))
                      (if (and (not line-scroll)
                               (emacs-window-builtins--screen-rows-p w margin))
                          (emacs-window-builtins--visible-line-start
                           (or (emacs-window-builtins--recenter-pixel-start
                                w height margin arg)
                               (car (emacs-window-builtins--gui-motion-scan
                                     (point) (- row) w))))
                        (car (emacs-window-builtins--batch-motion-scan
                              (point) (- row) (emacs-window-builtins--batch-scroll-width w))))
                    (save-excursion (forward-line (- row)) (point))))))))
    nil))

(when (emacs-window-builtins--install-function-p 'scroll-up)
  (defun scroll-up (&optional arg)
    "Scroll the selected window upward ARG lines."
    (interactive "P")
    (emacs-window-builtins--scroll arg 1)))

(when (emacs-window-builtins--install-function-p 'scroll-down)
  (defun scroll-down (&optional arg)
    "Scroll the selected window downward ARG lines."
    (interactive "P")
    (emacs-window-builtins--scroll arg -1)))

(when (emacs-window-builtins--install-function-p 'scroll-up-command)
  (defalias 'scroll-up-command #'scroll-up))

(when (emacs-window-builtins--install-function-p 'scroll-down-command)
  (defalias 'scroll-down-command #'scroll-down))

(when (emacs-window-builtins--install-function-p 'pos-visible-in-window-p)
  (defun pos-visible-in-window-p (&optional pos window partially)
    "Return whether POS is displayed in live WINDOW."
    (let ((w (emacs-window-builtins--window window)))
      (unless (or (null pos) (eq pos t))
        (setq pos (emacs-window-builtins--position pos)))
      ;; A batch frame has no displayed glyph rows.
      (unless noninteractive
        (emacs-window-pos-visible-in-window-p pos w partially)))))

(defun emacs-window-builtins--root-start (root)
  "ROOT, or the window to start from when ROOT is the minibuffer window.
The minibuffer window is not in the tree: use the window selected before
it, or the frame's other selected window."
  (when (and root (emacs-window-window-parameter root 'minibuffer))
    (let ((before (and (fboundp 'minibuffer-selected-window)
                       (minibuffer-selected-window))))
      ;; Not `frame-selected-window': that asks for the first window, which
      ;; comes back here when the selected window is the minibuffer itself.
      (unless (and before (window-live-p before)
                   (not (emacs-window-window-parameter before 'minibuffer)))
        (setq before (car (emacs-window--all-leaves))))
      (when (and before (window-live-p before)
                 (not (emacs-window-window-parameter before 'minibuffer)))
        (setq root before))))
  root)

(when (emacs-window-builtins--install-function-p 'frame-root-window)
  (defun frame-root-window (&optional frame-or-window)
    "Return the internal root of FRAME-OR-WINDOW's live window tree."
    (let ((root (if (window-valid-p frame-or-window) frame-or-window
                  (let ((frame (emacs-window-builtins--frame frame-or-window)))
                    (or (and (emacs-frame-p frame)
                             (emacs-frame-root-window frame))
                          (and (or (eq frame (selected-frame))
                                   ;; The runtime frame/tab preload keeps a
                                   ;; legacy selected-frame alist beside the
                                   ;; shared XCB frame record.  Use the shared
                                   ;; owner identity for its implicit root.
                                   (and (emacs-frame-p frame)
                                        (fboundp 'emacs-frame-selected-frame)
                                        (eq frame (emacs-frame-selected-frame))))
                               (emacs-window-selected-window)))))))
      (setq root (emacs-window-builtins--root-start root))
      (while (emacs-window-parent root) (setq root (emacs-window-parent root)))
      root)))

(when (emacs-window-builtins--install-function-p 'fit-window-to-buffer)
  (defun fit-window-to-buffer (&optional window max-height min-height max-width min-width preserve-size)
    (interactive)
    (emacs-window-fit-window-to-buffer (emacs-window-builtins--window window)
                                      max-height min-height max-width min-width preserve-size)))
(when (emacs-window-builtins--install-function-p 'window-resize)
  (defun window-resize (window delta &optional horizontal ignore pixelwise)
    (setq window (or window (selected-window)))
    (unless (window-valid-p window)
      (signal 'wrong-type-argument (list 'window-valid-p window)))
    (emacs-window-window-resize window delta horizontal ignore pixelwise)))
(when (emacs-window-builtins--install-function-p 'shrink-window-if-larger-than-buffer)
  (defun shrink-window-if-larger-than-buffer (&optional window)
    (interactive)
    (emacs-window-shrink-window-if-larger-than-buffer (emacs-window-builtins--window window))))
(when (emacs-window-builtins--install-function-p 'window-text-pixel-size)
  (defun window-text-pixel-size (&optional window from to x-limit y-limit mode-lines ignore-line-at-end)
    (emacs-window-text-pixel-size (emacs-window-builtins--window window)
                                 from to x-limit y-limit mode-lines ignore-line-at-end)))

(defvar emacs-window-builtins--legacy-pixel-measurement nil)

(defun emacs-window-builtins--pixel-measurement
    (&optional window from to x-limit y-limit mode-lines ignore-line-at-end)
  "Measure native buffers with shared window semantics.
The transitional ec-buffer renderer includes its final empty glyph row;
retain its existing shaping provider for that buffer family."
  (let ((window (emacs-window-builtins--window window)))
    (if (and emacs-window-builtins--legacy-pixel-measurement
             (nelisp-ec-buffer-p (emacs-window-window-buffer window)))
        (funcall emacs-window-builtins--legacy-pixel-measurement
                 window from to x-limit y-limit mode-lines ignore-line-at-end)
      (emacs-window-text-pixel-size
       window from to x-limit y-limit mode-lines ignore-line-at-end))))

;; The pixel adapter retains its installation entry point. Preserve host
;; Emacs primitives and the existing legacy renderer's measurement contract.
(defun emacs-window-builtins--install-pixel-measurement ()
  "Route the realized pixel adapter through the owning buffer family."
  (when (fboundp 'nelisp--write-stdout-bytes)
    (unless (eq (symbol-function 'emacs-frame-pixels-window-text-size)
                (symbol-function 'emacs-window-builtins--pixel-measurement))
      (setq emacs-window-builtins--legacy-pixel-measurement
            (symbol-function 'emacs-frame-pixels-window-text-size)))
    (fset 'emacs-frame-pixels-window-text-size
          (symbol-function 'emacs-window-builtins--pixel-measurement))))
(if (featurep 'emacs-frame-pixels)
    (emacs-window-builtins--install-pixel-measurement)
  (eval-after-load 'emacs-frame-pixels #'emacs-window-builtins--install-pixel-measurement))

(defun emacs-window-builtins--pos-property-window
    (original position property &optional object)
  "Decode a shared window OBJECT at the position-property boundary.
The buffer property owner handles stickiness; the window shim supplies the
displayed buffer. GNU position properties use buffer-wide overlays even
when OBJECT is a window. Host Emacs already implements this variant."
  (if (emacs-window-p object)
      (let* ((window (progn (emacs-window--check-leaf object) object))
             (position (emacs-window-builtins--position position))
             (buffer (emacs-window-window-buffer window)))
        (funcall original position property buffer))
    (funcall original position property object)))

(defvar emacs-window-builtins--pos-property-original nil)

(defun emacs-window-builtins--install-pos-property-window ()
  "Install the native window-object bridge after its property provider."
  (when (and (fboundp 'nelisp--write-stdout-bytes) (fboundp 'get-pos-property))
    ;; Not advice: GNU's primitive keeps its own arglist and arity errors.
    (unless emacs-window-builtins--pos-property-original
      (setq emacs-window-builtins--pos-property-original
            (symbol-function 'get-pos-property))
      (fset 'get-pos-property
            (lambda (position property &optional object)
              (emacs-window-builtins--pos-property-window
               emacs-window-builtins--pos-property-original
               position property object))))))
(if (featurep 'emacs-cc-editfns-1)
    (emacs-window-builtins--install-pos-property-window)
  (eval-after-load 'emacs-cc-editfns-1 #'emacs-window-builtins--install-pos-property-window))

;; Font metrics for rows that mix the default font with a CJK fallback font.
;; They are here because this file comes from the runtime dump: every GUI start
;; loads nelisp-gui-pango.el and emacs-frame-pixels.el, and few need these.

(defvar nelisp-gui-pango-font)
(defvar nelisp-gui-pango-font-size)
(defvar nelisp-gui-pango-dpi)
(defvar nelisp-gui-pango-line-height)
(defvar nelisp-gui-pango--realized-font-size)
(declare-function nelisp-gui-pango--cached-frame-fontset-rules "nelisp-gui-pango"
                  (frame))
(declare-function nelisp-gui-pango--font-object-for-family-char "nelisp-gui-pango"
                  (family character))
(declare-function nelisp-gui-pango--layout-font-metrics "nelisp-gui-pango"
                  (family pixel-size weight style))
(declare-function emacs-redisplay--measure-cjk-pixel-font "emacs-redisplay" (char))

(defvar emacs-window-builtins--fallback-family-cache (make-hash-table :test #'equal)
  "The fallback family of a character, by character and default font.")

(defun emacs-window-builtins--fallback-family (char)
  "Return the family that shows the CJK CHAR, or nil if the default font does.
Unlike `emacs-redisplay--measure-pixel-font' this also works outside a paint."
  (let* ((rules (condition-case nil
                    (nelisp-gui-pango--cached-frame-fontset-rules (selected-frame))
                  (error nil)))
         (key (list char nelisp-gui-pango-font nelisp-gui-pango-font-size rules))
         (cached (gethash key emacs-window-builtins--fallback-family-cache 'missing)))
    (if (not (eq cached 'missing))
        cached
      (let* ((font (nelisp-gui-pango--font-object-for-family-char
                    nelisp-gui-pango-font char))
             (family
              (or (and rules
                       (fboundp 'emacs-cc-fontset-1--family-for-char-in-rules)
                       (emacs-cc-fontset-1--family-for-char-in-rules char rules))
                  (and (not (and font (equal (font-get font :family)
                                             nelisp-gui-pango-font)))
                       (cdr-safe (emacs-redisplay--measure-cjk-pixel-font char))))))
        (when (>= (hash-table-count emacs-window-builtins--fallback-family-cache) 1024)
          (clrhash emacs-window-builtins--fallback-family-cache))
        (puthash key family emacs-window-builtins--fallback-family-cache)))))

(defvar emacs-window-builtins--family-row-height-cache (make-hash-table :test #'equal))

(defun emacs-window-builtins--row-height-with-family (family)
  "Return GNU's height of a row that mixes the default font with FAMILY.
It is the larger ascent plus the larger descent of the two fonts."
  (let* ((size (or nelisp-gui-pango--realized-font-size nelisp-gui-pango-font-size))
         (key (list family nelisp-gui-pango-font size nelisp-gui-pango-dpi
                    nelisp-gui-pango-line-height)))
    (or (gethash key emacs-window-builtins--family-row-height-cache)
        (let* ((own (nelisp-gui-pango--layout-font-metrics
                     nelisp-gui-pango-font size 400 0))
               (other (nelisp-gui-pango--layout-font-metrics family size 400 0))
               (ascent (round (nth 2 own)))
               (other-ascent (round (nth 2 other)))
               (total (+ (max ascent other-ascent)
                         (max (- (nth 1 own) ascent)
                              (- (nth 1 other) other-ascent)))))
          (puthash key (+ nelisp-gui-pango-line-height (- total (nth 1 own)))
                   emacs-window-builtins--family-row-height-cache)))))

;;; Automatic horizontal scrolling
;;
;; `emacs-redisplay--auto-hscroll' calls this.  It is here and not in
;; emacs-redisplay.el because a GUI start loads that file again.

(declare-function emacs-redisplay-glyph-pixel-size "emacs-redisplay")
(declare-function emacs-redisplay--buffer-substring "emacs-redisplay")
(declare-function emacs-redisplay--buffer-variable-row-height-p "emacs-redisplay")
(declare-function emacs-redisplay--display-tokens "emacs-redisplay")
(declare-function emacs-redisplay--explicit-buffer-paragraph-direction "emacs-redisplay")
(declare-function emacs-redisplay--fontify-unfontified "emacs-redisplay")
(declare-function emacs-redisplay--hscroll-line-end "emacs-redisplay")
(declare-function emacs-redisplay--hscroll-point "emacs-redisplay")
(declare-function emacs-redisplay--hscroll-state "emacs-redisplay")
(declare-function emacs-redisplay--line-hscroll "emacs-redisplay")
(declare-function emacs-redisplay--line-number-columns "emacs-redisplay")
(declare-function emacs-redisplay--line-property-spans "emacs-redisplay")
(declare-function emacs-redisplay--overlay-string-glyph-p "emacs-redisplay")
(declare-function emacs-redisplay--overlays-in "emacs-redisplay")
(declare-function emacs-redisplay--prefix-glyphs "emacs-redisplay")
(declare-function emacs-redisplay--standard-buffer-p "emacs-redisplay")
(declare-function emacs-redisplay--text-property-free-p "emacs-redisplay")
(declare-function emacs-frame-frame-char-height "emacs-frame")
(declare-function emacs-redisplay--full-row-count "emacs-redisplay")
(declare-function emacs-redisplay--pixel-bottom-start "emacs-redisplay")
(declare-function emacs-redisplay--pixel-rows "emacs-redisplay")
(declare-function emacs-redisplay--pixel-start-above "emacs-redisplay")
(declare-function emacs-redisplay--pixel-start-below "emacs-redisplay")
(declare-function emacs-redisplay--token-newline-p "emacs-redisplay")
(declare-function emacs-redisplay--truncate-partial-width-p "emacs-redisplay")
(declare-function emacs-redisplay--window-hscroll "emacs-redisplay")
(declare-function emacs-redisplay-glyph-buf-pos "emacs-redisplay")
(declare-function emacs-redisplay-glyph-pixel-advance "emacs-redisplay")
(declare-function emacs-redisplay-glyph-width "emacs-redisplay")
(declare-function emacs-window--text-cols "emacs-window")
(declare-function emacs-window-parameters "emacs-window")
(declare-function emacs-window-set-window-parameter "emacs-window")
(declare-function emacs-window-total-cols "emacs-window")
(declare-function emacs-window-window-buffer "emacs-window")
(declare-function emacs-window-window-parameter "emacs-window")

(defun emacs-window-builtins--hscroll-text-fits-p (size start point limit)
  "Whether the SIZE columns of START..POINT stay left of LIMIT as plain text.
SIZE already counts each character, and any prefix, once."
  (and (< size limit)
       (or (= start point)
           (let ((text (buffer-substring-no-properties start point)))
             (or (not (string-match-p "[^ -~]" text))
                 (progn
                   (setq size (+ size (- point start)))
                   (dotimes (i (- point start))
                     (let ((char (aref text i)))
                       (cond ((= char ?\t) (setq size (+ size tab-width)))
                             ((or (< char ?\s) (<= #x7f char #x9f))
                              (setq size (+ size 2))))))
                   (< size limit)))))))

(defun emacs-window-builtins--hscroll-point-fits-p (start point limit prefix)
  "Whether POINT is surely shown left of column LIMIT in an unscrolled window.
START is the start of its line and PREFIX the line prefix.  Only the text before
point counts.  The answer nil means that the line must be measured."
  (let ((size (- point start)))
    (and (or (null prefix) (stringp prefix))
         (emacs-window-builtins--hscroll-text-fits-p
          (+ size (* 2 (length prefix))) start point limit)
         (not (and (> start (point-min)) (invisible-p (1- start))))
         ;; Other text may be shown in place of this text, or larger.
         (or (= size 0)
             (emacs-redisplay--text-property-free-p (current-buffer) start point)
             (let ((plain t))
               (dolist (span (emacs-redisplay--line-property-spans
                              (current-buffer) start point))
                 (when (or (plist-get (nth 2 span) 'display)
                           (plist-get (nth 2 span) 'invisible))
                   (setq plain nil)))
               (and plain
                    (not (emacs-redisplay--buffer-variable-row-height-p
                          (current-buffer) start point nil)))))
         ;; An overlay that ends at START can have a string there.
         (let ((plain t))
           (dolist (overlay (overlays-in (max (point-min) (1- start))
                                         (min (point-max) (1+ point))))
             (when (or (overlay-get overlay 'before-string)
                       (overlay-get overlay 'after-string)
                       (overlay-get overlay 'display)
                       (overlay-get overlay 'invisible)
                       (overlay-get overlay 'line-prefix)
                       (and (> size 0) (overlay-get overlay 'face)
                            (emacs-redisplay--buffer-variable-row-height-p
                             (current-buffer) start start (list overlay))))
               (setq plain nil)))
           plain))))

;; With values: a declaration without one joins the lexical environment of
;; every closure made later, and each call that prepares one walks that list.
;; The values are those of emacs-redisplay.el.
(defvar emacs-redisplay--hscroll nil)
(defvar emacs-redisplay--xcb-window-p nil)
(defvar emacs-redisplay--pixel-cell-width nil)
(defvar emacs-redisplay--pixel-variable-row-height-p nil)
(defvar emacs-redisplay-truncate-lines t)
(defvar emacs-redisplay-default-tab-width 8)
(defun emacs-window-builtins--hscroll-measure-line (window buffer start end point unit)
  "Measure the line START..END of BUFFER in WINDOW as if it were not cut.
Return (X TOTAL AT-END): the distance of POINT and of the end of the line from
its start, in pixels if UNIT is a cell width greater than 1, and whether POINT
is at the end of the line."
  (let* ((emacs-redisplay--hscroll nil)
         (overlays (emacs-redisplay--overlays-in start end buffer))
         (emacs-redisplay--pixel-variable-row-height-p
          (emacs-redisplay--buffer-variable-row-height-p buffer start end overlays))
         (tokens (emacs-redisplay--display-tokens
                  (emacs-redisplay--buffer-substring buffer start end)
                  start buffer overlays))
         (pixels (and emacs-redisplay--xcb-window-p emacs-redisplay--pixel-cell-width))
         (total 0) (x nil) (at-end nil) (done nil)
         (hidden (and (< point (point-max)) (invisible-p point)))
         (size (lambda (glyph)
                 (if pixels
                     (or (emacs-redisplay-glyph-pixel-advance glyph)
                         (let ((cells (* unit (emacs-redisplay-glyph-width glyph)))
                               (size (emacs-redisplay-glyph-pixel-size glyph)))
                           ;; A fixed-width font of another size.
                           (if size
                               (round (* cells (/ size (float nelisp-gui-pango--realized-font-size))))
                             cells)))
                   (emacs-redisplay-glyph-width glyph)))))
    (ignore window)
    (dolist (glyph (emacs-redisplay--prefix-glyphs start buffer nil 100000))
      (setq total (+ total (funcall size glyph))))
    (dolist (token tokens)
      (unless done
        (if (emacs-redisplay--token-newline-p token)
            (setq done t)
          (let ((position (emacs-redisplay-glyph-buf-pos token)))
            ;; Point is shown after the overlay strings at its position.  At
            ;; a fold GNU Emacs measures up to the last dot of the ellipsis.
            (when (and (or (null x) (and hidden (eql position point)))
                       position (>= position point)
                       (not (emacs-redisplay--overlay-string-glyph-p token)))
              (setq x total)))
          (setq total (+ total (funcall size token))))))
    (unless x (setq x total at-end t))
    (list x total at-end)))

(defun emacs-window-builtins--auto-hscroll (window buffer late)
  "Do the work of `emacs-redisplay--auto-hscroll' in the current BUFFER.
LATE is as there."
  (let* ((current (emacs-redisplay--window-hscroll window))
         (point (if (eq window emacs-window--selected) (point)
                  (emacs-redisplay--hscroll-point window)))
         (state (or (cdr (assq 'emacs-redisplay-hscroll-state
                               (emacs-window-parameters window)))
                    (let ((new (vector 0 point nil nil)))
                      (emacs-window-set-window-parameter
                       window 'emacs-redisplay-hscroll-state new)
                      new))))
    (unless (= current (aref state 0))
      (aset state 0 current)
      (aset state 2 t))
    (unless (eql point (aref state 1))
      (aset state 1 point)
      (aset state 2 nil))
    (when (and (not (aref state 2))
               (or (> current 0) truncate-lines
                   (and truncate-partial-width-windows
                        (let ((columns (emacs-window-total-cols window)))
                          (and (or (not (integerp truncate-partial-width-windows))
                                   (< columns truncate-partial-width-windows))
                               (emacs-redisplay--truncate-partial-width-p
                                window columns)))))
               (bound-and-true-p auto-hscroll-mode))
      (let ((width (emacs-window--text-cols window))
            (numbers (if (bound-and-true-p display-line-numbers)
                         (emacs-redisplay--line-number-columns buffer)
                       0)))
        ;; While nothing is scrolled, only a point near the right edge counts.
        (unless (or (and (= current 0)
                         (let ((line (if (eql point (point)) (pos-bol)
                                       (save-excursion (goto-char point) (pos-bol))))
                               ;; The last column can be a divider.
                               (limit (- width 1
                                         (max 1 (if (integerp hscroll-margin)
                                                    hscroll-margin 0)))))
                           (if (and late
                                    (emacs-window-builtins--hscroll-text-fits-p
                                     (- point line) line point (- limit numbers)))
                               (set 'emacs-redisplay--hscroll-pending limit)
                             ;; Outside a paint the height check needs the cell.
                             (let ((emacs-redisplay--pixel-cell-width
                                    (or emacs-redisplay--pixel-cell-width
                                        (and (emacs-redisplay--window-xcb-p window)
                                             (symbol-value 'nelisp-gui-pango-cell-width)))))
                               (emacs-window-builtins--hscroll-point-fits-p
                                line point (- limit numbers)
                                (or (get-text-property line 'line-prefix)
                                    (bound-and-true-p line-prefix)))))))
                    (and (eq (bound-and-true-p bidi-paragraph-direction)
                             'right-to-left)
                         (eq (emacs-redisplay--explicit-buffer-paragraph-direction
                              buffer)
                             'right-to-left)))
          (let* ((current-line
                  (and (eq auto-hscroll-mode 'current-line)
                       (emacs-window-builtins--visible-line-start point t)))
                 ;; The line that point left is shown unscrolled again, and
                 ;; the new one starts unscrolled.
                 (from (if (and current-line (not (eql current-line (aref state 3))))
                           (or (emacs-window-window-parameter
                                window 'ccore-min-hscroll)
                               0)
                         current))
                 (new (emacs-window-builtins--wanted-hscroll
                       window buffer point from width numbers)))
            (aset state 3 current-line)
            (unless (= new current)
              (set-window-hscroll window new)
              (aset state 0 new)
              t)))))))

(defun emacs-window-builtins--wanted-hscroll (window buffer point current width numbers)
  "Return the scroll that keeps POINT of BUFFER visible in WINDOW.
CURRENT is the scroll now.  WIDTH is the text width in columns, of which
NUMBERS show line numbers."
  (let* ((emacs-redisplay--xcb-window-p (emacs-redisplay--window-xcb-p window))
         (emacs-redisplay--pixel-cell-width
          (and emacs-redisplay--xcb-window-p
               (or emacs-redisplay--pixel-cell-width
                   (bound-and-true-p nelisp-gui-pango-cell-width))))
         (emacs-redisplay-truncate-lines t)
         (emacs-redisplay-default-tab-width tab-width)
         (unit (or emacs-redisplay--pixel-cell-width 1))
         (start (emacs-window-builtins--visible-line-start point t))
         (end (or (emacs-redisplay--hscroll-line-end buffer start) (point-max)))
         ;; Font Lock can hide text, such as the target of a link.
         (_ (emacs-redisplay--fontify-unfontified buffer start end))
         (measure (emacs-window-builtins--hscroll-measure-line window buffer start end point unit))
         (offset (* numbers unit))
         (x (+ offset (nth 0 measure)))
         (area (* width unit))
         (margin (* unit (max 0 (if (integerp hscroll-margin) hscroll-margin 0))))
         (cursor (- x (* current unit)))
         (relative (and (floatp hscroll-step) hscroll-step))
         (step (if (and (integerp hscroll-step) (> hscroll-step 0)) hscroll-step 0))
         (minimum (or (emacs-window-window-parameter window 'ccore-min-hscroll) 0))
         (terminal (not emacs-redisplay--xcb-window-p))
         ;; The mark for cut text covers the last column of a terminal row.
         (right (and (> (- (+ offset (nth 1 measure)) (* current unit)) area)
                     (>= cursor (if terminal (min (- area margin) (1- area))
                                  (- area margin)))))
         ;; The mark at the left takes one column from the margin there.
         (margin (if (and terminal (not right)) (1- margin) margin))
         (left (and (> current 0) (<= cursor (+ margin offset)))))
    ;; Beyond the right edge counts as right even when only the newline is
    ;; there; a window with a fringe shows the cursor at the edge itself.
    (if (not (or right left (if terminal (>= cursor area) (> cursor area))))
        current
      (max minimum
           (floor
            (max 0
                 (- x
                    (cond
                     ((and (null relative) (= step 0))
                      (if (nth 2 measure) (- area (* 4 unit)) (/ area 2)))
                     (left (+ margin (if relative (* area relative) (* step unit))))
                     (t (- area margin
                           (if relative (* area relative) (* step unit)))))))
            unit)))))

(defun emacs-window-builtins--scrolled-out-p (position window)
  "Whether the horizontal scroll of WINDOW hides POSITION at the left."
  (let ((buffer (emacs-window-window-buffer window))
        (columns (emacs-redisplay--window-hscroll window)))
    (and (> columns 0) (emacs-redisplay--standard-buffer-p buffer)
         (with-current-buffer buffer
           (let* ((emacs-redisplay-truncate-lines
                   (or truncate-lines
                       (emacs-redisplay--truncate-partial-width-p
                        window (emacs-window-total-cols window))))
                  (emacs-redisplay--hscroll
                   (emacs-redisplay--hscroll-state window buffer)))
             (when emacs-redisplay--hscroll
               (let* ((emacs-redisplay--xcb-window-p
                       (emacs-redisplay--window-xcb-p window))
                      (emacs-redisplay--pixel-cell-width
                       (and emacs-redisplay--xcb-window-p (frame-char-width)))
                      (unit (or emacs-redisplay--pixel-cell-width 1))
                      (start (emacs-window-builtins--visible-line-start position t)))
                 (< (car (emacs-window-builtins--hscroll-measure-line
                          window buffer start
                          (or (emacs-redisplay--hscroll-line-end buffer start)
                              (point-max))
                          position unit))
                    (* unit (emacs-redisplay--line-hscroll start))))))))))

(defun emacs-window-builtins--empty-row-point (window position)
  "Return the position that a click on an empty row of WINDOW hits.
POSITION is the start of the row.  A line that is scrolled out as a whole is
hit at its end."
  (let ((buffer (emacs-window-window-buffer window)))
    (if (and (> (emacs-redisplay--window-hscroll window) 0)
             (integerp position) (emacs-redisplay--standard-buffer-p buffer))
        (with-current-buffer buffer
          (save-excursion (goto-char position) (line-end-position)))
      position)))

;;; Hit map of the GUI
;;
;; After an edit that painted its own row only, the rows below it still have
;; their old buffer positions in the hit map of nelisp-gui-pango.el.  This is
;; here for the same reason as the scrolling above.

(declare-function nelisp-gui-pango--take "nelisp-gui-pango")
(declare-function emacs-redisplay-glyph-row-pos-delta "emacs-redisplay")
(declare-function emacs-redisplay-glyph-row-start-pos "emacs-redisplay")
(declare-function emacs-redisplay-glyph-matrix-rows "emacs-redisplay")
(declare-function emacs-redisplay--get-matrix "emacs-redisplay")

(defun emacs-window-builtins--shift-hit-rows (r)
  "Move the hit map of rows whose text moved in the buffer, but was not painted."
  (dolist (w (emacs-window-window-list))
    (let* ((cache (cdr (assq (emacs-window-id w) (aref r 8))))
           (handle (bound-and-true-p nelisp-gui-frontend--redisplay))
           (matrix (and cache handle (emacs-redisplay--get-matrix handle w)))
           (rows (and matrix (emacs-redisplay-glyph-matrix-rows matrix))))
      (dotimes (i (min (length cache) (length rows)))
        (let* ((entry (aref cache i)) (row (aref rows i))
               (old (and entry (> (length entry) 5) (aref entry 4)))
               (new (emacs-redisplay-glyph-row-start-pos row)))
          (when (and (integerp old) (integerp new) (/= old new))
            (let* ((shift (- new old))
                   (delta (emacs-redisplay-glyph-row-pos-delta row))
                   (offset (if (eql (aref entry 2) delta)
                               (+ (or (aref entry 5) delta) shift)
                             delta))
                   (pending (aref entry 3)))
              (aset entry 2 delta) (aset entry 4 new) (aset entry 5 offset)
              (if pending
                  (aset entry 3 (append (nelisp-gui-pango--take pending 5)
                                         (list offset)))
                (aset entry 1 (mapcar (lambda (cell)
                                        (cons (car cell)
                                              (cons (+ (nth 1 cell) shift)
                                                    (nthcdr 2 cell))))
                                      (aref entry 1)))
                (set 'nelisp-gui-pango--rows
                      (mapcar (lambda (known)
                                (if (and (eq (nth 0 known) w) (eql (nth 4 known) i))
                                    (cons w (cons new (nthcdr 2 known)))
                                  known))
                              (symbol-value 'nelisp-gui-pango--rows))))
              (set 'nelisp-gui-pango--cells-dirty t))))))))

;;; Height of the GUI mini-window, here for the same reason

(declare-function emacs-frame-frame-parameter "emacs-frame")
(declare-function emacs-redisplay--resize-mini-window-before-display "emacs-redisplay")
(declare-function nelisp-gui-pango--current-frame "nelisp-gui-pango")
(declare-function nelisp-gui-pango--pixel-row-capacity "nelisp-gui-pango")
(declare-function nelisp-gui-pango--window-geometry "nelisp-gui-pango")

(defun emacs-window-builtins--mini-resize-needed-p (active text current-height)
  "Whether minibuffer preflight must run for ACTIVE TEXT and CURRENT-HEIGHT."
  (or active
      (and (stringp text) (> (length text) 0))
      (/= current-height 1)))

(defun emacs-window-builtins--mini-preflight-pixel-width
    (pixel-width active will-wrap no-special-glyphs)
  "Return mini preflight capacity matching active and echo-area painting."
  (if active
      (nelisp-gui-pango--pixel-row-capacity
       pixel-width (not will-wrap) no-special-glyphs)
    pixel-width))

(defun emacs-window-builtins--preflight-mini-window
    (mini active text current-height)
  "Resize MINI before display when its text or allocation requires it.
Skip frame geometry and pixel-width queries for an unchanged one-line mini
window, whose resize predicate is false."
  (when (and mini
             (emacs-window-builtins--mini-resize-needed-p
              active text current-height))
    (let* ((frame (nelisp-gui-pango--current-frame))
           (geometry (nelisp-gui-pango--window-geometry mini frame))
           (text-pixels (and geometry
                             (- (plist-get geometry :text-right)
                                (plist-get geometry :text-left))))
           (text-width (and text-pixels
                            (max 1 (/ text-pixels (symbol-value 'nelisp-gui-pango-cell-width)))))
           (no-special-glyphs
            (and (fboundp 'emacs-frame-frame-parameter)
                 (emacs-frame-frame-parameter frame 'no-special-glyphs)))
           (will-wrap (and active
                           (boundp 'resize-mini-windows) resize-mini-windows
                           t))
           (pixel-width
            (and text-pixels
                 (emacs-window-builtins--mini-preflight-pixel-width
                  text-pixels active will-wrap no-special-glyphs))))
      (when (emacs-redisplay--resize-mini-window-before-display
             text-width pixel-width)
        (set 'nelisp-gui-pango-force-paint t)
        (when (boundp 'nelisp-gui-frontend--paint-needed)
          (set 'nelisp-gui-frontend--paint-needed t))
        t))))

(provide 'emacs-window-builtins)

;;; emacs-window-builtins.el ends here
