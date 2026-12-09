;;; nemacs-main.el --- nemacs interactive runner / batch entry  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track N (2026-05-03) — Layer 2 production entry point.
;;
;; `nemacs-main' is the glue that turns the per-track substrates
;; into a runnable nemacs.  Layered on top of `nemacs-loadup':
;;
;;   1. (nemacs-init) handles the bootstrap (= scratch buffer +
;;      fundamental-mode + standalone init + startup-hook).
;;   2. `nemacs-main--realise-tui' brings up emacs-tui-backend +
;;      emacs-redisplay (= Track G) and binds the active handle.
;;   3. `nemacs-main--initial-paint' draws the scratch buffer's
;;      contents + a one-line status bar to the frame.
;;   4. `nemacs-main--event-loop' drains TUI events through
;;      `command-execute' (= Track B/C) until quit fires.
;;
;; Two driver entry points are exposed:
;;   - `nemacs-main' (= the interactive runner)
;;   - `nemacs-batch-main' (= the --batch equivalent)
;;
;; Both honour `nemacs-main-options' (a plist set by the
;; `bin/nemacs' shell launcher before loading this file) so the
;; same single entry covers `nemacs', `nemacs --batch', `nemacs
;; -l FILE', and `nemacs --eval FORM'.

;;; Code:

(require 'cl-lib)
(require 'nemacs-loadup)

;; Bridge thin-adapter (HANDOFF #4): pull the self-contained GUI
;; file/dired runtime adapters into every nemacs image so the GUI bridge's
;; `(fboundp 'emacs-fileio-gui-*)' / `emacs-dired-min-gui-*' guards always
;; take the runtime path in production (matching the test image), making
;; the bridge's hand-rolled fallbacks dead and removable.  Both files are
;; leaf modules (no further requires).
(require 'emacs-fileio-gui)
(require 'emacs-dired-min-gui)
(require 'emacs-help-gui)
(require 'emacs-info)
(require 'emacs-replace)
(require 'emacs-shell-command)
(require 'emacs-command-loop)
(require 'emacs-fileio-builtins)
(require 'emacs-keymap)
(require 'emacs-startup-screen)

(defvar menu-bar-mode)

(declare-function emacs-buffer-ui-confirm-kill-buffer "emacs-buffer-ui"
                  (buffer name read-confirmation-function))
(declare-function emacs-buffer-ui-run-switch-buffer-command "emacs-buffer-ui"
                  (&rest plist))
(declare-function emacs-buffer-ui-run-list-buffers-command "emacs-buffer-ui"
                  (&rest plist))
(declare-function emacs-buffer-ui-run-kill-buffer-command "emacs-buffer-ui"
                  (&rest plist))
(declare-function emacs-fileio-buffer-file-direct "emacs-fileio-builtins"
                  (&optional buffer))
(declare-function emacs-fileio-run-find-file-command "emacs-fileio-builtins"
                  (&rest plist))
(declare-function emacs-fileio-run-save-buffer-command "emacs-fileio-builtins"
                  (&rest plist))
(declare-function emacs-fileio-visit-file-direct "emacs-fileio-builtins"
                  (path))

;;;; --- options surface ---------------------------------------------

(defvar nemacs-main--read-line-max-rows 0
  "Most terminal rows the current minibuffer prompt has covered.")

(defvar nemacs-main-options nil
  "Plist of runtime options set by `bin/nemacs' before loading
this file.  Recognised keys:

  :batch       t when running in batch mode (= no TUI, no event loop)
  :command-line ordered startup and action arguments for GNU startup.el
  :daemon      daemon name, or t to let server.el choose its name
  :images      a list of legacy `.nli' image paths to restore before startup
  :load-path   a list of directory paths to prepend to `load-path'
  :load        a list of file paths to `load' after bootstrap
  :eval-forms  a list of sexps or source strings to evaluate after `:load'
  :funcall     a list of command/function symbols to call after `:eval-forms'
  :no-banner   t to suppress the ready banner
  :driver      symbol describing the driver (= host or nelisp);
               purely informational, used by `nemacs-status-banner'.
  :frontend    xcb or win32 selects a graphical frontend consumer.
  :home        the nemacs tree root; `load-path' entries inherited from
               another tree are moved under it at startup.")

(defvar nemacs-main--startup-timeline-origin nil)
(defvar nemacs-main--startup-timeline-seen nil)
(defvar nemacs-main--startup-census-baseline nil)
(defvar nemacs-main--startup-census-feature-baseline nil)
(defvar nemacs-main--startup-census-load-baseline nil)
(defvar nemacs-main--startup-census-gc-baseline nil)
(defvar nemacs-main--startup-census-gc-time-baseline nil)
(defvar nemacs-main--startup-census-elapsed-baseline nil)

(defun nemacs-main--startup-census-sample ()
  "Return numeric first-paint census values in the fixed trace field order.
The order is matrix ms, window setup ms, realized-face count,
font-height entries, font-width entries, layout misses, feature loads,
file loads, GC count/time, cached font-description realizations, and
unique active fontset rules.  -1 means unavailable."
  (let* ((paint-fields (and (boundp 'nelisp-gui-pango--trace-fields)
                            (symbol-value 'nelisp-gui-pango--trace-fields)))
         ;; The matrix/window trace slots hold completed stages.  Add the
         ;; currently open stage only to this sample; never mutate the slots.
         (trace-now (and (vectorp paint-fields) (float-time)))
         (matrix-ms (if (and (vectorp paint-fields) (> (length paint-fields) 22))
                        (+ (aref paint-fields 22)
                           (let ((started
                                  (and (boundp 'nelisp-gui-pango--startup-matrix-start)
                                       (symbol-value 'nelisp-gui-pango--startup-matrix-start))))
                             (if (numberp started)
                                 (* 1000.0 (max 0.0 (- trace-now started)))
                               0.0)))
                      -1.0))
         (window-ms (if (and (vectorp paint-fields) (> (length paint-fields) 16))
                        (+ (aref paint-fields 16)
                           (let ((started
                                  (and (boundp 'nelisp-gui-pango--startup-window-setup-start)
                                       (symbol-value 'nelisp-gui-pango--startup-window-setup-start))))
                             (if (numberp started)
                                 (* 1000.0 (max 0.0 (- trace-now started)))
                               0.0)))
                      -1.0))
         (faces (if (and (boundp 'emacs-redisplay--face-cache)
                         (hash-table-p (symbol-value 'emacs-redisplay--face-cache)))
                    (hash-table-count (symbol-value 'emacs-redisplay--face-cache))
                  -1))
         (font-heights (if (and (boundp 'nelisp-gui-pango--font-height-cache)
                                (hash-table-p (symbol-value 'nelisp-gui-pango--font-height-cache)))
                           (hash-table-count (symbol-value 'nelisp-gui-pango--font-height-cache))
                         -1))
         (font-widths (if (and (boundp 'nelisp-gui-pango--font-width-cache)
                               (hash-table-p (symbol-value 'nelisp-gui-pango--font-width-cache)))
                          (hash-table-count (symbol-value 'nelisp-gui-pango--font-width-cache))
                        -1))
         (layouts (if (and (boundp 'nelisp-gui-pango--trace-runs-shaped)
                           (integerp (symbol-value 'nelisp-gui-pango--trace-runs-shaped)))
                      (symbol-value 'nelisp-gui-pango--trace-runs-shaped) -1)))
    (vector matrix-ms window-ms faces font-heights font-widths layouts
            (if (listp features) (length features) -1)
            (if (listp load-history) (length load-history) -1)
            (if (boundp 'gcs-done) (symbol-value 'gcs-done) -1)
            (if (boundp 'gc-elapsed)
                (* 1000.0 (symbol-value 'gc-elapsed)) -1.0)
            (if (and (boundp 'nelisp-gui-pango--startup-font-realizations)
                     (integerp (symbol-value 'nelisp-gui-pango--startup-font-realizations)))
                (symbol-value 'nelisp-gui-pango--startup-font-realizations) -1)
            (if (and (boundp 'nelisp-gui-pango--startup-fontset-rules)
                     (listp (symbol-value 'nelisp-gui-pango--startup-fontset-rules)))
                (length (symbol-value 'nelisp-gui-pango--startup-fontset-rules)) -1))))

(defun nemacs-main--startup-census-fields (code elapsed)
  "Return numeric census fields for boundary CODE at ELAPSED milliseconds."
  (when (memq code '(PA LS L M0))
    (let* ((sample (nemacs-main--startup-census-sample))
           (start-p (memq code '(PA L)))
           (baseline (symbol-value 'nemacs-main--startup-census-baseline))
           (feature-base (symbol-value 'nemacs-main--startup-census-feature-baseline))
           (load-base (or (symbol-value 'nemacs-main--startup-census-load-baseline) 0))
           (gc-base (or (symbol-value 'nemacs-main--startup-census-gc-baseline) -1))
           (gc-time-base (or (symbol-value 'nemacs-main--startup-census-gc-time-baseline) -1.0))
           (span-ms (if (and (numberp (symbol-value 'nemacs-main--startup-census-elapsed-baseline))
                             (numberp elapsed))
                        (max 0 (- elapsed
                                  (symbol-value 'nemacs-main--startup-census-elapsed-baseline)))
                      -1))
           (matrix-ms (if (and (not start-p) (vectorp baseline)
                               (>= (length baseline) 1)
                               (numberp (aref sample 0))
                               (numberp (aref baseline 0))
                               (>= (aref sample 0) 0) (>= (aref baseline 0) 0))
                          (max 0 (- (aref sample 0) (aref baseline 0))) -1.0))
           (window-ms (if (and (not start-p) (vectorp baseline)
                               (> (length baseline) 1)
                               (numberp (aref sample 1))
                               (numberp (aref baseline 1))
                               (>= (aref sample 1) 0) (>= (aref baseline 1) 0))
                          (max 0 (- (aref sample 1) (aref baseline 1))) -1.0))
           (face-count (if (and (not start-p) (vectorp baseline)
                                (> (length baseline) 2)
                                (>= (aref sample 2) 0) (>= (aref baseline 2) 0))
                           (max 0 (- (aref sample 2) (aref baseline 2))) -1))
           (height-delta (if (and (not start-p) (vectorp baseline)
                                  (> (length baseline) 3)
                                  (>= (aref sample 3) 0) (>= (aref baseline 3) 0))
                             (max 0 (- (aref sample 3) (aref baseline 3))) -1))
           (width-delta (if (and (not start-p) (vectorp baseline)
                                 (> (length baseline) 4)
                                 (>= (aref sample 4) 0) (>= (aref baseline 4) 0))
                            (max 0 (- (aref sample 4) (aref baseline 4))) -1))
           (layout-delta (if (and (not start-p) (vectorp baseline)
                                  (> (length baseline) 5)
                                  (>= (aref sample 5) 0) (>= (aref baseline 5) 0))
                             (max 0 (- (aref sample 5) (aref baseline 5))) -1))
           (font-realization-delta
            (if (and (not start-p) (vectorp baseline) (> (length baseline) 10)
                     (>= (aref sample 10) 0) (>= (aref baseline 10) 0))
                (max 0 (- (aref sample 10) (aref baseline 10))) -1))
           (fontset-rule-delta
            (if (and (not start-p) (vectorp baseline) (> (length baseline) 11)
                     (>= (aref sample 11) 0) (>= (aref baseline 11) 0))
                (max 0 (- (aref sample 11) (aref baseline 11))) -1))
           (features-now (if (listp features) features nil))
           (feature-delta (if (and (not start-p) (vectorp baseline)
                                   (> (length baseline) 6) (>= (aref baseline 6) 0))
                              (let ((new 0))
                                (dolist (feature features-now)
                                  (unless (memq feature feature-base)
                                    (setq new (1+ new))))
                                new)
                            (if (listp features) 0 -1)))
           (load-delta (if (and (not start-p) (vectorp baseline)
                                (> (length baseline) 7) (>= (aref baseline 7) 0)
                                (>= (aref sample 7) 0))
                           (max 0 (- (aref sample 7) load-base)) -1))
           (gc-count (if (and (not start-p) (vectorp baseline)
                              (> (length baseline) 8) (>= (aref sample 8) 0)
                              (>= gc-base 0))
                         (max 0 (- (aref sample 8) gc-base)) -1))
           (gc-ms (if (and (not start-p) (vectorp baseline)
                           (> (length baseline) 9) (>= (aref sample 9) 0)
                           (>= gc-time-base 0))
                      (max 0.0 (- (aref sample 9) gc-time-base)) -1.0))
           ;; Child timings and GC can overlap the matrix interval.  This
           ;; remainder subtracts the directly measured matrix stage only;
           ;; unmeasured child time stays in the remainder and GC is reported
           ;; as a cross-cutting subset.
           (rest-ms (if (and (numberp span-ms) (>= span-ms 0)
                             (>= matrix-ms 0) (>= window-ms 0) (>= gc-ms 0))
                        (max 0.0 (- span-ms matrix-ms window-ms)) -1.0)))
      ;; Pango resets these two accumulators when its first paint starts just
      ;; after PA, so zero is the correct baseline for that first span.
      (when (eq code 'PA)
        (aset sample 0 0.0)
        (aset sample 1 0.0)
        (aset sample 5 0)
        (aset sample 10 0)
        (aset sample 11 0))
      (when start-p
        (set 'nemacs-main--startup-census-baseline sample)
        (set 'nemacs-main--startup-census-feature-baseline features-now)
        (set 'nemacs-main--startup-census-load-baseline
             (if (>= (aref sample 7) 0) (aref sample 7) 0))
        (set 'nemacs-main--startup-census-gc-baseline (aref sample 8))
        (set 'nemacs-main--startup-census-gc-time-baseline (aref sample 9))
        (set 'nemacs-main--startup-census-elapsed-baseline elapsed))
      (when (memq code '(LS M0))
        (set 'nemacs-main--startup-census-baseline sample))
      (if start-p
          nil
        ;; Fixed fields: span-ms, window-setup-ms/count, matrix-ms/count,
        ;; face-count/ms,
        ;; cached-font-description-realization-count/ms,
        ;; unique-active-fontset-rule-count,
        ;; layout-count/ms, metric-count/ms,
        ;; lazy-load/compile counts, GC count/ms, rest-ms.  -1 is unavailable.
        (list span-ms window-ms -1 matrix-ms -1 face-count -1.0
              font-realization-delta -1.0 fontset-rule-delta
              layout-delta -1.0
              (if (and (>= height-delta 0) (>= width-delta 0))
                  (+ height-delta width-delta) -1)
              -1.0 load-delta -1 feature-delta gc-count gc-ms rest-ms)))))

(defun nemacs-main--startup-timeline-reset ()
  "Initialize the opt-in first-paint timeline for this process."
  (setq nemacs-main--startup-timeline-origin nil
        nemacs-main--startup-timeline-seen nil)
  (when (equal (getenv "NEMACS_FIRST_PAINT_TRACE") "1")
    (let ((started-at (getenv "NEMACS_FIRST_PAINT_STARTED_AT")))
      (setq nemacs-main--startup-timeline-origin
            (if (and started-at (> (string-to-number started-at) 0))
                (string-to-number started-at)
              (float-time))
            nemacs-main--startup-timeline-seen (make-hash-table :test 'eq))))
  nil)

(defun nemacs-main--startup-trace (code)
  "Print the first occurrence of CODE and elapsed milliseconds to stderr.
On PA, LS, L, and M0, append fixed numeric census fields."
  (when (equal (getenv "NEMACS_FIRST_PAINT_TRACE") "1")
    (unless (hash-table-p nemacs-main--startup-timeline-seen)
      (setq nemacs-main--startup-timeline-origin (float-time)
            nemacs-main--startup-timeline-seen (make-hash-table :test 'eq)))
    (unless (gethash code nemacs-main--startup-timeline-seen)
      (puthash code t nemacs-main--startup-timeline-seen)
      (let* ((elapsed (max 0 (round (* 1000.0
                                      (- (float-time)
                                         nemacs-main--startup-timeline-origin)))))
             (fields (nemacs-main--startup-census-fields code elapsed)))
        (princ (concat (format "NEMACS-STARTUP|%s|%d" code elapsed)
                       (if fields
                           (concat "|" (mapconcat #'number-to-string fields "|"))
                         "")
                       "\n")
               'external-debugging-output))))
  nil)

(defun nemacs-main-option (key &optional default)
  "Return the value of KEY in `nemacs-main-options', or DEFAULT."
  ;; Standalone NeLisp's REPL evaluator can capture top-level defvars as
  ;; lexical nil inside closures.  Resolve through the symbol value so entry
  ;; functions see the plist installed by `bin/nemacs' immediately before
  ;; calling `nemacs-main' / `nemacs-batch-main'.
  (or (plist-get (and (boundp 'nemacs-main-options)
                      (symbol-value 'nemacs-main-options))
                 key)
      default))

;;;; --- TUI realisation ----------------------------------------------

(defvar nemacs-main--backend nil
  "The current emacs-tui-backend handle (= nil before realise).")
(defvar nemacs-main--frame nil
  "The current TUI frame object.")
(defvar nemacs-main--redisplay nil
  "The current emacs-redisplay handle.")
(defvar nemacs-main--event-handle nil
  "Doc 51 (2026-05-04) — the `emacs-tui-event' source handle.
Separate from `nemacs-main--backend' (= the canvas backend);
this one owns the stdin-byte-stream → key-event parser.  The
event loop drains it via `emacs-tui-event-poll', which in turn
pumps `emacs-tui-event-input-fn' (= our
`nemacs-main--stdin-byte-fn').")
(defvar nemacs-main--tui-features-loaded-p nil
  "Non-nil once lazy editor/TUI feature modules have been loaded.")
(defvar nemacs-main--tui-state-prepared-p nil
  "Non-nil when the reusable pure-Elisp TUI state has been prepared.")

(defun nemacs-main--tui-backend-live-p (handle)
  "Return non-nil when HANDLE is a live TUI backend handle."
  (and handle
       (fboundp 'emacs-tui-backend-handlep)
       (emacs-tui-backend-handlep handle)
       (or (not (fboundp 'emacs-tui-backend-handle-alive-p))
           (emacs-tui-backend-handle-alive-p handle))))

(defun nemacs-main--tui-frame-live-p (frame)
  "Return non-nil when FRAME has the TUI frame shape."
  (and frame
       (fboundp 'emacs-tui-backend-framep)
       (emacs-tui-backend-framep frame)))

(defun nemacs-main--redisplay-live-p (handle)
  "Return non-nil when HANDLE is a live redisplay handle."
  (and handle
       (fboundp 'emacs-redisplay-handlep)
       (emacs-redisplay-handlep handle)
       (or (not (fboundp 'emacs-redisplay-handle-alive-p))
           (emacs-redisplay-handle-alive-p handle))))

(defun nemacs-main--event-live-p (handle)
  "Return non-nil when HANDLE is a live TUI event handle."
  (and handle
       (fboundp 'emacs-tui-event-handlep)
       (emacs-tui-event-handlep handle)
       (or (not (fboundp 'emacs-tui-event-handle-alive-p))
           (emacs-tui-event-handle-alive-p handle))))

(defun nemacs-main--standalone-batch-p ()
  "Return non-nil in a noninteractive standalone NeLisp batch process."
  (and (boundp 'noninteractive)
       noninteractive
       (nemacs-main-option :batch)
       (fboundp 'nelisp--write-stdout-bytes)))

(defun nemacs-main--standalone-batch-tui-fallback-p ()
  "Return non-nil when batch tests should use lightweight TUI state."
  (nemacs-main--standalone-batch-p))

(defun nemacs-main--prepare-standalone-batch-tui-state ()
  "Prepare lightweight in-memory TUI state for standalone batch gates.
The full TUI backend still depends on struct constructor behavior that
the standalone REPL path is hardening.  Batch close-gates only need the
state variables to be realised so Layer 2 edit/event-loop teardown paths
can run without a host Emacs."
  (setq nemacs-main--tui-features-loaded-p t
        nemacs-main--tui-state-prepared-p t
        nemacs-main--backend (list 'nemacs-standalone-batch-tui-backend)
        nemacs-main--frame (list 'nemacs-standalone-batch-tui-frame)
        nemacs-main--redisplay (list 'nemacs-standalone-batch-redisplay)
        nemacs-main--event-handle nil)
  (when (and (boundp 'nelisp-ec--buffers)
             (fboundp 'nelisp-ec-generate-new-buffer)
             (null (assoc "*scratch*" nelisp-ec--buffers)))
    (nelisp-ec-generate-new-buffer "*scratch*"))
  nemacs-main--redisplay)

(defvar nemacs-main--tui-heap-prepared-p nil
  "Non-nil after bootstrap temporaries have been collected for this heap.")

(defun nemacs-main--prepare-image-heap ()
  "Collect bootstrap temporaries once, before dumping or starting the TUI.
Image builders may call this without loading editor features or creating
terminal state.  Retain the flag in the snapshot so each restored session
does not repeat a full bootstrap collection before its first input."
  (when (and (fboundp 'nelisp--repr) (not nemacs-main--tui-heap-prepared-p))
    (let ((startup-buffer (current-buffer)))
      (when (and (buffer-live-p startup-buffer)
                 (fboundp 'emacs-window-selected-window)
                 (fboundp 'emacs-window-buffer)
                 (fboundp 'emacs-window-set-window-buffer))
        (let* ((window (emacs-window-selected-window))
               (displayed-buffer (and window (emacs-window-buffer window))))
          (when (and window
                     (not (and (bufferp displayed-buffer)
                               (buffer-live-p displayed-buffer))))
            (emacs-window-set-window-buffer window startup-buffer)))))
    (garbage-collect)
    (setq nemacs-main--tui-heap-prepared-p t)))

(defun nemacs-main--prepare-tui-features ()
  "Preload shared TUI libraries without creating terminal state.
Safe to bake in a runtime image; terminal handles must be created in the
process that owns the live terminal.  Pure keymaps can be retained."
  (unless nemacs-main--tui-features-loaded-p
    (cond
     ((fboundp 'emacs-init-load-tui-core-features)
      (emacs-init-load-tui-core-features))
     ((fboundp 'emacs-init-load-editor-features)
      (emacs-init-load-editor-features))))
  (setq nemacs-main--tui-features-loaded-p t)
  ;; Source-loaded sessions still collect before live callbacks.  Heap images
  ;; already did this before dumping, without installing terminal handles.
  (nemacs-main--prepare-image-heap))

(defun nemacs-main--prepare-tui-state ()
  "Ensure the pure-Elisp TUI state objects exist and return redisplay.
This creates the current process's backend, frame, redisplay and event
parser handles after image restore.  Image builders may warm constructors
but must release terminal state before dumping.  The
restored process then creates its own live terminal handles."
  (if (nemacs-main--standalone-batch-tui-fallback-p)
      (nemacs-main--prepare-standalone-batch-tui-state)
    (nemacs-main--prepare-tui-features)
    (nemacs-main--ensure-keymap-after-feature-load)
    (if (and nemacs-main--tui-state-prepared-p
             nemacs-main--backend
             nemacs-main--frame
             nemacs-main--redisplay)
        nemacs-main--redisplay
      (when (and (fboundp 'emacs-tui-backend-init)
                 (fboundp 'emacs-tui-backend-frame-create)
                 (fboundp 'emacs-redisplay-init))
        (unless (nemacs-main--tui-backend-live-p nemacs-main--backend)
          (setq nemacs-main--backend (emacs-tui-backend-init)
                nemacs-main--frame nil
                nemacs-main--redisplay nil
                nemacs-main--event-handle nil))
        (unless (nemacs-main--tui-frame-live-p nemacs-main--frame)
          (setq nemacs-main--frame
                (emacs-tui-backend-frame-create nemacs-main--backend "main"))
          (nemacs-main--mark-tui-frame-clean))
        (unless (nemacs-main--redisplay-live-p nemacs-main--redisplay)
          (setq nemacs-main--redisplay
                (emacs-redisplay-init (list :backend nemacs-main--backend))))
        (when (and (fboundp 'emacs-tui-event-init)
                   (not (nemacs-main--event-live-p nemacs-main--event-handle)))
          (setq nemacs-main--event-handle (emacs-tui-event-init)))
        ;; Doc 06 A1: route Elisp `read-event' through live TUI stdin.
        (when (boundp 'emacs-command-loop-input-poll-function)
          (setq emacs-command-loop-input-poll-function
                #'nemacs-main--poll-input-event
                emacs-command-loop-input-pending-function
                (lambda ()
                  (emacs-tui-event-pending-event-p nemacs-main--event-handle))))
        ;; Adapt shared minibuffer readers to this terminal's input/output.
        ;; Search/replace semantics remain in their reusable library owners.
        (setq emacs-minibuffer--read-fn
              (lambda (prompt initial default hist keymap read)
                ;; GNU redisplays the windows before it waits for
                ;; minibuffer input, so a command's edits (mode-line
                ;; modified flag) show while the prompt is up.
                (ignore-errors (nemacs-main--repaint-tui))
                ;; Read through the shared event reader: its line editor
                ;; handles C-a/C-e/C-k/M-p..., and keys the caller's
                ;; KEYMAP (`map-y-or-n-p', completion maps, or the
                ;; global map under `minibuffer-local-map') binds run
                ;; as commands, as in GNU's minibuffer command loop.
                (let ((emacs-minibuffer-redisplay-function
                       (or emacs-minibuffer-redisplay-function
                           (lambda ()
                             (nemacs-main--read-line-repaint
                              prompt
                              (let ((mini (car-safe
                                           (bound-and-true-p
                                            emacs-minibuffer--buffers))))
                                (cond
                                 ((not (fboundp 'minibuffer-contents-no-properties))
                                  "")
                                 ((buffer-live-p mini)
                                  (with-current-buffer mini
                                    (minibuffer-contents-no-properties)))
                                 (t (minibuffer-contents-no-properties)))))))))
                  (let ((nemacs-main--read-line-max-rows 0))
                    (unwind-protect
                        (emacs-minibuffer--read-line-events
                         prompt initial default hist read keymap)
                      ;; A wrapped prompt grew over window rows (GNU's
                      ;; mini-window grows); give them back on exit.
                      (when (and (> nemacs-main--read-line-max-rows 1)
                                 nemacs-main--redisplay
                                 (not (consp nemacs-main--redisplay))
                                 (fboundp 'emacs-redisplay-mark-frame-dirty))
                        (ignore-errors
                          (emacs-redisplay-mark-frame-dirty
                           nemacs-main--redisplay)))))))
              emacs-minibuffer--key-fn
              (lambda (prompt)
                (nemacs-main--read-line-repaint (or prompt "") "")
                (read-event)))
        (setq nemacs-main--tui-state-prepared-p t)
        nemacs-main--redisplay))))

(defun nemacs-main--mark-tui-frame-clean ()
  "Mark the prepared TUI frame canvas as clean without changing pixels."
  (when (and nemacs-main--frame
             (fboundp 'emacs-tui-backend-frame-height)
             (fboundp 'emacs-tui-backend-frame-dirty-rows))
    (let ((rows (make-bool-vector
                 (emacs-tui-backend-frame-height nemacs-main--frame) nil)))
      (cond
       ((fboundp 'emacs-tui-backend-frame-set-dirty-rows)
        (emacs-tui-backend-frame-set-dirty-rows nemacs-main--frame rows))
       ;; Older loaded backends may not expose the setter helper.
       ((vectorp nemacs-main--frame)
        (aset nemacs-main--frame 7 rows)))))
  nil)

(defun nemacs-main--realise-tui ()
  "Bring up the TUI backend + redisplay engine for interactive use.

Sets the four state variables (`nemacs-main--backend', `--frame',
`--redisplay'), wires the redisplay current-handle slot (= Track G
bridge), and binds `*scratch*' into the selected window.  Returns
the redisplay handle on success, nil if the TUI side failed (= the
fallback path runs nemacs read-eval batch-style)."
  (condition-case err
      (progn
        (let ((h (nemacs-main--prepare-tui-state)))
          (when h
            (unless (nemacs-main--standalone-batch-tui-fallback-p)
              (when (fboundp 'emacs-redisplay-set-current-handle)
                (emacs-redisplay-set-current-handle h))
              ;; Doc 51 Track U (2026-05-04) — turn on bottom-row mode-line
              ;; reservation so every leaf window paints a status row.
              (when (boundp 'emacs-redisplay-paint-mode-line-p)
                (setq emacs-redisplay-paint-mode-line-p t))
              ;; Bind scratch into the selected window so the first
              ;; redisplay pass has something to paint.
              (let* ((w (and (fboundp 'emacs-window-selected-window)
                             (emacs-window-selected-window)))
                     (b (or (and w (emacs-window-buffer w))
                            nemacs--initial-buffer)))
                (when (and w b (fboundp 'emacs-window-set-window-buffer)
                           (boundp 'nelisp-ec--buffers)
                           (or (not (bufferp b)) (buffer-live-p b)))
                  (emacs-window-set-window-buffer w b))))
            h)))
    (error
     (when (fboundp 'message)
       (message "nemacs: TUI realise failed: %S" err))
     nil)))

(defun nemacs-main--enter-fullscreen ()
  "Doc 51 Track X (2026-05-04) — take over the user's TTY.
Resizes the frame to the actual terminal size (= so the very first
paint matches what the user sees, not the 80x24 default), then flips
into the alternate screen buffer so the post-quit shell scrollback
is preserved.  No-op when the backend / `terminal-current-winsize'
isn't available (= test fixtures, host driver in batch mode)."
  (nemacs-main--ensure-menu-bar-lines)
  (when (and nemacs-main--backend nemacs-main--frame
             (fboundp 'emacs-tui-backend-frame-resize))
    (condition-case _
        (when (or (nemacs-main-option :terminal-size)
                  (fboundp 'terminal-current-winsize))
          (let* ((live (nemacs-main-option :terminal-size))
                 (sz (if live (cons (car live) (cadr live))
                       (terminal-current-winsize))))
            (when (and sz (consp sz)
                       (integerp (car sz)) (integerp (cdr sz))
                       (> (car sz) 0) (> (cdr sz) 0))
              (emacs-tui-backend-frame-resize nemacs-main--backend
                                              nemacs-main--frame
                                              (car sz) (cdr sz))
              (nemacs-main--layout-tui-frame (car sz) (cdr sz))
              (nemacs-main--sync-shared-frame-size (car sz) (cdr sz))
              (nemacs-main--mark-tui-frame-clean))))
      (error nil)))
  ;; Cached terminal bookkeeping can omit the native winsize query.  The
  ;; backend still has valid dimensions; always lay out the shared tree.
  (when (and nemacs-main--frame (fboundp 'emacs-window-layout-frame))
    (nemacs-main--layout-tui-frame
     (emacs-tui-backend-frame-width nemacs-main--frame)
     (emacs-tui-backend-frame-height nemacs-main--frame)))
  (when (and nemacs-main--backend
             (fboundp 'emacs-tui-backend-enter-alt-screen))
    (condition-case _
        (emacs-tui-backend-enter-alt-screen nemacs-main--backend)
      (error nil))))

(defun nemacs-main--ensure-menu-bar-lines ()
  "Initialize an absent menu-bar height from menu-bar-mode."
  (when (and (fboundp 'selected-frame)
             (fboundp 'frame-parameters)
             (fboundp 'set-frame-parameter))
    (let ((frame (selected-frame)))
      (when (and frame
                 (not (assq 'menu-bar-lines (frame-parameters frame))))
        (set-frame-parameter
         frame 'menu-bar-lines
         (if (and (boundp 'menu-bar-mode) menu-bar-mode) 1 0))))))

(defun nemacs-main--layout-tui-frame (width height)
  "Lay out the shared windows in a WIDTH by HEIGHT TTY frame."
  (when (fboundp 'emacs-window-layout-frame)
    (let* ((frame (and (fboundp 'selected-frame) (selected-frame)))
           (raw (and frame (fboundp 'frame-parameter)
                     (frame-parameter frame 'menu-bar-lines)))
           (menu (max 0 (if (integerp raw) raw
                          (if (and (boundp 'menu-bar-mode) menu-bar-mode)
                              1 0))))
           (body-height (max 4 (- height menu))))
      (emacs-window-layout-frame width body-height menu))))

(defun nemacs-main--leave-fullscreen ()
  "Doc 51 Track X (2026-05-04) — flip back to the user's normal screen.
Called from `nemacs-main--shutdown-tui' before the backend is torn
down, so the alt-screen-off escape lands while the handle is still
alive.  No-op when alt-screen wasn't entered (= idempotent on the
backend side)."
  (when (and nemacs-main--backend
             (fboundp 'emacs-tui-backend-leave-alt-screen))
    (condition-case _
        (emacs-tui-backend-leave-alt-screen nemacs-main--backend)
      (error nil))))

(defun nemacs-main--shutdown-tui ()
  "Tear down the TUI subsystem realised by `nemacs-main--realise-tui'."
  (unless (nemacs-main--standalone-batch-tui-fallback-p)
    (nemacs-main--leave-fullscreen)
    (when (and nemacs-main--event-handle
               (fboundp 'emacs-tui-event-shutdown))
      (condition-case _
          (emacs-tui-event-shutdown nemacs-main--event-handle)
        (error nil)))
    (when (and nemacs-main--backend
               (fboundp 'emacs-tui-backend-shutdown))
      (condition-case _
          (emacs-tui-backend-shutdown nemacs-main--backend)
        (error nil))))
  (setq nemacs-main--backend nil
        nemacs-main--frame nil
        nemacs-main--redisplay nil
        nemacs-main--event-handle nil
        nemacs-main--tui-state-prepared-p nil)
  (when (fboundp 'emacs-redisplay-set-current-handle)
    (emacs-redisplay-set-current-handle nil))
  nil)

;;;; --- initial paint ------------------------------------------------

(defun nemacs-main--initial-paint ()
  "Run the first redisplay pass + flush so something appears.
Tolerant of missing pieces — any failure is logged but does not
abort the boot."
  (condition-case err
      (when (and nemacs-main--redisplay nemacs-main--frame
                 (or (fboundp 'emacs-redisplay-core-initial-paint)
                     (and (fboundp 'emacs-redisplay-redisplay-window)
                          (fboundp 'emacs-redisplay-flush-frame))))
        (cond
         ((fboundp 'emacs-redisplay-core-initial-paint)
          (emacs-redisplay-core-initial-paint nemacs-main--redisplay
                                              nemacs-main--frame))
         (t
          (let ((w (and (fboundp 'emacs-window-selected-window)
                        (emacs-window-selected-window))))
            (when w
              (emacs-redisplay-redisplay-window nemacs-main--redisplay w))
            (emacs-redisplay-flush-frame nemacs-main--redisplay
                                         nemacs-main--frame)))))
    (error
     (when (fboundp 'message)
       (message "nemacs: initial paint failed: %S" err)))))

;;;; --- keymap (Doc 51 Track C) ------------------------------------------
;;
;; nemacs's own command keymap.  Bound here so consumer code can
;; rebind cleanly without touching the host Emacs global map and so
;; the nelisp driver path has a single place to look.  Track C MVP:
;;
;;   C-x C-c     nemacs-kill           — graceful exit
;;   C-c C-q     nemacs-kill           — short-form alternative
;;   C-g         keyboard-quit         — abort current key sequence
;;
;; Under host driver this map is installed as
;; `overriding-terminal-local-map' so it takes precedence over any
;; mode map that happens to be active.  Under nelisp driver the
;; `nemacs-main--event-loop' threads raw keys through it directly.

(defvar nemacs-main--global-keymap nil
  "Top-level nemacs keymap.  See `nemacs-main--init-keymap'.")

(defalias 'nemacs-main--keymap-slot-vector
  #'emacs-keymap-direct-slot-vector)

(defun nemacs-main--define-key (keymap key def)
  "Bind KEY to DEF in KEYMAP, using a fast full-keymap slot when possible."
  (emacs-keymap-define-key-fast
   keymap key def (nemacs-main--keymap-slot-vector keymap)))

(defvar nemacs-main--single-key-cache nil
  "Vector cache for direct ASCII key lookup on the owned global keymap.")

(defvar nemacs-main--single-key-cache-map nil
  "The keymap object represented by `nemacs-main--single-key-cache'.")

(defun nemacs-main--rebuild-single-key-cache (keymap)
  "Rebuild direct ASCII lookup cache for KEYMAP."
  (let ((cache (emacs-keymap-build-single-key-cache keymap)))
    (setq nemacs-main--single-key-cache cache
          nemacs-main--single-key-cache-map keymap)
    cache))

(defalias 'nemacs-main--make-full-keymap
  #'emacs-keymap-make-compatible-full-keymap)

(defun nemacs-main-kill (&optional exit-code)
  "Quit nemacs gracefully.
Under host Emacs this calls `kill-emacs'; under the nelisp driver it
sets `nemacs-main--quit-flag' so the event loop unwinds normally.
EXIT-CODE defaults to 0.
Typed as a key (C-x C-c) with GNU files.el loaded, this runs GNU's
`save-buffers-kill-terminal', which offers to save modified file buffers
and asks before killing live processes, exactly as GNU Emacs does."
  (interactive (list :interactive))
  (if (and (eq exit-code :interactive)
           (nemacs-main--gnu-save-buffer-p)
           (fboundp 'save-buffers-kill-terminal))
      ;; Pass the prefix explicitly: C-u C-x C-c saves without asking.
      (save-buffers-kill-terminal current-prefix-arg)
    (when (eq exit-code :interactive) (setq exit-code nil))
    (nemacs-main--kill-now exit-code)))

(defun nemacs-main--kill-now (exit-code)
  "Exit nemacs with EXIT-CODE (default 0) without asking."
  (setq nemacs-main--quit-flag t)
  (cond
   ((fboundp 'kill-emacs)
    (kill-emacs (or exit-code 0)))
   (t
    (when (fboundp 'message)
      (message "nemacs: quit (exit %S)" (or exit-code 0))))))

(defalias 'nemacs-main--init-keymap
  (lambda ()
    "Construct `nemacs-main--global-keymap' if not yet built.
Idempotent — safe to call multiple times.  Returns the keymap.

Doc 51 Track A (2026-05-04): bind ASCII printable + RET to
self-insert-command / newline so a freshly booted nemacs is
typeable.  C-x C-c / C-c C-q / C-g remain the kill / quit
keys."
    (unless nemacs-main--global-keymap
      (let ((m
             (emacs-command-loop-build-standard-keymap
              :make-full-keymap #'nemacs-main--make-full-keymap
              :slot-vector #'nemacs-main--keymap-slot-vector
              :define-key #'nemacs-main--define-key
              :quit-command 'nemacs-main-kill
              :c-x-command-alist
              '((find-file . nemacs-main-find-file-interactive)
                (save-buffer . nemacs-main-save-buffer-interactive)
                (switch-to-buffer . nemacs-main-switch-to-buffer-interactive)
                (list-buffers . nemacs-main-list-buffers-interactive)
                (kill-buffer . nemacs-main-kill-buffer-interactive)
                (quit . nemacs-main-kill)
                (split-window-below . split-window-below)
                (split-window-right . split-window-right)
                (delete-window . delete-window)
                (delete-other-windows . delete-other-windows)
                (other-window . other-window))
              ;; ESC+x / Alt+x reaches the event loop as a single
              ;; Meta-modified printable event from `emacs-tui-event'.
              :extra-bindings
              (list
               (cons (vector (logior nemacs-main--meta-modifier-mask ?x))
                     'nemacs-main-execute-extended-command)
               (cons (vector (logior nemacs-main--meta-modifier-mask ?!))
                     'nemacs-main-shell-command-interactive)
               ;; GNU binds M-: to `eval-expression' in the global map.
               (cons (vector (logior nemacs-main--meta-modifier-mask ?:))
                     'eval-expression))
              ;; C-h is GNU's `help-map' (inherited from `global-map'):
              ;; help-fns.el and help.el render *Help* like GNU Emacs.
              )))
        (setq nemacs-main--global-keymap m)
        (nemacs-main--rebuild-single-key-cache m)))
    nemacs-main--global-keymap))

(defalias 'nemacs-main--ensure-keymap-after-feature-load
  (lambda ()
    "Ensure lazy-loaded editor commands are reflected in the keymap.

Runtime images may call `nemacs-main--init-keymap' before the editor
command modules have been loaded.  In that case printable keys and RET
were intentionally skipped because their commands were not `fboundp'
yet.  After `nemacs-main--prepare-tui-state' loads those modules, rebuild
the owned keymap if those core bindings are still missing."
    (emacs-command-loop-ensure-keymap-bindings
     :keymap nemacs-main--global-keymap
     :required-bindings
     `((,(vector ?a) . self-insert-command)
       (,(vector 13) . newline))
     :lookup-key (lambda (_keymap key)
                   (nemacs-main--lookup-key-vec key))
     :clear-keymap
     (lambda ()
       (setq nemacs-main--global-keymap nil
             nemacs-main--single-key-cache nil
             nemacs-main--single-key-cache-map nil))
     :init-keymap #'nemacs-main--init-keymap)))

(defalias 'nemacs-main--install-keymap-host
  (lambda ()
    "Install `nemacs-main--global-keymap' as the host Emacs override.
On host driver (= interactive Emacs) this lets us own `C-x C-c'
without disturbing the user's global map.  The override is bound
via `overriding-terminal-local-map' so it persists across mode
switches; callers should clear it from `nemacs-main--shutdown-tui'."
    (emacs-keymap-install-overriding-terminal-map
     (nemacs-main--init-keymap)
     (and (fboundp 'current-global-map)
          (current-global-map)))))

(defalias 'nemacs-main--uninstall-keymap-host
  (lambda ()
    "Reverse of `nemacs-main--install-keymap-host'."
    (emacs-keymap-clear-overriding-terminal-map)))

;;;; --- nelisp driver TTY wiring (Track E) ----------------------------
;;
;; Under the nelisp driver `bin/nemacs' (no args) needs raw TTY input
;; or every keypress is line-buffered by the kernel.  We expose three
;; NeLisp builtins (Track E, 2026-05-04):
;;
;;   (terminal-raw-mode-enter)     -> t / nil
;;   (terminal-raw-mode-leave)     -> t / nil
;;   (read-stdin-byte-available
;;        &optional TIMEOUT-MS)    -> integer / nil
;;
;; and plumb them through `emacs-tui-event-input-fn'.  Under host
;; driver these builtins are not bound — nemacs-main--install-keymap-host
;; is the active path and stdin is owned by host Emacs's command loop.
;; So everything below is gated on `(fboundp 'terminal-raw-mode-enter)'
;; or runs only under the nelisp driver branch.

(defvar emacs-tui-event-input-fn nil
  "Input callback slot used by `emacs-tui-event' when it is loaded lazily.")

(defvar nemacs-main--tty-raw-active nil
  "Non-nil when `terminal-raw-mode-enter' has been called from us.
Used by `nemacs-main--shutdown-tui' to decide whether to leave raw
mode (= we don't restore termios we didn't put into raw)." )

(defun nemacs-main--stdin-byte-fn ()
  "Input-fn for `emacs-tui-event-input-fn' (Track E).
Returns the next available byte (integer 0..255) or nil when no
input is queued.  TIMEOUT-MS=0 = pure non-blocking; the outer
event-poll's TIMEOUT-MS handles wait-for-input on idle."
  (when (fboundp 'read-stdin-byte-available)
    (read-stdin-byte-available 0)))

(defun nemacs-main--enable-tty-raw-input ()
  "Install raw-mode + the stdin reader under the nelisp driver.
Returns t on success, nil if the builtins are unavailable."
  (when (and (fboundp 'terminal-raw-mode-enter)
             (fboundp 'read-stdin-byte-available)
             (boundp 'emacs-tui-event-input-fn))
    (condition-case err
        (progn
          (terminal-raw-mode-enter)
          (setq nemacs-main--tty-raw-active t)
          (setq emacs-tui-event-input-fn 'nemacs-main--stdin-byte-fn)
          t)
      (error
       (when (fboundp 'message)
         (message "nemacs: TTY raw setup failed: %S" err))
       nil))))

(defun nemacs-main--disable-tty-raw-input ()
  "Reverse of `nemacs-main--enable-tty-raw-input'."
  (when (and nemacs-main--tty-raw-active
             (fboundp 'terminal-raw-mode-leave))
    (condition-case _
        (terminal-raw-mode-leave)
      (error nil))
    (setq nemacs-main--tty-raw-active nil))
  (when (boundp 'emacs-tui-event-input-fn)
    (setq emacs-tui-event-input-fn nil)))

;;;; --- event loop ---------------------------------------------------

(defvar nemacs-main--quit-flag nil
  "Set by the event loop's quit handler; checked each iteration.")

(defun nemacs-main--quit ()
  "Mark the event loop for termination.  Returns t."
  (setq nemacs-main--quit-flag t))

(defun nemacs-main--command-error (_binding err)
  "Show a command's error ERR in the echo area as GNU's command loop does.
GNU's `command-error-default-function' prints `error-message-string', e.g.
\"End of buffer\" for `end-of-buffer'."
  (when (fboundp 'message)
    (message "%s" (if (fboundp 'error-message-string)
                      (error-message-string err)
                    (format "%S" err)))))

(defun nemacs-main--keyboard-quit ()
  "Respond to a `quit' from a command as GNU's command loop does.
The command and any pending prefix are abandoned and \"Quit\" is shown;
the session continues.  Returns t."
  (setq quit-flag nil
        nemacs-main--prefix-keys [])
  (when (fboundp 'message) (message "Quit"))
  t)

(defvar nemacs-main--prefix-keys []
  "Accumulated key prefix for multi-key sequences (= e.g. C-x C-c).
A vector of integer keys cleared after every successful keymap
lookup.  Single-key bindings clear it on each press; prefix-key
bindings keep it growing.")

(defconst nemacs-main--control-modifier-mask (lsh 1 26)
  "Integer bit used by Emacs keymaps for Control-modified characters.")

(defconst nemacs-main--meta-modifier-mask (lsh 1 27)
  "Integer bit used by Emacs keymaps for Meta-modified characters.")

(defvar nemacs-main--repaint-hint nil
  "Hint for the next TUI repaint after input dispatch.
Currently `current-line' means a simple printable self-insert changed
only the selected window's current display row.")

(defvar nemacs-main--insert-repaint-hint (vector 'insert-char 0 1 1)
  "Reusable repaint hint vector for printable self-insert.
Shape: [insert-char CHAR POINT-BEFORE POINT-AFTER].")

(defvar nemacs-main--insert-text-repaint-hint (vector 'insert-text "" 1 1)
  "Reusable repaint hint vector for burst printable self-insert.
Shape: [insert-text TEXT POINT-BEFORE POINT-AFTER].")

(defun nemacs-main--insert-repaint-hint-p (hint)
  "Return non-nil when HINT describes printable text insertion."
  (or (and (vectorp hint)
           (= (length hint) 4)
           (memq (aref hint 0) '(insert-char insert-text)))
      (and (consp hint)
           (memq (plist-get hint :kind) '(insert-char insert-text)))))

(defun nemacs-main--insert-repaint-hint-char (hint)
  "Return HINT's inserted character, or nil."
  (cond
   ((and (vectorp hint) (= (length hint) 4)
         (eq (aref hint 0) 'insert-char))
    (aref hint 1))
   ((and (consp hint) (eq (plist-get hint :kind) 'insert-char))
    (plist-get hint :char))
   (t nil)))

(defun nemacs-main--insert-repaint-hint-beg (hint)
  "Return HINT's insertion start point, or nil."
  (cond
   ((and (vectorp hint) (= (length hint) 4))
    (aref hint 2))
   ((consp hint)
    (or (plist-get hint :beg)
        (plist-get hint :start)))
   (t nil)))

(defun nemacs-main--insert-repaint-hint-end (hint)
  "Return HINT's insertion end point, or nil."
  (cond
   ((and (vectorp hint) (= (length hint) 4))
    (aref hint 3))
   ((consp hint)
    (or (plist-get hint :end)
        (plist-get hint :point)))
   (t nil)))

(defun nemacs-main--set-insert-repaint-hint (char beg end)
  "Set `nemacs-main--repaint-hint' to reusable insert data."
  (aset nemacs-main--insert-repaint-hint 1 char)
  (aset nemacs-main--insert-repaint-hint 2 beg)
  (aset nemacs-main--insert-repaint-hint 3 end)
  (setq nemacs-main--repaint-hint nemacs-main--insert-repaint-hint))

(defun nemacs-main--set-insert-text-repaint-hint (text beg end)
  "Set `nemacs-main--repaint-hint' to reusable burst insert data."
  (aset nemacs-main--insert-text-repaint-hint 1 text)
  (aset nemacs-main--insert-text-repaint-hint 2 beg)
  (aset nemacs-main--insert-text-repaint-hint 3 end)
  (setq nemacs-main--repaint-hint nemacs-main--insert-text-repaint-hint))

(defun nemacs-main--key-event->key (ev)
  "Translate a tui-event-key plist EV into a keymap-lookup key.

Returns one of:
  - integer        plain ASCII char or symbol-as-int from :name
  - integer        C-a..C-z control byte (= 1..26)
  - integer + bit  M-X chord (= `(logior CHAR (ash 1 27))')
  - symbol         function key (= `up', `backspace', `f1', …)
  - the plist itself  fallback for shapes we don't recognise

The plist shape from `emacs-tui-event' uses `:name' / `:modifiers'
(= `:name' is integer for ASCII, symbol for function keys).  The
test fixtures use the older `:char' / `:mods' aliases.  Both are
accepted."
  (if (integerp ev)
      ev
    (let* ((char (or (plist-get ev :char)
                     (let ((n (plist-get ev :name)))
                       (and (integerp n) n))))
           (sym  (let ((n (plist-get ev :name)))
                   (and (symbolp n) (not (null n)) n)))
           (mods (or (plist-get ev :mods)
                     (plist-get ev :modifiers))))
      (cond
       ((and char (or (memq 'control mods) (memq 'meta mods)))
        ;; `kbd' represents ASCII control letters as control bytes
        ;; (C-a..C-z => 1..26), not as a modifier-bit integer.  Meta is
        ;; layered on top of that byte when both modifiers are present.
        (let ((key char))
          (when (and (memq 'control mods)
                     (or (and (>= key ?a) (<= key ?z))
                         (and (>= key ?A) (<= key ?Z))))
            (let ((lower (if (and (>= key ?A) (<= key ?Z))
                             (+ key (- ?a ?A))
                           key)))
              (setq key (1+ (- lower ?a)))))
          (when (memq 'meta mods)
            (setq key (logior key nemacs-main--meta-modifier-mask)))
          key))
       (char char)
       (sym sym)
       (t ev)))))

(defvar nemacs-main--chain-lookup nil
  "Non-nil once this TTY session looks keys up in the active keymaps.")

(defun nemacs-main--adopted-global-map-p ()
  "Return non-nil when key lookup walks the whole active chain.
After `nemacs-main--adopt-gnu-global-map', keys resolve as GNU's
keyboard.c does: transient and overriding maps, minor-mode and local
maps, then whatever map is global now, even after `use-global-map'."
  (and nemacs-main--chain-lookup
       (fboundp 'emacs-keymap-key-binding)))

(defvar emacs-minibuffer-use-gnu-completion)

(defun nemacs-main--defer-to-gnu-bindings (owned gnu)
  "Remove OWNED's bindings that GNU's global map GNU binds differently.
The owned map predates the GNU command layer (boot-time find-file,
buffer switching, M-x and line-motion substitutes).  Once GNU's maps are
inherited, its own commands run instead, so `where-is', help and menu
key hints name the same keys as GNU Emacs.  Bindings GNU leaves
unbound (terminal function keys such as <return>) stay."
  (let ((doomed nil))
    (cl-labels
        ((walk (map prefix)
           (map-keymap
            (lambda (event binding)
              (let ((key (vconcat prefix (vector event))))
                (cond
                 ((and (keymapp binding) (not (symbolp binding)))
                  (when (< (length key) 3) (walk binding key)))
                 ((and binding (symbolp binding))
                  (let ((theirs (lookup-key gnu key)))
                    (when (and theirs (not (integerp theirs))
                               (not (eq theirs binding))
                               (commandp theirs))
                      (push key doomed)))))))
            map)))
      (walk owned []))
    (dolist (key doomed)
      (ignore-errors (define-key owned key nil t)))
    doomed))

(defun nemacs-main--adopt-gnu-global-map ()
  "Make the owned keymap the global map, inheriting GNU's `global-map'.
The owned C-x and editing bindings stay first; GNU's global map answers
everything else, and `global-set-key' writes where lookup reads.  The GUI
frontend installs the same arrangement."
  (let ((owned (nemacs-main--init-keymap))
        (parent (and (fboundp 'emacs-keymap-current-global-map)
                     (emacs-keymap-current-global-map))))
    (when (and (fboundp 'emacs-keymap-keymapp)
               (fboundp 'emacs-keymap-use-global-map)
               (emacs-keymap-keymapp owned)
               (emacs-keymap-keymapp parent)
               (not (eq parent owned)))
      ;; Before linking the parent, so the walk sees only owned bindings.
      (nemacs-main--defer-to-gnu-bindings owned parent)
      (emacs-keymap-set-keymap-parent owned parent)
      ;; Set even before emacs-minibuffer loads: its defvar keeps it.
      (setq emacs-minibuffer-use-gnu-completion t)
      (setq nemacs-main--single-key-cache nil
            nemacs-main--single-key-cache-map nil)
      (emacs-keymap-use-global-map owned)
      ;; In GNU `global-map' names the current global map; help
      ;; (`help--binding-locus') and code that defines into it expect so.
      (when (and (boundp 'global-map) (eq global-map parent))
        (setq global-map owned))
      (setq nemacs-main--chain-lookup t))
    owned))

(defun nemacs-main--lookup-key-vec (vec)
  "Look up VEC in the active keymaps, or in `nemacs-main--global-keymap'.
Returns the binding (= a command symbol / keymap / nil)."
  (cond
   ((nemacs-main--adopted-global-map-p)
    ;; Public `key-binding' follows prefix commands named by symbols
    ;; (`help-command', `Control-X-prefix'), as keyboard.c does.
    (if (fboundp 'key-binding)
        (key-binding vec t)
      (emacs-keymap-key-binding vec t)))
   ((and nemacs-main--global-keymap
         (fboundp 'lookup-key))
    (lookup-key nemacs-main--global-keymap vec))))

(defun nemacs-main--lookup-single-key (key)
  "Look up unprefixed KEY in `nemacs-main--global-keymap'.
This is the per-character event-loop fast path.  It avoids allocating a
temporary vector and avoids the general `lookup-key' sequence walker when
the local pure-Elisp keymap substrate is available."
  (let ((binding nil))
    (setq binding
          (cond
           ((nemacs-main--adopted-global-map-p)
            (if (fboundp 'key-binding)
                (key-binding (vector key) t)
              (emacs-keymap-key-binding (vector key) t)))
           ((and (integerp key)
                 (>= key 0)
                 (< key 256)
                 nemacs-main--single-key-cache
                 (eq nemacs-main--single-key-cache-map nemacs-main--global-keymap))
            (aref nemacs-main--single-key-cache key))
           ((and nemacs-main--global-keymap
                 (integerp key)
                 (>= key 0)
                 (< key 256)
                 (fboundp 'emacs-keymap-keymapp)
                 (emacs-keymap-keymapp nemacs-main--global-keymap)
                 (fboundp 'emacs-keymap-lookup-with-parent))
            (emacs-keymap-lookup-with-parent nemacs-main--global-keymap key))
           (t
            (nemacs-main--lookup-key-vec (vector key)))))
    ;; The standard keymap stores printable ASCII explicitly.  Unicode TTY
    ;; events arrive as unmodified scalar integers and need the same default
    ;; binding.  Consult the real keymap first so explicit commands and
    ;; prefix maps always take precedence.
    (or binding
        (and (integerp key)
             (> key 127)
             (<= key 1114111)
             (not (and (>= key 55296) (<= key 57343)))
             (not (and (>= key 128) (<= key 159)))
             (fboundp 'self-insert-command)
             'self-insert-command))))

(defconst nemacs-main--direct-tui-commands
  '(nemacs-main-find-file-interactive
    nemacs-main-save-buffer-interactive
    nemacs-main-list-buffers-interactive
    nemacs-main-switch-to-buffer-interactive
    nemacs-main-kill-buffer-interactive
    nemacs-main-dired-interactive
    nemacs-main-info-interactive
    nemacs-main-shell-command-interactive
    nemacs-main-query-replace-interactive
    nemacs-main-describe-key-interactive
    emacs-help-gui-describe-bindings-current-context-command
    emacs-help-gui-describe-function-prompt-command
    emacs-help-gui-describe-variable-prompt-command
    emacs-help-gui-apropos-command-prompt-command
    emacs-help-gui-apropos-documentation-prompt-command)
  "Commands that should run by direct `funcall' in the boot TUI.")

(defalias 'nemacs-main--direct-tui-command-p
  (lambda (binding)
    "Return non-nil when BINDING should run directly in the boot TUI.
The standalone `command-execute' shim is still catching up with Emacs'
interactive calling convention.  These commands are implemented in this
module specifically for the `-nw' event loop, so direct `funcall' keeps
the boot path deterministic."
    (emacs-command-loop-key-dispatch-direct-command-p
     binding nemacs-main--direct-tui-commands)))

(defun nemacs-main--apply-self-insert-edit-result (key edit)
  "Apply self-insert EDIT for KEY to TUI repaint hints.
Return the edit end point, or nil when EDIT does not describe a range."
  (let ((beg (plist-get edit :beg))
        (end (plist-get edit :end)))
    (when (and beg end)
      (nemacs-main--set-insert-repaint-hint key beg end))
    end))

(defalias 'nemacs-main--execute-printable-self-insert
  (lambda (key)
    "Execute printable self-insert KEY without `command-execute'.
The normal `command-execute' path is semantically general but expensive
under standalone NeLisp because it has to inspect the interactive form
and build an argument list.  For a bare printable key the argument list
is already known: repeat count 1 and the character itself.
Return the new point for the inlined fast path, or nil when it falls
back to `self-insert-command'."
    (emacs-command-loop-key-dispatch-run-self-insert
     key
     (lambda () (emacs-edit-self-insert-direct key t))
     (lambda (edit)
       (nemacs-main--apply-self-insert-edit-result key edit)))))

(defalias 'nemacs-main--dispatch-printable-self-insert-direct
  (lambda (key)
    "Dispatch printable self-insert KEY on the event-loop fast path."
    (emacs-command-loop-key-dispatch-run-plan
     (list :kind 'self-insert
           :binding 'self-insert-command
           :event key
           :next-prefix [])
     :set-prefix (lambda (prefix)
                   (setq nemacs-main--prefix-keys prefix))
     :set-last-command-event
     (lambda (event)
       (when (boundp 'last-command-event)
         (setq last-command-event event))
       ;; keyboard.c also records the key as the last input and last
       ;; non-menu event; commands such as `map-y-or-n-p' choose between a
       ;; dialog and the minibuffer from it.
       (nemacs-main--note-input-event event))
     :run-self-insert
     (lambda (event _plan)
       (nemacs-main--execute-printable-self-insert event))
     :after-self-insert
     (lambda (_point _plan)
       (unless nemacs-main--repaint-hint
         (setq nemacs-main--repaint-hint 'current-line)))
     :after-command
     (lambda (point-after _plan)
       (nemacs-main--sync-selected-window-point point-after))
     :on-quit #'nemacs-main--keyboard-quit
     :on-self-insert-error #'nemacs-main--command-error)))

(defvar nemacs-main-gui-frontend-feature 'nelisp-gui-frontend
  "Feature that provides the GUI frontend `nemacs-main' starts with --gui.
The frontend is a pluggable backend that depends on this library, not the
other way round, so it is named here instead of required at top level.")

(defun nemacs-main--note-input-event (event)
  "Publish command EVENT as `last-input-event' and, at command level,
`last-nonmenu-event' (`emacs-command-loop-note-command-event')."
  (when (boundp 'last-input-event) (setq last-input-event event))
  (if (fboundp 'emacs-command-loop-note-command-event)
      (emacs-command-loop-note-command-event event)
    (when (boundp 'last-nonmenu-event) (setq last-nonmenu-event event))))

(defvar nemacs-main-gui-xcb-feature 'nelisp-gui-xcb
  "XCB transport feature loaded before user init to publish display properties.")

(defvar nemacs-main-gui-frontend-function 'nelisp-gui-frontend-run
  "Function `nemacs-main' calls after loading the GUI frontend feature.")

(defun nemacs-main--sync-selected-window-buffer (&optional buffer)
  "Make the selected TUI window display BUFFER or the current buffer.
Return non-nil when the selected window's buffer changed."
  (when (and (fboundp 'emacs-window-selected-window)
             (fboundp 'emacs-window-window-buffer)
             (fboundp 'emacs-window-set-window-buffer)
             (or buffer (fboundp 'nelisp-ec-current-buffer)))
    (let* ((w (emacs-window-selected-window))
           (cb (or buffer (nelisp-ec-current-buffer) (current-buffer)))
           (wb (and w (emacs-window-window-buffer w))))
      (when (and w cb (not (eq wb cb)))
        (emacs-window-set-window-buffer w cb))
      (when (and cb
                 (fboundp 'nelisp-ec-set-buffer)
                 (fboundp 'nelisp-ec-current-buffer)
                 (or (not (fboundp 'nelisp-ec-buffer-p))
                     (nelisp-ec-buffer-p cb))
                 (not (eq cb (nelisp-ec-current-buffer))))
        (nelisp-ec-set-buffer cb))
      (and w cb (not (eq wb cb))))))

(defalias 'nemacs-main--dispatch-key-code
  (lambda (key &optional source-event)
    "Process a single KEY through the keymap.
SOURCE-EVENT is the original tui-event plist when one exists.

Accumulates KEY into `nemacs-main--prefix-keys', looks the result up
in `nemacs-main--global-keymap', and:
  - Runs the command via `command-execute' on a non-keymap binding,
    then clears the prefix.
  - Keeps the prefix growing on a keymap binding (= prefix key).
  - Clears the prefix on an unbound sequence (= give up gracefully)."
    (emacs-command-loop-key-dispatch-run-plan
     (emacs-command-loop-key-dispatch-plan
      :events (vector key)
      :prefix nemacs-main--prefix-keys
      :lookup-single #'nemacs-main--lookup-single-key
      :lookup-sequence #'nemacs-main--lookup-key-vec)
     :source-event source-event
     :set-prefix (lambda (prefix)
                   (setq nemacs-main--prefix-keys prefix))
     :set-last-command-event
     (lambda (event)
       (when (boundp 'last-command-event)
         (setq last-command-event event))
       ;; keyboard.c also records the key as the last input and last
       ;; non-menu event; commands such as `map-y-or-n-p' choose between a
       ;; dialog and the minibuffer from it.
       (nemacs-main--note-input-event event))
     :run-self-insert
     (lambda (event _plan)
       (nemacs-main--execute-printable-self-insert event))
     :after-self-insert
     (lambda (_point _plan)
       (unless nemacs-main--repaint-hint
         (setq nemacs-main--repaint-hint 'current-line)))
     :inline-edit-commands '((self-insert-command . self-insert))
     :direct-command-p #'nemacs-main--direct-tui-command-p
     :command-execute (and (fboundp 'command-execute) #'command-execute)
     :after-command
     (lambda (point-after plan)
       (when (and (eq (plist-get plan :kind) 'command)
                  (nemacs-main--sync-selected-window-buffer))
         ;; A command such as find-file changed the displayed buffer; force
         ;; the next repaint to rebuild from the new window contents.
         (setq nemacs-main--repaint-hint nil))
       (nemacs-main--sync-selected-window-point point-after))
     :on-quit #'nemacs-main--keyboard-quit
     :on-error #'nemacs-main--command-error
     :on-direct-error
     (lambda (_binding dispatch)
       (when (fboundp 'message)
         (message "%s" (plist-get dispatch :message)))))))

(defconst nemacs-main--terminal-control-chars
  '((tab . 9) (return . 13) (linefeed . 10) (backspace . 127))
  "Named terminal keys and the characters a GNU terminal frame reads.
GNU's tty input delivers ^I, ^M, ^J and DEL as characters, so
TAB/RET/C-j/DEL bindings (minibuffer completion, `newline') apply.")

(defun nemacs-main--terminal-event (key)
  "Return KEY as GNU's terminal input would deliver it.
Only in the adopted session, whose lookups follow GNU's keymaps."
  (or (and (symbolp key)
           (nemacs-main--adopted-global-map-p)
           (cdr (assq key nemacs-main--terminal-control-chars)))
      key))

(defalias 'nemacs-main--dispatch-key-event
  (lambda (ev)
    "Process a single key EV through the keymap.
EV may be the usual tui-event plist or a plain integer key code from the
printable-byte fast path."
    (nemacs-main--dispatch-key-code
     (nemacs-main--terminal-event (nemacs-main--key-event->key ev)) ev)))

(defun nemacs-main--sync-selected-window-point (&optional known-point)
  "Copy the current buffer point into the selected TUI window cache."
  (when (and (fboundp 'emacs-window-selected-window)
             (fboundp 'emacs-window-window-buffer)
             (fboundp 'emacs-window-set-window-point)
             (fboundp 'nelisp-ec-current-buffer)
             (or known-point (fboundp 'nelisp-ec-point)))
    (let* ((w (emacs-window-selected-window))
           (wb (and w (emacs-window-window-buffer w)))
           (cb (or (nelisp-ec-current-buffer) (current-buffer))))
      (when (and w cb (eq wb cb))
        (emacs-window-set-window-point
         w (or known-point (if (nelisp-ec-current-buffer)
                               (nelisp-ec-point) (point))))))))

(defun nemacs-main--sync-shared-frame-size (cols lines)
  "Record the terminal's COLS x LINES on the selected shared frame.
`frame-width', `frame-height' and Lisp layout decisions read the shared
frame; the TUI canvas was resized separately, so keep the two equal.
Only the size fields change: the canvas already has the new size."
  (when (and (fboundp 'emacs-frame-selected-frame)
             (fboundp 'emacs-frame-p))
    (let ((frame (ignore-errors (emacs-frame-selected-frame))))
      (when (and (emacs-frame-p frame) (integerp cols) (integerp lines)
                 (> cols 0) (> lines 0))
        (setf (emacs-frame-width frame) cols
              (emacs-frame-height frame) lines
              (emacs-frame-pixel-width frame)
              (* cols (emacs-frame-frame-char-width frame))
              (emacs-frame-pixel-height frame)
              (* lines (emacs-frame-frame-char-height frame))))))
  ;; The TTY's public frame is the reader's native frame record, an alist
  ;; (nemacs-frame . t) whose size entries `frame-width' and
  ;; `frame-parameters' read; keep them equal to the terminal as well.
  (let ((native (ignore-errors (selected-frame))))
    (when (and (consp native) (assq 'nemacs-frame native)
               (integerp cols) (integerp lines) (> cols 0) (> lines 0))
      (dolist (entry (list (cons 'width cols) (cons 'height lines)))
        (let ((cell (assq (car entry) native)))
          (when cell (setcdr cell (cdr entry))))))))

(defun nemacs-main--handle-winsize ()
  "Doc 51 Track P — react to a pending SIGWINCH.
If the resize-pending flag is set, query the controlling tty's
current size, propagate to the frame, and force a redraw.  Safe
to call when the builtins are not bound (= host driver) — returns
nil silently.  Returns non-nil when a resize was consumed and applied.

`nemacs-main--frame' is an `emacs-tui-backend-frame', so we route
through `emacs-tui-backend-frame-resize' (= the TUI-side resize)
not `emacs-frame-set-frame-size' (= the higher-level frame
abstraction's resize, which expects an `emacs-frame')."
  (let ((changed nil))
    (when (and (fboundp 'terminal-take-winsize-changed)
               (terminal-take-winsize-changed))
      (when (fboundp 'terminal-current-winsize)
        (let ((sz (terminal-current-winsize)))
          (when (and sz (consp sz)
                     (integerp (car sz)) (integerp (cdr sz))
                     nemacs-main--frame nemacs-main--backend
                     (fboundp 'emacs-tui-backend-frame-resize))
            (condition-case err
                (progn
                  (emacs-tui-backend-frame-resize nemacs-main--backend
                                                  nemacs-main--frame
                                                  (car sz) (cdr sz))
                  ;; Re-lay out the window tree for the new size, as the
                  ;; startup path does, so every window and its mode line
                  ;; get rows in the resized frame.
                  (when (fboundp 'emacs-window-layout-frame)
                    (nemacs-main--layout-tui-frame (car sz) (cdr sz)))
                  (nemacs-main--sync-shared-frame-size (car sz) (cdr sz))
                  (setq changed t))
              (error
               (when (fboundp 'message)
                 (message "nemacs: SIGWINCH resize failed: %S" err))))))))
    changed))

(defun nemacs-main--handle-sigcont ()
  "Doc 51 Track Q — react to a SIGCONT (= just-resumed-from-suspend).
The TSTP handler dropped raw mode before suspending; on resume we
re-enter raw mode + force a full redraw.  Safe under host driver.
Returns non-nil when a SIGCONT was consumed."
  (let ((changed nil))
    (when (and (fboundp 'terminal-take-sigcont)
               (terminal-take-sigcont))
      (setq changed t)
      (when (fboundp 'nemacs-main--enable-tty-raw-input)
        (nemacs-main--enable-tty-raw-input))
      ;; Treat resume as an implicit resize too — terminal geometry
      ;; could have changed while we were suspended.
      (when (and (fboundp 'terminal-current-winsize)
                 (fboundp 'emacs-tui-backend-frame-resize)
                 nemacs-main--frame nemacs-main--backend)
        (let ((sz (terminal-current-winsize)))
          (when (and sz (consp sz)
                     (integerp (car sz)) (integerp (cdr sz)))
            (condition-case _
                (progn
                  (emacs-tui-backend-frame-resize nemacs-main--backend
                                                  nemacs-main--frame
                                                  (car sz) (cdr sz))
                  (nemacs-main--layout-tui-frame (car sz) (cdr sz)))
              (error nil))))))
    changed))

;;;; --- minibuffer-style line read (Doc 51 Track C) ----------------------

(defun nemacs-main--read-line-decoded-route-p ()
  "Return non-nil when minibuffer input comes from decoded TUI events."
  (and nemacs-main--event-handle
       (fboundp 'emacs-tui-event-poll-printable-byte)
       (fboundp 'emacs-tui-event-poll)))

(defun nemacs-main--read-line-printable-p (char decoded-route-p)
  "Return non-nil if CHAR is printable for the active input route.
DECODED-ROUTE-P allows Unicode scalar values and excludes C1 controls."
  (and (integerp char)
       (if decoded-route-p
           (and (>= char 32)
                (<= char #x10ffff)
                (not (and (>= char #x7f) (<= char #x9f)))
                (not (and (>= char #xd800) (<= char #xdfff))))
         (and (>= char 32) (<= char 126)))))

(defun nemacs-main--read-line-next-byte (timeout-ms)
  "Return the next minibuffer input byte, or nil on timeout.
Prefer the active `emacs-tui-event' handle so bytes already parsed while
dispatching a prefix key remain visible to prompt readers.  Fall back to
the NeLisp raw-stdin builtin for minimal prepared paths without an event
handle."
  (cond
   ((nemacs-main--read-line-decoded-route-p)
    (let ((ev (or (emacs-tui-event-poll-printable-byte
                   nemacs-main--event-handle)
                  (emacs-tui-event-poll nemacs-main--event-handle
                                        timeout-ms))))
      (cond
       ((integerp ev) ev)
       ((and (consp ev) (eq (plist-get ev :type) 'key))
        (let ((name (plist-get ev :name))
              (mods (plist-get ev :modifiers)))
          (cond
           ((memq name '(return linefeed)) 13)
           ((eq name 'backspace) 127)
           ((and (integerp name) (null mods)) name)
           ((and (integerp name)
                 (memq 'control mods)
                 (or (and (>= name ?a) (<= name ?z))
                     (and (>= name ?A) (<= name ?Z))))
            (let ((lower (if (and (>= name ?A) (<= name ?Z))
                             (+ name (- ?a ?A))
                           name)))
              (1+ (- lower ?a))))
           ((and (integerp name) (memq 'control mods) (= name ?g)) 7)
           ((and (integerp name) (memq 'control mods) (= name ?h)) 8)
           ((and (integerp name) (memq 'control mods) (= name ?m)) 13)
           (t nil))))
       (t nil))))
   ((fboundp 'read-stdin-byte-available)
    (read-stdin-byte-available timeout-ms))
   (t nil)))

(defun nemacs-main--tui-size ()
  "Return (WIDTH . HEIGHT) of the live TUI frame, or 80x24 without one."
  (let ((frame (and (boundp 'nemacs-main--frame) nemacs-main--frame)))
    (cons (or (and frame (fboundp 'emacs-tui-backend-frame-width)
                   (ignore-errors (emacs-tui-backend-frame-width frame)))
              80)
          (or (and frame (fboundp 'emacs-tui-backend-frame-height)
                   (ignore-errors (emacs-tui-backend-frame-height frame)))
              24))))

(defun nemacs-main--read-line-rows (line width)
  "Split LINE into terminal rows of WIDTH columns, as GNU wraps the minibuffer.
Every row but the last ends with the `\\' continuation glyph in its last
column."
  (let ((rows nil) (row "") (used 0) (limit (max 1 (1- width))))
    (dolist (ch (string-to-list line))
      (let ((w (if (fboundp 'char-width) (char-width ch) 1)))
        (when (> (+ used w) limit)
          (push (concat row (make-string (- limit used) ?\s) "\\") rows)
          (setq row "" used 0))
        (setq row (concat row (string ch)) used (+ used w))))
    (nreverse (cons row rows))))

(defun nemacs-main--read-line-repaint (prompt input)
  "Paint PROMPT and INPUT at the bottom of the active TUI frame.
A line wider than the frame wraps upward over several rows like GNU's
growing minibuffer window, at most `max-mini-window-height' of the frame;
the cursor ends after INPUT."
  ;; A blocking prompt does not return to the event loop, so consume a
  ;; terminal resize here (GNU redisplays the frame at the new size
  ;; while the minibuffer is active) and repaint the windows behind it.
  (when (ignore-errors (nemacs-main--handle-winsize))
    (ignore-errors (nemacs-main--repaint-tui)))
  (let* ((size (nemacs-main--tui-size))
         (width (max 2 (car size)))
         (height (max 1 (cdr size)))
         (rows (nemacs-main--read-line-rows (concat prompt input) width))
         (max-rows (max 1 (let ((m (and (boundp 'max-mini-window-height)
                                         max-mini-window-height)))
                            (cond ((integerp m) m)
                                  ((floatp m) (floor (* m height)))
                                  (t 1)))))
         (rows (if (> (length rows) max-rows) (last rows max-rows) rows))
         (_ (setq nemacs-main--read-line-max-rows
                  (max nemacs-main--read-line-max-rows (length rows))))
         (first (1+ (- height (length rows))))
         (out "")
         (row first))
    (dolist (text rows)
      (let ((pad (- width (string-width text))))
        (setq out (concat out "\e[" (number-to-string row) ";1H" text
                          (if (> pad 0) (make-string pad ?\s) ""))
              row (1+ row))))
    (setq out (concat out "\e[" (number-to-string height) ";"
                      (number-to-string
                       (min width (1+ (string-width (car (last rows))))))
                      "H"))
    (if (fboundp 'emacs-tui-backend-emit)
        (emacs-tui-backend-emit out)
      (princ out))))

(defun nemacs-main--read-line-blocking (prompt &optional initial)
  "Doc 51 Track C (2026-05-04) — block-read a line via TUI canvas.

Paints PROMPT at the bottom row of `nemacs-main--frame', echoes
each key as the user types, supports backspace, and returns the
typed string on RET (= byte 13).  Returns nil on C-g (= byte 7).
Blocks the event loop while reading — no other commands fire.

This is intentionally a minimal `read-from-minibuffer'-replacement
(= the full minibuffer machinery is too heavy for the boot path).
Used by `nemacs-main-find-file-interactive'."
  (if (memq (nemacs-main-option :frontend) '(xcb win32))
      (emacs-minibuffer-read-string prompt initial)
    (if (and (eq (or (nemacs-main-option :driver) 'host) 'host)
           (boundp 'noninteractive)
           (not noninteractive)
           (fboundp 'read-string))
      (let ((overriding-terminal-local-map nil))
        (read-string prompt initial))
    (let ((input (or initial ""))
          (done   nil)
          (cancel nil))
      (nemacs-main--read-line-repaint prompt input)
      (while (not done)
        (let ((b (nemacs-main--read-line-next-byte 100)))
          (when b
            (cond
             ((= b 13) (setq done t))                             ; RET
             ((= b 7)  (setq cancel t done t))                    ; C-g
             ((or (= b 127) (= b 8))                              ; BS / DEL
              (when (> (length input) 0)
                (setq input (substring input 0 (1- (length input))))
                (nemacs-main--read-line-repaint prompt input)))
            ((nemacs-main--read-line-printable-p
              b (nemacs-main--read-line-decoded-route-p))
              (setq input (concat input (string b)))
              ;; Drain immediately queued printable bytes in one paint pass.
              ;; PTY smokes often write an entire path/command at once; doing
              ;; one bottom-row emit per byte makes long paths miss the
              ;; short daily-driver observation window.
              (let ((more t))
                (while more
                  (let ((next (nemacs-main--read-line-next-byte 0)))
                    (cond
                     ((null next)
                      (setq more nil))
                     ((= next 13)
                      (setq done t
                            more nil))
                     ((= next 7)
                      (setq cancel t
                            done t
                            more nil))
                     ((or (= next 127) (= next 8))
                      (when (> (length input) 0)
                        (setq input (substring input 0 (1- (length input))))))
                     ((nemacs-main--read-line-printable-p
                       next (nemacs-main--read-line-decoded-route-p))
                      (setq input (concat input (string next))))
                     (t
                      (setq more nil))))))
              (nemacs-main--read-line-repaint prompt input))))))
      (if cancel nil input)))))

(defun nemacs-main--run-file-visit ()
  "Run the TUI find-file command through the shared IO helper."
  (interactive)
  (emacs-fileio-run-find-file-command
   :read-string #'nemacs-main--read-line-blocking
   :sync-window (lambda (buffer)
                  (when (nemacs-main--sync-selected-window-buffer buffer)
                    (setq nemacs-main--repaint-hint nil)))
   :message-function #'message))

(defalias 'nemacs-main-find-file-interactive
  #'nemacs-main--run-file-visit)

(defun nemacs-main--gnu-save-buffer-p ()
  "Return non-nil when GNU files.el provides `save-buffer' in this session."
  (and (eq (nemacs-main-option :driver) 'nelisp)
       (fboundp 'basic-save-buffer)
       (let ((file (symbol-file 'save-buffer)))
         (and (stringp file)
              (string-match-p "/files\\.elc?\\'" file)))))

(defun nemacs-main--run-file-save ()
  "Run the TUI save-buffer command through the shared IO helper.
When GNU's files.el is loaded, use its `save-buffer', so a save runs
`before-save-hook', `require-final-newline', backups, `write-file-functions'
and `after-save-hook' exactly as in GNU Emacs."
  (interactive)
  (if (nemacs-main--gnu-save-buffer-p)
      ;; save-buffer's (interactive "p"): C-u makes a backup, as in GNU.
      (save-buffer (prefix-numeric-value current-prefix-arg))
    (nemacs-main--run-file-save-direct)))

(defun nemacs-main--run-file-save-direct ()
  "Save through the shared IO helper (no GNU files.el)."
  (emacs-fileio-run-save-buffer-command
   :read-string #'nemacs-main--read-line-blocking
   :current-buffer
   (lambda ()
     (or (and (eq (or (nemacs-main-option :driver) 'host) 'host)
              (boundp 'noninteractive)
              (not noninteractive)
              (fboundp 'current-buffer)
              (current-buffer))
         (and (fboundp 'nelisp-ec-current-buffer)
              (nelisp-ec-current-buffer))
         (current-buffer)))
   :file-function #'emacs-fileio-buffer-file-direct
   :message-function #'message))

(defalias 'nemacs-main-save-buffer-interactive
  #'nemacs-main--run-file-save)

(defun nemacs-main--require-buffer-ui ()
  "Load and return non-nil when the buffer UI layer is available."
  (or (featurep 'emacs-buffer-ui)
      (condition-case err
          (progn
            (require 'emacs-buffer-ui)
            t)
        (error
         (when (fboundp 'message)
           (message "buffer UI unavailable: %S" err))
         nil))))

(defun nemacs-main--run-switch-buffer ()
  "Run the TUI switch-buffer command through the shared BUF UI helper."
  (interactive)
  (when (nemacs-main--require-buffer-ui)
    (emacs-buffer-ui-run-switch-buffer-command
     :read-string #'nemacs-main--read-line-blocking
     :sync-window #'nemacs-main--sync-selected-window-buffer
     :after-success (lambda (_buffer)
                      (setq nemacs-main--repaint-hint nil))
     :message-function #'message)))

(defalias 'nemacs-main-switch-to-buffer-interactive
  #'nemacs-main--run-switch-buffer)

(defun nemacs-main--run-buffer-menu ()
  "Run the TUI list-buffers command through the shared BUF UI helper."
  (interactive)
  (when (nemacs-main--require-buffer-ui)
    (emacs-buffer-ui-run-list-buffers-command
     :sync-window #'nemacs-main--sync-selected-window-buffer
     :emit-text #'nemacs-main--emit-screen-text
     :after-success (lambda (_buffer)
                      (setq nemacs-main--repaint-hint nil))
     :message-function #'message)))

(defalias 'nemacs-main-list-buffers-interactive
  #'nemacs-main--run-buffer-menu)

(defun nemacs-main--run-buffer-kill ()
  "Run the TUI kill-buffer command through the shared BUF UI helper."
  (interactive)
  (when (nemacs-main--require-buffer-ui)
    (emacs-buffer-ui-run-kill-buffer-command
     :read-string #'nemacs-main--read-line-blocking
     :sync-window (lambda (_buffer)
                    (nemacs-main--sync-selected-window-buffer))
     :after-success (lambda (_buffer)
                      (setq nemacs-main--repaint-hint nil))
     :message-function #'message)))

(defalias 'nemacs-main-kill-buffer-interactive
  #'nemacs-main--run-buffer-kill)

(defvar nemacs-main--mx-command-feature-hints
  '((dired . dired)
    (shell-command . emacs-shell-command)
    (async-shell-command . emacs-shell-command)
    (ielm . ielm)
    (project-find-file . project)
    (project-switch-project . project)
    (info . info)
    (Info-next . info)
    (Info-prev . info)
    (Info-up . info)
    (describe-function . help-fns)
    (describe-variable . help-fns)
    (describe-key . help-fns)
    (describe-bindings . help-fns)
    (apropos . help-fns)
    (apropos-command . help-fns)
    (apropos-documentation . help-fns))
  "Feature hints for common daily-driver `M-x' commands.")

(defun nemacs-main--mx-read-nonempty (prompt)
  "Read a non-empty string with PROMPT, returning nil on empty/cancel."
  (let ((value (nemacs-main--read-line-blocking prompt)))
    (and value (> (length value) 0) value)))

(defun nemacs-main--display-text-buffer (name text)
  "Display TEXT in a lightweight standalone buffer named NAME."
  (let ((buffer (and (fboundp 'nelisp-ec-generate-new-buffer)
                     (nelisp-ec-generate-new-buffer name))))
    (unless buffer
      (signal 'error (list "cannot create buffer" name)))
    (when (and (fboundp 'nelisp-ec-with-current-buffer)
               (fboundp 'nelisp-ec-erase-buffer)
               (fboundp 'nelisp-ec-insert))
      (nelisp-ec-with-current-buffer buffer
        (nelisp-ec-erase-buffer)
        (nelisp-ec-insert text)))
    (when (fboundp 'nelisp-ec-set-buffer)
      (nelisp-ec-set-buffer buffer))
    (when (nemacs-main--sync-selected-window-buffer buffer)
      (setq nemacs-main--repaint-hint nil))
    buffer))

(defvar nemacs-main--tui-dired-directory "")
(defvar nemacs-main--tui-dired-buffer-name "*Dired*")
(defvar nemacs-main--tui-info-buffer-name "*info*")
(defvar nemacs-main--tui-help-buffer-name "*Help*")
(defvar nemacs-main--tui-info-title "")

(defun nemacs-main--default-directory ()
  "Return the TUI default directory as a string."
  (if (and (boundp 'default-directory)
           (stringp default-directory))
      default-directory
    "."))

(defun nemacs-main--directory-files (directory)
  "Return DIRECTORY entries for the TUI runtime backend."
  (cond
   ((fboundp 'nelisp-ec-directory-files)
    (nelisp-ec-directory-files directory nil nil nil nil))
   ((fboundp 'directory-files)
    (directory-files directory nil nil t))
   (t nil)))

(defun nemacs-main--tui-apply-display-prefix (_action)
  "TUI direct backend placeholder for GUI display-prefix ACTION."
  nil)

(defalias 'nemacs-main--tui-dired-list-directory
  (lambda (directory)
    "Render DIRECTORY through the shared GUI Dired command core."
    (emacs-dired-min-gui-render-directory-buffer
     directory
     :default-directory #'nemacs-main--default-directory
     :directory-files #'nemacs-main--directory-files
     :emit-text #'nemacs-main--emit-screen-text
     :display-buffer #'nemacs-main--display-text-buffer
     :set-directory (lambda (dir)
                      (setq nemacs-main--tui-dired-directory dir))
     :set-buffer-name (lambda (buffer-name)
                        (setq nemacs-main--tui-dired-buffer-name buffer-name))
     :buffer-name "*Dired*")))

(defun nemacs-main--tui-show-help-buffer (_title body)
  "Render BODY through the TUI Help buffer."
  (setq nemacs-main--tui-help-buffer-name "*Help*")
  (nemacs-main--emit-screen-text body)
  (nemacs-main--display-text-buffer nemacs-main--tui-help-buffer-name body)
  nemacs-main--tui-help-buffer-name)

(defun nemacs-main--tui-show-info-buffer (title body)
  "Render TITLE and BODY through the TUI Info buffer."
  (let ((text (concat title "\n\n" body)))
    (setq nemacs-main--tui-info-title title
          nemacs-main--tui-info-buffer-name "*info*")
    (nemacs-main--emit-screen-text text)
    (nemacs-main--display-text-buffer nemacs-main--tui-info-buffer-name text)
    nemacs-main--tui-info-buffer-name))

(defun nemacs-main--tui-key-description (byte)
  "Return a GUI key description for BYTE."
  (cond
   ((not byte) "unknown")
   ((and (integerp byte) (> byte 0) (< byte 27))
    (concat "C-" (char-to-string (+ ?a byte -1))))
   ((and (integerp byte) (= byte 127)) "DEL")
   ((integerp byte) (char-to-string byte))
   (t "unknown")))

(defalias 'nemacs-main--tui-help-keymap-source
  #'emacs-help-gui-standard-keymap-source)

(defun nemacs-main--install-tui-gui-adapters ()
  "Install direct TUI backends for shared GUI command runtimes."
  (when (fboundp 'emacs-dired-min-gui-register-backend)
    (emacs-dired-min-gui-register-backend
     :list-directory 'nemacs-main--tui-dired-list-directory
     :current-directory (lambda ()
                          (if (and (boundp 'emacs-dired-min-gui-directory)
                                   (stringp emacs-dired-min-gui-directory)
                                   (> (length emacs-dired-min-gui-directory) 0))
                              emacs-dired-min-gui-directory
                            nemacs-main--tui-dired-directory))
     :current-target (lambda () "")
     :current-file-name (lambda () "")
     :current-status (lambda () "ok")
     :buffer-name (lambda () nemacs-main--tui-dired-buffer-name)
     :apply-display-prefix 'nemacs-main--tui-apply-display-prefix))
  (when (fboundp 'emacs-help-gui-register-backend)
    (emacs-help-gui-register-backend
     :current-arg (lambda () emacs-help-gui-arg)
     :current-file-name (lambda () "")
     :buffer-name (lambda () nemacs-main--tui-help-buffer-name)
     :buffer-read-only-p (lambda () t)
     :window-layout (lambda () "single")
     :keymap-source 'nemacs-main--tui-help-keymap-source
     :user-keymap-source (lambda () "")
     :minibuffer-keymap-source (lambda () "")
     :current-status (lambda () "ok")
     :read-symbol-name 'nemacs-main--mx-read-nonempty
     :show-help-buffer 'nemacs-main--tui-show-help-buffer))
  (when (fboundp 'emacs-info-gui-register-backend)
    (emacs-info-gui-register-backend
     :current-arg (lambda () emacs-info-gui-arg)
     :current-status (lambda () "ok")
     :buffer-name (lambda () nemacs-main--tui-info-buffer-name)
     :current-file (lambda () emacs-info-gui-file)
     :current-node (lambda () emacs-info-gui-node)
     :read-file (lambda (path)
                  (cond
                   ((and path (not (equal path "")) (fboundp 'rdf)) (rdf path))
                   ((and path (not (equal path "")) (fboundp 'insert-file-contents))
                    (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string)))
                   (t "")))
     :show-info-buffer 'nemacs-main--tui-show-info-buffer
     :file-exists-p (lambda (path)
                      (and path (not (equal path ""))
                           (fboundp 'file-exists-p)
                           (file-exists-p path)))
     :write-state (lambda (_file _node) nil)
     :current-header (lambda () nemacs-main--tui-info-title)
     :apply-display-prefix 'nemacs-main--tui-apply-display-prefix)))

(declare-function emacs-shell-command-run-lightweight-command
                  "emacs-shell-command" (&rest plist))

(defun nemacs-main--run-shell ()
  "Run the TUI shell command through the shared shell helper."
  (interactive)
  (emacs-shell-command-run-lightweight-command
   :read-string #'nemacs-main--mx-read-nonempty
   :emit-function #'nemacs-main--emit-screen-text
   :display-function #'nemacs-main--display-text-buffer))

(defalias 'nemacs-main-shell-command-interactive
  #'nemacs-main--run-shell)

(defun nemacs-main--join-lines (lines)
  "Join LINES with newlines."
  (let ((out ""))
    (dolist (line lines)
      (setq out (concat out line "\n")))
    out))

(defun nemacs-main--emit-screen-text (text)
  "Emit TEXT directly near the top-left of the TUI screen."
  (let ((out (concat "\e[1;1H" text)))
    (if (fboundp 'emacs-tui-backend-emit)
        (emacs-tui-backend-emit out)
      (princ out))))

(declare-function emacs-dired-min-gui-run-directory-command
                  "emacs-dired-min-gui" (&rest plist))

(defun nemacs-main--run-directory-browser ()
  "Run TUI Dired through the shared Dired helper."
  (interactive)
  (emacs-dired-min-gui-run-directory-command
   :install-function #'nemacs-main--install-tui-gui-adapters
   :read-string #'nemacs-main--mx-read-nonempty
   :default-directory #'nemacs-main--default-directory
   :buffer-name nemacs-main--tui-dired-buffer-name))

(defalias 'nemacs-main-dired-interactive
  #'nemacs-main--run-directory-browser)

(declare-function emacs-info-run-current-context-command
                  "emacs-info" (command &rest plist))

(defun nemacs-main--run-info-directory ()
  "Run the TUI Info directory command through the shared Info helper."
  (interactive)
  (emacs-info-run-current-context-command
   'info
   :install-function #'nemacs-main--install-tui-gui-adapters))

(defalias 'nemacs-main-info-interactive
  #'nemacs-main--run-info-directory)

(defun nemacs-main--run-info-file ()
  "Run the TUI Info file command through the shared Info helper."
  (interactive)
  (emacs-info-run-current-context-command
   'info
   :install-function #'nemacs-main--install-tui-gui-adapters
   :read-string #'nemacs-main--mx-read-nonempty
   :prompt "Info file: "))

(defalias 'nemacs-main-info-file-interactive
  #'nemacs-main--run-info-file)

(defun nemacs-main--run-info-next ()
  "Run the TUI Info-next command through the shared Info helper."
  (interactive)
  (emacs-info-run-current-context-command
   'Info-next
   :install-function #'nemacs-main--install-tui-gui-adapters))

(defalias 'nemacs-main-info-next-interactive
  #'nemacs-main--run-info-next)

(defun nemacs-main--run-info-prev ()
  "Run the TUI Info-prev command through the shared Info helper."
  (interactive)
  (emacs-info-run-current-context-command
   'Info-prev
   :install-function #'nemacs-main--install-tui-gui-adapters))

(defalias 'nemacs-main-info-prev-interactive
  #'nemacs-main--run-info-prev)

(defun nemacs-main--run-info-up ()
  "Run the TUI Info-up command through the shared Info helper."
  (interactive)
  (emacs-info-run-current-context-command
   'Info-up
   :install-function #'nemacs-main--install-tui-gui-adapters))

(defalias 'nemacs-main-info-up-interactive
  #'nemacs-main--run-info-up)

(declare-function emacs-help-gui-run-key-help-command
                  "emacs-help-gui" (&rest plist))

(defun nemacs-main--run-key-help ()
  "Run TUI key help through the shared Help helper."
  (interactive)
  (emacs-help-gui-run-key-help-command
   :install-function #'nemacs-main--install-tui-gui-adapters
   :read-key #'nemacs-main--read-line-next-byte
   :key-description #'nemacs-main--tui-key-description))

(defalias 'nemacs-main-describe-key-interactive
  #'nemacs-main--run-key-help)

(declare-function emacs-query-replace-run-command
                  "emacs-replace" (&rest plist))

(defun nemacs-main--run-replace ()
  "Run TUI query-replace through the shared replace helper."
  (interactive)
  (emacs-query-replace-run-command
   :read-string #'nemacs-main--mx-read-nonempty
   :read-confirmation #'nemacs-main--read-line-next-byte
   :current-buffer #'current-buffer
   :start-function #'point
   :after-success (lambda (_session)
                    (setq nemacs-main--repaint-hint nil))))

(defalias 'nemacs-main-query-replace-interactive
  #'nemacs-main--run-replace)

(defun nemacs-main--mx-help-describe-function ()
  "Run the TUI describe-function M-x handler."
  (nemacs-main--install-tui-gui-adapters)
  (emacs-help-gui-describe-function-prompt-command))

(defun nemacs-main--mx-help-describe-variable ()
  "Run the TUI describe-variable M-x handler."
  (nemacs-main--install-tui-gui-adapters)
  (emacs-help-gui-describe-variable-prompt-command))

(defun nemacs-main--mx-help-describe-bindings ()
  "Run the TUI describe-bindings M-x handler."
  (nemacs-main--install-tui-gui-adapters)
  (emacs-help-gui-current-context-command 'describe-bindings))

(defun nemacs-main--mx-help-apropos ()
  "Run the TUI apropos-command M-x handler."
  (nemacs-main--install-tui-gui-adapters)
  (emacs-help-gui-apropos-command-prompt-command))

(defun nemacs-main--mx-help-apropos-documentation ()
  "Run the TUI apropos-documentation M-x handler."
  (nemacs-main--install-tui-gui-adapters)
  (emacs-help-gui-apropos-documentation-prompt-command))

(defvar nemacs-main--mx-handlers
  '((find-file . nemacs-main-find-file-interactive)
    (switch-to-buffer . nemacs-main-switch-to-buffer-interactive)
    (list-buffers . nemacs-main-list-buffers-interactive)
    (kill-buffer . nemacs-main-kill-buffer-interactive)
    (dired . nemacs-main-dired-interactive)
    (shell-command . nemacs-main-shell-command-interactive)
    (async-shell-command . nemacs-main-shell-command-interactive)
    (Info-directory . nemacs-main-info-interactive)
    (info . nemacs-main-info-file-interactive)
    (Info-next . nemacs-main-info-next-interactive)
    (Info-prev . nemacs-main-info-prev-interactive)
    (Info-up . nemacs-main-info-up-interactive)
    (query-replace . nemacs-main-query-replace-interactive))
  "TUI-specific handlers for commands selected through M-x.")

(defvar nemacs-main--mx-prefix-arg nil
  "Prefix argument given to the running `M-x', passed to its command.")

(defun nemacs-main--run-mx (command)
  "Run COMMAND selected by the TUI `M-x' prompt."
  (emacs-command-loop-dispatch-command-with-handlers
   command nemacs-main--mx-handlers
   :ensure-command
   (lambda (cmd)
     (emacs-command-loop-ensure-command
      cmd
      :feature-alist nemacs-main--mx-command-feature-hints
      :message-function #'message))
   :call-command
   (lambda (cmd)
     ;; simple.el `execute-extended-command': the chosen command sees
     ;; the prefix argument typed before M-x.
     (when nemacs-main--mx-prefix-arg
       (emacs-command-loop--set-prefix-arg nemacs-main--mx-prefix-arg))
     (if (and (eq (or (nemacs-main-option :driver) 'host) 'host)
              (boundp 'noninteractive)
              (not noninteractive))
         (let ((overriding-terminal-local-map nil))
           (command-execute cmd))
       (command-execute cmd)))
   :after-command
   (lambda (_cmd _result)
     (when (nemacs-main--sync-selected-window-buffer)
       (setq nemacs-main--repaint-hint nil)))
   :message-function #'message))

(defun nemacs-main--run-mx-entry (&optional prefixarg)
  "Doc 51 Track C — read and run an extended command via the TUI prompt.
PREFIXARG is the raw prefix typed before M-x; the command runs with it."
  (interactive "P")
  (let ((nemacs-main--mx-prefix-arg prefixarg))
    (emacs-command-loop-run-extended-command
     :read-string #'nemacs-main--mx-read-nonempty
     :dispatch-command #'nemacs-main--run-mx
     :message-function #'message)))

(defalias 'nemacs-main-execute-extended-command
  #'nemacs-main--run-mx-entry)

(defun nemacs-main--drain-once (timeout-ms)
  "Pull one event and dispatch it.  Returns t when an event ran, nil
  on idle.  Honours TIMEOUT-MS (= caller's poll budget).

Doc 51 (2026-05-04): polls the `emacs-tui-event' handle FIRST
(= drains stdin → key events) and falls back to the backend's
in-process queue for any test-injected events.  Without this,
stdin under the nelisp driver was never consumed — bytes piled
up in the kernel buffer until program exit."
  (let ((ev nil))
    ;; 1) stdin → key events via the tui-event handle.
    (when (and nemacs-main--event-handle
               (fboundp 'emacs-tui-event-poll-printable-byte))
      (setq ev
            (emacs-tui-event-poll-printable-byte
             nemacs-main--event-handle)))
    (when (and (null ev)
               nemacs-main--event-handle
               (fboundp 'emacs-tui-event-poll))
      (setq ev (emacs-tui-event-poll nemacs-main--event-handle timeout-ms)))
    ;; 2) Fallback: in-process backend queue (= test injection).
    (when (and (null ev)
               nemacs-main--backend
               (fboundp 'emacs-tui-backend-event-poll))
      ;; Use 0 timeout so we don't double-wait — the tui-event poll
      ;; above already waited the budget when its queue was empty.
      (setq ev (emacs-tui-backend-event-poll nemacs-main--backend 0)))
    (cond
     ((null ev) nil)
     ;; tui-event key plist (= raw stdin byte translated to a key).
     ;; Route through the keymap dispatcher.
     ((and (consp ev) (eq (plist-get ev :type) 'key))
      (nemacs-main--dispatch-key-event ev)
      t)
     ;; Plain printable ASCII byte from `emacs-tui-event-poll-printable-byte'.
     ((integerp ev)
      (nemacs-main--dispatch-key-code ev ev)
      t)
     ;; Convention: event vector / list whose head matches a
     ;; bound-symbol command runs through `command-execute'.
     ((and (or (vectorp ev) (consp ev))
           (fboundp 'command-execute))
      ;; Each vector/list command is one command for command-scoped
      ;; state such as echo-area printing.
      (when (boundp 'emacs-command-loop-command-serial)
        (set 'emacs-command-loop-command-serial
             (1+ (symbol-value 'emacs-command-loop-command-serial))))
      (condition-case _
          (cond
           ((vectorp ev)
            (let ((cmd (aref ev 0)))
              (when (and (symbolp cmd) (commandp cmd))
                (command-execute cmd))))
           ((symbolp (car ev))
            (let ((cmd (car ev)))
              (when (commandp cmd) (command-execute cmd)))))
        (quit (nemacs-main--keyboard-quit)))
      t)
     (t
      ;; Unknown event shape: log + continue.
      (when (fboundp 'message)
        (message "nemacs: ignoring event %S" ev))
      t))))

(defvar nemacs-main--input-burst-limit 32
  "Maximum number of immediately queued input events handled per tick.

The first event in a tick may wait for the poll budget.  Follow-up
events are drained with timeout 0 and repainted together, so continuous
typing does not force one terminal repaint per queued byte.  The limit
keeps command execution bounded if input or tests keep producing events
without ever going idle.")

(defun nemacs-main--drain-input-burst (timeout-ms)
  "Drain one waited event plus queued follow-up events.
Returns non-nil when at least one event ran."
  (let ((count 0)
        (insert-text "")
        (insert-beg nil)
        (insert-end nil)
        (insert-burst-p t))
    (when (nemacs-main--drain-once timeout-ms)
      (setq count 1)
      (let* ((hint nemacs-main--repaint-hint)
             (char (nemacs-main--insert-repaint-hint-char hint))
             (beg (nemacs-main--insert-repaint-hint-beg hint))
             (end (nemacs-main--insert-repaint-hint-end hint)))
        (if (and (integerp char) (integerp beg) (integerp end))
            (setq insert-text (string char)
                  insert-beg beg
                  insert-end end)
          (setq insert-burst-p nil)))
      (while (and (not nemacs-main--quit-flag)
                  (< count nemacs-main--input-burst-limit)
                  (nemacs-main--drain-once 0))
        (setq count (1+ count))
        (let* ((hint nemacs-main--repaint-hint)
               (char (nemacs-main--insert-repaint-hint-char hint))
               (beg (nemacs-main--insert-repaint-hint-beg hint))
               (end (nemacs-main--insert-repaint-hint-end hint)))
          (if (and insert-burst-p
                   (integerp char) (integerp beg) (integerp end)
                   (= beg insert-end))
              (setq insert-text (concat insert-text (string char))
                    insert-end end)
            (setq insert-burst-p nil)))))
    (cond
     ((and (> count 1) insert-burst-p (> (length insert-text) 0))
      (nemacs-main--set-insert-text-repaint-hint
       insert-text insert-beg insert-end))
     ((> count 1)
      ;; Multiple arbitrary commands may invalidate more than one row or
      ;; window; avoid reusing the last command's narrow hint.
      (setq nemacs-main--repaint-hint nil)))
    (> count 0)))

(defun nemacs-main--repaint-tui ()
  "Repaint the realised TUI frame once.
Returns non-nil when a repaint was attempted.  The event loop calls
  this only after input, resize, or resume activity so an idle terminal
  does not continuously rebuild and flush the canvas."
  (when (and nemacs-main--redisplay nemacs-main--frame)
    (cond
     ;; A core handle keeps the standalone painter even when the full
     ;; formatter library is loaded.  Shared rendering visits every leaf
     ;; without building the full engine's glyph matrix per input burst.
     ((and (fboundp 'emacs-redisplay-core-repaint)
           (consp nemacs-main--redisplay))
	      (unwind-protect
	          (condition-case _
	              (if (and (or (eq nemacs-main--repaint-hint 'current-line)
	                           (nemacs-main--insert-repaint-hint-p
	                            nemacs-main--repaint-hint))
	                       (fboundp 'emacs-redisplay-core-repaint-current-line))
                  (emacs-redisplay-core-repaint-current-line
                   nemacs-main--redisplay nemacs-main--frame
                   nemacs-main--repaint-hint)
                (emacs-redisplay-core-repaint nemacs-main--redisplay
                                              nemacs-main--frame))
            (error nil))
        (setq nemacs-main--repaint-hint nil)))
     (t
      ;; Doc 51 Track S — re-fontify any dirty interval that the
      ;; just-dispatched edit recorded.  Cheap when nothing is dirty
      ;; (= early-exit on nil).
      (when (fboundp 'emacs-font-lock-flush-pending)
        (condition-case _ (emacs-font-lock-flush-pending) (error nil)))
      ;; Doc 51 Track A — re-paint the canvas from buffer state AFTER
      ;; input dispatch, so `self-insert-command' / `delete-backward-char'
      ;; / etc. show up on the next flush.
      ;;
      ;; Track V (2026-05-04): walk every leaf via
      ;; `emacs-redisplay-redisplay' so a fresh `split-window' /
      ;; `delete-window' / `other-window' immediately re-paints all
      ;; visible windows (= not just the selected one).  Falls back to
      ;; the per-window call when `redisplay' isn't available
      ;; (= early bootstrap).
      (cond
       ((fboundp 'emacs-redisplay-redisplay)
        (condition-case _
            (emacs-redisplay-redisplay nemacs-main--redisplay)
          (error nil)))
       ((fboundp 'emacs-redisplay-redisplay-window)
        (let ((w (and (fboundp 'emacs-window-selected-window)
                      (emacs-window-selected-window))))
          (when w
            (condition-case _
                (emacs-redisplay-redisplay-window
                 nemacs-main--redisplay w)
              (error nil))))))
      ;; Refresh the painted state after a successful activity tick.
      (when (fboundp 'emacs-redisplay-flush-frame)
        (condition-case _
            (progn
              (emacs-redisplay-flush-frame nemacs-main--redisplay
                                           nemacs-main--frame)
              (emacs-redisplay-set-cursor nemacs-main--redisplay
                                          nemacs-main--frame))
          (error nil)))))
    t))

(defvar nemacs-main--idle-since nil
  "float-time when the current idle period began, or nil when not idle
(Doc 06 B2).")

(defun nemacs-main--event-loop-tick (budget-ms)
  "Run one interactive loop tick.
Returns non-nil when input, SIGWINCH, or SIGCONT activity occurred.
Idle ticks intentionally skip repainting; this keeps the NeLisp TUI
from doing a full redisplay/flush every poll interval while the user is
not typing."
  (let ((activity nil))
    ;; Doc 51 Track P/Q — pick up signal-handler flags BEFORE polling
    ;; for input.  Resize first so the upcoming poll uses the new
    ;; geometry.
    (when (nemacs-main--handle-sigcont)
      (setq activity t))
    (when (nemacs-main--handle-winsize)
      (setq activity t))
    (when (nemacs-main--drain-input-burst budget-ms)
      (setq activity t))
    ;; Doc 06 B2: fire due regular timers every tick.
    (when (fboundp 'emacs-timer-run-pending)
      (emacs-timer-run-pending))
    (if activity
        (progn
          ;; input resets the idle clock + idle-timer fired flags.
          ;; Redisplay is part of waiting for the next input.  Start the
          ;; idle period after dispatch, so repaint time counts toward an
          ;; idle timer instead of postponing its deadline by another delay.
          (setq nemacs-main--idle-since (float-time))
          (when (fboundp 'emacs-timer-reset-idle) (emacs-timer-reset-idle))
          (nemacs-main--repaint-tui))
      ;; Doc 06 B2: idle — fire idle timers based on elapsed idle time.
      (when (and (fboundp 'emacs-timer-run-idle) (fboundp 'float-time))
        (let ((now (float-time)))
          (unless nemacs-main--idle-since (setq nemacs-main--idle-since now))
          (emacs-timer-run-idle (- now nemacs-main--idle-since)))))
    activity))

(defun nemacs-main--event-loop ()
  "Run the interactive event loop until the quit flag fires.

Returns nil immediately when no TUI backend is realised (= the
caller forgot `nemacs-main--realise-tui', or the realise step
failed) so that test fixtures + batch fallbacks do not spin
forever.  Honours `nemacs-main--quit-flag' if the caller has
pre-set it to t (= early-out before the first poll)."
  (cond
   ((null nemacs-main--backend) nil)
   (t
    ;; Doc 51 (2026-05-04) — point `emacs-tui-event-input-fn' at our
    ;; stdin reader IF raw mode is active (= the Track E install
    ;; path).  Without an active `--enable-tty-raw-input', the
    ;; tui-event handle has nothing to drain; the backend's
    ;; in-process queue still works for test injection.
    (when (and (fboundp 'nemacs-main--stdin-byte-fn)
               (boundp 'emacs-tui-event-input-fn)
               (null emacs-tui-event-input-fn))
      (setq emacs-tui-event-input-fn 'nemacs-main--stdin-byte-fn))
    (let ((budget-ms 50))
      (while (not nemacs-main--quit-flag)
        ;; GNU's command loop turns a `quit' (C-g, `keyboard-quit') into a
        ;; "Quit" message and keeps reading; it never ends the session.
        (condition-case nil
            (nemacs-main--event-loop-tick budget-ms)
          (quit
           (setq quit-flag nil)
           (when (fboundp 'message) (message "Quit"))
           (nemacs-main--repaint-tui))))))))

;;;; --- option-driven preload ----------------------------------------

(defun nemacs-main--load-path-file (filename)
  "Return the first readable FILENAME found under `load-path'."
  (let ((dirs (and (boundp 'load-path) load-path))
        (found nil))
    (while (and dirs (not found))
      (let ((candidate (expand-file-name filename (car dirs))))
        (when (and (fboundp 'file-exists-p)
                   (file-exists-p candidate))
          (setq found candidate)))
      (setq dirs (cdr dirs)))
    found))

(defun nemacs-main--refresh-standalone-foundation ()
  "Reload foundation shims needed for standalone command-line loading.
Some bootstrap images carry an old permissive `require'.  Refreshing
`emacs-fns.el' from the current `load-path' before handling user `-l'
options makes `-L src -l test/foo.el' behave like Emacs batch loading."
  (cond
   ((and (featurep 'emacs-fns)
         (fboundp 'locate-library)
         (fboundp 'nelisp--load-resolved-file)
         (fboundp 'nelisp--load-eval-source-hybrid))
    nil)
   ((or (fboundp 'nl-write-file)
        (and (boundp 'emacs-version)
             (not (stringp emacs-version))))
    (let ((path (nemacs-main--load-path-file "emacs-fns.el")))
      (when path
        (load path nil 'no-message))))))

(defun nemacs-main--startup-arguments ()
  "Translate options from Lisp callers into GNU command-line arguments."
  (let ((options nemacs-main-options)
        (args (nemacs-main-option :command-line)))
    (if (plist-member options :command-line)
        args
      (append (nemacs-main-option :startup-arguments)
              (when (and (plist-member options :init-file-user)
                         (null (nemacs-main-option :init-file-user)))
                '("-q"))
              (when (nemacs-main-option :inhibit-startup-screen)
                '("--no-splash"))
              (mapcan (lambda (dir) (list "-L" dir))
                      (nemacs-main-option :load-path))
              (mapcan (lambda (file) (list "-l" file))
                      (nemacs-main-option :load))
              (mapcan (lambda (form)
                        (list "--eval" (if (stringp form) form
                                         (prin1-to-string form))))
                      (nemacs-main-option :eval-forms))
              (mapcan (lambda (fn) (list "-f" (symbol-name fn)))
                      (nemacs-main-option :funcall))
              (nemacs-main-option :args)))))

(defun nemacs-main--add-frontend-directory ()
  "Put the launcher-selected GUI frontend directory first on `load-path'."
  (let ((directory (nemacs-main-option :frontend-directory)))
    (when (and directory (file-directory-p directory))
      (setq load-path (cons directory (delete directory load-path))))))

(defun nemacs-main--load-path-tree-roots ()
  "Return the NeLisp tree roots named by `load-path', longest first.
A root is a directory whose `packages/emacs-lib-core/src' is on `load-path';
the reader and a saved heap always carry that entry for their own tree, and
a user's unrelated `packages/NAME/src' checkout does not."
  (let (roots)
    (dolist (entry load-path)
      (when (and (stringp entry)
                 (string-match "\\`\\(.+\\)/packages/emacs-lib-core/src/?\\'"
                               entry))
        (let ((root (match-string 1 entry)))
          (unless (member root roots)
            (setq roots (cons root roots))))))
    (sort roots (lambda (a b) (> (length a) (length b))))))

(defun nemacs-main--relocate-load-path (home)
  "Point `load-path' entries inherited from another NeLisp tree at HOME.
The reader and a saved runtime heap record absolute directories of the tree
they were built in.  An entry under the most specific such root is rewritten
to the same relative directory under HOME when HOME has it, and dropped
otherwise, so a moved or packaged nemacs never reads Lisp from its build
tree.  A rewritten entry already on the path is not repeated; every other
entry, including nil, is kept as it is.  Return the dropped entries."
  (when (and (stringp home) (file-directory-p home))
    (let* ((home (directory-file-name (expand-file-name home)))
           (roots (delete home (nemacs-main--load-path-tree-roots)))
           result dropped)
      (dolist (entry load-path)
        ;; Runs before anything is required, so no `seq' helpers here.
        (let ((root nil))
          ;; An entry inside HOME already belongs to this tree, even when
          ;; HOME itself lies below an inherited root.
          (when (and (stringp entry)
                     (not (or (string= entry home)
                              (string-prefix-p (concat home "/") entry))))
            (dolist (candidate roots)
              (when (and (null root)
                         (string-prefix-p (concat candidate "/") entry))
                (setq root candidate))))
          (if (not root)
              (setq result (cons entry result))
            (let ((moved (concat home (substring entry (length root)))))
              (cond ((not (file-directory-p moved))
                     (setq dropped (cons entry dropped)))
                    ((not (member moved result))
                     (setq result (cons moved result))))))))
      (setq load-path (nreverse result))
      (nreverse dropped))))

(defun nemacs-main--face-spec-has-display-condition-p (spec)
  "Return non-nil when SPEC has a condition beyond `t' or `default'."
  (let ((tail spec)
        found)
    (while (and tail (not found))
      (unless (memq (caar tail) '(t default))
        (setq found t))
      (setq tail (cdr tail)))
    found))

(defun nemacs-main--face-has-display-condition-p (face)
  "Return non-nil when FACE has any display-conditioned spec."
  (let ((themes (get face 'theme-face))
        found)
    (while (and themes (not found))
      (setq found (nemacs-main--face-spec-has-display-condition-p
                   (cadr (car themes)))
            themes (cdr themes)))
    (or found
        (nemacs-main--face-spec-has-display-condition-p
         (face-default-spec face))
        (nemacs-main--face-spec-has-display-condition-p
         (get face 'face-override-spec)))))

(defun nemacs-main--face-spec-selection (face frame)
  "Return the display-selected specs for FACE on FRAME."
  (condition-case nil
      (let ((no-match 0))
        (list
         (mapcar (lambda (entry)
                   (face-spec-choose (cadr entry) frame no-match))
                 (get face 'theme-face))
         (face-spec-choose (face-default-spec face) frame no-match)
         (face-spec-choose (get face 'face-override-spec) frame no-match)))
    (error nil)))

(defun nemacs-main--frame-face-spec-snapshot (frame &optional faces)
  "Capture selected specs for display-conditioned faces on FRAME.
FACES limits the snapshot to an explicitly supplied list when non-nil."
  (when (and (fboundp 'face-list) (fboundp 'face-spec-choose))
    (let (snapshot)
      (dolist (face (or faces (face-list)))
        (when (nemacs-main--face-has-display-condition-p face)
          (push (cons face (nemacs-main--face-spec-selection face frame))
                snapshot)))
      (nreverse snapshot))))

(defun nemacs-main--collect-face-names (spec faces)
  "Add named faces found in SPEC to FACES and return the result."
  (cond
   ((and (symbolp spec) (fboundp 'facep) (facep spec))
    (unless (memq spec faces) (push spec faces)))
   ((consp spec)
    (setq faces (nemacs-main--collect-face-names (car spec) faces))
    (setq faces (nemacs-main--collect-face-names (cdr spec) faces)))
   ((and (vectorp spec) (not (stringp spec)))
    (dotimes (index (length spec))
      (setq faces (nemacs-main--collect-face-names (aref spec index) faces))))
   )
  faces)

(defun nemacs-main--initial-xcb-visible-faces ()
  "Return the named faces that can appear in the selected XCB viewport."
  (let* ((window (and (fboundp 'emacs-window-selected-window)
                      (emacs-window-selected-window)))
         (buffer (and window (emacs-window-window-buffer window)))
         (start (and window (fboundp 'emacs-window-window-start)
                     (emacs-window-window-start window)))
         (width (and window (max 1 (emacs-window-window-width window))))
         (height (and window (max 1 (emacs-window-window-height window))))
         (faces '(default mode-line mode-line-active mode-line-inactive
                  cursor fringe vertical-border region highlight
                  line-number line-number-current-line line-number-major-tick
                  line-number-minor-tick header-line minibuffer-prompt)))
    (setq faces (cl-remove-if-not (lambda (face) (and (fboundp 'facep) (facep face)))
                                  faces))
    (when (and buffer (buffer-live-p buffer) width height)
      (with-current-buffer buffer
        (save-excursion
          (goto-char (max (point-min) (min (or start (point-min)) (point-max))))
          (dotimes (_ height)
            (let ((limit (min (point-max) (+ (point) width))))
              (while (< (point) limit)
                (setq faces
                      (nemacs-main--collect-face-names
                       (get-char-property (point) 'face buffer) faces)
                      faces
                      (nemacs-main--collect-face-names
                       (get-char-property (point) 'font-lock-face buffer) faces))
                (forward-char 1)))
            (when (< (point) (point-max))
              (forward-line 1))))))
    (nreverse faces)))

(defun nemacs-main--recalc-changed-frame-face-specs (frame snapshot)
  "Recalculate faces whose selected spec changed since SNAPSHOT on FRAME."
  (let (changed)
    (dolist (entry snapshot)
      (let ((face (car entry)))
        (unless (equal (cdr entry)
                       (nemacs-main--face-spec-selection face frame))
          (condition-case nil
              (progn
                (face-spec-recalc face frame)
                (when (fboundp 'internal-merge-in-global-face)
                  (internal-merge-in-global-face face frame))
                (push face changed))
            (error nil)))))
    (nreverse changed)))

(defun nemacs-main--recalc-xcb-frame-face-specs (frame shared-frame &optional faces)
  "Recalculate face specs that change from provisional mono to XCB color.
FACES limits the pass when the first visible viewport is being prepared."
  (when (and shared-frame (fboundp 'emacs-frame-modify-frame-parameters)
             (fboundp 'face-spec-recalc))
    (when (fboundp 'emacs-frame-builtins-install-public-frame-queries)
      (emacs-frame-builtins-install-public-frame-queries))
    (let* ((display-type (emacs-frame-frame-parameter
                         shared-frame 'display-type))
          (trace-start
           (and (getenv "NEMACS_FACE_RECALC_TRACE") (float-time)))
          match-cache
          (match-cache-miss (make-symbol "face-match-cache-miss"))
          (original-match (and (fboundp 'face-spec-set-match-display)
                               (symbol-function 'face-spec-set-match-display)))
          snapshot changed)
      (setq match-cache (make-hash-table :test 'eq))
      ;; The snapshot and `face-spec-recalc' repeatedly ask the same display
      ;; clauses about one frame. Cache those answers while the frame's
      ;; display class is stable; clear between the simulated mono and final
      ;; display states so no answer crosses the transition.
      (cl-letf (((symbol-function 'face-spec-set-match-display)
                 (and original-match
                      (lambda (display match-frame)
                        (let* ((frame-cache
                                (or (gethash match-frame match-cache)
                                    (let ((cache (make-hash-table :test 'equal)))
                                      (puthash match-frame cache match-cache)
                                      cache)))
                               (cached (gethash display frame-cache
                                                match-cache-miss)))
                          (if (not (eq cached match-cache-miss))
                              cached
                            (let ((matched (funcall original-match
                                                    display match-frame)))
                              (puthash display matched frame-cache)
                              matched)))))))
        (unwind-protect
            (progn
              ;; XCB may have published its final parameters before this point,
              ;; but the frame-local face store can still contain mono results.
              ;; Simulate the provisional class to find only specs that differ.
              (emacs-frame-modify-frame-parameters
               shared-frame '((display-type . mono)))
              (setq snapshot
                    (nemacs-main--frame-face-spec-snapshot frame faces))
              ;; The transition itself may query face specs; do not let it
              ;; observe mono answers from the scoped memo table.
              (clrhash match-cache)
              (emacs-frame-modify-frame-parameters
               shared-frame (list (cons 'display-type display-type)))
              (setq changed
                    (nemacs-main--recalc-changed-frame-face-specs
                     frame snapshot)))
          (unless (equal display-type
                         (emacs-frame-frame-parameter
                          shared-frame 'display-type))
            (clrhash match-cache)
            (emacs-frame-modify-frame-parameters
             shared-frame (list (cons 'display-type display-type)))))
        ;; `face-spec-recalc' updates the frame face store, but redisplay can
        ;; already have memoized the provisional mono realization and Pango
        ;; can have row layouts keyed by the current face generation. Flush
        ;; that cache once so both the realized attributes and dependent row
        ;; layouts are rebuilt from the final display class.
        (when changed
          (if (fboundp 'emacs-redisplay-face-cache-clear)
              (emacs-redisplay-face-cache-clear)
            (when (fboundp 'emacs-redisplay-face-cache-invalidate-faces)
              (emacs-redisplay-face-cache-invalidate-faces changed)))
          ;; Tell the resolver these specs were recalculated for this frame.
          ;; Its frame-matched clause must replace a grayscale clause that may
          ;; have been used to populate the old realization cache.
          (when (and (boundp 'emacs-redisplay--face-recalculated-specs)
                     (hash-table-p emacs-redisplay--face-recalculated-specs))
            (dolist (face changed)
              (puthash face (copy-tree (get face 'face-defface-spec))
                       emacs-redisplay--face-recalculated-specs))))
        (when trace-start
          (princ (format "%.3f\n"
                         (* 1000.0 (- (float-time) trace-start)))
                 'external-debugging-output))
        changed))))

(defun nemacs-main--set-xcb-frame-default-colors
    (native-frame shared-frame foreground background)
  "Set XCB frame color parameters and the DEFAULT face colors."
  (let ((parameters (list (cons 'foreground-color foreground)
                          (cons 'background-color background))))
    (if (and shared-frame
             (fboundp 'emacs-frame-modify-frame-parameters))
        (emacs-frame-modify-frame-parameters shared-frame parameters)
      (modify-frame-parameters native-frame parameters)))
  (set-face-attribute 'default native-frame
                      :foreground foreground :background background))

(defun nemacs-main--prepare-xcb-fringe-face ()
  "Publish XCB display properties and realize display-dependent faces."
  (when (eq (nemacs-main-option :frontend) 'xcb)
    ;; Load the launcher-selected frontend, not a same-named library found
    ;; through a path recorded in the reader or runtime image.
    (nemacs-main--add-frontend-directory)
    ;; The XCB package depends on this one; name it through a variable, as
    ;; `nemacs-main-gui-frontend-feature' does, so core keeps no static edge.
    (require nemacs-main-gui-xcb-feature)
    (let* ((properties
            (condition-case nil
                (nelisp-gui-xcb-display-properties)
              ;; User init historically gets a chance to repair DISPLAY before
              ;; the real frontend attaches.  Keep that behavior if this
              ;; optional, windowless preflight cannot connect.
              (nelisp-gui-xcb-error nil)))
           (native-frame (and (fboundp 'selected-frame) (selected-frame)))
           (shared-frame (and (fboundp 'emacs-frame-selected-frame)
                              (emacs-frame-selected-frame)))
           (background
            (or (and shared-frame (emacs-frame-frame-parameter
                                   shared-frame 'background-color))
                (cdr (assq 'background-color initial-frame-alist))
                (cdr (assq 'background-color default-frame-alist))
                "white"))
           (foreground
            (or (and shared-frame (emacs-frame-frame-parameter
                                   shared-frame 'foreground-color))
                (cdr (assq 'foreground-color initial-frame-alist))
                (cdr (assq 'foreground-color default-frame-alist))
                "black"))
           (rgb (and (fboundp 'color-values)
                     (condition-case nil (color-values background native-frame)
                       (error nil))))
           (background-mode
            (or (and (boundp 'frame-background-mode)
                     (memq frame-background-mode '(light dark))
                     frame-background-mode)
                (and shared-frame
                     (memq (emacs-frame-frame-parameter
                            shared-frame 'background-mode)
                           '(light dark))
                     (emacs-frame-frame-parameter
                      shared-frame 'background-mode))
                (and rgb
                     (if (> (+ (* 299 (nth 0 rgb))
                               (* 587 (nth 1 rgb))
                               (* 114 (nth 2 rgb)))
                            (* 1000 32768))
                         'light 'dark)))))
      (when (and properties native-frame shared-frame
                 (fboundp 'emacs-frame-p) (emacs-frame-p shared-frame))
        ;; GNU loadup may have restored its public frame-query functions after
        ;; the shared-frame provider was loaded.  Reinstall them before asking
        ;; face-spec to select this frame's display conditions.
        (when (fboundp 'emacs-frame-builtins-install-public-frame-queries)
          (emacs-frame-builtins-install-public-frame-queries))
        ;; The frame bridge uses this owner to answer GNU's native-frame
        ;; face-spec queries before the XCB window itself is created.
        (setf (emacs-frame-backend shared-frame) 'xcb)
        ;; GNU creates the window-system frame (frame-initialize) before
        ;; loading init files, so init sees one frame whose windows report it
        ;; through `window-frame'.  Tie the public native frame to the shared
        ;; record now; `nelisp-gui-frontend-run' registering it again after
        ;; init is harmless.  Without this, `save-selected-window' (hl-line,
        ;; walk-windows) signals window-live-p during init.
        (unless (emacs-frame-p native-frame)
          (emacs-frame-register-native-twin shared-frame native-frame))
        (emacs-frame-modify-frame-parameters
         shared-frame
         (append (list (cons 'display-type (plist-get properties :display-type))
                       (cons 'display-depth (plist-get properties :display-depth))
                       (cons 'display-color-cells
                             (plist-get properties :display-color-cells)))
                 (and background-mode
                      (list (cons 'background-mode background-mode)))))
        ;; GNU's fresh GUI frame defaults to black on white without X
        ;; resources. Publish those parameters and match the DEFAULT face
        ;; before early-init, user init, or command-line --load can override it.
        (nemacs-main--set-xcb-frame-default-colors
         native-frame shared-frame foreground background)))))

(defun nemacs-main--publish-nelisp-tui-providers ()
  "Load the TTY provider and publish NeLisp's terminal bridge set."
  (require 'emacs-tui-event)
  (emacs-tui-event-publish-nelisp-terminal-bridges))

(defun nemacs-main--startup (&optional batch-p)
  "Prepare the runtime and enter GNU startup once."
  (unless nemacs-initialized
    (nemacs-main--refresh-standalone-foundation)
    (when (and (not batch-p)
               (eq (nemacs-main-option :frontend) 'tty))
      (nemacs-main--publish-nelisp-tui-providers))
    ;; GNU loadup clears this bootstrap-only inhibition after Unicode
    ;; character properties are ready.  The cold NeLisp image keeps the C
    ;; default, so perform the same one-time transition before user startup.
    (when (and (boundp 'redisplay--inhibit-bidi)
               redisplay--inhibit-bidi
               (fboundp 'get-char-code-property)
               (eq (get-char-code-property #x05d0 'bidi-class) 'R))
      (setq redisplay--inhibit-bidi nil))
    ;; GNU's GUI startup enables global font-lock before visiting command-line
    ;; files.  Mirror that timing for XCB so its normal mode hooks run; later
    ;; user init files can still disable the global or per-buffer mode.
    (when (eq (nemacs-main-option :frontend) 'xcb)
      (require 'font-lock)
      (when (fboundp 'global-font-lock-mode)
        (global-font-lock-mode 1)))
    (dolist (path (nemacs-main-option :images))
      (condition-case err
          (progn
            (require 'image-loader)
            (image-loader-load path t))
        (error (message "nemacs: image load %S failed: %S" path err))))
    (setq nemacs-daemon-name (nemacs-main-option :daemon))
    (when (and (not batch-p)
               (eq (nemacs-main-option :frontend) 'xcb))
      (nemacs-main--prepare-xcb-fringe-face))
    (nemacs-init batch-p (nemacs-main--startup-arguments)
                 (nemacs-main-option :frontend))
    (nemacs-main--startup-trace 'I)
    ;; Face specs loaded by init or command-line loads were not present during
    ;; the preflight. Re-select only faces visible in the first viewport before
    ;; its paint; the full display-conditioned face pass can follow that paint.
    (when (and (not batch-p)
               (eq (nemacs-main-option :frontend) 'xcb)
               (fboundp 'selected-frame)
               (fboundp 'emacs-frame-selected-frame))
      (nemacs-main--startup-trace 'VS)
      (nemacs-main--recalc-xcb-frame-face-specs
       (selected-frame) (emacs-frame-selected-frame)
       (nemacs-main--initial-xcb-visible-faces))
      (nemacs-main--startup-trace 'VE))))

(defun nemacs-main-status-banner ()
  "Return a one-line status string suitable for the bottom of the screen."
  (let* ((ver (and (boundp 'nemacs-version) nemacs-version))
         (drv (or (nemacs-main-option :driver) 'host))
         (fc  (and (boundp 'features) (length features))))
    (format "-- nemacs %s [%s driver] features=%d -- C-x C-c quit --"
            (or ver "?") drv (or fc 0))))

;;;; --- entry points -------------------------------------------------

(defun nemacs-batch-main ()
  "Enter GNU batch startup."
  (when (fboundp 'install-sigint-handler)
    (install-sigint-handler))
  (nemacs-main--startup t)
  'ok)

(defvar nemacs-gnu-startup-frame-open-function)

(defun nemacs-main--open-gui-frontend ()
  "Open the XCB frontend's frame during GNU startup (`frame-initialize')."
  (emacs-init-load-command-features)
  (nemacs-main--init-keymap)
  (nemacs-main--add-frontend-directory)
  (require nemacs-main-gui-frontend-feature)
  (when (fboundp 'nelisp-gui-frontend-open)
    (nelisp-gui-frontend-open)))

(defun nemacs-main ()
  "Interactive nemacs runner.

Boots the substrate, brings up the TUI, paints the initial frame,
then runs the event loop.  Returns the exit-code symbol when the
loop exits cleanly.

Under host Emacs (= interactive driver) this installs
`nemacs-main--global-keymap' as `overriding-terminal-local-map'
so `C-x C-c' / `C-c C-q' route to `nemacs-kill', and then defers
the read loop to host Emacs's command loop (= no nested loop).
Under nelisp driver the substrate's own `nemacs-main--event-loop'
takes over and dispatches TUI events directly."
  (nemacs-main--startup-timeline-reset)
  ;; Before anything is required: the inherited `load-path' still names the
  ;; reader's and the heap's build trees.
  (nemacs-main--relocate-load-path (nemacs-main-option :home))
  ;; Doc 51 Track M (2026-05-04) — install SIGINT → quit-flag handler
  ;; before we enter any long-running eval (= batch or interactive).
  ;; This is what makes Ctrl+C interrupt the evaluator instead of
  ;; killing the process.  The builtin is a no-op on non-Unix and
  ;; idempotent, so guarding by `fboundp' is the only condition.
  (when (fboundp 'install-sigint-handler)
    (install-sigint-handler))
  ;; Doc 51 Track P/Q (2026-05-04) — install SIGWINCH and
  ;; SIGTSTP/SIGCONT handlers.  All three are no-op on non-Unix
  ;; and idempotent.  The event loop polls the resulting flags.
  (condition-case nil
      (when (fboundp 'install-winsize-handler) (install-winsize-handler))
    (nelisp-unsupported-primitive nil))
  (condition-case nil
      (when (fboundp 'install-jobctrl-handlers) (install-jobctrl-handlers))
    (nelisp-unsupported-primitive nil))
  (when (and (eq (or (nemacs-main-option :driver) 'host) 'nelisp)
             (not (nemacs-main-option :batch)))
    (require 'emacs-mark-state)
    (emacs-mark-state-initialize-interactive))
  (cond
   ((nemacs-main-option :batch)
    (nemacs-batch-main))
   ((nemacs-main-option :daemon)
    (nemacs-main--startup)
    (while t (accept-process-output nil 0 200)))
   ((memq (nemacs-main-option :frontend) '(xcb win32))
    ;; GNU creates the X frame in `frame-initialize', before the user init
    ;; file, so init can prompt, query fonts and see the real frame.  Open
    ;; the XCB frontend at that point; its event loop starts after startup.
    (when (eq (nemacs-main-option :frontend) 'xcb)
      (setq nemacs-gnu-startup-frame-open-function
            #'nemacs-main--open-gui-frontend))
    (nemacs-main--startup)
    (setq nemacs-gnu-startup-frame-open-function nil)
    (emacs-init-load-command-features)
    (nemacs-main--init-keymap)
    ;; Startup functions may already have selected a native editing buffer.
    ;; Preserve that view; use the shared scratch only for an unbound window.
    (nemacs-main--sync-selected-window-buffer
     (emacs-window-buffer (emacs-window-selected-window)))
    (nemacs-main--add-frontend-directory)
    (let ((feature (if (eq (nemacs-main-option :frontend) 'win32)
                       'nelisp-gui-win32
                     nemacs-main-gui-frontend-feature))
          (runner (if (eq (nemacs-main-option :frontend) 'win32)
                      'nelisp-gui-win32-run
                    nemacs-main-gui-frontend-function)))
      (require feature)
      (funcall runner)))
   (t
    (nemacs-main--startup)
    (nemacs-main--init-keymap)
    (let ((tui-ok (nemacs-main--realise-tui))
          (driver (or (nemacs-main-option :driver) 'host)))
      (unwind-protect
          (cond
           (tui-ok
            (nemacs-main--install-tui-gui-adapters)
            (nemacs-main--initial-paint)
            ;; Banner before yielding control, unless GNU startup already
            ;; left its own echo message ("For information about GNU
            ;; Emacs..."), which the GUI keeps as well.
            (unless (or (nemacs-main-option :no-banner)
                        (and (fboundp 'current-message) (current-message)))
              (when (fboundp 'message)
                (message "%s" (nemacs-main-status-banner))))
            (cond
             ;; Host driver + interactive: install keymap + return,
             ;; let host Emacs's main loop drive.  Don't enter our
             ;; own event loop (= would nest two read-event drains).
             ((and (eq driver 'host)
                   (boundp 'noninteractive)
                   (not noninteractive))
              (nemacs-main--install-keymap-host)
              'ok)
             (t
              ;; nelisp driver / non-interactive: drive our own loop.
              ;; Try to enable raw TTY input when the builtins are
              ;; available (= nelisp driver).  Failure leaves the
              ;; loop running on whatever the backend's event-queue
              ;; injected (= test mode, no real TTY needed).
              (nemacs-main--enable-tty-raw-input)
              ;; Own loop: user `global-set-key' bindings, minor/local
              ;; maps and transient maps (C-u) must all be visible.
              (nemacs-main--adopt-gnu-global-map)
              ;; Doc 51 Track X (2026-05-04) — alt-screen takeover +
              ;; resize-to-actual-TTY happens AFTER raw-mode-enter so
              ;; the size query lands on a valid termios state.  Re-do
              ;; the initial paint at the new dimensions so the user
              ;; sees full-canvas content from frame zero (= no 80x24
              ;; corner before the first SIGWINCH catches up).
              (nemacs-main--enter-fullscreen)
              (nemacs-main--initial-paint)
              ;; Complete the initial buffer view after terminal takeover,
              ;; so the first command reuses the body and mode-line caches.
              (nemacs-main--repaint-tui)
              (nemacs-main--event-loop)
              'ok)))
           (t
            (error "nemacs: TUI not available")))
        ;; Clean up only the per-process state that we installed.
        ;; Note: under interactive host driver we do NOT shutdown TUI
        ;; here, because shutdown happens when the user runs C-x C-c
        ;; → nemacs-kill → kill-emacs → at-exit hooks.
        (nemacs-main--disable-tty-raw-input)
        (when (or (nemacs-main-option :batch)
                  (and (boundp 'noninteractive) noninteractive))
          (nemacs-main--shutdown-tui)))))))

(defun nemacs-main--event->key (ev)
  "Convert a tui-event key plist EV into an Emacs event (char or symbol).
Control on an ASCII letter and the Meta bit (2^27) are encoded; modifiers on
non-ASCII / special keys are dropped (refinement pending)."
  (let ((name (plist-get ev :name))
        (mods (plist-get ev :modifiers)))
    (cond
     ((null mods) name)
     ((and (memq 'control mods) (integerp name) (>= name ?a) (<= name ?z))
      (let ((base (- name 96)))
        (if (memq 'meta mods) (logior base 134217728) base)))
     ((and (memq 'meta mods) (integerp name))
      (logior name 134217728))
     (t name))))

(defun nemacs-main--poll-input-event (timeout-ms)
  "Poll one input event for the standard command loop (Doc 06 A1).
Return a character / key symbol, or nil when no input is available."
  (when (and nemacs-main--event-handle (fboundp 'emacs-tui-event-poll))
    (let ((b (and (fboundp 'emacs-tui-event-poll-printable-byte)
                  (emacs-tui-event-poll-printable-byte nemacs-main--event-handle))))
      (if (integerp b)
          b
        (let ((ev (emacs-tui-event-poll nemacs-main--event-handle timeout-ms)))
          (and (consp ev) (eq (plist-get ev :type) 'key)
               (nemacs-main--terminal-event
                (nemacs-main--event->key ev))))))))

(provide 'nemacs-main)

;;; nemacs-main.el ends here
