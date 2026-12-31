;;; emacs-redisplay.el --- Phase 3 redisplay engine MVP + face-realize + overlay-strings + 256/truecolor  -*- lexical-binding: t; -*-

;; Phase 3 module per nelisp-emacs Doc 01 (LOCKED-2026-04-25-v2 §3.3),
;; mirroring NeLisp Doc 43 v2 §3.2 Phase 11.B redisplay engine MVP.
;; Phase 3.B.1 adds face-realize MVP per Doc 43 v2 §2.4 (face / display
;; attribute system) — = the smallest shippable Phase 3.B sub-step:
;; face spec → backend-ready normalized SGR attribute alist
;; (foreground / background / weight / slant / underline /
;; inverse-video).  Inheritance + cascade are routed to upstream
;; `nelisp-face-resolve' when available; otherwise we use a local
;; registry + flattening logic so ERTs run in vanilla host Emacs.
;; Phase 3.B.2 (this file) adds overlay before-string / after-string
;; emission inside the glyph row build path: when an overlay covers a
;; buffer position, its `:before-string' is emitted as glyphs *before*
;; the buffer char at the overlay start, and its `:after-string' is
;; emitted as glyphs *after* the buffer char at the overlay end (-1 of
;; exclusive end).  Multiple overlays at the same position are emitted
;; in priority order (lower priority first → higher priority closest
;; to the buffer text), matching the Emacs convention.
;; Phase 3.B.3 (this file) extends the color value vocabulary recognized
;; by the realize layer + the SGR emit layer to include 256-color and
;; truecolor (24-bit) descriptors:
;;   - "#rrggbb" hex strings                → truecolor
;;   - (:r N :g N :b N) plist values        → truecolor
;;   - (palette N) / (palette . N) lists    → 256-color (N = 0..255)
;;   - :palette-N keyword                   → 256-color
;;   - existing 16-color symbols / names    → unchanged (regression-safe)
;; The new descriptors propagate as normalized cons / list values inside
;; the realized SGR alist (= `(palette N)' / `(rgb R G B)') and are
;; emitted by `emacs-tui-backend--sgr-from-face' as `\\e[38;5;Nm' /
;; `\\e[48;5;Nm' (256-color) or `\\e[38;2;R;G;Bm' / `\\e[48;2;R;G;Bm'
;; (truecolor) escape sequences per ECMA-48 / xterm conventions.
;; Layer: nelisp-emacs (Layer 3 inner = redisplay-driver + glyph-matrix).
;; Namespace: `emacs-redisplay-' so loading inside a host Emacs does
;; NOT shadow any `redisplay-' / `glyph-' / `display-' symbol.
;;
;; Foundation contracts (LOCKED):
;;   - Doc 01 v2 §3.3 Phase 3 = Phase 11.B redisplay engine MVP scope
;;     = redisplay-driver + glyph-matrix のみ MVP (~600-1000 LOC).
;;   - Doc 43 v2 §2.2 redisplay engine architecture
;;     (window-tree → frame canvas dirty propagation, force-mode-line-
;;     update / redraw-display trigger handler).
;;   - Doc 43 v2 §2.3 glyph matrix structure (window-private 2D char
;;     grid + face mapping, hash field for diff redraw, dirty-set
;;     bitset).
;;   - Doc 43 v2 §3.2 Phase 11.B MVP non-goals (bidi, composition,
;;     mouse-face deferred to v2.x).
;;
;; Role in the architecture:
;;   - This module is the *driver* between buffer text (nelisp-ec /
;;     emacs-buffer) + window tree (emacs-window) + display backend
;;     (emacs-tui-backend canvas API).  The only frame canvas writer
;;     is the backend; we never emit raw ANSI here.
;;   - Per-window glyph matrices live as window parameters keyed by
;;     `emacs-redisplay-glyph-matrix' so that window-{point,start}
;;     changes can incrementally re-fill / re-hash without rebuilding
;;     the global frame canvas every frame.
;;   - Face / display / overlay queries are routed to NeLisp
;;     upstream APIs (= `nelisp-face-resolve', `nelisp-display-resolve',
;;     `nelisp-ovly-overlays-in') with a graceful fallback so that the
;;     module loads + ERTs pass even when the upstream module is not
;;     yet installed (= MVP isolation).
;;
;; API surface (~17 public APIs):
;;
;;   A. driver lifecycle (3 APIs)
;;      emacs-redisplay-init             — return a fresh redisplay handle
;;      emacs-redisplay-shutdown         — tear down a handle
;;      emacs-redisplay-handlep          — predicate
;;
;;   B. redisplay drivers (6 APIs)
;;      emacs-redisplay-redisplay        — full-frame redisplay pass
;;      emacs-redisplay-redisplay-window — single-window redisplay pass
;;      emacs-redisplay-redraw-display   — full-frame dirty + redisplay
;;      emacs-redisplay-force-mode-line-update — mode-line dirty trigger
;;      emacs-redisplay-flush-frame      — flush via backend after redisplay
;;      emacs-redisplay-set-cursor       — park cursor at window-point
;;
;;   C. dirty tracking (2 APIs)
;;      emacs-redisplay-mark-frame-dirty  — invalidate every window's matrix
;;      emacs-redisplay-mark-window-dirty — invalidate one window's matrix
;;
;;   D. glyph matrix query (4 APIs)
;;      emacs-redisplay-glyph-matrix     — return a window's current matrix
;;      emacs-redisplay-text-to-glyphs   — buffer text → vector of glyph
;;      emacs-redisplay-glyph-row        — row accessor
;;      emacs-redisplay-glyph-row-text   — concatenated row chars (testing)
;;
;;   E. face-realize MVP — Phase 3.B.1 / Doc 43 §2.4 (5 APIs)
;;      emacs-redisplay-realize-face       — face spec → SGR-ready alist
;;      emacs-redisplay-defface            — register a face spec locally
;;      emacs-redisplay-face-attributes    — registry lookup
;;      emacs-redisplay-face-cache-clear   — drop cached realizations
;;      emacs-redisplay--parse-color-spec  — Phase 3.B.3 color descriptor
;;                                            parser (16/256/truecolor)
;;
;; Non-goals (deferred per Doc 43 §3.2 Phase 11.B v2.x):
;;   - bidi (双方向 text); MVP is LTR only.
;;   - composition (CJK glyph composite).
;;   - proportional font / variable glyph width.
;;   - jit-lock + lazy redisplay optimization.
;;   - line wrap edge cases / continuation glyph (basic clip only).
;;   - mouse-face (mouse event itself = Phase 11.A v2.1+).
;;   - display-property `image' / `space' / `slice' (capability declared).
;;   - `face-realize' incremental cache (= Phase 11.B v2.x).
;;   - 5x throughput diff-redraw bench (= Phase 3 close gate, not MVP).

;;; Code:

(require 'cl-lib)

;; The following modules live in the same nelisp-emacs repo
;; (Phase 1 / Phase 2 dependencies).
(require 'emacs-buffer)
(require 'emacs-window)
(require 'emacs-cc-xdisp-1)
(require 'emacs-tui-backend)

;; Forward declarations for special variables that are defined further
;; down but referenced or set by earlier functions.
(defvar emacs-redisplay--ml-trace-active)
(defvar emacs-redisplay--ml-trace-path)
(defvar emacs-redisplay--mode-line-window)
(defvar emacs-redisplay--trace-enabled)
(defvar emacs-redisplay--trace-header-eval-ms)
(defvar emacs-redisplay--trace-header-key-ms)
(defvar emacs-redisplay--trace-hi-site)
(defvar emacs-redisplay--trace-mode-constructs)
(defvar emacs-redisplay--trace-mode-eval-ms)
(defvar emacs-redisplay--trace-mode-key-ms)
(defvar emacs-redisplay--trace-shape-code)
(defvar emacs-redisplay--trace-shape-row)
(defvar emacs-redisplay--face-recalculated-specs)
(defvar emacs-redisplay--face-native-changed)

(declare-function emacs-window-builtins--line-scroll-margin "scroll/emacs-window-batch-scroll")
(declare-function emacs-window-builtins--batch-motion-scan "scroll/emacs-window-batch-scroll")
(declare-function emacs-window-builtins--batch-scroll-width "scroll/emacs-window-batch-scroll")
(declare-function emacs-window-builtins--batch-screen-row "scroll/emacs-window-batch-scroll")
(declare-function emacs-window-builtins--gui-motion-scan "emacs-window-builtins")
(declare-function emacs-window-builtins--gui-screen-row "emacs-window-builtins")
(declare-function emacs-window-builtins--visible-line-start "emacs-window-builtins")

;;; Errors

(define-error 'emacs-redisplay-error
  "emacs-redisplay error")

(define-error 'emacs-redisplay-bad-handle
  "Not an emacs-redisplay handle"
  'emacs-redisplay-error)

(define-error 'emacs-redisplay-no-backend
  "Redisplay handle has no associated backend frame"
  'emacs-redisplay-error)

;;; Contract version constants

(defconst emacs-redisplay-driver-contract-version 1
  "REDISPLAY_DRIVER_CONTRACT_VERSION per Doc 43 v2 §2.2.
Bumped on incompatible change to the per-frame redisplay invariants
(e.g. dirty-tracking semantics, matrix cache invalidation rules).")

(defconst emacs-redisplay-glyph-matrix-contract-version 2
  "GLYPH_MATRIX_CONTRACT_VERSION per Doc 43 v2 §2.3.
Bumped on incompatible change to the glyph / glyph-row / glyph-matrix
struct shape exposed via `emacs-redisplay-glyph-matrix'.

History:
  v1 — Phase 3 MVP (T160): glyph slots = char/face/face-id/width/
       composition/display-spec/buf-pos.
  v2 — Phase 3.B.1: glyph slot `realized-face' added (= SGR-ready
       attribute alist computed via `emacs-redisplay-realize-face').
       The original `face' slot continues to hold the raw spec for
       diff / observability / overlay merge intermediate state.")

(defconst emacs-redisplay-face-realize-contract-version 2
  "FACE_REALIZE_CONTRACT_VERSION per Doc 43 v2 §2.4.
Bumped on incompatible change to `emacs-redisplay-realize-face'
output shape (= SGR attribute alist canonical form).

History:
  v1 — Phase 3.B.1: alist values are 16-color palette symbols
       (`red', `bright-blue', `default', ...) plus boolean flags.
  v2 — Phase 3.B.3: alist values may additionally be 256-color
       descriptor `(palette N)' (cons-list, N = 0..255) or truecolor
       descriptor `(rgb R G B)' (cons-list, R/G/B = 0..255).  Existing
       symbol values continue to mean 16-color (backward-compatible).")

;;; defcustom

(defgroup emacs-redisplay nil
  "Phase 3 redisplay engine MVP."
  :group 'emacs-tui-backend)

(defcustom emacs-redisplay-truncate-lines t
  "If non-nil, lines longer than the window width are truncated.
MVP behaviour: no continuation glyph / line wrap.  Lines longer than
the window width are clipped, mirroring `truncate-lines = t' in Emacs."
  :type 'boolean
  :group 'emacs-redisplay)

(defcustom emacs-redisplay-log-enabled nil
  "If non-nil, append redisplay diagnostic lines to *Messages*."
  :type 'boolean
  :group 'emacs-redisplay)

(defcustom emacs-redisplay-default-tab-width 8
  "Tab width used when expanding TAB characters into spaces."
  :type 'integer
  :group 'emacs-redisplay)

(defcustom emacs-redisplay-default-mode-line-format " %b "
  "Fallback MVP mode-line format used when BUFFER has no local value.
Supported percent escapes are intentionally small in Phase 3 MVP:
`%b' expands to the buffer name and `%%' expands to a literal percent."
  :type 'string
  :group 'emacs-redisplay)

(defcustom emacs-redisplay-default-header-line-format nil
  "Fallback `header-line-format' when BUFFER has no local value.
nil means no header line (Emacs default).  Uses the same %-spec vocabulary as
the mode line (Doc 06 E6)."
  :type '(choice (const nil) string sexp)
  :group 'emacs-redisplay)

(defcustom emacs-redisplay-default-cursor-type 'box
  "Fallback cursor shape when BUFFER has no local `cursor-type' (Doc 06 E6).
One of `box', `hollow', `bar', `(bar . WIDTH)', `hbar', `(hbar . HEIGHT)',
t (frame default) or nil (no cursor) — matching Emacs `cursor-type'."
  :type 'sexp
  :group 'emacs-redisplay)

;; xdisp.c syms_of_xdisp: both title formats start as the same list
;; object; the generated C-variable table skips them (computed in C).
(unless (boundp 'frame-title-format)
  (let ((format (list 'multiple-frames "%b"
                      (list "" "%b - GNU Emacs at " 'system-name))))
    (defvar frame-title-format format
      "Template for displaying the title bar of visible frames.")
    (unless (boundp 'icon-title-format)
      (defvar icon-title-format format
        "Template for displaying the title bar of an iconified frame."))))

(defvar emacs-redisplay-paint-mode-line-p t
  "Non-nil means reserve the last row of each window for a mode line.")

(defvar nelisp-gui-pango-font-size)
(defvar nelisp-gui-pango-line-height)
(declare-function emacs-window-builtins--fallback-family "emacs-window-builtins" (char))

(defvar emacs-redisplay--pixel-cell-width nil
  "Nominal GUI cell width while building rows for a pixel renderer.
When non-nil, glyphs retain their realized advances for GUI placement and
row wrapping.  Terminal and non-renderer callers leave this nil.")

(defvar emacs-redisplay--token-pixel-x nil
  "Current pixel x while tokenizing one XCB text row; nil off GUI paths.")

(defvar emacs-redisplay--pixel-row-capacity nil
  "Available text width in pixels for the current graphical window row.
This can differ from logical columns times the nominal cell width.")

(defvar emacs-redisplay--pixel-truncation-glyph nil
  "Non-nil when an XCB row should reserve and display a truncation glyph.")

(defvar emacs-redisplay--pixel-truncation-width nil
  "Measured width of the XCB truncation glyph, or nil when unavailable.")

(defvar emacs-redisplay--pixel-left-fringe-hidden nil
  "Non-nil when a right-to-left row has no left fringe for truncation.")

(defvar emacs-redisplay--pixel-right-fringe-hidden nil
  "Non-nil when a left-to-right row has no right fringe for truncation.")

(defvar emacs-redisplay--pixel-paragraph-direction nil
  "Bidi paragraph base direction for the current pixel-layout source line.")

(defun emacs-redisplay--pixel-row-truncation-reserve (direction)
  "Return the measured truncation reserve for row DIRECTION, if needed."
  (and emacs-redisplay--pixel-truncation-glyph
       emacs-redisplay--pixel-truncation-width
       (if (eq direction 'right-to-left)
           emacs-redisplay--pixel-left-fringe-hidden
         emacs-redisplay--pixel-right-fringe-hidden)
       emacs-redisplay--pixel-truncation-width))

;;; Glyph / glyph-row / glyph-matrix struct (Doc 43 §2.3)

;; Reading a checked slot costs about twenty times an unchecked one in this
;; runtime, and a single cursor move reads many.  These four types are
;; private to redisplay, so their accessors skip the type check; `aref'
;; still rejects anything that is not a record or vector.
(cl-declaim (optimize (safety 0)))

(cl-defstruct (emacs-redisplay-glyph
               (:constructor emacs-redisplay--make-glyph)
               (:copier      nil))
  "A single glyph (= one displayed cell) per Doc 43 §2.3 / §2.4.
The `face' slot stores the raw / merged source face spec (symbol or
plist or list), preserved for overlay-merge intermediate state and
test observability.  The `realized-face' slot stores the *normalized*
SGR-ready attribute alist consumable by `emacs-tui-backend' (= Phase
3.B.1 face-realize MVP, Doc 43 §2.4)."
  (char          ?\s)        ;; codepoint (integer)
  (face          nil)        ;; raw face spec (symbol/plist/list)
  (realized-face nil)        ;; SGR-ready attribute alist (Phase 3.B.1)
  (face-id       0)          ;; realized face id (MVP = 0 default)
  (width         1)          ;; glyph width in cells (1 ASCII / 2 CJK)
  (composition   nil)        ;; nil or composition reference (deferred)
  (display-spec  nil)        ;; nil or display property override
  (mouse-face    nil)        ;; nil or `mouse-face' spec (hover highlight)
  (buf-pos       nil)        ;; source buffer position (for tooltips, etc.)
  (synthetic     nil)        ;; redisplay-only glyph (e.g. continuation marker)
  (pixel-advance nil)        ;; realized graphical font advance, in pixels
  (pixel-family  nil)        ;; family selected by the same font realization
  (pixel-size   nil)        ;; realized Pango pixel size for a remapped face
  (pixel-height nil))       ;; realized Pango row height for a remapped face

;; The checked struct readers call `type-of' on every access, which costs
;; several times the read itself in this runtime.  Loops that visit every
;; glyph of a row read the slots of their known glyph records directly.
(defmacro emacs-redisplay--glyph-slot (glyph slot)
  "Read SLOT of GLYPH, a known `emacs-redisplay-glyph', without a type check."
  `(aref ,glyph ,(cl-struct-slot-offset 'emacs-redisplay-glyph slot)))

;; When a keyword argument of the struct constructor is not a simple form,
;; its compiler macro falls back to a keyword-list parse that costs about
;; five times the record allocation here.  Binding such arguments first,
;; left to right, keeps every constructor call on the inlined record path.
(defmacro emacs-redisplay--mint-glyph (&rest arguments)
  "Make an `emacs-redisplay-glyph' from keyword ARGUMENTS.
Each value is evaluated once, left to right, like a constructor call."
  (let (bindings call)
    (while arguments
      (let ((key (car arguments)) (value (cadr arguments)))
        (setq arguments (cddr arguments))
        (if (or (symbolp value) (numberp value)
                (and (consp value) (eq (car value) 'quote)))
            (setq call (append call (list key value)))
          (let ((name (make-symbol (substring (symbol-name key) 1))))
            (push (list name value) bindings)
            (setq call (append call (list key name)))))))
    `(let* ,(nreverse bindings) (emacs-redisplay--make-glyph ,@call))))

(cl-defstruct (emacs-redisplay-glyph-row
               (:constructor emacs-redisplay--make-glyph-row)
               (:copier      nil))
  "A row of glyphs in a glyph matrix per Doc 43 §2.3."
  (glyphs    nil)           ;; vector of emacs-redisplay-glyph
  (used      0)             ;; integer = active glyph count
  (hash      0)             ;; row hash for diff propagation
  (pos-delta 0)             ;; Phase 3.B.6 lazy buf-pos shift (skip path)
  (start-pos nil)           ;; buffer position at row start
  (end-pos   nil)           ;; buffer position at row end (exclusive)
  (continuation-p nil)      ;; non-nil if this row continues the previous
  (direction 'left-to-right) ;; base paragraph direction (UAX #9 P2/P3)
  (left-truncated-p nil)    ;; logical left edge is clipped
  (right-truncated-p nil)   ;; logical right edge is clipped
  (resolved-levels nil)     ;; levels in GNU bidi-resolved-levels order
  (pixel-height nil))       ;; non-default realized row height, in pixels

;; Keep line-number-only data off ordinary glyph rows.  The weak-key table is
;; initialized only when a numbered row is first built, so plain redisplay
;; keeps the original row shape and does no per-row line-number bookkeeping.
(defvar emacs-redisplay--line-number-row-states nil)
(defvar emacs-redisplay--mode-line-row-damages nil)

(defvar emacs-redisplay--face-generation 0)

(defun emacs-redisplay--line-number-row-state (row)
  (and emacs-redisplay--line-number-row-states
       (gethash row emacs-redisplay--line-number-row-states)))

(defun emacs-redisplay-glyph-row-mode-line-damage (row)
  "Return the pending partial mode-line repaint cells for ROW."
  (and emacs-redisplay--mode-line-row-damages
       (gethash row emacs-redisplay--mode-line-row-damages)))

(defun emacs-redisplay--set-mode-line-row-damage (row damage)
  "Set ROW's partial mode-line repaint cells to DAMAGE, or clear them."
  (if damage
      (let ((table (or emacs-redisplay--mode-line-row-damages
                       (setq emacs-redisplay--mode-line-row-damages
                             (make-hash-table :test 'eq :weakness 'key)))))
        (puthash row damage table))
    (when emacs-redisplay--mode-line-row-damages
      (remhash row emacs-redisplay--mode-line-row-damages)))
  row)

(defun emacs-redisplay-glyph-row-number-columns (row)
  (let ((state (emacs-redisplay--line-number-row-state row)))
    (if state (aref state 0) 0)))
(defun emacs-redisplay-glyph-row-number-body-hash (row)
  (let ((state (emacs-redisplay--line-number-row-state row)))
    (if state (aref state 1) 0)))
(defun emacs-redisplay-glyph-row-number-only-dirty-p (row)
  (let ((state (emacs-redisplay--line-number-row-state row)))
    (and state (aref state 2))))
(defun emacs-redisplay-glyph-row-line-number-value (row)
  (let ((state (emacs-redisplay--line-number-row-state row)))
    (and state (aref state 3))))
(defun emacs-redisplay-glyph-row-line-number-position-offset (row)
  (let ((state (emacs-redisplay--line-number-row-state row)))
    (and state (aref state 4))))
(defun emacs-redisplay-glyph-row-line-number-disabled-p (row)
  (let ((state (emacs-redisplay--line-number-row-state row)))
    (and state (aref state 5))))

(defun emacs-redisplay-glyph-row-number-label-state (row)
  "Return ROW's cached padded number text, source face, and realized face."
  (let ((state (emacs-redisplay--line-number-row-state row)))
    (when (and state (> (aref state 0) 0))
      (when (< (length state) 7)
        (setq state (vconcat state (vector nil)))
        (emacs-redisplay--restore-line-number-row-state row state))
      (or (aref state 6)
          (let* ((columns (min (aref state 0)
                               (emacs-redisplay-glyph-row-used row)))
                 (glyphs (emacs-redisplay-glyph-row-glyphs row))
                 (text (make-string columns ?\s))
                 (face nil)
                 (realized nil))
            (dotimes (index columns)
              (let ((glyph (aref glyphs index)))
                (when glyph
                  (aset text index (emacs-redisplay-glyph-char glyph))
                  (unless face
                    (setq face (emacs-redisplay-glyph-face glyph)
                          realized (emacs-redisplay-glyph-realized-face glyph))))))
            (let ((label (vector text face realized
                                 (if (or realized (null face))
                                     emacs-redisplay--face-generation -1))))
              (aset state 6 label)
              label))))))

(defun emacs-redisplay--set-line-number-row-dirty (row value)
  "Set ROW's gutter-only dirty flag when it has line-number state."
  (let ((state (emacs-redisplay--line-number-row-state row)))
    (when state (aset state 2 value)))
  row)

(cl-defstruct (emacs-redisplay-glyph-matrix
               (:constructor emacs-redisplay--make-glyph-matrix)
               (:copier      nil))
  "A 2D glyph matrix attached to a window per Doc 43 §2.3."
  (rows      nil)           ;; vector of emacs-redisplay-glyph-row
  (width     0)             ;; column count
  (height    0)             ;; row count
  (window    nil)           ;; owning emacs-window leaf
  (dirty-set nil)           ;; bool-vector of dirty row indices
  (cursor    nil)           ;; cons (ROW . COL) or nil
  (fingerprint nil)         ;; Phase 3.B.5 rebuild short-circuit key
  (line-cache nil)          ;; Phase 3.B.6 per-row (LINE . OVLY-FP) input cache
  (pixel-row-offsets nil))  ;; cumulative offsets when rows have variable height

;;; Driver handle

(cl-defstruct (emacs-redisplay-handle
               (:constructor emacs-redisplay--make-handle)
               (:copier      nil)
               (:predicate   emacs-redisplay-handlep))
  "Opaque handle returned by `emacs-redisplay-init'."
  (id          nil :read-only t)   ;; gensym-style id
  (alive-p     t)                  ;; nil after shutdown
  (backend     nil)                ;; emacs-tui-backend handle (nil OK)
  (window-cache nil)               ;; alist (window-id . glyph-matrix)
  (text-cache  nil))               ;; Phase 3.B.7 buffer-string LRU

(cl-declaim (optimize (safety 1)))

(defun emacs-redisplay-glyph-matrix-dirty-rows (matrix)
  "Backward-compatible alias for MATRIX's dirty row bitvector."
  (vconcat (emacs-redisplay-glyph-matrix-dirty-set matrix)))

;;; Module-private id counter

(defvar emacs-redisplay--handle-counter 0
  "Monotonic counter for redisplay handle ids (printable as `rd-N').")

;;; Logging helper

(defun emacs-redisplay--log (fmt &rest args)
  "When logging is enabled, append a formatted line to *Messages*."
  (when emacs-redisplay-log-enabled
    (apply #'message (concat "[emacs-redisplay] " fmt) args)))

;;; Face registry + face-realize (Phase 3.B.1, Doc 43 §2.4 MVP)
;;
;; `emacs-redisplay-realize-face' is a SGR-oriented normalizer: it
;; takes any face spec form (nil / face-symbol / plist / cascade-list)
;; and returns a flat attribute alist consumable by
;; `emacs-tui-backend--sgr-from-face'.  Inheritance (= `:inherit') is
;; expanded; numeric / string color names are mapped to the backend's
;; symbolic palette (= `red' / `bright-blue' / `default' / nil).
;;
;; The cache key is the raw spec value (compared with `equal').  We
;; intentionally do NOT plug into a global LRU at the MVP stage; the
;; cache is single-table reset by `emacs-redisplay-face-cache-clear'
;; (called e.g. on backend swap, per Doc 43 §2.4 invariant 4).

(defvar emacs-redisplay--face-registry (make-hash-table :test 'eq)
  "Local face-name → attribute-plist registry (= MVP fallback).
Populated by `emacs-redisplay-defface'.  When upstream
`nelisp-face-attributes' is available *and* returns a value, we prefer
that; otherwise we fall back to this table so ERT runs in a vanilla
host Emacs.")

(defvar emacs-redisplay--default-mode-line-faces (make-hash-table :test 'eq)
  "Faces whose local specs are TTY fallbacks rather than GUI overrides.")


(defvar emacs-redisplay--line-face-generation 0
  "Generation for mode/header-line faces, which do not affect text glyphs.")

(defvar emacs-redisplay--visible-text-face-windows
  (make-hash-table :test #'eq)
  "Per-window face sets currently used by visible buffer glyphs.")

(defvar emacs-redisplay--visible-line-face-windows
  (make-hash-table :test #'eq)
  "Per-window face sets currently used by visible mode/header lines.")

(defvar emacs-redisplay--face-cache (make-hash-table :test 'equal)
  "Memoization cache: raw face spec → realized attribute alist.")

(defvar emacs-redisplay--face-frame nil
  "Frame currently realizing glyph faces, or nil outside window redisplay.")

(defcustom emacs-redisplay-face-realize-default-foreground nil
  "Optional default foreground (symbol) when realized face has none."
  :type '(choice (const nil) symbol)
  :group 'emacs-redisplay)

(defcustom emacs-redisplay-face-realize-default-background nil
  "Optional default background (symbol) when realized face has none."
  :type '(choice (const nil) symbol)
  :group 'emacs-redisplay)

(defconst emacs-redisplay--face-color-name-map
  '(("black" . black) ("red" . red) ("green" . green)
    ("yellow" . yellow) ("blue" . blue) ("magenta" . magenta)
    ("cyan" . cyan) ("white" . white)
    ("brightblack" . bright-black) ("brightred" . bright-red)
    ("brightgreen" . bright-green) ("brightyellow" . bright-yellow)
    ("brightblue" . bright-blue) ("brightmagenta" . bright-magenta)
    ("brightcyan" . bright-cyan) ("brightwhite" . bright-white)
    ("gray" . bright-black) ("grey" . bright-black)
    ("default" . default) ("none" . default))
  "Lowercase color-name string → backend palette symbol map (MVP subset).
Unknown strings are passed through as `default' (= no SGR emitted).
On an XCB frame the X value of a name takes precedence.")

(defun emacs-redisplay--parse-color-spec (spec)
  "Parse SPEC into a normalized color descriptor.

Returns a plist `(:type TYPE :value V)' where TYPE is one of:
  16        — V is a backend palette symbol (`red', `bright-blue', ...)
  256       — V is an integer 0..255 (xterm 256-color palette)
  truecolor — V is a list `(R G B)' with each component 0..255

Returns nil for SPEC = nil / `unspecified' / unrecognized shapes
(callers degrade to `default' = no SGR emitted for that channel).

Recognized SPEC shapes (Phase 3.B.3, Doc 43 §2.4 v2):
  nil / `unspecified'                       → nil
  symbol like `red' / `bright-blue'         → 16-color (registry lookup)
  symbol like `:palette-N' (keyword)        → 256-color (N = 0..255)
  string \"#rrggbb\" or \"#RRGGBB\"           → truecolor
  string \"red\" (lowercase color name)     → 16-color (registry lookup),
                                              or truecolor on an XCB frame
  list (palette N) / cons (palette . N)     → 256-color
  list (rgb R G B) / cons (rgb R G B)       → truecolor (already normal)
  plist (:r R :g G :b B)                    → truecolor

Out-of-range integers (negative / >255) are clamped silently to keep
the SGR pipeline robust against bad face data (= MVP graceful
degrade).  This contract is consumed by
`emacs-redisplay--face-color->symbol' (= realize layer) and by
`emacs-tui-backend--color-code' (= SGR emit layer)."
  (cl-flet ((clamp (n) (cond ((< n 0) 0) ((> n 255) 255) (t n))))
           (cond
            ;; nil / unspecified
            ((null spec) nil)
            ((eq spec 'unspecified) nil)
            ;; Keyword `:palette-N'
            ((and (symbolp spec)
                  (let ((name (symbol-name spec)))
                    (string-match-p "\\`:palette-[0-9]+\\'" name)))
             (let* ((name (symbol-name spec))
                    (n (string-to-number (substring name (length ":palette-")))))
               (list :type 256 :value (clamp n))))
            ;; Plain symbol = 16-color registry symbol (validated downstream)
            ((symbolp spec)
             (list :type 16 :value spec))
            ;; "#rrggbb" hex string
            ((and (stringp spec)
                  (string-match "\\`#\\([0-9a-fA-F]\\{6\\}\\)\\'" spec))
             (let* ((hex (match-string 1 spec))
                    (r (string-to-number (substring hex 0 2) 16))
                    (g (string-to-number (substring hex 2 4) 16))
                    (b (string-to-number (substring hex 4 6) 16)))
               (list :type 'truecolor :value (list r g b))))
            ;; "red" / lowercase color name
            ((stringp spec)
             (let* ((key (downcase (replace-regexp-in-string "[ \t-]+" ""
                                                             spec)))
                    (sym (cdr (assoc key emacs-redisplay--face-color-name-map)))
                    ;; The palette approximates a terminal.  A graphical frame
                    ;; draws the X color, which differs for most basic names.
                    (rgb (and (or (null sym)
                                  (emacs-redisplay--xcb-face-frame-p
                                   (emacs-redisplay--color-frame)))
                              (emacs-redisplay--named-color-rgb spec))))
               (cond (rgb (list :type 'truecolor :value rgb))
                     (sym (list :type 16 :value sym)))))
            ;; Plist (:r R :g G :b B)
            ((and (listp spec)
                  (keywordp (car spec))
                  (plist-member spec :r)
                  (plist-member spec :g)
                  (plist-member spec :b))
             (let ((r (plist-get spec :r))
                   (g (plist-get spec :g))
                   (b (plist-get spec :b)))
               (when (and (integerp r) (integerp g) (integerp b))
                 (list :type 'truecolor
                       :value (list (clamp r) (clamp g) (clamp b))))))
            ;; (palette N) or (palette . N)
            ((and (consp spec) (eq (car spec) 'palette))
             (let ((n (if (consp (cdr spec)) (cadr spec) (cdr spec))))
               (when (integerp n)
                 (list :type 256 :value (clamp n)))))
            ;; (rgb R G B) or (rgb R G B)
            ((and (consp spec) (eq (car spec) 'rgb)
                  (= (length spec) 4)
                  (cl-every #'integerp (cdr spec)))
             (list :type 'truecolor
                   :value (mapcar #'clamp (cdr spec))))
            (t nil))))

(defun emacs-redisplay--color-frame ()
  "Return the frame whose color provider resolves face colors."
  (condition-case nil
      (cond (emacs-redisplay--face-frame
             emacs-redisplay--face-frame)
            ((fboundp 'emacs-frame-selected-frame)
             (emacs-frame-selected-frame))
            ((fboundp 'selected-frame) (selected-frame)))
    (error nil)))

(defun emacs-redisplay--xcb-face-frame-p (frame)
  "Whether FRAME is a shared frame record drawn by the XCB backend."
  (and (fboundp 'emacs-frame-p)
       (emacs-frame-p frame)
       (fboundp 'emacs-frame-backend)
       (eq (emacs-frame-backend frame) 'xcb)))

(defun emacs-redisplay--named-color-rgb (name)
  "Resolve an arbitrary NAME through GNU or the active GUI color provider."
  (let* ((frame (emacs-redisplay--color-frame))
         (values (or (and (emacs-redisplay--xcb-face-frame-p frame)
                          (fboundp 'nelisp-gui-pango-color-values)
                          (condition-case nil
                              (nelisp-gui-pango-color-values name)
                            (error nil)))
                     (and (fboundp 'color-values)
                          (condition-case nil (color-values name frame)
                            (error nil))))))
    (when (and (consp values) (integerp (car values))
               (integerp (cadr values)) (integerp (caddr values)))
      (mapcar (lambda (channel)
                (max 0 (min 255 (lsh channel -8))))
              (list (car values) (cadr values) (caddr values))))))

(defun emacs-redisplay--face-color->symbol (color)
  "Map COLOR to a backend-ready color descriptor or palette symbol.

Returns nil when COLOR resolves to no SGR override (= unspecified).

For 16-color (= legacy MVP) inputs, returns a plain palette *symbol*
(`red', `bright-blue', `default', ...) so existing alist consumers
(downstream `emacs-tui-backend--sgr-from-face') stay compatible.

For 256-color / truecolor inputs (Phase 3.B.3, Doc 43 §2.4 v2),
returns a normalized cons / list descriptor:
  256-color  → (palette N)        (N = 0..255)
  truecolor  → (rgb R G B)        (R/G/B = 0..255)

The backend SGR layer dispatches on the descriptor shape."
  (let ((parsed (emacs-redisplay--parse-color-spec color)))
    (cond
     ((null parsed)
      ;; Unknown / unspecified — for legacy strings degrade to
      ;; `default' so the SGR pass simply skips the channel; for
      ;; everything else nil.
      (cond
       ((stringp color) 'default)
       (t nil)))
     (t
      (pcase (plist-get parsed :type)
        (16        (plist-get parsed :value))
        (256       (list 'palette (plist-get parsed :value)))
        ('truecolor (cons 'rgb (plist-get parsed :value))))))))

(defun emacs-redisplay--face-weight->bold (weight)
  "Return non-nil iff WEIGHT (a symbol) means bold-or-bolder."
  (memq weight '(bold semi-bold extra-bold ultra-bold heavy black)))

(defun emacs-redisplay--face-attributes-from-registry (sym)
  "Lookup SYM in upstream + local registry, then GNU face defaults."
  (let* ((upstream (and (fboundp 'nelisp-face-attributes)
                        (condition-case _err
                            (nelisp-face-attributes sym)
                          (error nil))))
         (registry (or upstream (gethash sym emacs-redisplay--face-registry)))
         (frame (or emacs-redisplay--face-frame
                    (and (fboundp 'selected-frame)
                         (condition-case nil (selected-frame) (error nil)))
                    (and (fboundp 'emacs-frame-selected-frame)
                         (condition-case nil (emacs-frame-selected-frame)
                           (error nil)))))
         (defface-spec (get sym 'face-defface-spec))
         (defaults (and defface-spec
                        (or (not (memq sym '(mode-line mode-line-inactive
                                             mode-line-buffer-id)))
                            (emacs-redisplay--gnu-color-frame-p frame))
                        (fboundp 'emacs-faces--default-attrs-from-spec)
                        (condition-case nil
                            (emacs-faces--default-attrs-from-spec defface-spec)
                          (error nil))))
         (theme-spec (and (fboundp 'emacs-faces--theme-face-spec)
                          (condition-case nil
                              (emacs-faces--theme-face-spec sym)
                            (error nil))))
         (theme (and theme-spec
                     (fboundp 'emacs-faces--default-attrs-from-spec)
                     (condition-case nil
                         (emacs-faces--default-attrs-from-spec theme-spec)
                       (error nil))))
         (native (emacs-redisplay--face-native-attributes sym))
         (native-key (list sym frame))
         (native-changed (gethash native-key
                                  emacs-redisplay--face-native-changed))
         (gnu (emacs-redisplay--gnu-face-attributes sym))
         (recalculated-spec
          (gethash sym emacs-redisplay--face-recalculated-specs
                   'emacs-redisplay--no-recalculated-face-spec))
         (recalculated-current
          (and (not (eq recalculated-spec
                        'emacs-redisplay--no-recalculated-face-spec))
               (equal recalculated-spec defface-spec)))
         (fallback-mode-line
          (and (gethash sym emacs-redisplay--default-mode-line-faces)
               (null upstream)))
         (base (if fallback-mode-line
                   registry
                 (if recalculated-current
                     ;; A freshly recalculated frame already selected the
                     ;; matching display clause.  Reusing REGISTRY or the
                     ;; first entry from DEFAULTS can reintroduce attributes
                     ;; from an earlier grayscale/mono clause.
                     gnu
                   (or registry defaults)))))
    (if fallback-mode-line
        (if (emacs-redisplay--gnu-color-frame-p frame)
            (or gnu registry)
          registry)
      (setq base (emacs-redisplay--face-merge-plists theme base)
            base (emacs-redisplay--face-merge-plists
                  (and native-changed native) base)
            base (emacs-redisplay--face-merge-plists
                  (and (or (null registry) recalculated-current) gnu) base))
      base)))

(defun emacs-redisplay--gnu-color-frame-p (frame)
  "Return non-nil when FRAME has an explicitly published color display."
  (and frame
       (eq (or (condition-case nil (frame-parameter frame 'display-type)
                 (error nil))
               (and (fboundp 'emacs-frame-frame-parameter)
                    (condition-case nil
                        (emacs-frame-frame-parameter frame 'display-type)
                      (error nil))))
           'color)))

(defun emacs-redisplay--gnu-face-attributes (sym)
  "Resolve SYM using active GNU face attributes or matching face specs."
  (let* ((frame (condition-case nil
                    (cond (emacs-redisplay--face-frame
                           emacs-redisplay--face-frame)
                          ((fboundp 'emacs-frame-selected-frame)
                           (emacs-frame-selected-frame))
                          ((fboundp 'selected-frame) (selected-frame)))
                  (error nil)))
         (attrs nil))
    ;; When GNU has already realized a theme or explicit face setting, retain
    ;; those values.  Unspecified attributes fall through to the default spec.
    (when (and (emacs-redisplay--gnu-color-frame-p frame)
               (fboundp 'face-attribute))
      (dolist (attr '(:foreground :background :weight :slant :underline
                                  :overline :strike-through :inverse-video :box :family))
        (let ((value (condition-case nil
                         (face-attribute sym attr frame nil)
                       (error 'unspecified))))
          (unless (or (memq value '(unspecified unspecified-fg unspecified-bg))
                      (and (memq attr '(:foreground :background)) (null value)))
            (setq attrs (plist-put attrs attr value))))))
    (let ((defaults
           (when (and (emacs-redisplay--gnu-color-frame-p frame)
                      (fboundp 'face-default-spec)
                      (fboundp 'face-spec-choose))
             (condition-case nil
                 (let ((spec (face-default-spec sym)))
                   (let ((chosen (and spec (face-spec-choose spec frame))))
                     (and (listp chosen) chosen)))
               (error nil)))))
      (cond ((and attrs defaults)
             ;; A recalculated face already has what its display clause
             ;; gives; an attribute it leaves open stays open.
             (if (and (gethash sym emacs-redisplay--face-recalculated-specs)
                      (not (plist-member defaults :inherit)))
                 attrs
               (emacs-redisplay--face-merge-plists attrs defaults)))
            (attrs attrs)
            (t defaults)))))

(defvar emacs-redisplay--face-resolution-cache nil)
(defvar emacs-redisplay--face-resolution-key nil)
(defconst emacs-redisplay--face-resolution-cache-limit 4096
  "Maximum number of persistent face-resolution entries.")
(defvar emacs-redisplay--face-resolution-persistent-cache
  (make-hash-table :test #'equal)
  "Resolved face specs shared between rebuilds until face invalidation.")
(defvar emacs-redisplay--rebuild-pixel-font-cache nil)
(defvar emacs-redisplay--rebuild-char-width-cache nil
  "Non-ASCII character widths memoized for one window rebuild, or nil.")
(defvar emacs-redisplay--face-recalculated-specs
  (make-hash-table :test #'eq)
  "Face specs whose latest value has been applied by `face-spec-recalc'.")
(defvar emacs-redisplay--face-native-changed
  (make-hash-table :test #'equal)
  "Faces whose native attributes changed since their last cache lookup.")

(defconst emacs-redisplay--face-source-attributes
  '(:foreground :background :weight :slant :underline :overline
    :strike-through :inverse-video :box :family :height :width :foundry
    :extend :stipple :inherit)
  "Face attributes whose live values can affect a resolved face.")

(defun emacs-redisplay--face-native-attributes (face)
  "Return FACE's currently realized attributes when the face API exposes them."
  (when (fboundp 'face-attribute)
    (let ((frame (or emacs-redisplay--face-frame
                     (and (fboundp 'selected-frame)
                          (ignore-errors (selected-frame)))))
          attrs)
      (dolist (attribute emacs-redisplay--face-source-attributes)
        (let ((value (condition-case nil
                         (face-attribute face attribute frame nil)
                       (error 'unspecified))))
          (unless (or (memq value '(unspecified unspecified-fg unspecified-bg))
                      (and (memq attribute '(:foreground :background))
                           (null value)))
            (setq attrs (nconc attrs (list attribute value))))))
      attrs)))

(defun emacs-redisplay--face-remapping (face)
  "Return the current buffer's remapping specs for FACE, if any."
  (let* ((buffer (or (and emacs-redisplay--mode-line-window
                          (fboundp 'emacs-window-window-buffer)
                          (emacs-window-window-buffer
                           emacs-redisplay--mode-line-window))
                     (current-buffer)))
         (remapping (and buffer (boundp 'face-remapping-alist)
                         (condition-case nil
                             (buffer-local-value 'face-remapping-alist buffer)
                           (error nil))))
         (entry (assq face remapping)))
    (cdr entry)))

(defun emacs-redisplay--face-resolution-context-key (&optional window)
  "Return cheap stable face inputs for WINDOW's resolution cache.
Face mutations advance `emacs-redisplay--face-generation'; do not query
`face-attribute' here, since callers resolve many glyph faces per paint."
  (when (and (boundp 'emacs-faces--invalidation-pending) emacs-faces--invalidation-pending
             (fboundp 'emacs-faces-flush-pending-invalidation))
    (emacs-faces-flush-pending-invalidation))
  (let* ((frame (or emacs-redisplay--face-frame
                    (and window (fboundp 'emacs-window-window-frame)
                         (emacs-window-window-frame window))
                    (and emacs-redisplay--mode-line-window
                         (fboundp 'emacs-window-window-frame)
                         (emacs-window-window-frame
                          emacs-redisplay--mode-line-window))
                    (and (fboundp 'selected-frame)
                         (ignore-errors (selected-frame)))))
         (buffer (or (and window (fboundp 'emacs-window-window-buffer)
                          (emacs-window-window-buffer window))
                     (and emacs-redisplay--mode-line-window
                          (fboundp 'emacs-window-window-buffer)
                          (emacs-window-window-buffer
                           emacs-redisplay--mode-line-window))
                     (and (fboundp 'current-buffer) (current-buffer))))
         (frame-font
          (and frame
               (or (and (fboundp 'emacs-frame-frame-parameter)
                        (condition-case nil
                            (emacs-frame-frame-parameter frame 'font)
                          (error nil)))
                   (and (fboundp 'frame-parameter)
                        (condition-case nil (frame-parameter frame 'font)
                          (error nil))))))
         (remapping
          (and buffer (boundp 'face-remapping-alist)
               (condition-case nil
                   (copy-tree
                    (buffer-local-value 'face-remapping-alist buffer))
                 (error nil))))
         (emacs-redisplay--face-frame frame))
    (list emacs-redisplay--face-generation
          emacs-redisplay--pixel-cell-width
          (and (boundp 'nelisp-gui-pango-font) nelisp-gui-pango-font)
          (and (boundp 'nelisp-gui-pango-font-size)
               nelisp-gui-pango-font-size)
          (and (boundp 'nelisp-gui-pango-dpi) nelisp-gui-pango-dpi)
          frame-font remapping
          frame)))

(defun emacs-redisplay--face-inheritance-spec (face)
  "Return FACE's inheritance spec through the lightweight face registry."
  (let* ((attrs (and (boundp 'emacs-redisplay--face-registry)
                     (gethash face emacs-redisplay--face-registry)))
         (inherit (and attrs (plist-get attrs :inherit))))
    (or inherit
        (and (fboundp 'emacs-faces-attribute)
             (let ((value (condition-case nil
                              (emacs-faces-attribute face :inherit)
                            (error 'unspecified))))
               (unless (eq value 'unspecified) value))))))

(defun emacs-redisplay--face-spec-symbols (spec &optional seen)
  "Return face symbols in SPEC and its inheritance chain.
SEEN prevents loops in cyclic face inheritance."
  (cond
   ((and (symbolp spec) spec)
    (if (memq spec seen)
        nil
      (let ((inherit (emacs-redisplay--face-inheritance-spec spec)))
        (cons spec
              (emacs-redisplay--face-spec-symbols
               inherit (cons spec seen))))))
   ((and (consp spec) (keywordp (car spec)))
    (emacs-redisplay--face-spec-symbols (plist-get spec :inherit) seen))
   ((consp spec)
    (let (faces)
      (dolist (piece spec)
        (dolist (face (emacs-redisplay--face-spec-symbols piece seen))
          (unless (memq face faces) (push face faces))))
      (nreverse faces)))
   (t nil)))

(defun emacs-redisplay--face-spec-has-current-recalc-p (spec)
  "Whether SPEC contains a face whose current defface spec was recalculated.
The upstream face registry stores process-wide attributes, which can still
reflect a provisional mono display class.  For a frame-recalculated face,
`emacs-redisplay--face-resolve-spec' has the authoritative frame-specific
attributes and should take precedence over that stale upstream cascade."
  (and (hash-table-p emacs-redisplay--face-recalculated-specs)
       (cl-some
        (lambda (face)
          (let ((recorded
                 (gethash face emacs-redisplay--face-recalculated-specs
                          'emacs-redisplay--no-recalculated-face-spec)))
            (and (not (eq recorded
                          'emacs-redisplay--no-recalculated-face-spec))
                 (equal recorded (get face 'face-defface-spec)))))
        (emacs-redisplay--face-spec-symbols spec))))

(defun emacs-redisplay--remember-visible-text-faces (window matrix)
  "Record face symbols used by text glyphs in WINDOW's MATRIX."
  (let ((faces (make-hash-table :test #'eq))
        (line-faces (make-hash-table :test #'eq))
        (seen-text-specs (make-hash-table :test #'equal))
        (seen-line-specs (make-hash-table :test #'equal))
        (rows (and matrix (emacs-redisplay-glyph-matrix-rows matrix))))
    (when rows
      (dotimes (row-index (length rows))
        (let* ((row (aref rows row-index))
               (start (emacs-redisplay-glyph-row-start-pos row))
               (end (emacs-redisplay-glyph-row-end-pos row))
               (glyphs (emacs-redisplay-glyph-row-glyphs row))
               (used (emacs-redisplay-glyph-row-used row)))
          (let* ((text-row-p (and (integerp start) (integerp end)))
                 (seen-specs (if text-row-p seen-text-specs seen-line-specs))
                 (face-set (if text-row-p faces line-faces))
                 ;; Neighbouring glyphs usually share one face spec object;
                 ;; an `eq' repeat was already recorded for this row.
                 (previous (make-symbol "none")))
            (dotimes (column used)
              (let ((glyph (aref glyphs column)))
                (when glyph
                  (let ((spec (or (emacs-redisplay--glyph-slot glyph face)
                                  'default)))
                    (unless (or (eq spec previous) (gethash spec seen-specs))
                      (puthash spec t seen-specs)
                      (dolist (face
                               (emacs-redisplay--face-spec-symbols spec))
                        (puthash face t face-set)))
                    (setq previous spec)))))))))
    (puthash window faces emacs-redisplay--visible-text-face-windows)
    (puthash window line-faces emacs-redisplay--visible-line-face-windows)
    faces))

(defun emacs-redisplay--face-spec-depends-on-any-p (spec faces &optional seen)
  "Return non-nil when SPEC resolves through a face in FACES."
  (cond
   ((and (symbolp spec) spec)
    (or (memq spec faces)
        (and (not (memq spec seen))
             (emacs-redisplay--face-spec-depends-on-any-p
              (emacs-redisplay--face-inheritance-spec spec)
              faces (cons spec seen)))))
   ((and (consp spec) (keywordp (car spec)))
    (emacs-redisplay--face-spec-depends-on-any-p
     (plist-get spec :inherit) faces seen))
   ((consp spec)
    (cl-some (lambda (piece)
               (emacs-redisplay--face-spec-depends-on-any-p
                piece faces seen))
             spec))
   (t nil)))

(defun emacs-redisplay--face-cache-prune (table faces &optional key-kind)
  "Remove cached results in TABLE that depend on FACES.
KEY-KIND is `resolution' for resolver keys or `pixel' for font keys."
  (when (hash-table-p table)
    (let (stale)
      (maphash
       (lambda (key _value)
         (when (emacs-redisplay--face-spec-depends-on-any-p
                (pcase key-kind
                  ('resolution (car key))
                  ('pixel (nth 1 key))
                  (_ key))
                faces)
           (push key stale)))
       table)
      (dolist (key stale) (remhash key table)))))

(defun emacs-redisplay--face-used-by-visible-text-p (face)
  "Return non-nil when FACE is used by any currently visible text glyph."
  (let ((used nil))
    (maphash
     (lambda (_window faces)
       (when (and (not used) (gethash face faces))
         (setq used t)))
     emacs-redisplay--visible-text-face-windows)
    used))

(defun emacs-redisplay--face-used-by-visible-line-p (face)
  "Return non-nil when FACE is used by a visible mode or header line."
  (let ((used nil))
    (maphash
     (lambda (_window faces)
       (when (and (not used) (gethash face faces))
         (setq used t)))
     emacs-redisplay--visible-line-face-windows)
    used))

(defun emacs-redisplay-face-cache-invalidate-faces (faces)
  "Invalidate caches for FACES without flushing unrelated text glyphs."
  (cond
   ((or (null faces)
        (cl-some #'emacs-redisplay--face-used-by-visible-text-p faces))
    (emacs-redisplay-face-cache-clear))
   (t
    (when (cl-some #'emacs-redisplay--face-used-by-visible-line-p faces)
      (setq emacs-redisplay--line-face-generation
            (1+ emacs-redisplay--line-face-generation)))
    (emacs-redisplay--face-cache-prune emacs-redisplay--face-cache faces)
    (emacs-redisplay--face-cache-prune
     emacs-redisplay--face-resolution-persistent-cache faces 'resolution)
    (emacs-redisplay--face-cache-prune
     emacs-redisplay--pixel-font-cache faces 'pixel)
    0)))

(defun emacs-redisplay--face-resolve-spec (spec depth seen)
  "Resolve SPEC through a rebuild-local or invalidation-scoped face cache."
  (when (and (boundp 'emacs-faces--invalidation-pending) emacs-faces--invalidation-pending
             (fboundp 'emacs-faces-flush-pending-invalidation))
    (emacs-faces-flush-pending-invalidation))
  (let* ((cache (or emacs-redisplay--face-resolution-cache
                    emacs-redisplay--face-resolution-persistent-cache))
         (context-key (or emacs-redisplay--face-resolution-key
                          (emacs-redisplay--face-resolution-context-key)))
         (key (list spec depth seen context-key))
         (cached (and cache (gethash key cache 'emacs-redisplay--cache-miss))))
    (if (and cache (not (eq cached 'emacs-redisplay--cache-miss)))
        cached
      (let ((value (emacs-redisplay--face-resolve-spec-uncached
                    spec depth seen)))
        (when cache
          (when (and (eq cache emacs-redisplay--face-resolution-persistent-cache)
                     (>= (hash-table-count cache)
                         emacs-redisplay--face-resolution-cache-limit))
            (clrhash cache))
          (puthash key value cache))
        value))))

(defun emacs-redisplay--face-resolve-spec-uncached (spec depth seen)
  "Internal recursive resolver of SPEC into a flat attribute plist.
Mirrors `nelisp-face-resolve' shape so the two stay interchangeable;
falls back to the local registry when upstream is absent.  DEPTH
bounds the `:inherit' chain (cap 16); SEEN guards cycles."
  (cond
   ((null spec) nil)
   ((>= depth 16) nil)
   ((symbolp spec)
    (cond
     ((memq spec seen) nil)
     (t
      (let ((own (emacs-redisplay--face-attributes-from-registry spec)))
        (cond
         ((null own) nil)
         (t
          (let* ((inherit (plist-get own :inherit))
                 (base (cl-loop for (k v) on own by #'cddr
                                unless (eq k :inherit)
                                nconc (list k v)))
                 (base (if (null inherit)
                           base
                         (emacs-redisplay--face-merge-plists
                          base
                          (emacs-redisplay--face-resolve-spec
                           inherit (1+ depth) (cons spec seen))))))
            ;; A buffer-local remapping is an aggregate face above the
            ;; global definition.  The first remapping spec has highest
            ;; priority, matching `face-remapping-alist' and text faces.
            (dolist (remapped (emacs-redisplay--face-remapping spec))
              (let ((piece (emacs-redisplay--face-resolve-spec
                            remapped (1+ depth) (cons spec seen))))
                (when piece
                  (setq base (emacs-redisplay--face-merge-plists
                              piece base)))))
            base))))))
    )
   ((and (listp spec) (keywordp (car spec)))
    ;; Raw plist with possible :inherit
    (let ((inherit (plist-get spec :inherit))
          (base (cl-loop for (k v) on spec by #'cddr
                         unless (eq k :inherit)
                         nconc (list k v))))
      (if (null inherit)
          base
        (emacs-redisplay--face-merge-plists
         base
         (emacs-redisplay--face-resolve-spec
          inherit (1+ depth) seen)))))
   ((listp spec)
    ;; Cascade — left wins.
    (let (acc)
      (dolist (entry spec)
        (let ((piece (emacs-redisplay--face-resolve-spec
                      entry depth seen)))
          (when piece
            (setq acc (emacs-redisplay--face-merge-plists acc piece)))))
      acc))
   (t nil)))

(defun emacs-redisplay--face-merge-plists (left right)
  "Return LEFT overlaid on RIGHT (LEFT wins on key conflict)."
  (let ((result (copy-sequence left)))
    (cl-loop for (k v) on right by #'cddr
             unless (plist-member result k)
             do (setq result (nconc result (list k v))))
    result))

(defun emacs-redisplay--face-plist->alist (plist)
  "Translate Emacs-vocab attribute PLIST to backend SGR alist.

Recognized keys:
  :foreground / :background  → (:foreground . SYM) / (:background . SYM)
  :weight (bold-or-bolder)   → (:bold . t)
  :slant (italic / oblique)  → (:italic . t)  -- not yet emitted by SGR
  :underline (non-nil)       → (:underline . t)
  :inverse-video (non-nil)   → (:reverse . t)
  :reverse (non-nil)         → (:reverse . t)
  :bold (non-nil)            → (:bold . t)   -- short-hand pass-through
  :italic (non-nil)          → (:italic . t)

Unknown / `unspecified' values are skipped.  Returns nil when no
attribute survives normalization."
  (let ((out nil))
    (cl-loop for (k v) on plist by #'cddr do
             (pcase k
               (:foreground
                (let ((sym (emacs-redisplay--face-color->symbol v)))
                  (when sym (push (cons :foreground sym) out))))
               (:background
                (let ((sym (emacs-redisplay--face-color->symbol v)))
                  (when sym (push (cons :background sym) out))))
               (:weight
                (when (emacs-redisplay--face-weight->bold v)
                  (push (cons :bold t) out)))
               (:bold
                (when v (push (cons :bold t) out)))
               (:slant
                (when (memq v '(italic oblique))
                  (push (cons :italic t) out)))
               (:italic
                (when v (push (cons :italic t) out)))
               (:underline
                (when v (push (cons :underline t) out)))
               (:inverse-video
                (when v (push (cons :reverse t) out)))
               (:reverse
                (when v (push (cons :reverse t) out)))
               ;; GUI painters draw it; character backends ignore it.
               (:box
                (when (and v (not (eq v 'unspecified)))
                  (push (cons :box v) out)))
               (_ nil)))
    ;; Apply defaults if no fg / bg survived.
    (when (and emacs-redisplay-face-realize-default-foreground
               (not (assq :foreground out)))
      (push (cons :foreground
                  emacs-redisplay-face-realize-default-foreground)
            out))
    (when (and emacs-redisplay-face-realize-default-background
               (not (assq :background out)))
      (push (cons :background
                  emacs-redisplay-face-realize-default-background)
            out))
    (nreverse out)))

(defun emacs-redisplay--realize-face-untraced (spec)
  "Realize face SPEC into a backend-ready SGR attribute alist.

Accepts:
  nil                       — returns nil (= default face).
  FACE-SYMBOL               — registry lookup with `:inherit' chain.
  (:foreground STR ...)     — raw plist; `:inherit' supported.
  (FACE ...)                — cascade, left-wins merge.

Returns a flat alist consumable by
`emacs-tui-backend--sgr-from-face' with keys `:foreground' /
`:background' / `:bold' / `:italic' / `:underline' / `:reverse'.
Unknown / `unspecified' values are dropped.

Result is memoized in `emacs-redisplay--face-cache'; call
`emacs-redisplay-face-cache-clear' on backend swap or registry
mutation to invalidate.

This API is the Phase 3.B.1 face-realize MVP per Doc 43 v2 §2.4."
  (cond
   ((null spec) nil)
   (t
    (when (and (boundp 'emacs-faces--invalidation-pending) emacs-faces--invalidation-pending
               (fboundp 'emacs-faces-flush-pending-invalidation))
      (emacs-faces-flush-pending-invalidation))
    (let ((cached (gethash spec emacs-redisplay--face-cache 'miss)))
      (cond
       ((not (eq cached 'miss)) cached)
       (t
        (let* ((upstream (and (not
                              (emacs-redisplay--face-spec-has-current-recalc-p
                               spec))
                              (fboundp 'nelisp-face-resolve)
                              (condition-case _err
                                  (nelisp-face-resolve spec)
                                (error nil))))
               ;; Always merge in the local registry's view as fallback
               ;; so faces registered via `emacs-redisplay-defface' work
               ;; even when upstream `nelisp-face-resolve' is loaded but
               ;; has no entry for the spec (= ERT in vanilla host).
               (local (emacs-redisplay--face-resolve-spec spec 0 nil))
               (plist (emacs-redisplay--face-merge-plists
                       (or upstream nil) (or local nil)))
               (alist (emacs-redisplay--face-plist->alist plist)))
          (puthash spec alist emacs-redisplay--face-cache)
          alist)))))))


(defvar emacs-redisplay--trace-enabled nil)
(defvar emacs-redisplay--trace-builder-details [0.0 0.0 0.0])
(defvar emacs-redisplay--trace-source-build-details nil)

(defmacro emacs-redisplay--trace-source-build-time (index &rest body)
  "Accumulate elapsed milliseconds in source-build detail slot INDEX around BODY."
  (declare (indent 1) (debug t))
  `(if emacs-redisplay--trace-enabled
       (let ((started (float-time)))
         (unwind-protect (progn ,@body)
           (when (vectorp emacs-redisplay--trace-source-build-details)
             (aset emacs-redisplay--trace-source-build-details ,index
                   (+ (aref emacs-redisplay--trace-source-build-details ,index)
                      (* 1000.0 (- (float-time) started)))))))
     (progn ,@body)))

(defmacro emacs-redisplay--trace-builder-time (index &rest body)
  "Accumulate elapsed milliseconds in builder-detail slot INDEX around BODY."
  (declare (indent 1) (debug t))
  `(if emacs-redisplay--trace-enabled
       (let ((started (float-time)))
         (unwind-protect (progn ,@body)
           (aset emacs-redisplay--trace-builder-details ,index
                 (+ (aref emacs-redisplay--trace-builder-details ,index)
                    (* 1000.0 (- (float-time) started))))))
     (progn ,@body)))

(defun emacs-redisplay-realize-face (spec)
  "Realize SPEC and account for its builder time when tracing."
  (emacs-redisplay--trace-builder-time 1
    (emacs-redisplay--realize-face-untraced spec)))
(defun emacs-redisplay-defface (name attr-plist)
  "Register face NAME with ATTR-PLIST in the local face registry.
The same name registered via upstream `nelisp-face-define' takes
precedence; this helper is the MVP fallback so ERTs run in a vanilla
host Emacs.  Returns NAME."
  (unless (symbolp name)
    (signal 'wrong-type-argument (list 'symbolp name)))
  (unless (and (listp attr-plist) (zerop (mod (length attr-plist) 2)))
    (signal 'wrong-type-argument (list 'plistp attr-plist)))
  ;; A direct registration is explicit, even if it repeats the TTY fallback.
  (remhash name emacs-redisplay--default-mode-line-faces)
  (puthash name attr-plist emacs-redisplay--face-registry)
  ;; Mutating the registry invalidates the realization cache.
  (emacs-redisplay-face-cache-clear)
  name)

(defun emacs-redisplay--defface-mode-line-default (name attr-plist)
  "Register a TTY fallback for NAME while leaving GUI face specs active."
  (let ((current (gethash name emacs-redisplay--face-registry :absent)))
    (if (or (eq current :absent) (equal current attr-plist))
        (progn
          (unless (eq current :absent)
            (puthash name attr-plist emacs-redisplay--face-registry))
          (puthash name t emacs-redisplay--default-mode-line-faces))
      (remhash name emacs-redisplay--default-mode-line-faces)))
  (emacs-redisplay-face-cache-clear)
  name)

(defun emacs-redisplay-face-attributes (name)
  "Return the registered attribute plist for face NAME, or nil.
Defers to upstream `nelisp-face-attributes' first; falls back to the
local registry maintained by `emacs-redisplay-defface'."
  (emacs-redisplay--face-attributes-from-registry name))

(defun emacs-redisplay-face-cache-clear ()
  "Drop every cached face realization.  Returns the entry count cleared.
Call after backend swap (Doc 43 §2.4 invariant 4) or after registry
mutation."
  (let ((n (hash-table-count emacs-redisplay--face-cache)))
    (clrhash emacs-redisplay--face-cache)
    (clrhash emacs-redisplay--face-resolution-persistent-cache)
    (clrhash emacs-redisplay--face-native-changed)
    (setq emacs-redisplay--face-generation (1+ emacs-redisplay--face-generation)
          emacs-redisplay--line-face-generation
          (1+ emacs-redisplay--line-face-generation))
    n))

;;; Optional NeLisp upstream API bridges (graceful fallback)
;;
;; Phase 3 MVP can route face / display / overlay queries to NeLisp
;; upstream modules (`nelisp-emacs-compat-face',
;; `nelisp-textprop-display', `nelisp-overlay').  When those are not
;; loaded — e.g. running this module in a vanilla host Emacs for ERT
;; without the full NeLisp dist — we fall back to an inert pass-through
;; so the engine still drives a coherent frame canvas (= MVP scope:
;; rendering the buffer text + face mapping when available).

(defun emacs-redisplay--resolve-face (spec)
  "Resolve face SPEC, deferring to `nelisp-face-resolve' when available.
When upstream resolution returns nil (= face not yet defined) we keep
the raw SPEC so the glyph face slot stays observable for diff /
backend SGR mapping.  Returns nil only when SPEC itself is nil."
  (cond
   ((null spec) nil)
   ((fboundp 'nelisp-face-resolve)
    (condition-case _err
        (or (nelisp-face-resolve spec) spec)
      (error spec)))
   (t spec)))

(defun emacs-redisplay--resolve-display (spec frame)
  "Resolve display-property SPEC for FRAME, deferring to upstream API.
Falls back to the raw SPEC if upstream returns nil so callers can
still inspect the unresolved value."
  (cond
   ((null spec) nil)
   ((fboundp 'nelisp-display-resolve)
    (condition-case _err
        (or (nelisp-display-resolve spec frame) spec)
      (error spec)))
   (t spec)))

(defun emacs-redisplay--space-align-sum (form)
  "Return the column named by FORM, a `(+ TERM...)' of `:align-to', or nil.
A TERM is a number or a variable holding one, as in the column
specs `tabulated-list-mode' builds from `header-line-indent-width'."
  (when (eq (car-safe form) '+)
    (let ((sum 0) (terms (cdr form)))
      (while (and sum terms)
        (let* ((term (car terms))
               (value (cond ((numberp term) term)
                            ((and (symbolp term) (boundp term))
                             (symbol-value term)))))
          (setq sum (and (numberp value) (+ sum value))
                terms (cdr terms))))
      sum)))

(defun emacs-redisplay--expand-space-spans (spans buffer)
  "Replace `(space ...)' display runs in mode or header line SPANS by blanks.
SPANS are (TEXT . FACE) pairs of one line of BUFFER."
  (if (not (cl-some (lambda (span)
                      (text-property-not-all 0 (length (car span))
                                             'display nil (car span)))
                    spans))
      spans
   (let ((column 0))
    (mapcar
     (lambda (span)
       (let* ((text (car span))
              (length (length text))
              (start 0)
              (index 0)
              (pieces nil))
         (while (< index length)
           (let* ((display (get-text-property index 'display text))
                  (end (if display
                           (next-single-property-change index 'display text length)
                         (1+ index)))
                  (align (and (eq (car-safe display) 'space)
                              (plist-get (cdr display) :align-to)))
                  (cells (and display
                              (if (buffer-live-p buffer)
                                  (with-current-buffer buffer
                                    (emacs-redisplay--space-display-width
                                     display column))
                                (emacs-redisplay--space-display-width
                                 display column)))))
             ;; A blank reaching no further than COLUMN has no width.
             (let ((target (if (numberp align) align
                             (and align
                                  (if (buffer-live-p buffer)
                                      (with-current-buffer buffer
                                        (emacs-redisplay--space-align-sum align))
                                    (emacs-redisplay--space-align-sum align))))))
               (when (and target (<= target column))
                 (setq cells 0)))
             (if (not (integerp cells))
                 (while (< index end)
                   (setq column (+ column (max 1 (emacs-redisplay--char-width
                                                  (aref text index))))
                         index (1+ index)))
               (let ((blank (make-string cells ?\s)))
                 (set-text-properties 0 cells (text-properties-at index text) blank)
                 (remove-text-properties 0 cells '(display nil) blank)
                 (push (substring text start index) pieces)
                 (push blank pieces)
                 (setq column (+ column cells)
                       index end
                       start end)))))
         (if pieces
             (cons (apply #'concat (nreverse (cons (substring text start) pieces)))
                   (cdr span))
           span)))
     spans))))

(defun emacs-redisplay--space-display-width
    (spec col &optional pixel-col cell-width source-char source-face)
  "Cell width of a `(space ...)' display SPEC at column COL, or nil.
SPEC may be a single `(space ...)' spec or a list of display specs.  GUI
`:width' numbers and bare `:align-to' numbers use canonical columns; a
one-element numeric list is an absolute pixel value.  `:relative-width'
uses the replaced character's pixel advance.  Terminal rows keep their
cell-based behavior."
  (cond
   ((not (consp spec)) nil)
   ((eq (car spec) 'space)
    (let* ((raw-width (plist-get (cdr spec) :width))
           (raw-align (plist-get (cdr spec) :align-to))
           (logical-row-capacity
            (and (or (eq raw-align 'center)
                     (and (consp raw-align) (eq (car raw-align) '-)
                          (eq (cadr raw-align) 'right)))
                 (numberp emacs-redisplay--pixel-row-capacity)
                 (numberp cell-width) (> cell-width 0)
                 (truncate (/ emacs-redisplay--pixel-row-capacity cell-width))))
           (align-column
            (cond ((numberp raw-align) raw-align)
                  ((emacs-redisplay--space-align-sum raw-align))
                  ((eq raw-align 'center)
                   (and logical-row-capacity
                        (/ logical-row-capacity 2)))
                  ((and (consp raw-align) (eq (car raw-align) '+)
                        (eq (cadr raw-align) 'left) (numberp (nth 2 raw-align))
                        (null (nthcdr 3 raw-align)))
                   (nth 2 raw-align))
                  ((and (consp raw-align) (eq (car raw-align) '-)
                        (eq (cadr raw-align) 'right) (numberp (nth 2 raw-align))
                        (null (nthcdr 3 raw-align))
                        logical-row-capacity)
                   (- logical-row-capacity (nth 2 raw-align)))))
           (explicit-pixel-width
            (and (consp raw-width) (null (cdr raw-width))
                 (numberp (car raw-width))))
           (w (if explicit-pixel-width (car raw-width) raw-width))
           (explicit-pixel-align
            (and (consp raw-align) (null (cdr raw-align))
                 (numberp (car raw-align))))
           (pixel-align-to
            (cond (explicit-pixel-align (car raw-align))
                  ((and (numberp align-column) (numberp cell-width))
                   (* align-column cell-width))))
           (pixel-p (and (numberp cell-width) (> cell-width 0)))
           (relative (plist-get (cdr spec) :relative-width))
           (source-pixel-width
            (and pixel-p (numberp relative) (> relative 0)
                 (or (car-safe (emacs-redisplay--measure-pixel-font
                                source-char source-face))
                     (* (max 1 (emacs-redisplay--char-width source-char))
                        cell-width))))
           (pixel-width
            (and pixel-p
                 (cond ((numberp w)
                        (max 0 (truncate (* w (if explicit-pixel-width
                                                  1 cell-width)))))
                       ((and (numberp relative) (> relative 0)
                             (numberp source-pixel-width))
                        (max 0 (truncate (* relative source-pixel-width))))
                       ((and (numberp pixel-align-to) (numberp pixel-col))
                        (max 0 (truncate (- pixel-align-to pixel-col))))
                       (t nil)))))
      (cond
       (pixel-width
        ;; The vector uses cells; rendering, wrapping, and positions retain the
        ;; exact pixel advance, including zero-width and fractional cases.
        (cons (max 1 (ceiling pixel-width cell-width)) pixel-width))
       ((numberp raw-width) (max 1 (truncate raw-width)))
                       ((numberp align-column) (max 1 (- (truncate align-column) col)))
       (t 1))))
   (t
    (let (result)
      (dolist (s spec)
        (when (and (null result) (consp s) (eq (car s) 'space))
          (setq result (emacs-redisplay--space-display-width
                        s col pixel-col cell-width source-char source-face))))
      result))))

(defun emacs-redisplay--space-display-align-to-p (spec)
  "Non-nil when SPEC contains a `(space :align-to ...)'."
  (cond
   ((not (consp spec)) nil)
   ((eq (car spec) 'space) (memq :align-to (cdr spec)))
   (t (cl-some #'emacs-redisplay--space-display-align-to-p spec))))

(defun emacs-redisplay--display-replacement-string (spec)
  "Return the string SPEC tells redisplay to render in place of the buffer
text, or nil when SPEC layers onto the text rather than replacing it.

- a bare string                      -> itself (`'display \"x\"')
- `(image ... :string S ...)'        -> S (the TTY text fallback), else nil
                                        (a real image is a backend placeholder)
- a list of specs `(SPEC...)'        -> the first replacement found in it
- `(space/raise/height/slice ...)'   -> nil (width/attribute specs, not text)

Mirrors how Emacs treats a `display' property whose value is a string or
image (Doc 06 E3)."
  (cond
   ((stringp spec) spec)
   ((not (consp spec)) nil)
   ;; ((margin SIDE) THING) takes THING out of the text.  Margins are not
   ;; painted, which is also what GNU shows in a window without them.
   ((eq (car-safe (car spec)) 'margin)
    (if (car-safe (cdr (car spec)))
        ""
      (emacs-redisplay--display-replacement-string (car-safe (cdr spec)))))
   ((eq (car spec) 'image)
    (let ((s (plist-get (cdr spec) :string)))
      (and (stringp s) s)))
   ((memq (car spec)
          '(space raise height slice when margin left-fringe right-fringe
                  left-margin right-margin))
    nil)
   (t
    ;; A list of display specs: first string element, or a nested image's
    ;; :string fallback.
    (let ((result nil) (rest spec))
      (while (and (consp rest) (null result))
        (let ((el (car rest)))
          (cond
           ((stringp el) (setq result el))
           ((and (consp el) (eq (car el) 'image))
            (setq result (emacs-redisplay--display-replacement-string el)))))
        (setq rest (cdr rest)))
      result))))

(defun emacs-redisplay--display-attribute (spec key)
  "Extract the KEY (`raise' or `height') factor from display SPEC, or nil.
SPEC may be `(raise N)' / `(height N)' directly or a list containing one.
These attributes layer onto the covered text (no TTY column change); a GUI
backend reads them off the glyph's `display-spec' (Doc 06 E3)."
  (cond
   ((not (consp spec)) nil)
   ((eq (car spec) key) (cadr spec))
   ((memq (car spec) '(image space slice when margin)) nil)
   (t
    (let ((result nil) (rest spec))
      (while (and (consp rest) (null result))
        (let ((el (car rest)))
          (when (and (consp el) (eq (car el) key))
            (setq result (cadr el))))
        (setq rest (cdr rest)))
      result))))

(defvar emacs-redisplay--xcb-paint-overlay-layer nil
  "Whether the caller draws paint-only overlays after layout.")

(defvar emacs-redisplay--xcb-paint-overlay-snapshot nil
  "When bound to :capture, record paint spans while validating a cursor move.")

(defun emacs-redisplay--paint-overlay-style (overlay)
  "Return a face spec safe to apply to existing glyphs, or nil."
  (let ((face (emacs-redisplay--ovly-prop overlay 'face)))
    (when (and face
               (not (or (emacs-redisplay--ovly-prop overlay 'display)
                        (emacs-redisplay--ovly-prop overlay 'invisible)
                        (emacs-redisplay--ovly-prop overlay 'before-string)
                        (emacs-redisplay--ovly-prop overlay 'after-string)
                        (emacs-redisplay--ovly-prop overlay 'line-prefix)
                        (emacs-redisplay--ovly-prop overlay 'wrap-prefix)
                        (emacs-redisplay--ovly-prop overlay 'mouse-face))))
      (let ((attributes (emacs-redisplay--face-resolve-spec face 0 nil)))
        (when (and attributes
                   (cl-loop for (key _) on attributes by #'cddr
                            always (memq key '(:foreground :background :underline :extend))))
          attributes)))))

(defun emacs-redisplay--hiding-only-props-p (props)
  "Whether overlay property list PROPS only hides text.
Such an overlay contributes no face or display text.  A `category' symbol
could supply either, so its presence disqualifies the overlay."
  (and (plist-get props 'invisible)
       (not (or (plist-member props 'category)
                (plist-get props 'face)
                (plist-get props 'mouse-face)
                (plist-get props 'display)
                (plist-get props 'before-string)
                (plist-get props 'after-string)
                (plist-get props 'line-prefix)
                (plist-get props 'wrap-prefix)
                (plist-get props 'line-height)
                (plist-get props 'line-spacing)))))

(defun emacs-redisplay--layout-overlays-hide-only-p (snapshot)
  "Whether layout overlay SNAPSHOT entries (START END PROPS) only hide text.
Such a viewport can still carry paint-only overlays drawn after layout."
  (cl-every (lambda (entry) (emacs-redisplay--hiding-only-props-p (nth 2 entry)))
            snapshot))

(defun emacs-redisplay--overlay-entry-before-p (a b)
  "Whether the overlay of entry A merges before the one of entry B."
  (emacs-redisplay--overlay-before-p (car a) (car b)))

;; No lambda here or in `emacs-redisplay--visible-overlay-fingerprint': the
;; native row harvest declines a function whose body holds one.
(defun emacs-redisplay--split-xcb-overlays (start end buffer &optional snapshot)
  "Return (LAYOUT . PAINT) overlay data for BUFFER between START and END.
LAYOUT lists overlays, or their snapshots when SNAPSHOT is non-nil.
A viewport containing a layout overlay keeps the existing merge and priority
rules during tokenization.  Overlays that only hide text (folding) contribute
no face, so face-only overlays beside them still paint after layout, unless
one overlaps hidden text."
  (with-current-buffer buffer
    (let ((overlays (overlays-in (max (point-min) (min (point-max) start))
                                (max (point-min) (min (point-max) end))))
          paint hidden)
      (catch 'layout
        (dolist (overlay overlays)
          ;; A hiding overlay never has a paint style.  Test for it first:
          ;; folded buffers have many, and the style lookup costs more.
          (let ((props (overlay-properties overlay)) style)
            (cond
             ((emacs-redisplay--hiding-only-props-p props)
              (push (cons overlay props) hidden))
             ((setq style (emacs-redisplay--paint-overlay-style overlay))
              (push (cons overlay style) paint))
             (t (throw 'layout
                       (cons (if snapshot
                                 (mapcar #'emacs-redisplay--overlay-snapshot overlays)
                               overlays)
                             nil))))))
        (when hidden
          (dolist (entry paint)
            (let ((p-start (overlay-start (car entry)))
                  (p-end (overlay-end (car entry))))
              (dolist (item hidden)
                (when (and (< p-start (overlay-end (car item)))
                           (< (overlay-start (car item)) p-end))
                  (throw 'layout
                         (cons (if snapshot
                                   (mapcar #'emacs-redisplay--overlay-snapshot overlays)
                                 overlays)
                               nil)))))))
        (cons (let (layout)
                ;; HIDDEN is in reverse order, so this restores the original.
                (dolist (item hidden)
                  (push (if snapshot
                            (list (overlay-start (car item)) (overlay-end (car item))
                                  (emacs-redisplay--copy-property-list (cdr item)))
                          (car item))
                        layout))
                layout)
              (let (spans)
                (dolist (entry (sort paint #'emacs-redisplay--overlay-entry-before-p))
                  (push (list (overlay-start (car entry)) (overlay-end (car entry))
                              (emacs-redisplay-realize-face (cdr entry)))
                        spans))
                (nreverse spans)))))))

(defun emacs-redisplay--overlays-in (beg end &optional buffer)
  "Return rendering overlays through the owning buffer/overlay APIs."
  (if (emacs-redisplay--standard-buffer-p buffer)
      (if emacs-redisplay--xcb-paint-overlay-layer
          (car (emacs-redisplay--split-xcb-overlays beg end buffer))
        (with-current-buffer buffer (overlays-in beg end)))
    (append (and (fboundp 'emacs-buffer-overlays-in)
                 (emacs-buffer-overlays-in beg end buffer))
            (and (fboundp 'nelisp-ovly-overlays-in)
                 (let ((nelisp-ec--current-buffer buffer))
                   (nelisp-ovly-overlays-in beg end))))))

(defun emacs-redisplay--ovly-prop (overlay prop)
  "Return PROP from OVERLAY using its public owner API."
  (cond
   ((and (fboundp 'overlayp) (overlayp overlay)) (overlay-get overlay prop))
   ((and (fboundp 'emacs-buffer-overlayp) (emacs-buffer-overlayp overlay))
    (emacs-buffer-overlay-get overlay prop))
   ((fboundp 'nelisp-ovly-get) (nelisp-ovly-get overlay prop))))

(defun emacs-redisplay--ovly-bounds (overlay)
  "Return OVERLAY's public (START . END) bounds."
  (cond
   ((and (fboundp 'overlayp) (overlayp overlay))
    (let ((start (overlay-start overlay)) (end (overlay-end overlay)))
      (and start end (cons start end))))
   ((and (fboundp 'emacs-buffer-overlayp) (emacs-buffer-overlayp overlay))
    (let ((start (emacs-buffer-overlay-start overlay))
          (end (emacs-buffer-overlay-end overlay)))
      (and start end (cons start end))))
   ((fboundp 'nelisp-ovly-start)
    (let ((start (nelisp-ovly-start overlay)) (end (nelisp-ovly-end overlay)))
      (and start end (cons start end))))))

;;; Buffer text + text-property access (works against emacs-buffer or
;;; nelisp-ec depending on which is wired in the host).

(defun emacs-redisplay--standard-buffer-p (buffer)
  "Non-nil for buffers owned by the host or the standalone buffer API.
Legacy `nelisp-ec-buffer' objects continue through their prefixed API."
  (and (fboundp 'bufferp) (bufferp buffer)
       (or (not (fboundp 'nelisp--repr))
           (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p buffer)))))

(defun emacs-redisplay--buffer-string (buffer)
  "Return the full text of BUFFER as a string (current narrowing OK).
Works whether BUFFER is a `nelisp-ec-buffer' (Phase 1) or has been
made-current via the emacs-buffer compatibility layer.  Returns the
empty string when no text is reachable (= safe MVP default)."
  (cond
   ((null buffer) "")
   ((emacs-redisplay--standard-buffer-p buffer)
    (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max))))
   ((and (fboundp 'nelisp-ec-buffer-p)
         (nelisp-ec-buffer-p buffer))
    (condition-case _err
        (let ((nelisp-ec--current-buffer buffer))
          (nelisp-ec-buffer-string))
      (error "")))
   ((stringp buffer) buffer)  ;; test convenience
   (t "")))

(defconst emacs-redisplay--text-cache-size 2
  "Max LRU entries in `emacs-redisplay-handle-text-cache'.")

(defun emacs-redisplay--cached-buffer-string (handle buffer)
  "Return BUFFER's text via HANDLE's text-cache (Phase 3.B.7).
Cache key = (BUFFER + TEXT-TICK + accessible bounds).
When BUFFER is a string or nil,
falls back to the uncached path because there is no tick to gate on.
Cache holds at most `emacs-redisplay--text-cache-size' entries with
LRU ordering — the head is most-recent."
  (cond
   ((or (null buffer) (stringp buffer))
    (emacs-redisplay--buffer-string buffer))
   (t
    (let* ((tick (if (emacs-redisplay--standard-buffer-p buffer)
                     (with-current-buffer buffer
                       (list (buffer-chars-modified-tick) (point-min) (point-max)))
                   ;; The buffer owns this tick, including fast insertion
                   ;; paths that do not run advice on `nelisp-ec-insert'.
                   (list (nelisp-ec-buffer-text-tick buffer)
                         (nelisp-ec-buffer-narrow-start buffer)
                         (nelisp-ec-buffer-narrow-end buffer))))
           (cache (emacs-redisplay-handle-text-cache handle))
           (hit (and tick
                     (cl-loop for entry in cache
                              when (and (eq (car entry) buffer)
                                        (equal (cadr entry) tick))
                              return entry))))
      (cond
       (hit
        (unless (eq (car cache) hit)
          (setf (emacs-redisplay-handle-text-cache handle)
                (cons hit (delq hit cache))))
        (cddr hit))
       (t
        (let* ((text (emacs-redisplay--buffer-string buffer))
               (new-entry (cons buffer (cons (or tick 0) text)))
               (trimmed (if (> (length cache)
                               (1- emacs-redisplay--text-cache-size))
                            (cl-subseq cache 0
                                       (1- emacs-redisplay--text-cache-size))
                          cache)))
          (setf (emacs-redisplay-handle-text-cache handle)
                (cons new-entry trimmed))
          text)))))))

(defun emacs-redisplay--buffer-substring (buffer start end)
  "Return BUFFER text in 1-based [START, END), with safe fallbacks."
  (cond
   ((null buffer) "")
   ((emacs-redisplay--standard-buffer-p buffer)
    (with-current-buffer buffer (buffer-substring-no-properties start end)))
   ((stringp buffer)
    (let* ((s0 (max 0 (min (length buffer) (1- start))))
           (e0 (max s0 (min (length buffer) (1- end)))))
      (substring buffer s0 e0)))
   ((and (fboundp 'nelisp-ec-buffer-p)
         (nelisp-ec-buffer-p buffer))
    (condition-case _err
        (let ((nelisp-ec--current-buffer buffer))
          (nelisp-ec-buffer-substring start end))
      (error "")))
   (t "")))

(defun emacs-redisplay--text-property-at (pos prop buffer)
  "Return the value of PROP at POS in BUFFER, or nil if no value.
Routes to `emacs-buffer-get-text-property' when available; otherwise
returns nil (= MVP face = default, display = no override)."
  (cond
   ((or (null pos) (null buffer)) nil)
   ((emacs-redisplay--standard-buffer-p buffer)
    (get-text-property pos prop buffer))
   ((fboundp 'emacs-buffer-get-text-property)
    (condition-case _err
        (emacs-buffer-get-text-property pos prop buffer)
      (error nil)))
   (t nil)))

(defun emacs-redisplay--face-at (pos buffer)
  "Return the effective text face at POS in BUFFER.
GNU redisplay uses `face' when present and falls back to
`font-lock-face' when it is nil.  Keeping that precedence here lets
font-lock clients which intentionally use the latter property reach
the same face resolver as ordinary text faces."
  (or (emacs-redisplay--text-property-at pos 'face buffer)
      (emacs-redisplay--text-property-at pos 'font-lock-face buffer)))

(defun emacs-redisplay--invisibility-value (value spec)
  "Resolve invisible VALUE against SPEC, returning nil, t, or 2 (ellipsis)."
  (cond
   ((null value) nil)
   ((eq spec t) t)
   ((null spec) nil)
   (t
    (let ((result nil) (tags (if (listp value) value (list value))))
      (dolist (entry spec)
        (when (memq (if (consp entry) (car entry) entry) tags)
          (setq result (if (and (consp entry) (cdr entry)) 2 (or result t)))))
      result))))

(defun emacs-redisplay--invisible-at-p (pos buffer &optional overlays)
  "Return the visibility state at POS: nil, hidden t, or ellipsis 2."
  (let ((value (emacs-redisplay--text-property-at pos 'invisible buffer))
        (spec (emacs-redisplay--ml-local 'buffer-invisibility-spec buffer t))
        (best nil))
    ;; `overlays-at' is usually already in priority order, but the ordering
    ;; has changed across buffer implementations.  Resolve the winning
    ;; invisible value explicitly using the same primary/secondary/nesting
    ;; order as overlay faces.
    (dolist (ov overlays)
      (let ((bounds (emacs-redisplay--ovly-bounds ov))
            (invisible (emacs-redisplay--ovly-prop ov 'invisible)))
        (when (and invisible bounds (<= (car bounds) pos) (< pos (cdr bounds))
                   (or (null best)
                       (and (fboundp 'emacs-redisplay--overlay-before-p)
                            (emacs-redisplay--overlay-before-p ov best))))
          (setq best ov value invisible))))
    (emacs-redisplay--invisibility-value value spec)))

(defun emacs-redisplay--ellipsis-hidden-p (pos buffer)
  "Whether the character at POS of BUFFER is hidden behind an ellipsis."
  (eq (emacs-redisplay--invisible-at-p
       pos buffer (emacs-redisplay--overlays-in pos (1+ pos) buffer))
      2))

(defun emacs-redisplay--ellipsis-end (row col point buffer)
  "Column after the ellipsis of ROW left of COL, or nil.
That ellipsis is one for text of BUFFER hidden from before POINT."
  (let ((glyphs (emacs-redisplay-glyph-row-glyphs row))
        (start nil))
    (while (and (> col 0) (not start))
      (let ((bp (and (aref glyphs (1- col))
                     (emacs-redisplay-glyph-buf-pos (aref glyphs (1- col))))))
        (if (and (integerp bp) (< bp point))
            (setq start bp)
          (setq col (1- col)))))
    (and start (emacs-redisplay--ellipsis-hidden-p start buffer) col)))

(defun emacs-redisplay--before-ellipsis (row col point window)
  "Column of the cursor for POINT when COL follows its ellipsis in ROW.
As in GNU Emacs, point inside hidden text is shown on the first dot."
  (let* ((buffer (and window (emacs-window-window-buffer window)))
         (end (and buffer
                   (emacs-redisplay--ellipsis-hidden-p point buffer)
                   (emacs-redisplay--ellipsis-end row col point buffer))))
    (if (not end)
        col
      (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
             (start (emacs-redisplay-glyph-buf-pos (aref glyphs (1- end)))))
        (while (and (> end 0) (aref glyphs (1- end))
                    (eql (emacs-redisplay-glyph-buf-pos (aref glyphs (1- end)))
                         start))
          (setq end (1- end)))
        end))))

(defvar emacs-redisplay--building-fingerprint nil
  "The fingerprint of the matrix being built, or nil.
Fontification during layout runs before the text is read, so the ticks it
advances are carried into this vector.")

(defun emacs-redisplay--call-fontification-functions (position)
  "Run `fontification-functions' at POSITION as GNU's redisplay does.
An error is logged and ends that function only."
  (let ((functions fontification-functions)
        (fontification-functions nil) (inhibit-quit t) (deactivate-mark nil))
    (when (or (functionp functions) (not (listp functions)))
      (setq functions (list functions)))
    (dolist (function functions)
      (dolist (f (if (eq function t)
                     (let ((global (default-value 'fontification-functions)))
                       (if (or (functionp global) (not (listp global)))
                           (list global)
                         global))
                   (list function)))
        (unless (memq f '(t nil))
          (condition-case err
              (save-current-buffer (funcall f position))
            ((error quit)
             (let ((inhibit-message t))
               (message "Error during redisplay: (%S %S) signaled %S"
                        f position err)))))))))

(defun emacs-redisplay--hidden-overlay-ranges (buffer start end)
  "Return the ranges that overlays of BUFFER hide in START..END, ascending.
Return nil when overlays with an `invisible' property overlap: then their
priorities decide, and each position has to be asked."
  (let ((spec (emacs-redisplay--ml-local 'buffer-invisibility-spec buffer t))
        (ranges nil) (last nil) (out nil))
    (dolist (overlay (with-current-buffer buffer (overlays-in start end)))
      (let ((value (emacs-redisplay--ovly-prop overlay 'invisible))
            (bounds (emacs-redisplay--ovly-bounds overlay)))
        (when (and value bounds (< (car bounds) (cdr bounds)))
          (push (cons bounds (emacs-redisplay--invisibility-value value spec))
                ranges))))
    (catch 'overlap
      (dolist (range (sort ranges (lambda (a b) (< (caar a) (caar b)))))
        (when (and last (< (caar range) last)) (throw 'overlap nil))
        (setq last (cdar range))
        (when (cdr range) (push (car range) out)))
      (nreverse out))))

(defun emacs-redisplay--fontify-unfontified (buffer start end)
  "Run BUFFER's `fontification-functions' on its visible text in [START, END).
Each call gets the first visible position whose `fontified' property is nil and
chooses its own chunk.  Hidden text is skipped, so a folded body costs nothing
until it is shown.  A function that marks nothing is not called again for the
same run of text."
  (with-current-buffer buffer
    (when (and (boundp 'fontification-functions) fontification-functions)
      (let* ((start (max start (point-min))) (end (min end (point-max)))
             (position (and (< start end)
                            (text-property-any start end 'fontified nil))))
        (when position
          (let ((tick (buffer-modified-tick))
                (char-tick (buffer-chars-modified-tick))
                (building emacs-redisplay--building-fingerprint)
                (boundaries (emacs-redisplay--overlay-invisibility-boundaries
                             (overlays-in start end)))
                (hidden (emacs-redisplay--hidden-overlay-ranges buffer start end)))
            (save-match-data
              (save-excursion
                (while position
                  (while (and hidden (<= (cdar hidden) position))
                    (setq hidden (cdr hidden)))
                  (let ((next
                         (cond
                          ((and hidden (<= (caar hidden) position))
                           (min end (cdar hidden)))
                          ((emacs-redisplay--invisible-at-p
                            position buffer (overlays-at position))
                           (emacs-redisplay--invisibility-boundary
                            position buffer nil end boundaries))
                          (t
                           (emacs-redisplay--call-fontification-functions position)
                           ;; They may have changed overlays.
                           (setq hidden (emacs-redisplay--hidden-overlay-ranges
                                         buffer position (min end (point-max))))
                           (if (get-text-property position 'fontified)
                               position
                             (next-single-property-change
                              position 'fontified nil end))))))
                    (setq end (min end (point-max))
                          position
                          (and (integerp next) (< next end)
                               (text-property-any
                                (if (and (= next position)
                                         (not (get-text-property next 'fontified)))
                                    (1+ next)
                                  next)
                                end 'fontified nil)))))))
            (when (and building (eq buffer (aref building 0))
                       (eql tick (aref building 5)))
              (aset building 5 (buffer-modified-tick))
              (when (eql char-tick (aref building 39))
                (aset building 39 (buffer-chars-modified-tick))))))))))

(defun emacs-redisplay--fontify-window-end (window buffer start end)
  "Return END, or less when WINDOW cannot show BUFFER's text from START to END.
END is where the last paint ended.  If folds were opened since, that can be far
below the window, and fontifying it all would delay the command that opened
them."
  (let ((height (emacs-window-window-height window)))
    (if (<= (- end start) (* height (1+ (emacs-window-window-width window))))
        end
      (min end (or (emacs-redisplay--move-by-visible-lines buffer start height)
                   end)))))

(defun emacs-redisplay--fontify-window (window buffer old-fp)
  "Fontify what WINDOW shows of BUFFER before its inputs are compared.
OLD-FP is the fingerprint of its matrix.  Without one, or after a scroll, the
layout fontifies the text it reads."
  (when (and old-fp (eq buffer (aref old-fp 0)))
    (let ((end (emacs-window-window-parameter window 'emacs-redisplay-window-end))
          (functions (emacs-redisplay--ml-local 'fontification-functions buffer nil))
          (done (emacs-window-window-parameter window 'emacs-redisplay-fontified)))
      (when (and functions (integerp end) (integerp (aref old-fp 6))
                 (eql (aref old-fp 6) (emacs-window-start window))
                 (not (and done (eq (cdr done) functions)
                           (eql (car done) (buffer-modified-tick buffer)))))
        (let ((grown (- (with-current-buffer buffer (buffer-size))
                        (aref old-fp 1))))
          (emacs-redisplay--fontify-unfontified
           buffer (aref old-fp 6)
           ;; Opening folds keeps the size of the text.  After an edit the
           ;; last end is right but for the edit, so do not walk the lines.
           (if (zerop grown)
               (emacs-redisplay--fontify-window-end
                window buffer (aref old-fp 6) end)
             (+ end (max 0 grown)))))
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-fontified
         (cons (buffer-modified-tick buffer) functions))))))

(defun emacs-redisplay--fontify-visible-runs (buffer start end)
  "Fontify visible ranges of BUFFER within [START, END), skipping folded text.
Buffers with `fontification-functions' use those, as GNU does; others with
Font Lock on are fontified at once."
  (when (and (emacs-redisplay--standard-buffer-p buffer) (< start end))
    (emacs-redisplay--fontify-unfontified buffer start end)
    (with-current-buffer buffer
      (unless (and (boundp 'jit-lock-mode) jit-lock-mode)
        (let ((position start) (run-start nil)
              (overlay-boundaries
               (emacs-redisplay--overlay-invisibility-boundaries
                (overlays-in start end))))
          (while (< position end)
            (let* ((active (overlays-at position buffer))
                   (hidden (emacs-redisplay--invisible-at-p
                            position buffer active))
                   (next (emacs-redisplay--invisibility-boundary
                          position buffer nil end overlay-boundaries)))
              (if hidden
                  (progn
                    (when run-start
                      (font-lock-ensure run-start position)
                      (setq run-start nil)))
                (unless run-start (setq run-start position)))
              (setq position (if (and (integerp next) (> next position))
                                 next (1+ position)))))
          (when run-start
            (font-lock-ensure run-start end)))))))

(defsubst emacs-redisplay--properties-at (position buffer)
  "Return the text properties at POSITION of BUFFER, only to be read.
`text-properties-at' hands out the buffer's own list.  After that the regexp
code no longer trusts what it remembers about syntax properties and walks the
whole buffer again for each search."
  (if (and (fboundp 'emacs-buffer-builtins--native-text-properties-at)
           (fboundp 'emacs-buffer-builtins--text-properties-at-private))
      (emacs-buffer-builtins--text-properties-at-private position buffer)
    (text-properties-at position buffer)))

(defun emacs-redisplay--overlay-invisibility-boundaries (overlays)
  "Return sorted unique bounds of invisible OVERLAYS."
  (let (positions)
    (dolist (overlay overlays)
      (when (emacs-redisplay--ovly-prop overlay 'invisible)
        (let ((bounds (emacs-redisplay--ovly-bounds overlay)))
          (when bounds
            (push (car bounds) positions)
            (push (cdr bounds) positions)))))
    (vconcat (sort (delete-dups positions) #'<))))

(defun emacs-redisplay--invisibility-boundary
    (position buffer backward limit &optional overlay-boundaries)
  "Return the nearest invisible-property or overlay boundary from POSITION.
BACKWARD means search toward LIMIT; otherwise search forward.  OVERLAY-BOUNDARIES,
when supplied, contains only the bounds of invisible overlays."
  (when (emacs-redisplay--standard-buffer-p buffer)
    (with-current-buffer buffer
      (let* ((overlay-change
              (if overlay-boundaries
                  (let ((low 0) (high (length overlay-boundaries)))
                    ;; Find the first boundary after POSITION (or the first
                    ;; boundary at/after it when walking backward) in O(log n).
                    (while (< low high)
                      (let ((middle (/ (+ low high) 2)))
                        (if (if backward
                                (< (aref overlay-boundaries middle) position)
                              (<= (aref overlay-boundaries middle) position))
                            (setq low (1+ middle))
                          (setq high middle))))
                    (let ((index (if backward (1- low) low)))
                      (if (and (>= index 0) (< index (length overlay-boundaries)))
                          (aref overlay-boundaries index)
                        limit)))
                (cond
                 ((and backward (fboundp 'previous-overlay-change))
                  (previous-overlay-change position))
                 ((and (not backward) (fboundp 'next-overlay-change))
                  (next-overlay-change position)))))
             ;; Folds are mostly overlays.  Their edge is found at once, while
             ;; the property search walks every run up to its limit: let it
             ;; stop at that edge, not at the end of the buffer.
             (near (if backward (max limit (or overlay-change limit))
                     (min limit (or overlay-change limit))))
             (property-change
              ;; Search only the relevant text property.  The char-property
              ;; fallback walks every face and wrap-prefix boundary while
              ;; crossing a folded Org body, which can be thousands of steps.
              (cond
               ((and backward (fboundp 'previous-single-property-change))
                (previous-single-property-change position 'invisible buffer near))
               ((and (not backward) (fboundp 'next-single-property-change))
                (next-single-property-change position 'invisible buffer near))
               ((and backward (fboundp 'previous-single-char-property-change))
                (previous-single-char-property-change position 'invisible buffer near))
               ((and (not backward) (fboundp 'next-single-char-property-change))
                (next-single-char-property-change position 'invisible buffer near))
               ((and backward (fboundp 'previous-char-property-change))
                (previous-char-property-change position near))
               ((and (not backward) (fboundp 'next-char-property-change))
                (next-char-property-change position near)))))
        (if backward
            (max near (or property-change near))
          (min near (or property-change near)))))))

(defun emacs-redisplay--move-by-visible-lines (buffer position count)
  "Move POSITION by COUNT visible newline boundaries in standard BUFFER.
Invisible runs are crossed by property or overlay boundaries."
  (when (and (emacs-redisplay--standard-buffer-p buffer)
             (integerp position) (integerp count) (/= count 0))
    (with-current-buffer buffer
      (save-excursion
        (let* ((minimum (point-min))
               (maximum (point-max))
               (backward (< count 0))
               (remaining (abs count))
               (position (max minimum (min position maximum)))
               ;; The nearest boundary stays valid until POSITION reaches it:
               ;; no invisible property or overlay changes in between.  Reuse
               ;; it so each visible line does not rescan to the buffer edge.
               (cached-boundary nil)
               ;; Non-nil when a backward search stopped at its limit inside a
               ;; visible line: a newline just before POSITION still counts.
               (inside-line nil))
          (while (and (> remaining 0)
                      (if backward (> position minimum) (< position maximum)))
            (let* ((char-position (if backward (1- position) position))
                   (hidden (and (>= char-position minimum)
                                (< char-position maximum)
                                (emacs-redisplay--invisible-at-p
                                 char-position buffer (overlays-at char-position))))
                   (boundary
                    (if (and cached-boundary
                             (if backward (< cached-boundary position)
                               (> cached-boundary position)))
                        cached-boundary
                      (setq cached-boundary
                            (emacs-redisplay--invisibility-boundary
                             position buffer backward
                             ;; The search walks every property run up to its
                             ;; limit.  Visible text needs it only as far as
                             ;; the next newline; hidden text is crossed whole.
                             (cond
                              (hidden (if backward minimum maximum))
                              (backward (max minimum (- position 2000)))
                              (t (min maximum (+ position 2000)))))))))
              (cond
               (hidden
                (setq inside-line nil
                      position
                      (if backward
                          (if (< boundary position) boundary (max minimum (1- position)))
                        (if (> boundary position) boundary (min maximum (1+ position))))))
               (t
                (let ((newline
                       (save-excursion
                         (goto-char (if (and backward (not inside-line))
                                        (1- position)
                                      position))
                         (if backward
                             (search-backward "\n" boundary t)
                           (search-forward "\n" boundary t)))))
                  (if newline
                      (progn
                        (setq remaining (1- remaining) inside-line nil)
                        (setq position (if backward (1+ newline) newline))
                        ;; Nothing is hidden before BOUNDARY, so count the
                        ;; lines up to there without testing each again.
                        (if backward
                            (while (and (> remaining 0) (> position boundary)
                                        (progn (goto-char (1- position))
                                               (search-backward "\n" boundary t)))
                              (setq remaining (1- remaining) position (1+ (point))))
                          (goto-char position)
                          (while (and (> remaining 0) (< position boundary)
                                      (search-forward "\n" boundary t))
                            (setq remaining (1- remaining) position (point)))))
                    (setq inside-line t
                          position
                          (if backward
                              (if (< boundary position) boundary (max minimum (1- position)))
                            (if (> boundary position) boundary (min maximum (1+ position)))))))))))
          position)))))

;;; Hash helper for diff propagation

(defvar emacs-redisplay--nil-padding-cache nil
  "Process-local affine transforms for repeated empty glyph cells.")

(defun emacs-redisplay--nil-padding (count)
  "Return the multiplier/addend for COUNT nil cells in the row hash."
  (let* ((seed (sxhash-equal nil))
         (entry (assoc (cons count seed) emacs-redisplay--nil-padding-cache)))
    (or (cdr entry)
        (let ((power 31) (addend (logand seed #x3FFFFFFF))
              (multiplier 1) (offset 0) (remaining count))
          ;; Compose h -> 31*h + seed using binary exponentiation.
          (while (> remaining 0)
            (when (= (logand remaining 1) 1)
              (setq multiplier (logand (* multiplier power) #x3FFFFFFF)
                    offset (logand (+ (* offset power) addend) #x3FFFFFFF)))
            (setq addend (logand (* addend (1+ power)) #x3FFFFFFF)
                  power (logand (* power power) #x3FFFFFFF)
                  remaining (ash remaining -1)))
          (let ((transform (cons multiplier offset)))
            (push (cons (cons count seed) transform) emacs-redisplay--nil-padding-cache)
            (when (> (length emacs-redisplay--nil-padding-cache) 128)
              (setcdr (nthcdr 127 emacs-redisplay--nil-padding-cache) nil))
            transform)))))

(defun emacs-redisplay--row-hash (row-vec &optional used)
  "Return the same stable char/face hash, skipping known-empty trailing cells.
USED is supplied only by the row filler after it has cleared the padding;
other callers continue to hash every cell. Position changes stay excluded."
  (let* ((h 0) (i 0) (len (length row-vec)) (limit (or used len))
         (style-valid nil) (last-face nil) (last-advance nil) (last-family nil)
         (style-hash 0))
    (while (< i limit)
      (let* ((g (aref row-vec i))
             (c (if g (emacs-redisplay--glyph-slot g char) 0))
             (face (if g (or (emacs-redisplay--glyph-slot g realized-face)
                             (emacs-redisplay--glyph-slot g face))
                     nil))
             (advance (and g (emacs-redisplay--glyph-slot g pixel-advance)))
             (family (and advance (emacs-redisplay--glyph-slot g pixel-family))))
        ;; Neighbouring glyphs nearly always share one face object, advance
        ;; and family; reuse the previous style hash when all are `eq'.
        (unless (and style-valid (eq face last-face) (eql advance last-advance)
                     (eq family last-family))
          (setq style-valid t last-face face last-advance advance
                last-family family
                style-hash (logand #x3FFFFFFF
                                   (sxhash-equal (if advance (list face advance family)
                                                   face)))))
        (setq h (logand #x3FFFFFFF (+ (* h 31) (logxor c style-hash))))
        ;; Images of one size differ only in their specification.
        (let ((display (and advance
                            (emacs-redisplay--glyph-slot g display-spec))))
          (when (eq (car-safe display) 'image)
            (setq h (logand #x3FFFFFFF (+ h (sxhash-eq display)))))))
      (setq i (1+ i)))
    (if (= limit len) h
      (let ((transform (emacs-redisplay--nil-padding (- len limit))))
        (logand #x3FFFFFFF (+ (* h (car transform)) (cdr transform)))))))

(defun emacs-redisplay--row-hash-range (row-vec start end)
  "Hash ROW-VEC cells in [START, END), using `emacs-redisplay--row-hash' rules."
  (let ((h 0) (i (max 0 start)) (limit (min (length row-vec) end))
        (style-valid nil) (last-face nil) (last-advance nil) (last-family nil)
        (style-hash 0))
    (while (< i limit)
      (let* ((g (aref row-vec i))
             (c (if g (emacs-redisplay--glyph-slot g char) 0))
             (face (if g (or (emacs-redisplay--glyph-slot g realized-face)
                             (emacs-redisplay--glyph-slot g face))
                     nil))
             (advance (and g (emacs-redisplay--glyph-slot g pixel-advance)))
             (family (and advance (emacs-redisplay--glyph-slot g pixel-family))))
        ;; Neighbouring glyphs nearly always share one face object, advance
        ;; and family; reuse the previous style hash when all are `eq'.
        (unless (and style-valid (eq face last-face) (eql advance last-advance)
                     (eq family last-family))
          (setq style-valid t last-face face last-advance advance
                last-family family
                style-hash (logand #x3FFFFFFF
                                   (sxhash-equal (if advance (list face advance family)
                                                   face)))))
        (setq h (logand #x3FFFFFFF (+ (* h 31) (logxor c style-hash)))))
      (setq i (1+ i)))
    h))

(defvar emacs-redisplay--row-hash-power-cache (make-hash-table :test #'eql)
  "Cached powers of 31 modulo the row-hash width.")

(defun emacs-redisplay--row-hash-suffix (row-vec start used)
  "Return the contribution of ROW-VEC's cells from START to the row hash.
Cells from USED on are empty."
  (let ((padding (emacs-redisplay--nil-padding (- (length row-vec) used))))
    (logand #x3FFFFFFF
            (+ (* (emacs-redisplay--row-hash-range row-vec start used)
                  (car padding))
               (cdr padding)))))

(defun emacs-redisplay--row-hash-power-31 (count)
  "Return 31 raised to COUNT modulo 2^32."
  (or (gethash count emacs-redisplay--row-hash-power-cache)
      (let ((power (logand #x3FFFFFFF (expt 31 count))))
        (puthash count power emacs-redisplay--row-hash-power-cache)
        power)))

(defun emacs-redisplay--line-number-row-hash (row &optional prefix-hash)
  "Return ROW's normal hash using its cached body hash after gutter changes.
PREFIX-HASH, when supplied, is the already computed hash of the gutter."
  (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
         (length (length glyphs))
         (used (min length (emacs-redisplay-glyph-row-used row)))
         (state (emacs-redisplay--line-number-row-state row))
         (columns (min used (if state (aref state 0) 0)))
         (body-length (- used columns))
         (prefix (if (integerp prefix-hash) prefix-hash
                   (emacs-redisplay--row-hash-range glyphs 0 columns)))
         (body (if state (aref state 1) 0))
         (hash (logand #x3FFFFFFF
                       (+ (* prefix (emacs-redisplay--row-hash-power-31 body-length))
                          body))))
    (if (= used length) hash
      (let ((padding (emacs-redisplay--nil-padding (- length used))))
        (logand #x3FFFFFFF
                (+ (* hash (car padding)) (cdr padding)))))))

(defun emacs-redisplay--record-line-number-row-state
    (row columns &optional line position disabled)
  "Store ROW's gutter width, body hash, number metadata, and DISABLED state."
  (let ((width (max 0 (or columns 0))))
    (if (> width 0)
        (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
               (used (emacs-redisplay-glyph-row-used row))
               (table (or emacs-redisplay--line-number-row-states
                          (setq emacs-redisplay--line-number-row-states
                                (make-hash-table :test #'eq :weakness 'key))))
               (position-offset
                (and (integerp position)
                     (integerp (emacs-redisplay-glyph-row-start-pos row))
                     (- position (emacs-redisplay-glyph-row-start-pos row)))))
          (puthash row
                   (vector width (emacs-redisplay--row-hash-range glyphs width used)
                           nil line position-offset disabled nil)
                   table)
          (emacs-redisplay-glyph-row-number-label-state row))
      (when emacs-redisplay--line-number-row-states
        (remhash row emacs-redisplay--line-number-row-states)))
    row))

(defun emacs-redisplay--restore-line-number-row-state (row state)
  "Restore optional line-number STATE on ROW."
  (if state
      (let ((table (or emacs-redisplay--line-number-row-states
                       (setq emacs-redisplay--line-number-row-states
                             (make-hash-table :test #'eq :weakness 'key)))))
        (puthash row state table))
    (when emacs-redisplay--line-number-row-states
      (remhash row emacs-redisplay--line-number-row-states)))
  row)

(defun emacs-redisplay--clear-line-number-row-state (row)
  "Clear cached gutter metadata from ROW."
  (when emacs-redisplay--line-number-row-states
    (remhash row emacs-redisplay--line-number-row-states))
  row)

(defun emacs-redisplay--row-number-prefix-equal-p (row entry)
  "Whether ROW already has the gutter glyphs in numbered display ENTRY."
  (let* ((columns (or (nth 9 entry) 0))
         (old (emacs-redisplay-glyph-row-glyphs row))
         (new (car entry))
         (i 0) (same (and (integerp columns) (>= columns 0)
                          (= columns (emacs-redisplay-glyph-row-number-columns row))
                          (<= columns (length old)) (<= columns (length new)))))
    (while (and same (< i columns))
      (let ((a (aref old i)) (b (aref new i)))
        (unless (and (equal (and a (emacs-redisplay-glyph-char a))
                            (and b (emacs-redisplay-glyph-char b)))
                     (equal (and a (emacs-redisplay-glyph-face a))
                            (and b (emacs-redisplay-glyph-face b)))
                     (equal (and a (emacs-redisplay-glyph-realized-face a))
                            (and b (emacs-redisplay-glyph-realized-face b))))
          (setq same nil)))
      (setq i (1+ i)))
    same))

;;; Glyph matrix construction

(defun emacs-redisplay--make-empty-row (width)
  "Allocate an empty row of WIDTH spaces (face nil)."
  (let ((vec (make-vector width nil)))
    ;; Nil cells are blank cells, as for the tail of a wide glyph.  Avoid
    ;; allocating thousands of unused glyph objects before the first layout.
    (emacs-redisplay--make-glyph-row
     :glyphs vec :used 0 :hash 0
     :start-pos nil :end-pos nil
     :continuation-p nil)))

(defun emacs-redisplay--make-empty-matrix (window width height)
  "Build a fresh glyph-matrix sized WIDTH x HEIGHT for WINDOW."
  (let ((rows (make-vector height nil)))
    (dotimes (r height)
      (aset rows r (emacs-redisplay--make-empty-row width)))
    (emacs-redisplay--make-glyph-matrix
     :rows rows :width width :height height
     :window window
     :dirty-set (make-bool-vector height t)
     :cursor nil
     :line-cache (make-vector height nil))))

;;; A. driver lifecycle

;;;###autoload
(defun emacs-redisplay-init (&optional args)
  "Initialize a fresh redisplay driver and return its handle.
ARGS is an optional plist:
  :backend BACKEND  — backend handle returned by
                      `emacs-tui-backend-init'.  May be left nil for
                      logical redisplay (= matrix building only)."
  (let* ((counter (cl-incf emacs-redisplay--handle-counter))
         (id (intern (format "rd-%d" counter)))
         (backend (plist-get args :backend))
         (handle (emacs-redisplay--make-handle
                  :id id
                  :alive-p t
                  :backend backend
                  :window-cache nil)))
    (emacs-redisplay--log "init handle=%S backend=%S" id backend)
    handle))

;;;###autoload
(defun emacs-redisplay-shutdown (handle)
  "Tear down HANDLE, dropping every cached glyph matrix.  Returns t."
  (emacs-redisplay--check-handle handle)
  (emacs-redisplay--log "shutdown handle=%S cache=%d"
                        (emacs-redisplay-handle-id handle)
                        (length (emacs-redisplay-handle-window-cache handle)))
  (setf (emacs-redisplay-handle-alive-p handle) nil
        (emacs-redisplay-handle-window-cache handle) nil
        (emacs-redisplay-handle-backend handle) nil)
  t)

(defun emacs-redisplay--check-handle (handle)
  "Signal `emacs-redisplay-bad-handle' unless HANDLE is alive."
  (unless (emacs-redisplay-handlep handle)
    (signal 'emacs-redisplay-bad-handle (list handle)))
  (unless (emacs-redisplay-handle-alive-p handle)
    (signal 'emacs-redisplay-bad-handle
            (list 'shutdown (emacs-redisplay-handle-id handle)))))

;;; Window-cache helpers

(defun emacs-redisplay--cache-key (window)
  "Return the cache key (= window id) for WINDOW."
  (and window (emacs-window-id window)))

(defun emacs-redisplay--get-matrix (handle window)
  "Return the cached glyph-matrix for WINDOW, or nil."
  (cdr (assq (emacs-redisplay--cache-key window)
             (emacs-redisplay-handle-window-cache handle))))

(defun emacs-redisplay--put-matrix (handle window matrix)
  "Store MATRIX as the cache entry for WINDOW under HANDLE."
  (let* ((key (emacs-redisplay--cache-key window))
         (cache (emacs-redisplay-handle-window-cache handle))
         (cell (assq key cache)))
    (if cell
        (setcdr cell matrix)
      (setf (emacs-redisplay-handle-window-cache handle)
            (cons (cons key matrix) cache))))
  matrix)

(defun emacs-redisplay--ensure-matrix (handle window)
  "Return WINDOW's glyph-matrix, allocating + caching it if missing.
Reallocates when window dimensions changed under the cached entry."
  (let* ((margins (emacs-redisplay--window-margin-columns window))
         (width  (+ (emacs-window-window-width window)
                    (if margins (+ (car margins) (cdr margins)) 0)))
         (height (emacs-window-window-height window))
         (cur (emacs-redisplay--get-matrix handle window)))
    (cond
     ((and cur
           (= width  (emacs-redisplay-glyph-matrix-width  cur))
           (= height (emacs-redisplay-glyph-matrix-height cur)))
      cur)
     (t
      (let ((m (emacs-redisplay--make-empty-matrix window width height)))
        (emacs-redisplay--put-matrix handle window m))))))

;;; D. glyph matrix query (public)

(defun emacs-redisplay-glyph-matrix (handle window)
  "Return WINDOW's current glyph-matrix under HANDLE.
Returns nil when no redisplay pass has been run yet."
  (emacs-redisplay--check-handle handle)
  (emacs-redisplay--get-matrix handle window))

(defun emacs-redisplay-glyph-row (matrix row)
  "Return ROW (0-based) of MATRIX, or nil if out of range."
  (when (and matrix
             (integerp row)
             (>= row 0)
             (< row (emacs-redisplay-glyph-matrix-height matrix)))
    (aref (emacs-redisplay-glyph-matrix-rows matrix) row)))

(defun emacs-redisplay-glyph-row-text (row)
  "Return ROW's painted text as a string (used cells only).
Convenience helper for ERT — concatenates the `char' field of every
glyph in [0, used) and returns the result.  Spaces produced by
TAB-expansion or unused trailing cells are NOT included."
  (when row
    (let* ((used (emacs-redisplay-glyph-row-used row))
           (vec (emacs-redisplay-glyph-row-glyphs row))
           (chars nil)
           (nonascii nil))
      (dotimes (i used)
        (let* ((g (aref vec i))
               (char (if g (emacs-redisplay-glyph-char g) ?\s)))
          (push char chars)
          (when (> char #xff) (setq nonascii t))))
      (apply (if nonascii #'string #'unibyte-string) (nreverse chars)))))

(defun emacs-redisplay-bidi-resolved-levels (&optional vpos)
  "Return cached resolved bidi levels for selected-window row VPOS.
When VPOS is nil, use the row containing the matrix cursor.  Levels are
captured by the bidi reorder pass, in screen-edge-to-interior order as
specified by `bidi-resolved-levels'.  No redisplay is forced here."
  (when (and vpos (not (integerp vpos)))
    (signal 'wrong-type-argument (list 'integerp vpos)))
  (let* ((window (and (fboundp 'emacs-window-selected-window)
                      (emacs-window-selected-window)))
         (handle (or (and (boundp 'nelisp-gui-frontend--redisplay)
                          nelisp-gui-frontend--redisplay)
                     (and (boundp 'nemacs-main--redisplay)
                          nemacs-main--redisplay)))
         (matrix (and window handle (emacs-redisplay-handlep handle)
                      (emacs-redisplay-handle-alive-p handle)
                      (emacs-redisplay--get-matrix handle window)))
         (point (if (and window (eq (current-buffer)
                                    (emacs-window-window-buffer window)))
                    (point)
                  (and window (emacs-window-point window))))
         (cursor (and matrix
                      (if point
                          (emacs-redisplay--visual-cursor-for-point matrix point)
                        (emacs-redisplay-glyph-matrix-cursor matrix))))
         (row-index (if vpos vpos (car-safe cursor))))
    (when (and matrix (integerp row-index) (>= row-index 0)
               (< row-index (emacs-redisplay-glyph-matrix-height matrix)))
      (let* ((row (aref (emacs-redisplay-glyph-matrix-rows matrix) row-index))
             (levels (emacs-redisplay-glyph-row-resolved-levels row)))
        ;; Rows without source text (header/mode lines, blank matrix rows,
        ;; or synthetic padding) do not have resolved character levels.
        (and (emacs-redisplay-glyph-row-start-pos row)
             (let ((start (emacs-redisplay-glyph-row-start-pos row))
                   (end (emacs-redisplay-glyph-row-end-pos row)))
               (and end (> end start)))
             levels)))))

(defun emacs-redisplay-text-to-glyphs (handle buffer &optional start end)
  "Convert BUFFER text in [START, END) into a vector of glyphs.
If START / END are nil, the entire buffer (or string, when BUFFER is
literal) is converted.  Each glyph carries its source buffer position
in the `buf-pos' slot.  HANDLE may be nil — only used for logging."
  (when handle
    (emacs-redisplay--check-handle handle))
  (let* ((text (cond
                ((stringp buffer)
                 (cond
                  ((and start end)
                   (substring buffer (max 0 (1- start))
                              (min (length buffer) (1- end))))
                  (t buffer)))
                (t
                 (let ((s (or start 1))
                       (e (or end (1+ (length
                                       (emacs-redisplay--buffer-string
                                        buffer))))))
                   (emacs-redisplay--buffer-substring buffer s e)))))
         (offset (or start 1))
         (n (length text))
         glyphs)
    (dotimes (i n)
      (let* ((pos (+ offset i))
             (face (emacs-redisplay--face-at pos buffer))
             (display (emacs-redisplay--text-property-at pos 'display buffer))
             (resolved (emacs-redisplay--resolve-face face)))
        (unless (emacs-redisplay--invisible-at-p pos buffer)
          (push (emacs-redisplay--mint-glyph
                 :char (aref text i)
                 :face resolved
                 :realized-face (emacs-redisplay-realize-face face)
                 :face-id 0
                 :width 1
                 :composition nil
                 :display-spec (emacs-redisplay--resolve-display display nil)
                 :mouse-face (emacs-redisplay--text-property-at
                              pos 'mouse-face buffer)
                 :buf-pos pos)
                glyphs))))
    (vconcat (nreverse glyphs))))

;;; Line layout (= xdisp.c try_window_id MVP equivalent)

(defun emacs-redisplay--char-width (ch)
  "Return the visual width of CH (1 normally, 2 for CJK, special for TAB).
TAB returns -1 sentinel meaning the caller must expand to next tab stop;
control characters return 1."
  (cond
   ((eq ch ?\t) -1)
   ((eq ch ?\n) 0)
   ;; GNU's CHAR_WIDTH answers printable ASCII without `char-width-table'.
   ((and (integerp ch) (>= ch 32) (< ch 127)) 1)
   ;; Rough CJK coverage — same heuristic as char-width when called on
   ;; a real buffer.  When `char-width' is bound, defer to it.
   ((and (fboundp 'char-width)
         (integerp ch))
    (let ((cached (and emacs-redisplay--rebuild-char-width-cache
                       (gethash ch emacs-redisplay--rebuild-char-width-cache))))
      (or cached
          (let ((width (condition-case _err (char-width ch) (error 1))))
            (when emacs-redisplay--rebuild-char-width-cache
              (puthash ch width emacs-redisplay--rebuild-char-width-cache))
            width))))
   (t 1)))

(defvar emacs-redisplay--combining-mark-cache
  (make-hash-table :test #'eql)
  "Unicode mark classification memoized by character codepoint.")

(defun emacs-redisplay--combining-mark-p (ch)
  "Return non-nil when CH composes with the character before it.
`emacs-redisplay--char-width' is not a usable test for this.  It defers
to `char-width', and on a host with no display configured `char-width'
answers 2 for U+0301 COMBINING ACUTE ACCENT -- whose Unicode general
category is Mn, nonspacing mark.  The category is what actually says a
character carries no column of its own, so ask for it where the
property tables exist and fall back to the width elsewhere."
  (let ((cached (and (integerp ch)
                     (gethash ch emacs-redisplay--combining-mark-cache :missing))))
    (if (not (eq cached :missing))
        cached
      (let* ((category (and (integerp ch)
                            (fboundp 'get-char-code-property)
                            (condition-case _err
                                (get-char-code-property ch 'general-category)
                              (error nil))))
             (result
              (if category
                  ;; Mn nonspacing, Me enclosing.  Mc is a *spacing* combining
                  ;; mark and does take a column, so it is deliberately absent.
                  (memq category '(Mn Me))
                (= (emacs-redisplay--char-width ch) 0))))
        (when (integerp ch)
          (puthash ch result emacs-redisplay--combining-mark-cache))
        result))))

(defun emacs-redisplay--char-bidi-class (ch)
  "Return the simplified bidi class of CH: `L', `R', `AL', or `neutral'.
Only the strong directional classes needed for base-direction detection
(UAX #9 P2/P3) are distinguished; weak / neutral types collapse to
`neutral'.  Hebrew is R, Arabic-family scripts are AL, ASCII / Latin /
CJK letters are L."
  (cond
   ;; strong R: Hebrew + Hebrew presentation forms
   ((or (and (>= ch #x0590) (<= ch #x05FF))
        (and (>= ch #xFB1D) (<= ch #xFB4F)))
    'R)
   ;; strong AL: Arabic / Syriac / Thaana + Arabic presentation forms
   ((or (and (>= ch #x0600) (<= ch #x07BF))
        (and (>= ch #x08A0) (<= ch #x08FF))
        (and (>= ch #xFB50) (<= ch #xFDFF))
        (and (>= ch #xFE70) (<= ch #xFEFF)))
    'AL)
   ;; EN: European numbers (read left-to-right even inside RTL)
   ((and (>= ch ?0) (<= ch ?9)) 'EN)
   ;; AN: Arabic-Indic / Extended Arabic-Indic numbers
   ((or (and (>= ch #x0660) (<= ch #x0669))
        (and (>= ch #x06F0) (<= ch #x06F9)))
    'AN)
   ;; ES: European number separator (+ -)
   ((or (= ch ?+) (= ch ?-)) 'ES)
   ;; ET: European number terminator ($ % # currencies degree)
   ((or (= ch ?$) (= ch ?%) (= ch ?#)
        (= ch #x00B0) (= ch #x00A3) (= ch #x00A5) (= ch #x20AC))
    'ET)
   ;; CS: common number separator (, . : /)
   ((or (= ch ?,) (= ch ?.) (= ch ?:) (= ch ?/)) 'CS)
   ;; strong L: ASCII letters, Latin-1/Extended letters, CJK and beyond
   ((or (and (>= ch ?A) (<= ch ?Z))
        (and (>= ch ?a) (<= ch ?z))
        (and (>= ch #x00C0) (<= ch #x024F))
        (>= ch #x2E80))
    'L)
   (t 'neutral)))

(defun emacs-redisplay--base-direction (string)
  "Return the base paragraph direction of STRING (UAX #9 rules P2/P3).
The direction is set by the first strong (L / R / AL) character: L yields
`left-to-right', R or AL yields `right-to-left'.  With no strong character
the direction defaults to `left-to-right'."
  (let ((i 0) (n (length string)) (dir nil))
    (while (and (< i n) (null dir))
      (let ((cls (emacs-redisplay--char-bidi-class (aref string i))))
        (cond
         ((eq cls 'L) (setq dir 'left-to-right))
         ((or (eq cls 'R) (eq cls 'AL)) (setq dir 'right-to-left))))
      (setq i (1+ i)))
    (or dir 'left-to-right)))

(defun emacs-redisplay--glyphs-base-direction (glyphs)
  "Return `emacs-redisplay--base-direction' of the characters of GLYPHS.
GLYPHS is a glyph vector or list; nil cells contribute no character.  Scan
the glyphs directly instead of building the row text first."
  (let* ((glyphs (if (vectorp glyphs) glyphs (vconcat glyphs)))
         (i 0) (n (length glyphs)) (dir nil))
    (while (and (< i n) (null dir))
      (let ((glyph (aref glyphs i)))
        (when glyph
          (let ((cls (emacs-redisplay--char-bidi-class
                      (emacs-redisplay-glyph-char glyph))))
            (cond
             ((eq cls 'L) (setq dir 'left-to-right))
             ((or (eq cls 'R) (eq cls 'AL)) (setq dir 'right-to-left))))))
      (setq i (1+ i)))
    (or dir 'left-to-right)))

(defun emacs-redisplay--reverse-glyph-vector (vec)
  "Return a new vector with VEC's glyphs in reverse visual order.
This is the UAX #9 level-1 reorder applied to a right-to-left paragraph:
correct for pure-RTL text (each glyph keeps its own `buf-pos', so the visual-
first glyph is the logical-last char).  Mixed L/R run reordering with proper
embedding levels (so an embedded Latin/number run keeps its internal order) is
a follow-up."
  (let* ((n (length vec))
         (out (make-vector n nil)))
    (dotimes (i n)
      (aset out i (aref vec (- n 1 i))))
    out))


(defun emacs-redisplay--char-level (cls base-level)
  "Embedding level for a glyph of bidi CLS given BASE-LEVEL (0 or 1).
Simplified UAX #9 level assignment: a strong char matching the base direction
stays at BASE-LEVEL; an opposite-direction strong char gets BASE-LEVEL+1 (an
embedded run); European numbers (EN) read left-to-right, so in an RTL base they
get BASE-LEVEL+1 (even level); neutrals take the base level."
  (let ((base-rtl (= (logand base-level 1) 1)))
    (cond
     ((eq cls 'L)  (if base-rtl (1+ base-level) base-level))
     ((or (eq cls 'R) (eq cls 'AL)) (if base-rtl base-level (1+ base-level)))
     ((or (eq cls 'EN) (eq cls 'AN)) (if base-rtl (1+ base-level) base-level))
     (t base-level))))

(defun emacs-redisplay--reverse-subrange (vec i j)
  "Reverse VEC[I..J] (inclusive) in place."
  (while (< i j)
    (let ((tmp (aref vec i)))
      (aset vec i (aref vec j))
      (aset vec j tmp))
    (setq i (1+ i) j (1- j))))

(defun emacs-redisplay--bidi-neutral-p (cls)
  "Non-nil when bidi class CLS is a neutral (resolved by rules N1/N2)."
  (eq cls 'neutral))

(defun emacs-redisplay--bidi-dir-of (cls base-level)
  "Resolved direction symbol (`L' or `R') of a strong/number class CLS.
For neutral resolution (rule N1) numbers act as R.  A nil class (a line edge)
yields the base direction."
  (cond
   ((eq cls 'L) 'L)
   ((or (eq cls 'R) (eq cls 'AL) (eq cls 'EN) (eq cls 'AN)) 'R)
   (t (if (= (logand base-level 1) 1) 'R 'L))))

(defun emacs-redisplay--bidi-resolve-weak (classes base-level)
  "Resolve weak bidi types in CLASSES in place (UAX #9 W2-W7, simplified).
W1 (NSM) is handled upstream by glyph composition, so it is omitted.  After
this pass CLASSES holds only L, R, EN, AN, and neutral."
  (let ((n (length classes))
        (sos (if (= (logand base-level 1) 1) 'R 'L)))
    ;; W2: EN -> AN when the last strong type seen is AL.
    (let ((last-strong sos))
      (dotimes (i n)
        (let ((c (aref classes i)))
          (cond
           ((memq c '(L R AL)) (setq last-strong c))
           ((and (eq c 'EN) (eq last-strong 'AL)) (aset classes i 'AN))))))
    ;; W3: AL -> R.
    (dotimes (i n) (when (eq (aref classes i) 'AL) (aset classes i 'R)))
    ;; W4: a single ES or CS between two EN -> EN; a single CS between two AN -> AN.
    (dotimes (i n)
      (when (and (> i 0) (< i (1- n)))
        (let ((c (aref classes i))
              (p (aref classes (1- i)))
              (q (aref classes (1+ i))))
          (cond
           ((and (memq c '(ES CS)) (eq p 'EN) (eq q 'EN)) (aset classes i 'EN))
           ((and (eq c 'CS) (eq p 'AN) (eq q 'AN)) (aset classes i 'AN))))))
    ;; W5: a run of ET adjacent to EN -> EN.
    (let ((i 0))
      (while (< i n)
        (if (eq (aref classes i) 'ET)
            (let ((j i))
              (while (and (< j n) (eq (aref classes j) 'ET)) (setq j (1+ j)))
              (when (or (and (> i 0) (eq (aref classes (1- i)) 'EN))
                        (and (< j n) (eq (aref classes j) 'EN)))
                (let ((k i))
                  (while (< k j) (aset classes k 'EN) (setq k (1+ k)))))
              (setq i j))
          (setq i (1+ i)))))
    ;; W6: any remaining ES / ET / CS -> neutral (ON).
    (dotimes (i n)
      (when (memq (aref classes i) '(ES ET CS)) (aset classes i 'neutral)))
    ;; W7: EN -> L when the last strong type seen is L.
    (let ((last-strong sos))
      (dotimes (i n)
        (let ((c (aref classes i)))
          (cond
           ((memq c '(L R)) (setq last-strong c))
           ((and (eq c 'EN) (eq last-strong 'L)) (aset classes i 'L))))))
    classes))

(defun emacs-redisplay--bidi-open-bracket (ch)
  "Return the matching closing-bracket char for opening bracket CH, else nil."
  (cond ((eq ch ?\() ?\))
        ((eq ch ?\[) ?\])
        ((eq ch ?{) ?})
        (t nil)))

(defun emacs-redisplay--bidi-close-bracket-p (ch)
  "Non-nil when CH is a closing bracket."
  (memq ch '(?\) ?\] ?})))

(defun emacs-redisplay--bidi-bracket-dir (cls)
  "Direction (`L'/`R') of a resolved class CLS for N0 (EN/AN count as R), or nil."
  (cond ((eq cls 'L) 'L)
        ((memq cls '(R EN AN)) 'R)
        (t nil)))

(defun emacs-redisplay--bidi-prev-strong-dir (classes pos base-level)
  "Direction of the first strong class before POS in CLASSES; sos if none."
  (let ((i (1- pos)) (dir nil))
    (while (and (>= i 0) (null dir))
      (setq dir (emacs-redisplay--bidi-bracket-dir (aref classes i)))
      (setq i (1- i)))
    (or dir (if (= (logand base-level 1) 1) 'R 'L))))

(defun emacs-redisplay--bidi-apply-n0 (classes open close base-level)
  "Apply rule N0 to the bracket pair at OPEN/CLOSE positions in CLASSES.
Both brackets take the embedding direction when a matching strong type is
inside; the opposite direction only when the inside has it AND the preceding
context is also that direction; otherwise they are left for N1."
  (let* ((e (if (= (logand base-level 1) 1) 'R 'L))
         (o (if (eq e 'L) 'R 'L))
         (has-e nil) (has-o nil) (k (1+ open)))
    (while (< k close)
      (let ((d (emacs-redisplay--bidi-bracket-dir (aref classes k))))
        (cond ((eq d e) (setq has-e t))
              ((eq d o) (setq has-o t))))
      (setq k (1+ k)))
    (let ((resolved
           (cond
            (has-e e)
            (has-o (if (eq (emacs-redisplay--bidi-prev-strong-dir
                            classes open base-level)
                           o)
                       o e))
            (t nil))))
      (when resolved
        (aset classes open resolved)
        (aset classes close resolved)))))

(defun emacs-redisplay--bidi-resolve-brackets (vec classes base-level)
  "Resolve matched bracket pairs in CLASSES in place (UAX #9 N0, simplified).
Pairs are matched with a stack over (), [], {}; each pair is resolved by
`emacs-redisplay--bidi-apply-n0'.  Operates after the weak pass and before
N1 so unresolved (no-strong-inside) brackets fall through to N1."
  (let ((n (length vec)) (stack nil))
    (dotimes (i n)
      (let* ((g (aref vec i))
             (ch (and g (emacs-redisplay-glyph-char g)))
             (closer (and ch (emacs-redisplay--bidi-open-bracket ch))))
        (cond
         (closer (push (cons i closer) stack))
         ((and ch (emacs-redisplay--bidi-close-bracket-p ch)
               stack (eq (cdar stack) ch))
          (let ((open (caar stack)))
            (setq stack (cdr stack))
            (emacs-redisplay--bidi-apply-n0 classes open i base-level))))))
    classes))

(defun emacs-redisplay--bidi-levels (vec base-level)
  "Return a vector of embedding levels for VEC's glyphs (simplified UAX #9).
Resolve neutral runs by rule N1 -- a run of neutrals between two strong
contexts of the same direction takes that direction, else the base direction
(N2) -- then assign levels with `emacs-redisplay--char-level'.  This keeps a
space or punctuation inside an embedded opposite-direction run attached to that
run instead of splitting it."
  (let* ((n (length vec))
         (classes (make-vector n 'neutral))
         (levels (make-vector n base-level)))
    (dotimes (i n)
      (let ((g (aref vec i)))
        (aset classes i (if g (emacs-redisplay--char-bidi-class
                               (emacs-redisplay-glyph-char g))
                          'neutral))))
    ;; W2-W7 (weak), then N0 (bracket pairs), then N1/N2 (neutrals): UAX #9 order
    (emacs-redisplay--bidi-resolve-weak classes base-level)
    (emacs-redisplay--bidi-resolve-brackets vec classes base-level)
    (let ((i 0))
      (while (< i n)
        (if (emacs-redisplay--bidi-neutral-p (aref classes i))
            (let ((j i))
              (while (and (< j n)
                          (emacs-redisplay--bidi-neutral-p (aref classes j)))
                (setq j (1+ j)))
              (let* ((before (emacs-redisplay--bidi-dir-of
                              (and (> i 0) (aref classes (1- i))) base-level))
                     (after (emacs-redisplay--bidi-dir-of
                             (and (< j n) (aref classes j)) base-level))
                     (resolved (if (eq before after)
                                   before
                                 (if (= (logand base-level 1) 1) 'R 'L)))
                     (k i))
                (while (< k j)
                  (aset classes k resolved)
                  (setq k (1+ k))))
              (setq i j))
          (setq i (1+ i)))))
    (dotimes (i n)
      (aset levels i (emacs-redisplay--char-level (aref classes i) base-level)))
    levels))

(defun emacs-redisplay--bidi-mirror-char (ch)
  "Return the mirror image of CH (UAX #9 L4 / Bidi_Mirrored), or nil.
Covers the common mirrored characters: brackets, angle brackets, guillemets."
  (cond
   ((eq ch ?\() ?\)) ((eq ch ?\)) ?\()
   ((eq ch ?\[) ?\]) ((eq ch ?\]) ?\[)
   ((eq ch ?{)  ?})  ((eq ch ?})  ?{)
   ((eq ch ?<)  ?>)  ((eq ch ?>)  ?<)
   ((eq ch #x00AB) #x00BB) ((eq ch #x00BB) #x00AB)
   (t nil)))

(defun emacs-redisplay--ascii-glyph-vector-p (vec)
  "Whether VEC contains only printable ASCII glyphs and empty wide tails."
  (let ((i 0) (plain t))
    (while (and plain (< i (length vec)))
      (let ((g (aref vec i)))
        (when g
          (let ((ch (emacs-redisplay-glyph-char g)))
            (setq plain (and (>= ch 32) (< ch 127))))))
      (setq i (1+ i)))
    plain))

(defun emacs-redisplay--bidi-reorder-glyphs-with-levels (vec base-level)
  "Reorder VEC into visual order for BASE-LEVEL (UAX #9 L2, simplified).
Assign each glyph an embedding level (`emacs-redisplay--char-level'), then for
L from the maximum level down to 1, reverse every maximal contiguous run of
glyphs whose level is >= L.  This flips the overall flow for an RTL paragraph
while leaving embedded opposite-direction runs (a Latin word or a number inside
Hebrew) in their own internal order.  Returns a new vector; LTR-only text
(max level 0) is returned in logical order."
  (if (and (= base-level 0) (emacs-redisplay--ascii-glyph-vector-p vec))
      ;; Without a right-to-left strong character, W7 and N1/N2 resolve
      ;; printable ASCII (including European numbers) to level zero.
      (cons (copy-sequence vec) (make-vector (length vec) 0))
    (let* ((n (length vec))
           (levels (emacs-redisplay--bidi-levels vec base-level))
           (out (make-vector n nil))
           (maxlevel base-level))
      (dotimes (i n)
        (when (> (aref levels i) maxlevel)
          (setq maxlevel (aref levels i)))
        (aset out i (aref vec i)))
      (unless (= n 0)
        (let ((lev maxlevel))
          (while (>= lev 1)
            (let ((i 0))
              (while (< i n)
                (if (>= (aref levels i) lev)
                    (let ((j i))
                      (while (and (< j n) (>= (aref levels j) lev))
                        (setq j (1+ j)))
                      (emacs-redisplay--reverse-subrange out i (1- j))
                      (emacs-redisplay--reverse-subrange levels i (1- j))
                      (setq i j))
                  (setq i (1+ i)))))
            (setq lev (1- lev))))
        ;; L4: mirror Bidi_Mirrored glyphs at odd (RTL) levels for display.
        ;; `levels' was reversed in lock-step with `out', so levels[i] is the
        ;; embedding level of out[i].
        (dotimes (i n)
          (when (= (logand (aref levels i) 1) 1)
            (let* ((g (aref out i))
                   (m (and g (emacs-redisplay--bidi-mirror-char
                              (emacs-redisplay-glyph-char g)))))
              (when m (setf (emacs-redisplay-glyph-char g) m))))))
      (cons out levels))))

(defun emacs-redisplay--bidi-reorder-glyphs (vec base-level)
  "Reorder VEC visually for BASE-LEVEL, preserving the old vector API."
  (car (emacs-redisplay--bidi-reorder-glyphs-with-levels vec base-level)))

(defun emacs-redisplay--bidi-levels-for-glyphs (glyphs levels)
  "Return LEVELS for real GLYPHS, omitting empty cells and synthetic marks."
  (let ((i 0) (out nil))
    (while (< i (length glyphs))
      (let ((glyph (aref glyphs i)))
        (when (and glyph (not (emacs-redisplay-glyph-synthetic glyph)))
          (push (aref levels i) out)))
      (setq i (1+ i)))
    (vconcat (nreverse out))))

(defun emacs-redisplay--right-align-glyphs (vec width)
  "Return a WIDTH-length vector with VEC's glyphs flush against the right.
Cells left of the content are nil (rendered blank).  Used to right-align an
RTL paragraph row against the window's right edge.  When VEC already fills (or
exceeds) WIDTH it is returned unchanged."
  (let ((n (length vec)))
    (if (>= n width)
        vec
      (let ((out (make-vector width nil))
            (pad (- width n)))
        (dotimes (i n)
          (aset out (+ pad i) (aref vec i)))
        out))))
(defun emacs-redisplay--buffer-name (buffer)
  "Return BUFFER's display name for the MVP mode-line."
  (cond
   ((emacs-redisplay--standard-buffer-p buffer) (buffer-name buffer))
   ((and buffer (nelisp-ec-buffer-p buffer))
    (nelisp-ec-buffer-name buffer))
   ((stringp buffer) "*string*")
   (t "")))
(defun emacs-redisplay--mode-line-modified-indicator (buffer)
  "Return \"*\" when BUFFER is modified, else \"-\" (mode-line `%*' / `%+')."
  (if (if (emacs-redisplay--standard-buffer-p buffer)
          (buffer-modified-p buffer)
        (and buffer (nelisp-ec-buffer-p buffer)
             (fboundp 'nelisp-ec-buffer-modified-p)
             (nelisp-ec-buffer-modified-p buffer)))
      "*" "-"))


(defsubst emacs-redisplay--window-line-format (window variable)
  "Return WINDOW's parameter VARIABLE, a line format that overrides its buffer's.
VARIABLE is `mode-line-format' or `header-line-format'.  nil means the
buffer's format applies; `none' means the window shows no such line."
  (and window (emacs-window-p window)
       (cdr (assq variable (emacs-window-parameters window)))))

(defun emacs-redisplay--mode-line-format (buffer &optional window)
  "Return BUFFER's mode-line format or the Phase 3 MVP fallback.
WINDOW's `mode-line-format' parameter overrides it, and `none' gives nil."
  (let ((own (emacs-redisplay--window-line-format window 'mode-line-format)))
    (cond
     ((eq own 'none) nil)
     (own own)
     ((eq (current-buffer) buffer) mode-line-format)
     ((emacs-redisplay--standard-buffer-p buffer)
      (buffer-local-value 'mode-line-format buffer))
     ((and buffer (nelisp-ec-buffer-p buffer))
      (emacs-redisplay--ml-local
       'mode-line-format buffer emacs-redisplay-default-mode-line-format))
     (t emacs-redisplay-default-mode-line-format))))

(defun emacs-redisplay--header-line-format (buffer &optional window)
  "Return BUFFER's `header-line-format', or the default (nil = no header line).
WINDOW's `header-line-format' parameter overrides it, and `none' gives nil.
Doc 06 E6 — header lines reuse the mode-line %-spec machinery."
  (let ((own (emacs-redisplay--window-line-format window 'header-line-format)))
    (cond
     ((eq own 'none) nil)
     (own own)
     ((eq (current-buffer) buffer) header-line-format)
     ((emacs-redisplay--standard-buffer-p buffer)
      (buffer-local-value 'header-line-format buffer))
     ((and buffer (nelisp-ec-buffer-p buffer))
      (emacs-redisplay--ml-local
       'header-line-format buffer emacs-redisplay-default-header-line-format))
     (t emacs-redisplay-default-header-line-format))))

(defun emacs-redisplay--header-line-format-to-string (format buffer)
  "Render header-line FORMAT for BUFFER (same %-spec vocabulary as the mode
line, Doc 06 E6)."
  (emacs-redisplay--mode-line-format-to-string format buffer))

(defun emacs-redisplay--header-line-enabled-p (buffer &optional window)
  "Non-nil when BUFFER has a non-nil `header-line-format' (Doc 06 E6).
WINDOW's `header-line-format' parameter overrides it."
  (let ((fmt (emacs-redisplay--header-line-format buffer window)))
    (and fmt (not (equal fmt "")))))

(defun emacs-redisplay--cursor-type (buffer)
  "Return BUFFER's `cursor-type', or the default shape (Doc 06 E6)."
  (cond
   ((emacs-redisplay--standard-buffer-p buffer)
    (buffer-local-value 'cursor-type buffer))
   ;; Only an explicit buffer-local value overrides the fallback shape.
   ;; `emacs-redisplay--ml-local' falls back to the global default cell,
   ;; which is t (frame default) on a host Emacs.
   ((and buffer (nelisp-ec-buffer-p buffer))
    (if (and (fboundp 'emacs-buffer-local-variable-p)
             (emacs-buffer-local-variable-p 'cursor-type buffer))
        (emacs-buffer-buffer-local-value 'cursor-type buffer)
      emacs-redisplay-default-cursor-type))
   (t emacs-redisplay-default-cursor-type)))

(defun emacs-redisplay--ml-text-before-point (buffer)
  "Return BUFFER's text from point-min up to point, or nil."
  (if (emacs-redisplay--standard-buffer-p buffer)
      (with-current-buffer buffer
        (buffer-substring-no-properties
         (point-min)
         (if (integerp emacs-redisplay--ml-point-override)
             emacs-redisplay--ml-point-override
           (if emacs-redisplay--mode-line-window
               (emacs-window-point emacs-redisplay--mode-line-window)
             (point)))))
    (let ((nelisp-ec--current-buffer buffer))
      (let ((position
             (cond
              ((integerp emacs-redisplay--ml-point-override)
               emacs-redisplay--ml-point-override)
              ((and emacs-redisplay--mode-line-window
                    (fboundp 'emacs-window-window-point))
               (emacs-window-window-point
                emacs-redisplay--mode-line-window))
              ((fboundp 'nelisp-ec-point) (nelisp-ec-point)))))
       (and (integerp position) (fboundp 'nelisp-ec-buffer-substring)
           (ignore-errors
             (nelisp-ec-buffer-substring (if (fboundp 'nelisp-ec-point-min)
                                             (nelisp-ec-point-min) 1)
                                         position)))))))

(defvar-local emacs-redisplay--edit-region nil
  "Tick-keyed summary of the most recent contiguous text/property edit.
The vector stores old start/end, current start/end, total length delta,
first/last modification ticks, first/last character ticks, raw changed
bounds, an invalid flag, and newline/visibility edge risks.  It is populated
by the existing newline change hooks so incremental redisplay adds no new
buffer hook.")
(defvar-local emacs-redisplay--ml-newline-total nil
  "Known newline count for a standard buffer whose edits were observed.")
(defvar-local emacs-redisplay--ml-newline-tick nil
  "Modification tick matching `emacs-redisplay--ml-newline-total'.")
(defvar-local emacs-redisplay--ml-newline-changes nil
  "Before-change newline counts awaiting their after-change callbacks.")
(defvar-local emacs-redisplay--ml-newline-tracking-installed nil
  "Non-nil when this buffer has local newline-index change hooks.")
(defvar emacs-redisplay--ml-point-override nil
  "Optional point used while formatting only a cursor-dependent line span.")
(defvar emacs-redisplay--ml-defer-cold-count nil
  "When non-nil, defer a cold `%l' count until after the first GUI paint.")
(defvar emacs-redisplay--ml-count-is-gutter nil
  "Non-nil while a line number is being computed for a display gutter.")
(defvar emacs-redisplay--ml-deferred-line-queries nil
  "Pending exact `%l' queries as (BUFFER WINDOW POSITION) entries.")
(defvar-local emacs-redisplay--ml-line-cache-entries nil
  "Window-specific `%l' cache entries: [WINDOW POSITION LINE CHAR-TICK MIN].")
(defvar-local emacs-redisplay--ml-line-index nil
  "Sparse vector of (POSITION . LINE) checkpoints for large standard buffers.")
(defvar-local emacs-redisplay--ml-line-index-char-tick nil
  "Character tick matching `emacs-redisplay--ml-line-index'.")
(defvar-local emacs-redisplay--ml-line-index-min nil
  "Point-min matching `emacs-redisplay--ml-line-index'.")

(defconst emacs-redisplay--ml-line-index-stride 16
  "Number of lines between sparse `%l' checkpoints.")

(defun emacs-redisplay--ml-line-cache-entry (window)
  "Return the `%l' line-cache entry for WINDOW in the current buffer."
  (let ((entries emacs-redisplay--ml-line-cache-entries)
        entry)
    (while (and entries (null entry))
      (when (eq window (aref (car entries) 0))
        (setq entry (car entries)))
      (setq entries (cdr entries)))
    entry))

(defun emacs-redisplay--ml-line-cache-put
    (window position line char-tick minimum)
  "Store WINDOW's last (POSITION, LINE) pair in the current buffer."
  (let ((entry (emacs-redisplay--ml-line-cache-entry window)))
    (unless entry
      (setq entry (vector window position line char-tick minimum)
            emacs-redisplay--ml-line-cache-entries
            (cons entry emacs-redisplay--ml-line-cache-entries)))
    (aset entry 1 position)
    (aset entry 2 line)
    (aset entry 3 char-tick)
    (aset entry 4 minimum)
    ;; A buffer may be shown in many short-lived windows. Keep the per-window
    ;; anchors bounded; the newest windows are first.
    (when (> (length emacs-redisplay--ml-line-cache-entries) 8)
      (setcdr (nthcdr 7 emacs-redisplay--ml-line-cache-entries) nil))
    entry))

(defun emacs-redisplay--ml-count-newlines (start end)
  "Count newline characters in START..END without copying the source text."
  (if (<= (- end start) 1)
      ;; Typing: the range is empty or one character.
      (if (and (< start end) (eq (char-after start) ?\n)) 1 0)
    (save-excursion
      (goto-char start)
      (let ((count 0))
        (while (search-forward "\n" end t)
          (setq count (1+ count)))
        count))))

(defun emacs-redisplay--ml-newlines-between (start end)
  "Count newline characters at positions in the half-open range START..END."
  (cond
   ((= start end) 0)
   ((< start end) (emacs-redisplay--ml-count-newlines start end))
   (t (- (emacs-redisplay--ml-count-newlines end start)))))

(defun emacs-redisplay--ml-build-line-index (minimum maximum char-tick)
  "Build and return a sparse line index for the accessible buffer range.
CHAR-TICK and MINIMUM are retained so edits and narrowing invalidate it."
  (save-excursion
    (goto-char minimum)
    (let ((line 1)
          (stride emacs-redisplay--ml-line-index-stride)
          (checkpoints (list (cons minimum 1))))
      (while (search-forward "\n" maximum t)
        (setq line (1+ line))
        (when (= (% (1- line) stride) 0)
          (push (cons (point) line) checkpoints)))
      (setq emacs-redisplay--ml-line-index (vconcat (nreverse checkpoints))
            emacs-redisplay--ml-line-index-char-tick char-tick
            emacs-redisplay--ml-line-index-min minimum)
      emacs-redisplay--ml-line-index)))

(defun emacs-redisplay--ml-line-from-index (position minimum maximum char-tick)
  "Return POSITION's line using the nearest sparse checkpoint.
Build the index on first use and after character edits or narrowing."
  (let ((index
         (if (and (vectorp emacs-redisplay--ml-line-index)
                  (> (length emacs-redisplay--ml-line-index) 0)
                  (equal emacs-redisplay--ml-line-index-char-tick char-tick)
                  (= emacs-redisplay--ml-line-index-min minimum))
             emacs-redisplay--ml-line-index
           (emacs-redisplay--ml-build-line-index minimum maximum char-tick))))
    (let ((low 0)
          (high (1- (length index)))
          (best 0))
      (while (<= low high)
        (let* ((middle (/ (+ low high) 2))
               (entry (aref index middle)))
          (if (<= (car entry) position)
              (setq best middle low (1+ middle))
            (setq high (1- middle)))))
      (let ((entry (aref index best)))
        (+ (cdr entry)
           (emacs-redisplay--ml-count-newlines (car entry) position))))))

(defun emacs-redisplay--ml-update-line-index-after-change
    (beg end old-length old-newlines new-newlines)
  "Update the sparse line index after an edit, scanning only its local region."
  (let* ((index emacs-redisplay--ml-line-index)
         (minimum (point-min))
         (char-tick (if (fboundp 'buffer-chars-modified-tick)
                        (buffer-chars-modified-tick)
                      (buffer-modified-tick)))
         (old-end (+ beg old-length))
         (position-delta (- (- end beg) old-length))
         (line-delta (- new-newlines old-newlines))
         (index-length (and (vectorp index) (length index)))
         (anchor-index -1)
         (anchor-position minimum)
         (anchor-line 1)
         prefix local suffix)
    (if (not (and (> (or index-length 0) 0)
                  (equal emacs-redisplay--ml-line-index-min minimum)))
        (setq emacs-redisplay--ml-line-index nil
              emacs-redisplay--ml-line-index-char-tick nil
              emacs-redisplay--ml-line-index-min nil)
      (if (and (integerp old-newlines) (= old-newlines 0)
               (integerp new-newlines) (= new-newlines 0))
          ;; Character-only edits cannot add or remove a checkpoint.  Shift
          ;; the affected suffix in the existing vector and checkpoint cells;
          ;; allocating prefix/suffix lists here made every keystroke copy the
          ;; full sparse index of large buffers.
          (let ((i (1- index-length))
                (first-affected (if (= old-length 0) beg old-end)))
            (while (and (>= i 0)
                        (if (= old-length 0)
                            (> (car (aref index i)) first-affected)
                          (>= (car (aref index i)) first-affected)))
              (when (/= position-delta 0)
                (setcar (aref index i)
                        (+ (car (aref index i)) position-delta)))
              (setq i (1- i)))
            (setq emacs-redisplay--ml-line-index-char-tick char-tick
                  emacs-redisplay--ml-line-index-min minimum))
        ;; Newline edits can create or remove a stride checkpoint, so retain
        ;; the local splice path for those infrequent changes.
        (progn
          (let ((i 0))
            (while (and (< i index-length)
                        (<= (car (aref index i)) beg))
              (setq anchor-index i
                    anchor-position (car (aref index i))
                    anchor-line (cdr (aref index i))
                    i (1+ i)))
            (setq i 0)
            (while (<= i anchor-index)
              (push (aref index i) prefix)
              (setq i (1+ i))))
          (let ((line anchor-line))
            (save-excursion
              (goto-char anchor-position)
              (while (search-forward "\n" end t)
                (setq line (1+ line))
                (when (= (% line emacs-redisplay--ml-line-index-stride) 0)
                  (push (cons (point) line) local)))))
          (setq prefix (nreverse prefix)
                local (nreverse local))
          (let ((last-position (if local (caar (last local)) anchor-position))
                (i 0))
            (while (< i index-length)
              (let* ((entry (aref index i))
                     (position (car entry))
                     (keep (if (= old-length 0)
                               (> position beg)
                             (>= position old-end))))
                (when keep
                  (let ((new-position (+ position position-delta)))
                    (when (> new-position last-position)
                      (push (cons new-position (+ (cdr entry) line-delta)) suffix)
                      (setq last-position new-position))))
                (setq i (1+ i)))))
          (setq suffix (nreverse suffix)
                emacs-redisplay--ml-line-index
                (vconcat (append prefix local suffix))
                emacs-redisplay--ml-line-index-char-tick char-tick
                emacs-redisplay--ml-line-index-min minimum))))))

(defvar-local emacs-redisplay--edit-region-pending nil
  "The edit region recorded by the current change, until its finalizer runs.")

(defconst emacs-redisplay--edit-region-quiet-hooks
  '(jit-lock-after-change org-element--cache-after-change
                          syntax-ppss-flush-cache)
  "After-change functions that change no rendered text property.
`jit-lock-after-change' only resets `fontified' on the edited lines; the
others update caches.")

(defun emacs-redisplay--edit-region-quiet-segment-p ()
  "Whether only quiet functions run between the edit recorder and finalizer.
A global hook list in the segment must be quiet as well."
  (catch 'done
    (let ((inside nil))
      (dolist (function after-change-functions)
        (cond
         ((eq function 'emacs-redisplay--ml-newline-after-change)
          (setq inside t))
         ((eq function 'emacs-redisplay--edit-region-after-quiet-hooks)
          (throw 'done inside))
         ((not inside))
         ((memq function emacs-redisplay--edit-region-quiet-hooks))
         ((eq function t)
          (dolist (global (default-value 'after-change-functions))
            (unless (memq global emacs-redisplay--edit-region-quiet-hooks)
              (throw 'done nil))))
         (t (throw 'done nil))))
      nil)))

(defun emacs-redisplay--edit-region-after-quiet-hooks (_beg _end _old-length)
  "Carry quiet after-change property ticks into the recorded edit region.
Runs directly after `jit-lock-after-change'.  The tick is carried only when
no character changed since the recorder and every function in between is
listed in `emacs-redisplay--edit-region-quiet-hooks'."
  (let ((region emacs-redisplay--edit-region)
        (pending emacs-redisplay--edit-region-pending)
        (tick (buffer-modified-tick)))
    (setq emacs-redisplay--edit-region-pending nil)
    (when (and pending (eq pending region)
               (= (length region) 14)
               (not (aref region 11))
               (integerp (aref region 6)) (integerp (aref region 8))
               (< (aref region 6) tick)
               (= (aref region 8)
                  (if (fboundp 'buffer-chars-modified-tick)
                      (buffer-chars-modified-tick)
                    tick))
               (emacs-redisplay--edit-region-quiet-segment-p))
      (aset region 6 tick))))

(defun emacs-redisplay--ml-install-newline-tracking (buffer)
  "Install the newline index hooks when redisplay needs them for BUFFER."
  (when (emacs-redisplay--standard-buffer-p buffer)
    (with-current-buffer buffer
      (unless emacs-redisplay--ml-newline-tracking-installed
        (add-hook 'before-change-functions
                  #'emacs-redisplay--ml-newline-before-change nil t)
        ;; Record before any other after-change function, so a property
        ;; change they make with hooks inhibited moves the tick past the
        ;; region and keeps the conservative redisplay path.
        (add-hook 'after-change-functions
                  #'emacs-redisplay--ml-newline-after-change -90 t)
        ;; JIT's `fontified' reset is the common harmless case; a finalizer
        ;; directly after it carries that tick into the region.
        (when (memq 'jit-lock-after-change after-change-functions)
          (let (hooks)
            (dolist (function after-change-functions)
              (push function hooks)
              (when (eq function 'jit-lock-after-change)
                (push 'emacs-redisplay--edit-region-after-quiet-hooks hooks)))
            (setq-local after-change-functions (nreverse hooks))))
        (setq emacs-redisplay--ml-newline-tracking-installed t)))))

(defun emacs-redisplay--invisible-property-edge-in-range-p (beg end)
  "Whether an `invisible' text-property edge lies in [BEG, END]."
  (when (and (emacs-redisplay--standard-buffer-p (current-buffer))
             (integerp beg) (integerp end) (<= beg end))
    (let* ((minimum (point-min))
           (maximum (point-max))
           (scan-start (max minimum (1- beg)))
           (scan-end (min maximum (1+ end)))
           (boundary (and (< scan-start scan-end)
                          (next-single-property-change
                           scan-start 'invisible nil scan-end))))
      (or (and (= beg minimum) (get-text-property beg 'invisible))
          (and boundary (>= boundary beg) (<= boundary end))))))

(defun emacs-redisplay--ml-newline-before-change (beg end)
  "Record newline, visibility, and `%l' cache inputs before an edit."
  (let* ((tick (buffer-modified-tick))
         (char-tick (if (fboundp 'buffer-chars-modified-tick)
                        (buffer-chars-modified-tick)
                      tick)))
    (unless (and (integerp emacs-redisplay--ml-newline-total)
                 (equal emacs-redisplay--ml-newline-tick tick))
      (setq emacs-redisplay--ml-newline-total nil
            emacs-redisplay--ml-newline-tick nil
            emacs-redisplay--ml-newline-changes nil)
      ;; A newly created buffer starts with a known empty line index.  Edits
      ;; then maintain the count using only the changed range.
      (when (and (= (point-min) 1) (= (point-max) 1))
        (setq emacs-redisplay--ml-newline-total 0
              emacs-redisplay--ml-newline-tick tick)))
    (let* ((line-cache-snapshots
            (let ((entries emacs-redisplay--ml-line-cache-entries)
                  valid)
              (while entries
                (let ((entry (car entries)))
                  (when (and (integerp (aref entry 1))
                             (integerp (aref entry 2))
                             (equal (aref entry 3) char-tick)
                             (= (aref entry 4) (point-min)))
                    (push (list (aref entry 0) (aref entry 1)
                                (aref entry 2) (aref entry 4))
                          valid)))
                (setq entries (cdr entries)))
              (nreverse valid)))
           (newline-cache-valid
            (and (integerp emacs-redisplay--ml-newline-total)
                 (equal emacs-redisplay--ml-newline-tick tick)))
           (line-index-valid
            (and (vectorp emacs-redisplay--ml-line-index)
                 (> (length emacs-redisplay--ml-line-index) 0)
                 (equal emacs-redisplay--ml-line-index-char-tick char-tick)
                 (= emacs-redisplay--ml-line-index-min (point-min))))
           (old-newlines
            (when (or line-cache-snapshots newline-cache-valid line-index-valid)
              (emacs-redisplay--ml-count-newlines beg end)))
           (edit-old-newlines
            (cond ((integerp old-newlines) old-newlines)
                  ((<= (- end beg) 8192)
                   (emacs-redisplay--ml-count-newlines beg end))
                  (t nil)))
           (edit-invisible-edge
            (or (> (- end beg) 8192)
                (emacs-redisplay--invisible-property-edge-in-range-p beg end))))
      (push (list beg (- end beg) old-newlines
                  nil nil nil nil
                  line-index-valid
                  tick
                  char-tick
                  edit-old-newlines edit-invisible-edge line-cache-snapshots)
            emacs-redisplay--ml-newline-changes))))

(defun emacs-redisplay--record-edit-region (change beg end old-length)
  "Record a cheap tick-keyed edit region using CHANGE's before-change data."
  (let* ((old-tick (and change (nth 8 change)))
         (old-char-tick (and change (nth 9 change)))
         (new-tick (buffer-modified-tick))
         (new-char-tick (if (fboundp 'buffer-chars-modified-tick)
                            (buffer-chars-modified-tick) new-tick))
         (old-end (+ beg old-length))
         (delta (- (- end beg) old-length))
         (old-newlines (and change (nth 10 change)))
         (new-newlines
          (and (integerp old-newlines)
               (emacs-redisplay--ml-count-newlines beg end)))
         (newline-risk
          (or (not (integerp old-newlines))
              (> old-newlines 0)
              (not (integerp new-newlines))
              (> new-newlines 0)))
         (invisible-risk
          (or (and change (nth 11 change))
              (emacs-redisplay--invisible-property-edge-in-range-p beg end)))
         (region emacs-redisplay--edit-region))
    (cond
     ((not (and change (integerp old-tick) (integerp old-char-tick)))
      (setq emacs-redisplay--edit-region nil))
     ((and (vectorp region) (= (length region) 14)
           (= (aref region 6) old-tick)
           (= (aref region 8) old-char-tick)
           (not (aref region 11)))
      (let ((prior-start (aref region 2))
            (prior-end (aref region 3))
            (prior-delta (aref region 4)))
        (cond
         ((and (>= beg prior-start) (<= old-end prior-end))
          ;; Font-lock commonly applies properties inside the text edit's
          ;; interval.  The original bounds already cover that work.
          (aset region 2 (min prior-start beg))
          (aset region 3 (max prior-end end))
          (aset region 6 new-tick)
          (aset region 8 new-char-tick)
          (when newline-risk (aset region 12 t))
          (when invisible-risk (aset region 13 t)))
         ((>= beg prior-end)
          ;; A later adjacent edit extends the same dirty range.  Convert it
          ;; back through the length delta accumulated since the old matrix.
          (aset region 1 (max (aref region 1) (- old-end prior-delta)))
          (aset region 3 (max prior-end end))
          (aset region 4 (+ prior-delta delta))
          (aset region 6 new-tick)
          (aset region 8 new-char-tick)
          (aset region 10 (max (aref region 10) end))
          (when newline-risk (aset region 12 t))
          (when invisible-risk (aset region 13 t)))
         (t
          ;; A disjoint edit before or across the tracked interval cannot be
          ;; represented by one shifted range without rescanning its history.
          ;; Keep its bounds for diagnostics and force the conservative path.
          (aset region 11 t)
          (aset region 6 new-tick)
          (aset region 8 new-char-tick)))))
     (t
      (setq emacs-redisplay--edit-region
            (vector beg old-end beg end delta old-tick new-tick
                    old-char-tick new-char-tick beg end nil
                    newline-risk invisible-risk))))))

(defun emacs-redisplay--ml-newline-after-change (beg end old-length)
  "Update newline and `%l' caches from the changed range only."
  (let* ((change (pop emacs-redisplay--ml-newline-changes))
         (old-newlines (and change (nth 2 change)))
         (new-newlines (and (integerp old-newlines)
                            (emacs-redisplay--ml-count-newlines beg end))))
    (emacs-redisplay--record-edit-region change beg end old-length)
    (setq emacs-redisplay--edit-region-pending emacs-redisplay--edit-region)
    (if (and (integerp emacs-redisplay--ml-newline-total)
             change (= beg (car change)) (= old-length (cadr change))
             (integerp old-newlines))
        (setq emacs-redisplay--ml-newline-total
              (+ emacs-redisplay--ml-newline-total
                 (- new-newlines old-newlines))
              emacs-redisplay--ml-newline-tick (buffer-modified-tick))
      (when (integerp emacs-redisplay--ml-newline-total)
        (setq emacs-redisplay--ml-newline-total nil
              emacs-redisplay--ml-newline-tick nil
              emacs-redisplay--ml-newline-changes nil)))
    (when change
      (let ((cache-snapshots (nth 12 change))
            (char-tick (if (fboundp 'buffer-chars-modified-tick)
                           (buffer-chars-modified-tick)
                         (buffer-modified-tick)))
            (minimum (point-min))
            (old-end (+ beg old-length))
            (position-delta (- (- end beg) old-length))
            updated)
        (dolist (snapshot cache-snapshots)
          (let* ((window (nth 0 snapshot))
                 (cached-position (nth 1 snapshot))
                 (cached-line (nth 2 snapshot))
                 (cached-min (nth 3 snapshot))
                 new-position new-line)
            (cond
             ((< cached-position beg)
              (setq new-position cached-position new-line cached-line))
             ((= cached-position beg)
              (when (integerp new-newlines)
                (setq new-position end
                      new-line (+ cached-line new-newlines))))
             ((and (>= cached-position old-end)
                   (integerp new-newlines) (integerp old-newlines))
              (setq new-position (+ cached-position position-delta)
                    new-line (+ cached-line (- new-newlines old-newlines))))
             ;; An edit crossing a cached anchor invalidates that window's
             ;; pair; its next lookup will seed a new one from the line index.
             (t nil))
            (when (and (integerp new-position) (integerp new-line)
                       (= cached-min minimum))
              (push (vector window new-position new-line char-tick minimum)
                    updated))))
        (setq emacs-redisplay--ml-line-cache-entries (nreverse updated))))
    (when (and change (nth 7 change))
      (emacs-redisplay--ml-update-line-index-after-change
       beg end old-length old-newlines new-newlines))))

(defun emacs-redisplay--ml-line (buffer)
  "Line number at point in BUFFER (Doc 06 E2, %l)."
  (when (and (bound-and-true-p nemacs-main--startup-trace-on)
             (boundp 'nelisp-gui-frontend--startup-paint-complete)
             (not (symbol-value 'nelisp-gui-frontend--startup-paint-complete))
             (fboundp 'nemacs-main--startup-trace))
    (nemacs-main--startup-trace 'LS))
  (if (emacs-redisplay--standard-buffer-p buffer)
      (progn
        (emacs-redisplay--ml-install-newline-tracking buffer)
        (with-current-buffer buffer
          (let* ((window emacs-redisplay--mode-line-window)
                 (cache (emacs-redisplay--ml-line-cache-entry window))
                 ;; A window's point lies in the accessible region, as in
                 ;; GNU; the window record may still hold one from before
                 ;; the buffer was narrowed.
                 (position (max (point-min)
                                (min (point-max)
                                     (if (integerp emacs-redisplay--ml-point-override)
                                         emacs-redisplay--ml-point-override
                                       (if emacs-redisplay--mode-line-window
                                           (emacs-window-point emacs-redisplay--mode-line-window)
                                         (point))))))
                 (tick (buffer-modified-tick))
                 (char-tick (if (fboundp 'buffer-chars-modified-tick)
                                (buffer-chars-modified-tick) tick))
                 (minimum (point-min))
                 (cache-valid
                  (and cache
                       (integerp (aref cache 1))
                       (integerp (aref cache 2))
                       (equal (aref cache 3) char-tick)
                       (= (aref cache 4) minimum)
                       ;; Counting from a cached position past a narrowed end
                       ;; misses the newlines that narrowing hides.
                       (<= (aref cache 1) (point-max))))
                 (newline-total-valid
                  (and (= minimum 1)
                       ;; The total counts the whole buffer.
                       (= (point-max) (1+ (buffer-size)))
                       (integerp emacs-redisplay--ml-newline-total)
                       (equal emacs-redisplay--ml-newline-tick tick)))
                 (defer-cold
                  (and emacs-redisplay--ml-defer-cold-count
                       (/= position minimum)
                       (not (and cache-valid
                                 (or (= position (aref cache 1))
                                     (<= (abs (- position (aref cache 1))) 256))))))
                 (line
                  (cond
                   (defer-cold (if cache-valid (aref cache 2) 1))
                   (cache-valid
                    (cond
                     ((= position (aref cache 1))
                      (aref cache 2))
                     ((<= (abs (- position (aref cache 1))) 256)
                      (+ (aref cache 2)
                         (emacs-redisplay--ml-newlines-between
                          (aref cache 1) position)))
                     (newline-total-valid
                      (if (<= (- position minimum) (- (point-max) position))
                          (1+ (emacs-redisplay--ml-count-newlines minimum position))
                        (1+ (- emacs-redisplay--ml-newline-total
                               (emacs-redisplay--ml-count-newlines
                                position (point-max))))))
                     ((> (- (point-max) minimum) 8192)
                      (emacs-redisplay--ml-line-from-index
                       position minimum (point-max) char-tick))
                     (t
                      (+ (aref cache 2)
                         (emacs-redisplay--ml-newlines-between
                          (aref cache 1) position)))))
                   (newline-total-valid
                    (if (<= (- position minimum) (- (point-max) position))
                        (1+ (emacs-redisplay--ml-count-newlines minimum position))
                      (1+ (- emacs-redisplay--ml-newline-total
                             (emacs-redisplay--ml-count-newlines
                              position (point-max))))))
                   ((> (- (point-max) minimum) 8192)
                    (emacs-redisplay--ml-line-from-index
                     position minimum (point-max) char-tick))
                   (t (line-number-at-pos position)))))
            (if defer-cold
                (let ((query (list buffer window position)))
                  (unless (member query emacs-redisplay--ml-deferred-line-queries)
                    (push query emacs-redisplay--ml-deferred-line-queries)))
              (emacs-redisplay--ml-line-cache-put
               window position line char-tick minimum)
              (when (and (bound-and-true-p nemacs-main--startup-trace-on)
                         (not emacs-redisplay--ml-count-is-gutter)
                         (fboundp 'nemacs-main--startup-trace))
                (nemacs-main--startup-trace 'L)))
            ;; Seed the total for pre-existing buffers when the first query
            ;; reaches point-max.  Later point moves use the nearby-position
            ;; cache instead of rescanning half of the buffer.
            (when (and (not defer-cold)
                       (= minimum 1) (= position (point-max))
                       (not (and (integerp emacs-redisplay--ml-newline-total)
                                 (equal emacs-redisplay--ml-newline-tick tick))))
              (setq emacs-redisplay--ml-newline-total (1- line)
                    emacs-redisplay--ml-newline-tick tick))
            line)))
    (let ((s (emacs-redisplay--ml-text-before-point buffer)) (n 1) (i 0))
      (when s
        (while (< i (length s))
          (when (eq (aref s i) ?\n) (setq n (1+ n)))
          (setq i (1+ i))))
      n)))

(defun emacs-redisplay--ml-complete-deferred-line-counts ()
  "Compute deferred first-paint `%l' values and invalidate mode lines."
  (let ((queries (nreverse emacs-redisplay--ml-deferred-line-queries))
        completed)
    (setq emacs-redisplay--ml-deferred-line-queries nil)
    (dolist (query queries)
      (let ((buffer (nth 0 query))
            (window (nth 1 query))
            (position (nth 2 query)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (let ((emacs-redisplay--mode-line-window window)
                  (emacs-redisplay--ml-point-override position)
                  (emacs-redisplay--ml-defer-cold-count nil))
              (emacs-redisplay--ml-line buffer)
              (setq completed t))))))
    (when (and (null queries)
               (fboundp 'emacs-window-selected-window)
               (fboundp 'emacs-window-window-buffer)
               (fboundp 'emacs-window-point)
               (fboundp 'emacs-window-p))
      (let* ((window (emacs-window-selected-window))
             (buffer (and (emacs-window-p window)
                          (emacs-window-window-buffer window))))
        (when (and (emacs-window-p window)
                   buffer (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (or (not (boundp 'line-number-mode)) line-number-mode)))
          (with-current-buffer buffer
            (let ((emacs-redisplay--mode-line-window window)
                  (emacs-redisplay--ml-point-override
                   (emacs-window-point window))
                  (emacs-redisplay--ml-defer-cold-count nil))
              (emacs-redisplay--ml-line buffer))))))
    (when completed
      (when (fboundp 'force-mode-line-update)
        (force-mode-line-update t)))
    completed))

(defun emacs-redisplay--ml-column (buffer)
  "Return the visual column at point, including tabs and wide characters."
  (if (emacs-redisplay--standard-buffer-p buffer)
      (with-current-buffer buffer
        (let* ((pos (if (integerp emacs-redisplay--ml-point-override)
                        emacs-redisplay--ml-point-override
                      (if emacs-redisplay--mode-line-window
                          (emacs-window-point emacs-redisplay--mode-line-window)
                        (point))))
               (tab (max 1 (emacs-redisplay--ml-local 'tab-width buffer 8)))
               (column 0))
          (save-excursion
            (goto-char pos)
            (let ((line-start (line-beginning-position)))
              (while (< line-start pos)
                (let ((ch (char-after line-start)))
                  (setq column (if (= ch ?\t) (* (1+ (/ column tab)) tab)
                                 (+ column (emacs-redisplay--char-width ch)))))
                (setq line-start (1+ line-start)))))
          column))
    (let* ((text (or (emacs-redisplay--ml-text-before-point buffer) ""))
           (i (length text)) (column 0)
           (tab (max 1 (emacs-redisplay--ml-local 'tab-width buffer 8))))
      (while (and (> i 0) (/= (aref text (1- i)) ?\n)) (setq i (1- i)))
      (while (< i (length text))
        (let ((ch (aref text i)))
          (setq column (if (= ch ?\t) (* (1+ (/ column tab)) tab)
                         (+ column (emacs-redisplay--char-width ch)))))
        (setq i (1+ i)))
      column)))

(defun emacs-redisplay--ml-narrowed-p (buffer)
  "Return non-nil when BUFFER is narrowed (Doc 06 E2, %n)."
  (if (emacs-redisplay--standard-buffer-p buffer)
      (with-current-buffer buffer
        (or (> (point-min) 1) (< (point-max) (1+ (buffer-size)))))
    (let ((nelisp-ec--current-buffer buffer))
      (and (fboundp 'nelisp-ec-point-min) (fboundp 'nelisp-ec-buffer-size)
           (or (> (nelisp-ec-point-min) 1)
               (and (fboundp 'nelisp-ec-point-max)
                    (<= (nelisp-ec-point-max) (nelisp-ec-buffer-size))))))))

(defun emacs-redisplay--ml-local (sym buffer default)
  "Return BUFFER's buffer-local value of SYM, or DEFAULT."
  (cond
   ;; The current buffer is always a standard buffer; skip the type
   ;; dispatch on this hot path (mode-line and fingerprint lookups).
   ((eq (current-buffer) buffer)
    (if (boundp sym) (symbol-value sym) default))
   ((emacs-redisplay--standard-buffer-p buffer)
    (if (with-current-buffer buffer (boundp sym))
        (buffer-local-value sym buffer) default))
   (t
    (if (and (fboundp 'emacs-buffer-local-variable-p)
             (emacs-buffer-local-variable-p sym buffer))
        (emacs-buffer-buffer-local-value sym buffer)
      ;; A buffer without an explicit local value inherits the default cell,
      ;; not nil.  This also resolves symbols in the default mode-line format
      ;; while formatting a buffer other than the current one.
      (if (boundp sym) (default-value sym) default)))))

(defvar emacs-redisplay--mode-line-window nil
  "Window whose mode/header line is being formatted.")
(defvar emacs-redisplay--xcb-window-p nil
  "Non-nil while laying out a window painted by the XCB GUI frontend.")
(defvar emacs-redisplay--mode-line-end nil
  "Exclusive visible end of the window currently being formatted.")
(defvar emacs-redisplay--ml-public nil)
(defvar emacs-redisplay--ml-element-number 0)
(defvar emacs-redisplay--ml-risky nil)
(defvar emacs-redisplay--ml-call-depth 0)

(defvar emacs-redisplay--mode-line-placeholders nil
  "Mode-line variables bound here only because GNU bindings.el was absent.
A runtime image that later loads bindings.el unbinds them first, so GNU's
`defvar' installs the real constructs (graphic-aware ends, frame
identification, help echo and mouse maps).")

;; The standalone mode shim supplies only a placeholder.  These defaults
;; belong to redisplay, and must never replace host Emacs or user formats.
(when (fboundp 'nelisp--repr)
  (dolist (entry
           '((mode-line-front-space . "-")
             (mode-line-mule-info . ("%Z"))
             (mode-line-frame-identification . (" %F  "))
             (mode-line-modified . ("%1*%1+"))
             (mode-line-remote . ("%1@"))
             (mode-line-buffer-identification . ((:propertize "%12b" face mode-line-buffer-id)))
             (mode-line-position . ((-3 "%p") (line-number-mode (6 " L%l"))))
             (mode-line-modes-delimiters . ("(" . ")"))
             (mode-line-modes . ("(" mode-name mode-line-process minor-mode-alist ")"))
             (mode-line-minor-modes . (:eval (emacs-redisplay--minor-modes)))
             (mode-line-end-spaces . ("-%-"))))
    (unless (boundp (car entry))
      (set (car entry) (cdr entry))
      (push (car entry) emacs-redisplay--mode-line-placeholders)))
  (when (equal (default-value 'mode-line-format) " %b ")
    (setq-default mode-line-format
                  '("%e" mode-line-front-space mode-line-mule-info
                    mode-line-client mode-line-modified mode-line-remote
                    mode-line-window-dedicated mode-line-frame-identification
                    mode-line-buffer-identification "   " mode-line-position
                    (project-mode-line project-mode-line-format) (vc-mode vc-mode)
                    "  " mode-line-modes mode-line-misc-info mode-line-end-spaces)))
  (emacs-redisplay--defface-mode-line-default 'mode-line '(:inverse-video t))
  (emacs-redisplay--defface-mode-line-default 'mode-line-inactive '(:inherit mode-line))
  (emacs-redisplay--defface-mode-line-default 'mode-line-buffer-id '(:weight bold)))

(defun emacs-redisplay--minor-modes ()
  "Return enabled minor-mode constructs in their display order."
  (let (out)
    (dolist (entry minor-mode-alist)
      (when (and (boundp (car entry)) (symbol-value (car entry)))
        (push (cdr entry) out)))
    (nreverse out)))

(defun emacs-redisplay--ml-percent (buffer)
  "Return the scroll position of the formatted window, as in GNU `%p'."
  (let* ((standard (emacs-redisplay--standard-buffer-p buffer))
         (text (unless standard (emacs-redisplay--buffer-string buffer)))
         (minimum (if standard
                      (with-current-buffer buffer (point-min)) 1))
         (maximum (if standard
                      (with-current-buffer buffer (point-max))
                    (+ minimum (length text))))
         (start (if emacs-redisplay--mode-line-window
                    (or (emacs-window-start emacs-redisplay--mode-line-window) minimum)
                  minimum))
         (end (or emacs-redisplay--mode-line-end maximum)))
    (cond ((and (<= start minimum) (>= end maximum)) "All")
          ((<= start minimum) "Top")
          ((>= end maximum) "Bot")
          (t (format "%2d%%" (min 99 (/ (+ (* 100 (- start minimum))
                                           (max 0 (1- (- maximum minimum))))
                                        (max 1 (- maximum minimum)))))))))

(defun emacs-redisplay--coding-mnemonic (coding)
  "Return CODING's mode-line mnemonic, using the coding registry when present."
  (let ((mnemonic (and (fboundp 'coding-system-get)
                       (ignore-errors (coding-system-get coding 'mnemonic)))))
    (if (integerp mnemonic) (string mnemonic)
      (cond ((memq coding '(undecided undecided-unix)) "-")
            ((memq coding '(no-conversion raw-text raw-text-unix)) "=")
            ((let ((name (format "%s" coding)))
               ;; This is a literal substring, not a regexp.  Avoid loading
               ;; and running the regexp engine on the first status repaint.
               (string-search "utf" (if (and (boundp 'case-fold-search) case-fold-search)
                                        (downcase name) name))) "U")
            (t "-")))))

(defun emacs-redisplay--coding-eol (coding)
  "Return the GNU terminal end-of-line marker for CODING."
  (let ((type (and (fboundp 'coding-system-eol-type)
                   (ignore-errors (coding-system-eol-type coding)))))
    (cond ((eq type 1) "\\") ((eq type 2) "/") (t ":"))))

(declare-function emacs-frame-backend "emacs-frame" (frame))

(defvar emacs-redisplay--ml-record-line-number-field nil
  "When non-nil, tag the characters emitted by `%l' in formatted spans.")

(defun emacs-redisplay--ml-window-frame-p ()
  "Return non-nil when the mode line being formatted is on a GUI frame."
  (or emacs-redisplay--xcb-window-p
      (ignore-errors
        (let ((frame (and emacs-redisplay--mode-line-window
                          (fboundp 'emacs-window-window-frame)
                          (emacs-window-window-frame
                           emacs-redisplay--mode-line-window))))
          (if (and (fboundp 'emacs-frame-p) (emacs-frame-p frame))
              (memq (emacs-frame-backend frame) '(xcb win32))
            ;; A window of the default shared frame names no frame record;
            ;; that frame is the selected one.
            (and (fboundp 'display-graphic-p) (display-graphic-p)))))))

(defun emacs-redisplay--ml-escape (char buffer width)
  "Expand one mode-line percent CHAR for BUFFER at WIDTH."
  (let ((started (and emacs-redisplay--ml-trace-active (float-time))))
    (prog1
        (cond
     ((eq char ?b) (emacs-redisplay--buffer-name buffer))
     ((eq char ?f) (or (emacs-redisplay--ml-local 'buffer-file-name buffer nil) ""))
     ((eq char ?*) (if (emacs-redisplay--ml-local 'buffer-read-only buffer nil)
                      "%" (emacs-redisplay--mode-line-modified-indicator buffer)))
     ((eq char ?+) (if (equal (emacs-redisplay--mode-line-modified-indicator buffer) "*")
                       "*" (if (emacs-redisplay--ml-local 'buffer-read-only buffer nil) "%" "-")))
     ((eq char ?&) (emacs-redisplay--mode-line-modified-indicator buffer))
     ((eq char ?%) "%")
     ((eq char ?-) (make-string (max 0 width) ?-))
     ((eq char ?l)
      (let ((text (number-to-string (emacs-redisplay--ml-line buffer))))
        (when (and emacs-redisplay--ml-record-line-number-field
                   (> (length text) 0))
          (add-text-properties
           0 (length text) '(emacs-redisplay--ml-line-number-field t) text))
        text))
     ((eq char ?c) (number-to-string (emacs-redisplay--ml-column buffer)))
     ((eq char ?C) (number-to-string (1+ (emacs-redisplay--ml-column buffer))))
     ((memq char '(?p ?P))
      (let ((text (emacs-redisplay--ml-percent buffer)))
        ;; Tag a fresh copy: the percent text can be a shared constant.
        (when (and emacs-redisplay--ml-record-line-number-field
                   (> (length text) 0))
          (setq text (copy-sequence text))
          (add-text-properties
           0 (length text) '(emacs-redisplay--ml-percent-field t) text))
        text))
     ((eq char ?n) (if (emacs-redisplay--ml-narrowed-p buffer) " Narrow" ""))
     ((eq char ?m) (emacs-redisplay--ml-local 'mode-name buffer "Fundamental"))
     ((memq char '(?i ?I)) (number-to-string (length (emacs-redisplay--buffer-string buffer))))
     ((eq char ?@) (if (and (fboundp 'file-remote-p)
                            (file-remote-p (emacs-redisplay--ml-local 'default-directory buffer "")))
                       "@" "-"))
     ((eq char ?F)
      (let* ((frame (and emacs-redisplay--mode-line-window
                         (emacs-window-window-frame emacs-redisplay--mode-line-window)))
             (name (and (fboundp 'emacs-frame-p) (emacs-frame-p frame)
                        (emacs-frame-name frame))))
        (or name "F1")))
     ((memq char '(?z ?Z))
      (let* ((coding (or (emacs-redisplay--ml-local 'buffer-file-coding-system buffer nil)
                         (emacs-redisplay--ml-local 'default-buffer-file-coding-system buffer 'utf-8-unix)))
             (keyboard (or (and (fboundp 'keyboard-coding-system)
                                (ignore-errors (keyboard-coding-system))) 'utf-8-unix))
             (terminal (or (and (fboundp 'terminal-coding-system)
                                (ignore-errors (terminal-coding-system))) 'utf-8-unix)))
        ;; As in GNU `decode_mode_spec': only a terminal frame mentions the
        ;; keyboard and terminal coding systems.
        (concat (if (emacs-redisplay--ml-window-frame-p) ""
                  (concat (emacs-redisplay--coding-mnemonic keyboard)
                          (emacs-redisplay--coding-mnemonic terminal)))
                (emacs-redisplay--coding-mnemonic coding)
                (if (eq char ?Z) (emacs-redisplay--coding-eol coding) ""))))
     ((memq char '(?\[ ?\]))
      (make-string (if (fboundp 'emacs-command-loop-recursion-depth)
                       (emacs-command-loop-recursion-depth) 0) char))
     (t ""))
      (when started
        (emacs-redisplay--ml-trace-note
         2 emacs-redisplay--ml-trace-path started)))))
(defvar emacs-redisplay--ml-trace-active nil)
(defvar emacs-redisplay--ml-trace-layer 0)
(defvar emacs-redisplay--ml-trace-top-index -1)
(defvar emacs-redisplay--ml-trace-path nil)

(defvar emacs-redisplay--trace-public-fn-index-table :unloaded)

(defun emacs-redisplay--trace-public-fn-index (function)
  "Return FUNCTION's index in the fixed public function list, or -1.
The list is read once from the file named by the environment variable
NELISP_REDISPLAY_TRACE_FNS, one function name per line.  Without it,
every index is -1."
  (when (eq emacs-redisplay--trace-public-fn-index-table :unloaded)
    (let ((table (make-hash-table :test #'equal))
          (path (getenv-internal "NELISP_REDISPLAY_TRACE_FNS")))
      (when (and path (> (length path) 0) (file-readable-p path))
        (with-temp-buffer
          (insert-file-contents path)
          (goto-char (point-min))
          (let ((index 0))
            (while (not (eobp))
              (let ((name (buffer-substring-no-properties
                           (line-beginning-position) (line-end-position))))
                (unless (= (length name) 0)
                  (puthash name index table))
                (setq index (1+ index)))
              (forward-line 1)))))
      (setq emacs-redisplay--trace-public-fn-index-table table)))
  (if (symbolp function)
      (gethash (symbol-name function)
               emacs-redisplay--trace-public-fn-index-table -1)
    -1))

(defun emacs-redisplay--ml-trace-note (kind path started &optional function)
  "Record numeric mode-line construct timing KIND at index PATH."
  (when (and started emacs-redisplay--trace-enabled)
    (push (list emacs-redisplay--ml-trace-layer
                (or (car path) -1) kind path
                (* 1000.0 (- (float-time) started))
                (if (= kind 1)
                    (emacs-redisplay--trace-public-fn-index function)
                  -1))
          emacs-redisplay--trace-mode-constructs)))

(defun emacs-redisplay--trace-mode-eval-index-string (constructs)
  "Return PATH/INDEX pairs for the eight slowest evaluated constructs."
  (let ((entries
         (sort (cl-remove-if-not
                (lambda (entry) (= (nth 2 entry) 1))
                (copy-sequence constructs))
               (lambda (left right) (> (nth 4 left) (nth 4 right)))))
        out)
    (dolist (entry (cl-subseq entries 0 (min 8 (length entries))))
      (let ((path (nth 3 entry)) (index (nth 5 entry)))
        (push (format "%s/%d"
                      (if path (mapconcat #'number-to-string path ".") "-1")
                      (if (integerp index) index -1))
              out)))
    (mapconcat #'identity (nreverse out) ",")))

(defvar emacs-redisplay--ml-plain-cache nil
  "Bounded parse plans for property-free percent strings; never cache their values.")

(defun emacs-redisplay--ml-plain-plan (text)
  "Parse TEXT once, retaining a copy so destructive string edits invalidate it."
  (or (cdr (assoc text emacs-redisplay--ml-plain-cache))
      (let ((i 0) (n (length text)) tokens)
        (while (< i n)
          (let ((escape (string-search "%" text i)))
            (if (and escape (< escape (1- n)))
                (progn
                  (when (> escape i) (push (substring text i escape) tokens))
                  (setq i (1+ escape))
                  (let ((minimum 0))
                    (while (and (< i n) (>= (aref text i) ?0) (<= (aref text i) ?9))
                      (setq minimum (+ (* minimum 10) (- (aref text i) ?0)) i (1+ i)))
                    (push (vector (and (< i n) (aref text i)) minimum) tokens)
                    (setq i (1+ i))))
              (push (substring text i n) tokens) (setq i n))))
        (setq tokens (nreverse tokens))
        (push (cons (substring-no-properties text) tokens) emacs-redisplay--ml-plain-cache)
        (when (> (length emacs-redisplay--ml-plain-cache) 32)
          (setcdr (nthcdr 31 emacs-redisplay--ml-plain-cache) nil))
        tokens)))

(defun emacs-redisplay--ml-plain-spans (text buffer face width)
  "Execute a cached parse plan, expanding every dynamic field on this pass."
  (let ((index 0) out)
    (dolist (token (emacs-redisplay--ml-plain-plan text))
      (let* ((path (and emacs-redisplay--ml-trace-active
                        (append emacs-redisplay--ml-trace-path (list index))))
             (emacs-redisplay--ml-trace-path
              (or path emacs-redisplay--ml-trace-path))
             (piece (if (stringp token) (substring token 0)
                      (if (aref token 0) (emacs-redisplay--ml-escape (aref token 0) buffer width) ""))))
        (unless (stringp token)
          (let ((minimum (aref token 1)))
            (when (> minimum 0)
              ;; Field widths count characters, as in xdisp.c.
              (let ((columns (length piece)))
                (when (< columns minimum)
                  (setq piece (concat piece (make-string (- minimum columns) ?\s))))))))
        (push (cons piece face) out))
      (setq index (1+ index)))
    (nreverse out)))

(defun emacs-redisplay--ml-inherit-properties (target source position)
  "Copy non-face formatting properties at SOURCE POSITION onto TARGET."
  (when (and (stringp target) (> (length target) 0)
             (stringp source) (<= 0 position) (< position (length source)))
    (let ((properties (text-properties-at position source)) copied)
      (while (consp properties)
        (unless (memq (car properties) '(face mode-line-elt-no))
          (setq copied (append copied (list (car properties) (cadr properties)))))
        (setq properties (cddr properties)))
      (when copied
        (setq target (substring target 0))
        (add-text-properties 0 (length target) copied target))))
  target)

(defvar emacs-redisplay--ml-optimize-spans t
  "When non-nil, use property-run fast paths in mode-line formatting.")

(defun emacs-redisplay--ml-uniform-property-p (text property value)
  "Return non-nil when PROPERTY is uniformly VALUE across TEXT."
  (let ((length (length text)))
    (and (> length 0)
         (equal (get-text-property 0 property text) value)
         (>= (or (next-single-property-change 0 property text length) length)
             length))))

(defun emacs-redisplay--ml-add-properties-if-needed (text properties)
  "Add PROPERTIES to TEXT only when at least one property run differs."
  (when (and (> (length text) 0) properties
             (not (cl-loop for (property value) on properties by #'cddr
                           always (emacs-redisplay--ml-uniform-property-p
                                   text property value))))
    (add-text-properties 0 (length text) properties text)))

(defun emacs-redisplay--ml-string (text buffer face width literal)
  "Return styled spans, scanning literal runs rather than allocating per character."
  (let ((i 0) (n (length text)) (escape-index 0)
        (plain (and (fboundp 'object-intervals) (null (object-intervals text)))) out)
    (cond
     ((= n 0) nil)
     ((and emacs-redisplay--ml-public (not literal) (> n 0)
           (= (aref text (1- n)) ?%)
           (let ((i (1- n)))
             (while (and (> i 0) (= (aref text (1- i)) ?%)) (setq i (1- i)))
             (= (% (- n i) 2) 1)))
      (emacs-redisplay--ml-string (substring text 0 (1- n)) buffer face width literal))
     ((and plain (not literal) (string-search "%" text))
      (emacs-redisplay--ml-plain-spans text buffer face width))
     ((and emacs-redisplay--ml-optimize-spans (null face)
           (or literal (not (string-search "%" text))))
      ;; With no base face, the copied string already carries every source
      ;; face run and all non-face properties.  One span retains that data.
      (list (cons (substring text 0) nil)))
     ((and (or literal (not (string-search "%" text)))
           (or plain (and (null (get-text-property 0 'face text))
                          (= n (next-single-property-change 0 'face text n)))))
      (list (cons (substring text 0) face)))
     (t
      (while (< i n)
	(let* ((own (unless plain (get-text-property i 'face text)))
               (effective (if own (if face (list own face) own) face))
               (next (if plain n (next-single-property-change i 'face text n)))
               (escape (and (not literal) (string-search "%" text i))))
          (if (and escape (= escape i) (< (1+ i) n))
              (progn
		(setq i (1+ i))
              (let ((minimum 0) (source-position (1- i)) piece)
                  (while (and (< i n) (>= (aref text i) ?0) (<= (aref text i) ?9))
                    (setq minimum (+ (* minimum 10) (- (aref text i) ?0)) i (1+ i)))
                  (setq piece
                        (if (< i n)
                            (let ((emacs-redisplay--ml-trace-path
                                   (and emacs-redisplay--ml-trace-active
                                        (append emacs-redisplay--ml-trace-path
                                                (list escape-index)))))
                              (emacs-redisplay--ml-escape (aref text i) buffer width))
                          ""))
                  (setq escape-index (1+ escape-index))
                  (when (> minimum 0)
                    ;; xdisp.c pads a %-construct's field width in
                    ;; characters, not columns (wide CJK names too).
                    (let ((columns (length piece)))
                      (when (< columns minimum)
			(setq piece (concat piece (make-string (- minimum columns) ?\s))))))
                  (setq piece (emacs-redisplay--ml-inherit-properties
                               piece text source-position))
                  (push (cons piece effective) out)
                  (setq i (1+ i))))
            (let ((end (min next (if (and escape (> escape i)) escape n))))
              ;; A trailing percent is literal, as in the former character loop.
              (when (= end i) (setq end (1+ i)))
              (push (cons (substring text i end) effective) out)
              (setq i end)))))
      (nreverse out)))))

(defun emacs-redisplay--ml-fit-spans (spans length face)
  "Pad SPANS to positive LENGTH or truncate to its negative absolute width."
  (let ((used 0) (limit (abs length)) out)
    (dolist (span spans)
      (let ((s (car span)) (i 0) (piece ""))
        (if (not (string-match "[^ -~]" s))
            (let ((n (if (>= length 0) (length s)
                       (min (length s) (max 0 (- limit used))))))
              (setq piece (if emacs-redisplay--ml-public
                              (substring s 0 n) (substring-no-properties s 0 n))
                    used (+ used n)))
          (while (and (< i (length s))
                      (or (>= length 0) (<= (+ used (emacs-redisplay--char-width (aref s i))) limit)))
            (setq piece (concat piece (string (aref s i)))
                  used (+ used (emacs-redisplay--char-width (aref s i))) i (1+ i))))
        ;; Internal line-span snapshots need the `%l' and `%p' locators to
        ;; survive GNU's fixed-width mode-line-position wrapper.  Preserve
        ;; just these private markers; all other properties remain stripped.
        (when (and emacs-redisplay--ml-record-line-number-field
                   (not emacs-redisplay--ml-public)
                   (> (length piece) 0))
          (dolist (marker '(emacs-redisplay--ml-line-number-field
                            emacs-redisplay--ml-percent-field))
            (let ((offset 0) (piece-length (length piece)))
              (while (< offset (min piece-length (length s)))
                (if (eq (get-text-property offset marker s) t)
                    (let ((next (next-single-property-change
                                 offset marker s (length s))))
                      (add-text-properties
                       offset (min piece-length (or next (length s)))
                       (list marker t) piece)
                      (setq offset (or next (length s))))
                  (setq offset
                        (or (next-single-property-change
                             offset marker s (length s))
                            (length s))))))))
        (when (and emacs-redisplay--ml-public (cdr span) (> (length piece) 0)
                   (not (emacs-redisplay--ml-uniform-property-p
                         piece 'face (cdr span))))
          ;; Public span strings already carry their realized face.  Rebuild
          ;; the whole property list only when truncation or a nonstandard
          ;; span left mixed face runs behind.
          (let* ((old (text-properties-at 0 piece))
                 (elt (plist-get old 'mode-line-elt-no))
                 (plist (list 'mode-line-elt-no elt 'face (cdr span)))
                 (rest old))
            (while (consp rest)
              (unless (memq (car rest) '(face mode-line-elt-no))
                (setq plist (append plist (list (car rest) (cadr rest)))))
              (setq rest (cddr rest)))
            (when elt
              (let ((rest plist) (reverse-pairs nil))
                (while (consp rest)
                  (setq reverse-pairs (cons (car rest) (cons (cadr rest) reverse-pairs))
                        rest (cddr rest)))
                (set-text-properties 0 (length piece) reverse-pairs piece)))))
        (push (cons piece (cdr span)) out)))
    ;; Remember the padding of a fixed-width wrapper containing `%l'.  A
    ;; later cursor move across a digit boundary can update the number and
    ;; wrapper padding without reevaluating unrelated mode-line constructs.
    (when emacs-redisplay--ml-record-line-number-field
      (let ((field-padding
             (if (>= length 0) (max 0 (- limit used)) :truncated)))
        (dolist (span out)
          (let ((text (car span)) (offset 0) (size (length (car span))))
            (while (< offset size)
              (if (eq (get-text-property
                       offset 'emacs-redisplay--ml-line-number-field text)
                      t)
                  (let ((start offset)
                        (next (next-single-property-change
                               offset 'emacs-redisplay--ml-line-number-field
                               text size)))
                    (add-text-properties
                     start (or next size)
                     (list 'emacs-redisplay--ml-line-number-field-padding
                           (if (and (eq span (car out))
                                    (= (or next size) size))
                               field-padding :unsupported))
                     text)
                    (setq offset (or next size)))
                (setq offset
                      (or (next-single-property-change
                           offset 'emacs-redisplay--ml-line-number-field text size)
                          size))))))))
    (when (and (> length 0) (< used limit))
      (let ((padding (make-string (- limit used) ?\s)))
        (when (and emacs-redisplay--ml-record-line-number-field
                   (cl-some
                    (lambda (span)
                      (let ((text (car span)))
                        (and (> (length text) 0)
                             (text-property-not-all
                              0 (length text)
                              'emacs-redisplay--ml-line-number-field nil text))))
                    spans))
          (add-text-properties
           0 (length padding)
           '(emacs-redisplay--ml-line-number-padding t) padding))
        (when (and emacs-redisplay--ml-public face)
          (set-text-properties 0 (length padding) (list 'face face) padding))
        (push (cons padding face) out)))
    (nreverse out)))

(defun emacs-redisplay--ml-spans (format buffer face width depth &optional literal)
  "Interpret FORMAT into (TEXT . FACE) spans, bounding recursion by DEPTH.
In public formatting mode, preserve GNU element properties and risky guards."
  (if (and emacs-redisplay--ml-public
           emacs-redisplay--ml-optimize-spans
           (null face)
           (or (null format)
               (and (stringp format)
                    (or literal (not (string-search "%" format))))))
      (let ((element
             (setq emacs-redisplay--ml-element-number
                   (1+ emacs-redisplay--ml-element-number))))
        (if (or (null format) (= (length format) 0))
            nil
          (let ((text
                 (if (and (zerop emacs-redisplay--ml-call-depth)
                          emacs-redisplay--ml-no-properties)
                     (substring-no-properties format)
                   (substring format 0))))
            (unless (and (zerop emacs-redisplay--ml-call-depth)
                         emacs-redisplay--ml-no-properties)
              (add-text-properties 0 (length text)
                                   (list 'mode-line-elt-no element) text))
            (list (cons text nil)))))
    (let* ((outer (zerop emacs-redisplay--ml-call-depth))
         (simple-leaf (and emacs-redisplay--ml-optimize-spans
                           (or (null format) (stringp format))))
         (symbol-format (and format (symbolp format)))
         (symbol-format-value
          (and symbol-format (emacs-redisplay--ml-local format buffer nil)))
         (risk (or emacs-redisplay--ml-risky
                   (and symbol-format
                        (null (get format 'risky-local-variable))))))
    (when emacs-redisplay--ml-public
      (setq emacs-redisplay--ml-element-number (1+ emacs-redisplay--ml-element-number)))
    (if (and emacs-redisplay--ml-public risk (consp format)
             (memq (car format) '(:eval :propertize)))
        nil
      (let ((result
             (if (or simple-leaf (not emacs-redisplay--ml-no-properties))
                 (if (eq risk emacs-redisplay--ml-risky)
                     (if symbol-format
                         (emacs-redisplay--ml-spans-walk
                          format buffer face width depth literal
                          symbol-format-value symbol-format)
                       (emacs-redisplay--ml-spans-walk
                        format buffer face width depth literal))
                   (let ((emacs-redisplay--ml-risky risk))
                     (if symbol-format
                         (emacs-redisplay--ml-spans-walk
                          format buffer face width depth literal
                          symbol-format-value symbol-format)
                       (emacs-redisplay--ml-spans-walk
                        format buffer face width depth literal))))
               (let ((emacs-redisplay--ml-call-depth
                      (1+ emacs-redisplay--ml-call-depth)))
                 (if (eq risk emacs-redisplay--ml-risky)
                     (if symbol-format
                         (emacs-redisplay--ml-spans-walk
                          format buffer face width depth literal
                          symbol-format-value symbol-format)
                       (emacs-redisplay--ml-spans-walk
                        format buffer face width depth literal))
                   (let ((emacs-redisplay--ml-risky risk))
                     (if symbol-format
                         (emacs-redisplay--ml-spans-walk
                          format buffer face width depth literal
                          symbol-format-value symbol-format)
                       (emacs-redisplay--ml-spans-walk
                        format buffer face width depth literal))))))))
        (when (and emacs-redisplay--ml-public result
                   (or (stringp format)
                       (and symbol-format (stringp symbol-format-value)
                            (fboundp 'object-intervals)
                            (null (object-intervals symbol-format-value)))))
          (when symbol-format
            (setq emacs-redisplay--ml-element-number
                  (1+ emacs-redisplay--ml-element-number)))
          (dolist (span result)
            (let ((text (car span)) (styled-face (cdr span)))
              (when (> (length text) 0)
                (add-text-properties
                 0 (length text)
                 (if styled-face
                     (list 'face styled-face 'mode-line-elt-no
                           emacs-redisplay--ml-element-number)
                   (list 'mode-line-elt-no emacs-redisplay--ml-element-number))
                 text)))))
        (when (and outer emacs-redisplay--ml-public emacs-redisplay--ml-no-properties)
          (dolist (span result)
            (setcar span (substring-no-properties (car span)))))
        result)))))

(defvar emacs-redisplay--ml-eval-cache (make-hash-table :test #'equal)
  "Cached zero-argument functions for mode-line :eval forms.")

(defvar emacs-redisplay--ml-constant-cache (make-hash-table :test #'eq)
  "Cached plain-string leaves for constant mode-line subtrees.")

(defun emacs-redisplay--ml-constant-strings (format)
  "Return plain string leaves of constant FORMAT, or nil.
Only literal strings and flat lists of literal strings are eligible.
Property-bearing strings and percent constructs stay on the normal path."
  (let ((strings (cond ((stringp format) (list format))
                       ((and (consp format) (cl-every #'stringp format)) format))))
    (and strings
         (fboundp 'object-intervals)
         (cl-every (lambda (string)
                     (and (not (string-search "%" string))
                          (null (object-intervals string))))
                   strings)
         strings)))

(defun emacs-redisplay--ml-cache-constant-strings (format strings)
  "Reuse FORMAT's string vector while its source strings remain unchanged."
  (let ((entry (gethash format emacs-redisplay--ml-constant-cache)))
    (if (and entry (equal strings (car entry)))
        (cdr entry)
      (let ((snapshot (mapcar #'substring-no-properties strings)))
        (when (>= (hash-table-count emacs-redisplay--ml-constant-cache) 256)
          (clrhash emacs-redisplay--ml-constant-cache))
        (let ((value (vconcat strings)))
          (puthash format (cons snapshot value)
                   emacs-redisplay--ml-constant-cache)
          value)))))

(defun emacs-redisplay--ml-constant-spans (strings face per-string-element)
  "Return spans for cached constant STRINGS, retaining public element IDs."
  (let (out)
    (dotimes (index (length strings))
      (let ((source (aref strings index)))
        (when (and per-string-element emacs-redisplay--ml-public)
          ;; Match the general walker: empty elements advance the counter too.
          (setq emacs-redisplay--ml-element-number
                (1+ emacs-redisplay--ml-element-number)))
        (when (> (length source) 0)
          (let ((text (if emacs-redisplay--ml-public
                          (substring-no-properties source)
                        source)))
            (when (and emacs-redisplay--ml-public per-string-element)
              (emacs-redisplay--ml-add-properties-if-needed
               text (if face
                        (list 'face face 'mode-line-elt-no
                              emacs-redisplay--ml-element-number)
                      (list 'mode-line-elt-no
                            emacs-redisplay--ml-element-number))))
            (push (cons text face) out)))))
    (nreverse out)))

(defvar emacs-redisplay--ml-eval-precomputed nil
  "One already-evaluated :eval form consumed by the span walker.")

(defconst emacs-redisplay--ml-direct-eval-tag
  'emacs-redisplay--ml-direct-eval-tag)
(defun emacs-redisplay--ml-eval-known-form (form)
  "Evaluate stable built-in mode-line FORM directly, or return the cache miss."
  (cond
   ((and (consp form) (null (cdr form)) (symbolp (car form))
         (not (memq (car form)
                    '(mode-line--minor-modes emacs-redisplay--minor-modes)))
         (fboundp (car form))
         (fboundp 'special-form-p) (not (special-form-p (car form)))
         (fboundp 'macrop) (not (macrop (car form))))
    ;; Segment calls are already zero-argument functions.  Returning a tagged
    ;; value keeps nil and other values distinct from the cache-miss sentinel.
    (let ((function (car form)))
      (cons emacs-redisplay--ml-direct-eval-tag
            (ignore-errors (funcall function)))))
   ((equal form '(if (display-graphic-p) " " "-"))
    (if (display-graphic-p) " " "-"))
   ((equal form '(mode-line-eol-desc))
    (when (fboundp 'mode-line-eol-desc) (mode-line-eol-desc)))
   ((and (consp form) (eq (car form) 'if)
         (equal (cadr form) '(frame-parameter nil 'client))
         (or (stringp (nth 2 form)) (vectorp (nth 2 form)))
         (null (nthcdr 3 form)))
    (when (frame-parameter nil 'client) (nth 2 form)))
   ((equal form '(mode-line-window-control))
    (when (fboundp 'mode-line-window-control) (mode-line-window-control)))
   ((equal form '(mode-line-frame-control))
    (when (fboundp 'mode-line-frame-control) (mode-line-frame-control)))
   ((equal form '(car mode-line-modes-delimiters))
    (and (boundp 'mode-line-modes-delimiters)
         (car mode-line-modes-delimiters)))
   ((equal form '(mode-line--minor-modes))
    (if (and (fboundp 'mode-line--minor-modes)
             (boundp 'mode-line-collapse-minor-modes)
             (null mode-line-collapse-minor-modes)
             (boundp 'minor-mode-alist)
             (boundp 'mode-line-minor-mode-keymap))
        ;; In the common no-collapse case the built-in function formats an
        ;; empty hidden-mode list just to decide that there is no menu.  That
        ;; re-enters the mode-line formatter on every cursor move.
        (list ""
              `(:propertize ("" ,minor-mode-alist)
                            mouse-face mode-line-highlight
                            help-echo "Minor mode\nmouse-1: Display minor mode menu\nmouse-2: Show help for minor mode\nmouse-3: Toggle minor modes"
                            local-map ,mode-line-minor-mode-keymap)
              nil)
      (when (fboundp 'mode-line--minor-modes)
        (mode-line--minor-modes))))
   ((equal form '(emacs-redisplay--minor-modes))
    (when (fboundp 'emacs-redisplay--minor-modes)
      (emacs-redisplay--minor-modes)))
   ((equal form '(cdr mode-line-modes-delimiters))
    (and (boundp 'mode-line-modes-delimiters)
         (cdr mode-line-modes-delimiters)))
   ((equal form '(unless (display-graphic-p) "-%-"))
    (unless (display-graphic-p) "-%-"))
   (t 'emacs-redisplay--cache-miss)))

(defun emacs-redisplay--ml-eval-form-current (form)
  "Evaluate mode-line FORM in the current buffer without recompiling it."
  (let ((known (emacs-redisplay--ml-eval-known-form form)))
    (cond
     ((eq (car-safe known) emacs-redisplay--ml-direct-eval-tag)
      (cdr known))
     ((not (eq known 'emacs-redisplay--cache-miss))
      known)
     (t
      (let* ((cached (gethash form emacs-redisplay--ml-eval-cache
                              'emacs-redisplay--cache-miss))
             (function
              (if (eq cached 'emacs-redisplay--cache-miss)
                  (let* ((lexical-binding nil)
                         (compiled
                          (if (fboundp 'byte-compile)
                              (byte-compile (list 'lambda nil form))
                            (eval (list 'lambda nil form) t))))
                    (puthash form compiled emacs-redisplay--ml-eval-cache)
                    compiled)
                cached)))
        (ignore-errors (funcall function)))))))

(defun emacs-redisplay--ml-eval-form (form buffer)
  "Evaluate mode-line FORM in BUFFER without recompiling built-in forms."
  (if (emacs-redisplay--standard-buffer-p buffer)
      (if (eq (current-buffer) buffer)
          (emacs-redisplay--ml-eval-form-current form)
        (with-current-buffer buffer
          (emacs-redisplay--ml-eval-form-current form)))
    (let ((nelisp-ec--current-buffer buffer))
      (ignore-errors (eval form t)))))

(defun emacs-redisplay--ml-simple-zero-arg-form-p (form)
  "Whether FORM is one ordinary zero-argument function call."
  (and (consp form) (null (cdr form)) (symbolp (car form))
       (not (memq (car form)
                  '(mode-line--minor-modes emacs-redisplay--minor-modes)))
       (fboundp (car form))
       (fboundp 'special-form-p) (not (special-form-p (car form)))
       (fboundp 'macrop) (not (macrop (car form)))))

(defun emacs-redisplay--ml-simple-eval-string-spans (text &optional face)
  "Convert a simple :eval result string while preserving its properties."
  (let* ((length (length text))
         (element (1+ emacs-redisplay--ml-element-number))
         (copy (substring text 0)))
    (setq emacs-redisplay--ml-element-number element)
    (when (> length 0)
      ;; Every character from this :eval result belongs to one mode-line
      ;; element, so preserve its other property runs and mark the copy once.
      (add-text-properties 0 length (list 'mode-line-elt-no element) copy)
      (when face
        (let ((position 0))
          (while (< position length)
            (let* ((own-face (get-text-property position 'face text))
                   (next (or (next-single-property-change position 'face text length)
                             length))
                   (styled-face (if own-face (if face (list own-face face) own-face) face)))
              (when (<= next position) (setq next (1+ position)))
              (unless (equal own-face styled-face)
                (add-text-properties position (min next length)
                                     (list 'face styled-face) copy))
              (setq position (min next length)))))))
    (and (> length 0) (list (cons copy face)))))

(defun emacs-redisplay--ml-fast-public-eval-spans (format buffer face width)
  "Fast-format a simple public :eval call, or return nil on a cache miss."
  (when (and emacs-redisplay--ml-public
             emacs-redisplay--ml-optimize-spans
             (not emacs-redisplay--ml-trace-active)
             (not emacs-redisplay--ml-risky)
             (null face)
             (emacs-redisplay--standard-buffer-p buffer)
             (consp format) (eq (car format) :eval)
             (null (cddr format))
             (emacs-redisplay--ml-simple-zero-arg-form-p (cadr format)))
    (let* ((form (cadr format))
           (value
            (let ((emacs-redisplay--ml-element-number
                   (1+ emacs-redisplay--ml-element-number))
                  (emacs-redisplay--ml-call-depth
                   (1+ emacs-redisplay--ml-call-depth)))
              (emacs-redisplay--ml-eval-form-current form)))
           (spans
            (if (and (stringp value) (not (string-search "%" value)))
                (let ((emacs-redisplay--ml-element-number
                       (1+ emacs-redisplay--ml-element-number)))
                  (emacs-redisplay--ml-simple-eval-string-spans value))
              (let ((emacs-redisplay--ml-eval-precomputed (cons form value)))
                (emacs-redisplay--ml-spans format buffer face width 0)))))
      ;; A vector distinguishes a handled empty result from a cache miss.
      (vector t spans))))

(defun emacs-redisplay--ml-propertize-uniform-span (text effective-face extra)
  "Apply :propertize properties to TEXT when its property runs are uniform."
  (let* ((old (text-properties-at 0 text))
         (element (plist-get old 'mode-line-elt-no))
         (properties nil)
         (rest old))
    (while (consp rest)
      (unless (memq (car rest) '(face mode-line-elt-no))
        (setq properties (plist-put properties (car rest) (cadr rest))))
      (setq rest (cddr rest)))
    (setq rest extra)
    (while (consp rest)
      (setq properties (plist-put properties (car rest) (cadr rest)))
      (setq rest (cddr rest)))
    (let ((plist nil))
      (when effective-face (setq plist (list 'face effective-face)))
      (when properties (setq plist (append plist properties)))
      (when element
        (setq plist (append plist (list 'mode-line-elt-no element))))
      (let ((rest plist) (reverse-pairs nil))
        (while (consp rest)
          (setq reverse-pairs
                (cons (car rest) (cons (cadr rest) reverse-pairs))
                rest (cddr rest)))
        (set-text-properties 0 (length text) reverse-pairs text)))))

(defun emacs-redisplay--ml-spans-walk
    (format buffer face width depth &optional literal symbol-value symbol-value-known)
  "Interpret FORMAT into (TEXT . FACE) spans, bounding recursion by DEPTH."
  (let ((constant-strings
         (and emacs-redisplay--ml-optimize-spans
              (not emacs-redisplay--ml-trace-active)
              (emacs-redisplay--ml-constant-strings format))))
   (cond
   ((or (null format) (> depth 50)) nil)
   (constant-strings
    (emacs-redisplay--ml-constant-spans
     (emacs-redisplay--ml-cache-constant-strings format constant-strings)
     face (consp format)))
   ((stringp format) (emacs-redisplay--ml-string format buffer face width literal))
   ((symbolp format)
    (let ((value (if symbol-value-known
                     symbol-value
                   (emacs-redisplay--ml-local format buffer nil))))
      (cond
       ((or (null value) (eq value format)) nil)
       ((and (<= depth 49) (stringp value) (fboundp 'object-intervals)
             (null (object-intervals value)))
        ;; A symbol's string value is literal. No recursive parsing or
        ;; property lookup is necessary for this proven plain string.
        (when (> (length value) 0) (list (cons (substring value 0) face))))
       (t (emacs-redisplay--ml-spans value buffer face width (1+ depth) (stringp value))))))
   ((consp format)
    (cond
     ((eq (car format) :eval)
      (let* ((started (and emacs-redisplay--ml-trace-active (float-time)))
             (precomputed
              (and emacs-redisplay--ml-eval-precomputed
                   (equal (car emacs-redisplay--ml-eval-precomputed)
                          (cadr format))))
             (value
              (if precomputed
                  (prog1 (cdr emacs-redisplay--ml-eval-precomputed)
                    (setq emacs-redisplay--ml-eval-precomputed nil))
                (if (emacs-redisplay--standard-buffer-p buffer)
                    (emacs-redisplay--ml-eval-form (cadr format) buffer)
                  (let ((nelisp-ec--current-buffer buffer))
                    (ignore-errors (eval (cadr format) t)))))))
        (when started
          (let* ((form (cadr format))
                 (function (if (symbolp form) form (car-safe form))))
            (emacs-redisplay--ml-trace-note
             1 emacs-redisplay--ml-trace-path started function)))
        (if (and emacs-redisplay--ml-public emacs-redisplay--ml-optimize-spans
                 (stringp value) (not (string-search "%" value)))
            ;; This is the same property-run conversion as the recursive
            ;; path, without another parser walk through a large eval value.
            (emacs-redisplay--ml-simple-eval-string-spans value face)
          (emacs-redisplay--ml-spans value buffer face width (1+ depth)))))
     ((eq (car format) :propertize)
      (let* ((properties (cddr format))
             (own (plist-get properties 'face))
             (styled (cond ((null own) face) ((null face) own) (t (list own face))))
             (spans (emacs-redisplay--ml-spans (cadr format) buffer
                                       styled width (1+ depth))))
        (when emacs-redisplay--ml-public
          (if emacs-redisplay--ml-optimize-spans
              (let ((extra nil) (rest properties))
                (while (consp rest)
                  (unless (eq (car rest) 'face)
                    (setq extra (plist-put extra (car rest) (cadr rest))))
                  (setq rest (cddr rest)))
                (dolist (span spans)
                  (let ((text (car span)) (effective-face (cdr span)))
                    (let ((limit (length text)))
                      (when (> limit 0)
                        (if (and (>= (or (next-property-change 0 text limit)
                                        limit)
                                    limit)
                                 (or (null effective-face)
                                     (not (text-property-not-all
                                           0 limit 'face nil text))))
                            (emacs-redisplay--ml-propertize-uniform-span
                             text effective-face extra)
                          (progn
                            (if effective-face
                                (let ((position 0))
                            (while (< position limit)
                              (let* ((own-face
                                      (get-text-property position 'face text))
                                     (next
                                      (or (next-single-property-change
                                           position 'face text limit)
                                          limit))
                                     (styled-face
                                      (cond
                                       ((null own-face) effective-face)
                                       ((or (equal own-face effective-face)
                                            (and (listp own-face)
                                                 (member effective-face own-face)))
                                        own-face)
                                       (t (list own-face effective-face)))))
                                (unless (equal own-face styled-face)
                                  (add-text-properties
                                   position next (list 'face styled-face) text))
                                (setq position (max (1+ position) next)))))
                              (when (text-property-not-all
                                     0 limit 'face nil text)
                                (remove-text-properties
                                 0 limit '(face nil) text)))
                            ;; Apply the added properties and private marker
                            ;; together to avoid a second property update.
                            (let ((element (get-text-property
                                            0 'mode-line-elt-no text)))
                              (if (and extra element
                                       (not (plist-member extra 'mode-line-elt-no)))
                                  (progn
                              (remove-text-properties
                               0 limit '(mode-line-elt-no nil) text)
                              (add-text-properties
                               0 limit
                               (append extra (list 'mode-line-elt-no element))
                               text))
                                (when extra
                                  (add-text-properties 0 limit extra text))
                                (when element
                                  (remove-text-properties
                                   0 limit '(mode-line-elt-no nil) text)
                                  (add-text-properties
                                   0 limit
                                   (list 'mode-line-elt-no element) text)))))))))))
            (dolist (span spans)
            (let* ((text (car span))
                   (old (and (> (length text) 0) (text-properties-at 0 text)))
                   (elt (plist-get old 'mode-line-elt-no))
                   (extra nil)
                   (rest old))
              (while (consp rest)
                (unless (memq (car rest) '(face mode-line-elt-no))
                  (setq extra (plist-put extra (car rest) (cadr rest))))
                (setq rest (cddr rest)))
              (setq rest properties)
              (while (consp rest)
                (unless (eq (car rest) 'face)
                  (setq extra (plist-put extra (car rest) (cadr rest))))
                (setq rest (cddr rest)))
              (let ((effective-face (cdr span)) (plist nil))
                (when effective-face (setq plist (list 'face effective-face)))
                (when extra (setq plist (append plist extra)))
                (when elt (setq plist (append plist (list 'mode-line-elt-no elt))))
                (let ((rest plist) (reverse-pairs nil))
                  (while (consp rest)
                    (setq reverse-pairs (cons (car rest) (cons (cadr rest) reverse-pairs))
                          rest (cddr rest)))
                  (when (> (length text) 0)
                    (set-text-properties 0 (length text) reverse-pairs text))))))))
        spans))
     ((integerp (car format))
      (emacs-redisplay--ml-fit-spans
       (emacs-redisplay--ml-spans (cdr format) buffer face width (1+ depth))
       (car format) face))
     ((and (symbolp (car format)) (car format))
      (emacs-redisplay--ml-spans
       (if (emacs-redisplay--ml-local (car format) buffer nil) (cadr format) (nth 2 format))
       buffer face width (1+ depth)))
     (t
      (if emacs-redisplay--ml-trace-active
          (let ((index 0) out tail)
            (dolist (part format)
              (let* ((path (append emacs-redisplay--ml-trace-path (list index)))
                     (top-level (= depth 0))
                     (top-index (if top-level index emacs-redisplay--ml-trace-top-index))
                     (started (and top-level (float-time)))
                     (emacs-redisplay--ml-trace-path path)
                     (emacs-redisplay--ml-trace-top-index top-index)
                     (spans (emacs-redisplay--ml-spans part buffer face width (1+ depth))))
                ;; NCONC scans the accumulated output to find its tail on
                ;; every item.  Keep the tail explicitly so wide mode lines
                ;; append all fresh span lists in linear time.
                (when spans
                  (if tail (setcdr tail spans) (setq out spans))
                  (setq tail (if (cdr spans) (last spans) spans)))
                (when started
                  (emacs-redisplay--ml-trace-note 0 path started)))
              (setq index (1+ index)))
            out)
        (let (out tail)
          (dolist (part format)
            (let ((spans (emacs-redisplay--ml-spans part buffer face width (1+ depth))))
              ;; Each recursive branch returns fresh span conses.  Link them
              ;; through the remembered tail instead of rescanning OUT.
              (when spans
                (if tail (setcdr tail spans) (setq out spans))
                (setq tail (if (cdr spans) (last spans) spans)))))
          out)))))

   (t (if emacs-redisplay--ml-public
          (emacs-redisplay--ml-spans "*invalid*" buffer face width (1+ depth) t)
        nil)))))

(defvar emacs-redisplay--ml-no-properties nil)
(defvar emacs-redisplay--ml-face-first nil)

(defvar emacs-redisplay--ml-fast-public-eval t)

(defun emacs-redisplay--ml-position-format-p (format buffer)
  "Return non-nil when FORMAT is BUFFER's `mode-line-position' tree."
  (and (consp format)
       (eq format (emacs-redisplay--ml-local 'mode-line-position buffer nil))))

(defun emacs-redisplay-format-mode-line (format face window buffer)
  "Format public mode-line FORMAT using FACE, WINDOW and BUFFER."
  (let ((win (or window (emacs-window-selected-window))))
    (unless (and (fboundp 'window-live-p) (window-live-p win))
      (signal 'wrong-type-argument (list 'window-live-p win)))
    (let ((buf (or buffer (emacs-window-window-buffer win))))
      (unless (bufferp buf)
        (signal 'wrong-type-argument (list 'bufferp buf)))
      (unless (buffer-live-p buf)
        (signal 'error (list "Attempt to format a mode line for a dead buffer")))
      (if (or (null format) noninteractive)
          (string-make-unibyte "")
        (if (and (not emacs-redisplay--ml-public)
                 (not emacs-redisplay--ml-trace-active)
                 (stringp format) (equal format "%l")
                 (or (not (fboundp 'object-intervals))
                     (null (object-intervals format))))
            ;; `%l' is a single cached numeric field. Avoid selecting the
            ;; window and walking the public span machinery for this common
            ;; direct query, while retaining its result properties.
            (let* ((emacs-redisplay--mode-line-window win)
                   (base-face (cond ((integerp face) nil)
                                    ((eq face t)
                                     (if (eq win (emacs-window-selected-window))
                                         'mode-line-active 'mode-line-inactive))
                                    ((eq face 'default) nil)
                                    (t face))))
              (with-current-buffer buf
                (let ((text (number-to-string
                             (emacs-redisplay--ml-line buf))))
                  (unless (integerp face)
                    (when (> (length text) 0)
                      (add-text-properties
                       0 (length text)
                       (append (and base-face (list 'face base-face))
                               '(mode-line-elt-no 1))
                       text)))
                  text)))
          (if (and (stringp format)
                   (or (null face) (integerp face))
                   (not (string-search "%" format))
                   (fboundp 'object-intervals)
                   (null (object-intervals format)))
              ;; A plain literal needs no window selection, span list, or
              ;; mode-line percent parsing.
              (substring-no-properties format)
            (let* ((no-properties (integerp face))
                   (base-face (cond ((integerp face) nil)
                                    ((eq face t)
                                     (if (eq win (emacs-window-selected-window))
                                         'mode-line-active 'mode-line-inactive))
                                    ((eq face 'default) nil)
                                    (t face)))
                   (emacs-redisplay--mode-line-window win)
                   (emacs-redisplay--mode-line-end
                    (emacs-window-window-parameter win 'emacs-redisplay-window-end))
                   (emacs-redisplay--ml-public t)
                   (emacs-redisplay--ml-no-properties no-properties)
                   (emacs-redisplay--ml-face-first nil)
                   (emacs-redisplay--ml-element-number 0)
                   (emacs-redisplay--ml-call-depth 0)
                   (emacs-redisplay--ml-risky nil)
                   (emacs-redisplay--face-frame
                    (and (fboundp 'emacs-window-window-frame)
                         (emacs-window-window-frame win)))
                   (emacs-redisplay--ml-optimize-spans
                    (if (and emacs-redisplay--ml-optimize-spans
                             (emacs-redisplay--ml-position-format-p format buf))
                        nil
                      emacs-redisplay--ml-optimize-spans))
                   spans)
              (setq spans
                    (save-selected-window
                      ;; Keeping an already-selected window needs no
                      ;; select-window call.  save-selected-window still
                      ;; restores selection if the :eval form changes it.
                      (unless (eq win (emacs-window-selected-window))
                        (select-window win t))
                      (if (emacs-redisplay--standard-buffer-p buf)
                          (with-current-buffer buf
                            (let ((fast
                                   (and emacs-redisplay--ml-fast-public-eval
                                        (emacs-redisplay--ml-fast-public-eval-spans
                                         format buf base-face 80))))
                              (if fast
                                  (if no-properties
                                      (mapcar (lambda (span)
                                                (cons (substring-no-properties (car span))
                                                      (cdr span)))
                                              (aref fast 1))
                                    (aref fast 1))
                                (emacs-redisplay--ml-spans
                                 format buf base-face 80 0))))
                        (let ((nelisp-ec--current-buffer buf))
                          (emacs-redisplay--ml-spans format buf base-face 80 0)))))
              (mapconcat #'car spans ""))))))))

(defun emacs-redisplay--mode-line-format-to-string (format buffer)
  "Render mode/header line FORMAT for BUFFER using shared GNU constructs."
  (mapconcat #'car (emacs-redisplay--ml-spans format buffer nil 80 0) ""))

(defun emacs-redisplay-mode-line-spans (window width end)
  "Return WINDOW's mode line as (TEXT . REALIZED-FACE) spans.
WIDTH is its display width; END is the exclusive visible buffer position.
The lightweight TTY painter shares the full renderer's format semantics
without allocating one glyph structure for each terminal cell."
  (let* ((emacs-redisplay--face-frame
          (and (fboundp 'emacs-window-window-frame)
               (emacs-window-window-frame window)))
         (emacs-redisplay--mode-line-window window)
         (emacs-redisplay--mode-line-end end)
         (buffer (emacs-window-window-buffer window))
         (face (if (eq window (emacs-window-selected-window))
                   'mode-line 'mode-line-inactive))
         (format (emacs-redisplay--mode-line-format buffer window)))
    (if (equal format " %b ")
        ;; The legacy buffer default has one face and no dynamic fields.
        ;; Avoid parsing three spans on every key in that common case.
        (list (cons (concat " " (emacs-redisplay--buffer-name buffer) " ")
                    (emacs-redisplay-realize-face face)))
      ;; Escape expansion can produce a span per character.  Paint a whole
      ;; run with the same face in one backend operation, including runs
      ;; crossing format fields.  Keep distinct faces as separate runs.
      (let (runs)
        (dolist (span (emacs-redisplay--ml-spans format buffer face width 0))
          (unless (equal (car span) "")
            (if (and runs (equal (cdr span) (cdar runs)))
                (setcar (car runs) (concat (caar runs) (car span)))
              (push (cons (car span) (cdr span)) runs))))
        (mapcar (lambda (span)
                  (cons (car span) (emacs-redisplay-realize-face (cdr span))))
                (nreverse runs))))))

(defun emacs-redisplay--format-line-glyphs (format buffer width face &optional spans)
  "Render a fixed WIDTH mode/header line with base FACE and styled fields."
  (let* ((emacs-redisplay--face-resolution-key
          (or emacs-redisplay--face-resolution-key
              (emacs-redisplay--face-resolution-context-key)))
         (vec (make-vector (max 0 width) nil)) (col 0)
         (base (or (emacs-redisplay--face-resolve-spec face 0 nil)
                   (and (memq face '(mode-line mode-line-inactive)) '(:inverse-video t))))
         (realized (emacs-redisplay-realize-face base))
         (remaining (emacs-redisplay--expand-space-spans
                     (or spans (emacs-redisplay--ml-spans format buffer face width 0))
                     buffer)))
    ;; Render only cells that can fit.  Mode-line values may contain a long
    ;; propertized string even though the painter displays only WIDTH columns.
    (while (and remaining (< col width))
      (let* ((span (car remaining))
             (s (car span))
             (f (or (emacs-redisplay--face-resolve-spec (cdr span) 0 nil) base))
             (rf (emacs-redisplay-realize-face f))
             (i 0)
             (limit (length s)))
        (while (and (< i limit) (< col width))
          (let ((w (max 1 (emacs-redisplay--char-width (aref s i)))))
            (when (<= (+ col w) width)
              (aset vec col (emacs-redisplay--mint-glyph
                             :char (aref s i) :width w
                             :face (if (eq (cdr span) 'header-line) 'header-line f)
                             :realized-face rf
                             ;; A GUI frontend highlights the element under
                             ;; the mouse with this face (xdisp.c mouse-face).
                             :mouse-face (get-text-property i 'mouse-face s))))
            (setq col (+ col w)
                  i (1+ i))))
        (setq remaining (cdr remaining))))
    (while (< col width)
      (aset vec col (emacs-redisplay--mint-glyph
                     :char ?\s :width 1
                     :face base :realized-face realized))
      (setq col (1+ col)))
    vec))

(defun emacs-redisplay--mode-line-glyphs (buffer width)
  "Return BUFFER's fixed-width mode line, choosing its window's active face."
  (emacs-redisplay--format-line-glyphs
   (emacs-redisplay--mode-line-format buffer emacs-redisplay--mode-line-window) buffer width
   (if (or (null emacs-redisplay--mode-line-window)
           (eq emacs-redisplay--mode-line-window (emacs-window-selected-window)))
       'mode-line 'mode-line-inactive)))

(defun emacs-redisplay--header-line-glyphs (buffer width)
  "Return BUFFER's fixed-width header line with styled format fields."
  (emacs-redisplay--format-line-glyphs
   (emacs-redisplay--header-line-format buffer emacs-redisplay--mode-line-window) buffer width 'header-line))

;;; Phase 3.B.2 — overlay before-string / after-string emission

(defun emacs-redisplay--ovly-priority (overlay)
  "Return OVERLAY's numeric primary priority, defaulting to zero."
  (let ((p (emacs-redisplay--ovly-prop overlay 'priority)))
    (if (consp p) (or (car p) 0) (if (integerp p) p 0))))

(defun emacs-redisplay--overlays-with-before-string-at (overlays pos)
  "Return OVERLAYS that start exactly at POS and carry a non-empty
`before-string', sorted by priority ascending so that higher-priority
strings are emitted last (= closest to the buffer character).  Each
list element is a cons (OVERLAY . STRING)."
  (let (result)
    (dolist (ov overlays)
      (let ((bounds (emacs-redisplay--ovly-bounds ov))
            (str (emacs-redisplay--ovly-prop ov 'before-string)))
        (when (and bounds str (stringp str) (> (length str) 0)
                   (= (car bounds) pos))
          (push (cons ov str) result))))
    (sort result
          (lambda (a b)
            (< (emacs-redisplay--ovly-priority (car a))
               (emacs-redisplay--ovly-priority (car b)))))))

(defun emacs-redisplay--overlays-with-after-string-ending-at (overlays pos)
  "Return OVERLAYS whose exclusive end equals POS and carry a non-empty
`after-string', sorted by priority ascending so that higher-priority
strings are emitted last (= farther from the buffer character on the
right side, but consistent with Emacs ordering).  Each element is a
cons (OVERLAY . STRING)."
  (let (result)
    (dolist (ov overlays)
      (let ((bounds (emacs-redisplay--ovly-bounds ov))
            (str (emacs-redisplay--ovly-prop ov 'after-string)))
        (when (and bounds str (stringp str) (> (length str) 0)
                   (= (cdr bounds) pos))
          (push (cons ov str) result))))
    (sort result
          (lambda (a b)
            (< (emacs-redisplay--ovly-priority (car a))
               (emacs-redisplay--ovly-priority (car b)))))))

(defun emacs-redisplay--string-face-at (string idx fallback-face)
  "Return the effective face for STRING char at IDX.
If STRING has a `face' text-property at IDX, return that; otherwise
return FALLBACK-FACE (= the overlay's `face' property)."
  (let ((own (and (> (length string) idx)
                  (get-text-property idx 'face string))))
    (or own fallback-face)))

(defun emacs-redisplay--emit-overlay-string-untraced (str overlay used col width
                                                 anchor-pos)
  "Emit STRING as glyphs into USED starting at COL, clipped to WIDTH.
Each glyph receives the overlay's face (or the string's own face
text-property when present), and its `buf-pos' is set to ANCHOR-POS so
cursor positioning + diff hashing remain stable.  Returns the new COL
after emission (= COL when WIDTH is exhausted before any char)."
  (let* ((ov-face (emacs-redisplay--ovly-prop overlay 'face))
         (n (length str))
         (i 0)
         (overflow nil))
    (while (and (< i n) (not overflow))
      (let* ((ch (aref str i))
             (cw (emacs-redisplay--char-width ch))
             (cw* (max 1 (if (eq cw -1) 1 cw))))
        (cond
         ;; Skip embedded newlines / control chars cleanly: render as
         ;; a single space so the row stays well-formed (= MVP, no
         ;; multi-row before-string).
         ((or (eq ch ?\n) (eq cw -1))
          (when (< col width)
            (let* ((face (emacs-redisplay--string-face-at str i ov-face))
                   (g (emacs-redisplay--mint-glyph
                       :char ?\s
                       :face (emacs-redisplay--resolve-face face)
                       :realized-face (emacs-redisplay-realize-face face)
                       :face-id 0 :width 1
                       :buf-pos anchor-pos)))
              (aset used col g)
              (setq col (1+ col)))))
         (t
          (cond
           ((>= (+ col cw*) (1+ width))
            (setq overflow t))
           (t
            (let* ((face (emacs-redisplay--string-face-at str i ov-face))
                   (g (emacs-redisplay--mint-glyph
                       :char ch
                       :face (emacs-redisplay--resolve-face face)
                       :realized-face (emacs-redisplay-realize-face face)
                       :face-id 0 :width cw*
                       :buf-pos anchor-pos)))
              (aset used col g)
              (setq col (+ col cw*))))))))
      (setq i (1+ i)))
    col))


(defun emacs-redisplay--emit-overlay-string (str overlay used col width anchor-pos)
  "Emit an overlay string and account for its builder time when tracing."
  (emacs-redisplay--trace-builder-time 2
    (emacs-redisplay--emit-overlay-string-untraced
     str overlay used col width anchor-pos)))
(defun emacs-redisplay--emit-before-strings (overlays pos used col width)
  "Emit all overlay before-strings at POS and return the new COL."
  (let ((out col))
    (when overlays
      (dolist (entry (emacs-redisplay--overlays-with-before-string-at
                      overlays pos))
        (setq out (emacs-redisplay--emit-overlay-string
                   (cdr entry) (car entry) used out width pos))))
    out))

(defun emacs-redisplay--emit-after-strings (overlays pos used col width)
  "Emit all overlay after-strings ending at POS and return the new COL."
  (let ((out col))
    (when overlays
      (dolist (entry (emacs-redisplay--overlays-with-after-string-ending-at
                      overlays pos))
        (setq out (emacs-redisplay--emit-overlay-string
                   (cdr entry) (car entry) used out width pos))))
    out))

(defun emacs-redisplay--apply-overlay-face (glyph overlays pos)
  "Merge overlay face attributes (highest priority wins) into GLYPH.
An overlay `mouse-face' at POS likewise overrides the glyph's
text-property `mouse-face' by the same priority rule."
  (when overlays
    (let (best best-prio best-mface best-mface-prio)
      (dolist (ov overlays)
        (let* ((bounds (emacs-redisplay--ovly-bounds ov))
               (prio   (emacs-redisplay--ovly-priority ov))
               (face   (emacs-redisplay--ovly-prop ov 'face))
               (mface  (emacs-redisplay--ovly-prop ov 'mouse-face))
               (inside (and bounds
                            (<= (car bounds) pos)
                            (< pos (cdr bounds)))))
          (when (and inside face (or (null best) (emacs-redisplay--overlay-before-p ov best-prio)))
            (setq best face
                  best-prio ov))
          (when (and inside mface (or (null best-mface) (emacs-redisplay--overlay-before-p ov best-mface-prio)))
            (setq best-mface mface
                  best-mface-prio ov))))
      (when best-mface
        (setf (emacs-redisplay-glyph-mouse-face glyph) best-mface))
      (when best
        (let* ((existing (emacs-redisplay-glyph-face glyph))
               (resolved (emacs-redisplay--resolve-face best))
               ;; When upstream resolve returns nil (= face not yet
               ;; defined or no match for current backend) fall back to
               ;; the raw spec so the merge stays observable.
               (eff (or resolved best))
               (merged (if existing
                           (cond
                            ((listp existing) (cons eff existing))
                            (t (list eff existing)))
                         eff)))
          (setf (emacs-redisplay-glyph-face glyph) merged)
          ;; Phase 3.B.1: re-realize the merged spec into the SGR-
          ;; ready alist so the backend flush picks up the overlay
          ;; contribution without an extra realize call per row seg.
          (setf (emacs-redisplay-glyph-realized-face glyph)
                (emacs-redisplay-realize-face merged)))))))

(defvar emacs-redisplay--glyph-run-state nil
  "Resolved face and lazy pixel metrics shared by one property/overlay run.")

(defun emacs-redisplay--pixel-ascii-run-p (buffer)
  "Whether printable ASCII in BUFFER shares the generic monospace advance."
  (and emacs-redisplay--pixel-cell-width
       (boundp 'nelisp-gui-pango--default-monospace-p)
       (symbol-value 'nelisp-gui-pango--default-monospace-p)
       (not (and buffer (boundp 'face-remapping-alist)
                 (condition-case nil
                     (buffer-local-value 'face-remapping-alist buffer)
                   (error nil))))))

(defun emacs-redisplay--glyph-run-face-state (buffer position face overlays)
  "Resolve face and mouse-face once for a stable run beginning at POSITION."
  (let* ((effective-face (emacs-redisplay--region-face buffer position face))
         (glyph (emacs-redisplay--mint-glyph
                 :face (emacs-redisplay--resolve-face effective-face)
                 :realized-face (emacs-redisplay-realize-face effective-face)
                 :mouse-face (emacs-redisplay--text-property-at
                              position 'mouse-face buffer))))
    (emacs-redisplay--apply-overlay-face glyph overlays position)
    (vector (emacs-redisplay-glyph-face glyph)
            (emacs-redisplay-glyph-realized-face glyph)
            (emacs-redisplay-glyph-mouse-face glyph)
            (if (emacs-redisplay--pixel-ascii-run-p buffer)
                :unmeasured
              nil)
            nil)))

(defvar emacs-redisplay--pixel-variable-row-height-p)

(defvar emacs-redisplay--fallback-height-cache
  (cons nil (make-hash-table :test #'equal))
  "The face generation and the fallback font heights measured in it.")

(defun emacs-redisplay--fallback-font-height (family metrics)
  "Return the height of fallback FAMILY in a face with font METRICS.
Return nil when FAMILY is the face's own.  Each family and size is measured
once per face generation: a row of Japanese text asks for every character."
  (and family (not (equal family (car metrics)))
       (let ((cache emacs-redisplay--fallback-height-cache)
             (key (cons family (nth 1 metrics))))
         (unless (eql (car cache) emacs-redisplay--face-generation)
           (setcar cache emacs-redisplay--face-generation)
           (clrhash (cdr cache)))
         (let ((height (gethash key (cdr cache) 'emacs-redisplay--cache-miss)))
           (if (eq height 'emacs-redisplay--cache-miss)
               (puthash key
                        (condition-case nil
                            (emacs-frame-pixels-query
                             :font-height family (nth 1 metrics) 400 0)
                          (error nil))
                        (cdr cache))
             height)))))

(defun emacs-redisplay--make-text-glyph-1
    (char pos face display buffer overlays)
  "Build the glyph of `emacs-redisplay--make-text-glyph' from its inputs."
  (let* ((run-state emacs-redisplay--glyph-run-state)
         (g (emacs-redisplay--mint-glyph
             :char char :buf-pos pos
             :face (if run-state (aref run-state 0)
                     (emacs-redisplay--resolve-face
                      (emacs-redisplay--region-face buffer pos face)))
             :realized-face (if run-state (aref run-state 1)
                              (emacs-redisplay-realize-face
                               (emacs-redisplay--region-face buffer pos face)))
             :width (max 1 (if (and (integerp char) (<= ?\s char) (<= char ?~))
                               1
                             (emacs-redisplay--char-width char)))
             :display-spec display
             :mouse-face (if run-state (aref run-state 2)
                           (emacs-redisplay--text-property-at
                            pos 'mouse-face buffer)))))
    (unless run-state
      (emacs-redisplay--apply-overlay-face g overlays pos))
    (let* ((glyph-face (or (emacs-redisplay-glyph-face g) 'default))
           (run-pixel-font
            (and run-state (vectorp run-state) (> (length run-state) 4)
                 (integerp char) (<= ?\s char) (<= char ?~)
                 (or (eq (aref run-state 3) :unmeasured)
                     (eq (aref run-state 3) t))))
           (pixel-font
            (if run-pixel-font
                (if (eq (aref run-state 3) :unmeasured)
                    (let ((metric
                           (emacs-redisplay--measure-pixel-font
                            ?M glyph-face buffer)))
                      (aset run-state 3 t)
                      (aset run-state 4 metric)
                      metric)
                  (aref run-state 4))
              (emacs-redisplay--measure-pixel-font char glyph-face buffer))))
      (setf (emacs-redisplay-glyph-pixel-advance g) (car-safe pixel-font)
            (emacs-redisplay-glyph-pixel-family g) (cdr-safe pixel-font))
      (when emacs-redisplay--pixel-variable-row-height-p
        (let ((metrics (emacs-redisplay--pixel-face-metrics glyph-face buffer)))
          (when metrics
            (setf (emacs-redisplay-glyph-pixel-size g)
                  (unless (= (round nelisp-gui-pango--realized-font-size)
                             (nth 1 metrics))
                    (nth 1 metrics))
                  (emacs-redisplay-glyph-pixel-height g)
                  (or (emacs-redisplay--fallback-font-height
                       (cdr-safe pixel-font) metrics)
                      (nth 2 metrics)))))))
    g))

(defsubst emacs-redisplay--make-text-glyph
    (char pos face display buffer overlays)
  "Make a rendering glyph at POS, honoring text and overlay FACE.
Once a run has measured its font, printable ASCII needs no further lookup."
  (let ((run emacs-redisplay--glyph-run-state))
    (if (and run (eq (aref run 3) t)
             (integerp char) (<= ?\s char) (<= char ?~)
             (not emacs-redisplay--pixel-variable-row-height-p))
        (emacs-redisplay--mint-glyph
         :char char :buf-pos pos :face (aref run 0)
         :realized-face (aref run 1) :width 1 :display-spec display
         :mouse-face (aref run 2)
         :pixel-advance (car-safe (aref run 4))
         :pixel-family (cdr-safe (aref run 4)))
      (emacs-redisplay--make-text-glyph-1
       char pos face display buffer overlays))))

(defvar emacs-redisplay--pixel-variable-row-height-p nil)
(defvar emacs-redisplay--rebuild-pixel-face-cache nil)

(defun emacs-redisplay--face-height-spec (face buffer)
  "Return FACE's explicit height, resolving its specification in BUFFER."
  (let* ((plist (and face (emacs-redisplay--face-resolve-spec face 0 nil)))
         (value (and (listp plist) (plist-get plist :height))))
    (or (and (numberp value) value)
        (and (symbolp face) (fboundp 'face-attribute)
             (condition-case nil
                 (let ((height (face-attribute face :height
                                               (and (fboundp 'selected-frame)
                                                    (selected-frame)) nil)))
                   (and (numberp height) height))
               (error nil)))
        (and (eq face 'default) buffer
             (boundp 'face-remapping-alist)
             (let* ((remapping (condition-case nil
                                   (buffer-local-value 'face-remapping-alist buffer)
                                 (error nil)))
                    (entry (assq 'default remapping)) found)
               (dolist (spec (cdr entry))
                 (when (and (listp spec) (numberp (plist-get spec :height)))
                   (setq found (plist-get spec :height))))
               found)))))

(defvar emacs-redisplay--box-padding-cache nil
  "Box padding per face, as (TICK . TABLE) for the face change tick TICK.")

(defun emacs-redisplay--face-box-padding (face)
  "Return the top and bottom line width of FACE's box, or 0.
GNU adds it above and below the text of a box with a positive width.
Face attributes change only with `emacs-cc-xfaces-1-change-tick', so each
face is resolved once per tick; rows ask for every face they show."
  (let* ((tick (and (boundp 'emacs-cc-xfaces-1-change-tick)
                    emacs-cc-xfaces-1-change-tick))
         (cache (if (and emacs-redisplay--box-padding-cache
                         (eql (car emacs-redisplay--box-padding-cache) tick))
                    (cdr emacs-redisplay--box-padding-cache)
                  (cdr (setq emacs-redisplay--box-padding-cache
                             (cons tick (make-hash-table :test #'equal)))))))
    (or (gethash face cache)
        (puthash face (emacs-redisplay--face-box-padding-1 face) cache))))

(defun emacs-redisplay--face-box-padding-1 (face)
  "Compute FACE's box line width for `emacs-redisplay--face-box-padding'."
  (let* ((plist (and face (emacs-redisplay--face-resolve-spec face 0 nil)))
         (box (and (listp plist) (plist-get plist :box))))
    (when (and (null box) (symbolp face) face (fboundp 'face-attribute))
      (setq box (condition-case nil (face-attribute face :box nil t)
                  (error nil))))
    (cond
     ((or (null box) (eq box 'unspecified)) 0)
     ((integerp box) (max 0 box))
     ((consp box)
      (let ((width (if (keywordp (car box))
                       (if (plist-member box :line-width)
                           (plist-get box :line-width)
                         1)
                     box)))
        (cond ((integerp width) (max 0 width))
              ((and (consp width) (integerp (cdr width))) (max 0 (cdr width)))
              (t 0))))
     ;; t or a color: a one-pixel box.
     (t 1))))

(defun emacs-redisplay--face-height-deviates-p (face buffer default-height)
  "Whether FACE in BUFFER requests a height distinct from DEFAULT-HEIGHT."
  (let ((value (emacs-redisplay--face-height-spec face buffer)))
    (and value
         (if (floatp value)
             (/= value 1.0)
           (/= value default-height)))))

;; GNU gives a row the height of its tallest font, also of a fallback font.
(defvar emacs-redisplay--tall-fallback-cache nil
  "Cons of a font key and whether Japanese text is taller than that font.")

(defun emacs-redisplay--tall-fallback-kept-p ()
  "Return non-nil when the kept fallback-font answer still holds.
Compared item by item: building the key for each redisplay costs."
  (let ((kept (car emacs-redisplay--tall-fallback-cache)))
    (and kept
         (eq (car kept) (bound-and-true-p nelisp-gui-pango-font))
         (eql (nth 1 kept)
              (bound-and-true-p nelisp-gui-pango--realized-font-size))
         (eql (nth 2 kept) emacs-redisplay--face-generation))))

(defun emacs-redisplay--tall-fallback-p ()
  "Return non-nil when the fallback font of Japanese text makes rows taller."
  (progn
    (unless (emacs-redisplay--tall-fallback-kept-p)
      (let* ((key (emacs-redisplay--tall-fallback-key))
             (family (cdr-safe (emacs-redisplay--measure-cjk-pixel-font #x3042)))
             (size (nth 1 key)))
        (setq emacs-redisplay--tall-fallback-cache
              (cons key
                    (and family (numberp size)
                         (> (or (condition-case nil
                                    (emacs-frame-pixels-query
                                     :font-height family (float (floor size)) 400 0)
                                  (error nil))
                                0)
                            (emacs-frame-frame-char-height)))))))
    (cdr emacs-redisplay--tall-fallback-cache)))

(defun emacs-redisplay--ascii-buffer-p (buffer)
  "Return non-nil when live BUFFER holds only ASCII text."
  (and (bufferp buffer) (buffer-live-p buffer)
       (if (eq buffer (current-buffer))
           (= (position-bytes (point-max)) (point-max))
         (with-current-buffer buffer
           (= (position-bytes (point-max)) (point-max))))))

(defun emacs-redisplay--tall-fallback-text-p (buffer start end)
  "Return non-nil when BUFFER shows Japanese text from START to END in tall rows."
  (and (< start end)
       ;; ASCII text never needs the fallback font; do not ask for it.
       (not (emacs-redisplay--ascii-buffer-p buffer))
       ;; The answer for the font is kept; the text is searched only then.
       (emacs-redisplay--tall-fallback-p)
       (with-current-buffer buffer
         (save-excursion
           (goto-char start)
           (save-match-data
             (re-search-forward
              "[\u2e80-\u9fff\uac00-\ud7af\uf900-\ufaff\ufe30-\ufe4f\uff00-\uffef]"
              end t))))))

(defun emacs-redisplay--tall-fallback-key ()
  "Return what the answer of `emacs-redisplay--tall-fallback-p' depends on."
  (list (bound-and-true-p nelisp-gui-pango-font)
        (bound-and-true-p nelisp-gui-pango--realized-font-size)
        emacs-redisplay--face-generation))

(defun emacs-redisplay--buffer-variable-row-height-p (buffer start end overlays)
  "Return non-nil when visible BUFFER content has a non-default face height."
  (when (and emacs-redisplay--pixel-cell-width
             (emacs-redisplay--standard-buffer-p buffer)
             (fboundp 'face-attribute))
    (let* ((frame (selected-frame))
           (default-height (or (condition-case nil
                                   (face-attribute 'default :height frame nil)
                                 (error nil)) 0))
           (remapping (and (boundp 'face-remapping-alist)
                           (condition-case nil
                               (buffer-local-value 'face-remapping-alist buffer)
                             (error nil))))
           (default-map (assq 'default remapping))
           ;; Visible spans repeat a handful of faces; resolve each once.
           (seen nil)
           (deviates
            (lambda (face)
              (let ((cell (assq face seen)))
                (if cell (cdr cell)
                  (let ((value (or (emacs-redisplay--face-height-deviates-p
                                    face buffer default-height)
                                   (> (emacs-redisplay--face-box-padding face) 0))))
                    (push (cons face value) seen)
                    value)))))
           (position start)
           (found (emacs-redisplay--tall-fallback-text-p buffer start end)))
      (when default-map
        (dolist (spec (cdr default-map))
          (let ((height (and (listp spec) (plist-get spec :height))))
            (when (and (numberp height)
                       (emacs-redisplay--face-height-deviates-p
                        (list :height height) buffer default-height))
              (setq found t)))))
      (when (and (not found) (<= start end)
                 ;; Without text properties no text has a face of its own.
                 (not (emacs-redisplay--text-property-free-p buffer start end)))
        ;; A window's worth of lines shares the answers kept for the layout.
        (when (< (- end start) 16384)
          (with-current-buffer buffer
            (save-excursion
              (while (and (< position end) (not found))
                (goto-char position)
                (let ((to (or (search-forward "\n" end t) end)))
                  (dolist (span (emacs-redisplay--line-property-spans
                                 buffer position to))
                    (let ((face (plist-get (nth 2 span) 'face)))
                      (when (and face (funcall deviates face)) (setq found t))))
                  (setq position to))))))
        ;; Skip hidden text: a folded body can hold thousands of face runs.
        (let ((hidden (and (< position end)
                           (emacs-redisplay--hidden-overlay-ranges
                            buffer position end))))
          (while (and (< position end) (not found))
            (while (and hidden (<= (cdar hidden) position))
              (setq hidden (cdr hidden)))
            (setq position
                  (cond
                   ((and hidden (<= (caar hidden) position))
                    (min end (cdar hidden)))
                   ((and (get-text-property position 'invisible buffer)
                         (emacs-redisplay--invisible-at-p position buffer nil))
                    (or (next-single-property-change
                         position 'invisible buffer end) end))
                   (t
                    (when (funcall deviates
                                   (condition-case nil
                                       (get-text-property position 'face buffer)
                                     (error nil)))
                      (setq found t))
                    (or (next-single-property-change
                         position 'face buffer end) end)))))))
      (when (and (not found)
                 (or overlays
                     (not (emacs-redisplay--text-property-free-p
                           buffer start end))))
        (with-current-buffer buffer
          (when (emacs-redisplay--image-shown-p buffer start end overlays)
            (setq found t))))
      (when (and (not found) overlays)
        (dolist (overlay overlays)
          (when (emacs-redisplay--face-height-deviates-p
                 (emacs-redisplay--ovly-prop overlay 'face) buffer default-height)
            (setq found t))))
      found)))

(defun emacs-redisplay--pixel-face-metrics (face buffer)
  "Return (FAMILY SIZE ROW-HEIGHT) for FACE, cached during one rebuild."
  (when emacs-redisplay--pixel-variable-row-height-p
    (let* ((remapping (and buffer (boundp 'face-remapping-alist)
                           (condition-case nil
                               (buffer-local-value 'face-remapping-alist buffer)
                             (error nil))))
           (key (list face remapping))
           (cached (and emacs-redisplay--rebuild-pixel-face-cache
                        (gethash key emacs-redisplay--rebuild-pixel-face-cache
                                 'emacs-redisplay--cache-miss))))
      (if (and cached (not (eq cached 'emacs-redisplay--cache-miss)))
          cached
        (let* ((frame (selected-frame))
               (plist (and face (emacs-redisplay--face-resolve-spec face 0 nil)))
               (family (or (and (symbolp face) (fboundp 'face-attribute)
                                (let ((value (face-attribute face :family frame nil)))
                                  (and (stringp value) value)))
                           (and (listp plist) (plist-get plist :family))
                           (and (boundp 'nelisp-gui-pango-font) nelisp-gui-pango-font)))
               (base-height (or (and (fboundp 'face-attribute)
                                     (condition-case nil
                                         (face-attribute 'default :height frame nil)
                                       (error nil)))
                                113))
               (height-spec (or (and (listp plist) (plist-get plist :height))
                                (and (symbolp face) (fboundp 'face-attribute)
                                     (condition-case nil
                                         (let ((value (face-attribute face :height frame nil)))
                                           (and (numberp value) value))
                                       (error nil)))))
               (effective-height (cond ((floatp height-spec)
                                        (* base-height height-spec))
                                       ((and (numberp height-spec) (> height-spec 0))
                                        height-spec)
                                       (t base-height)))
               (default-map (and (eq face 'default) (assq 'default remapping)))
               (remap-height nil)
               (dpi (if (and (boundp 'nelisp-gui-pango-dpi)
                             (numberp nelisp-gui-pango-dpi))
                        nelisp-gui-pango-dpi 96))
               (size nil)
               (renderer-size (if (and (boundp 'nelisp-gui-pango--realized-font-size)
                                       (numberp nelisp-gui-pango--realized-font-size))
                                  nelisp-gui-pango--realized-font-size
                                (or (and (boundp 'nelisp-gui-pango-font-size)
                                         nelisp-gui-pango-font-size) 15)))
               (weight (or (and (symbolp face) (fboundp 'face-attribute)
                                (condition-case nil (face-attribute face :weight frame nil)
                                  (error nil)))
                           (and (listp plist) (plist-get plist :weight))))
               (slant (or (and (symbolp face) (fboundp 'face-attribute)
                               (condition-case nil (face-attribute face :slant frame nil)
                                 (error nil)))
                          (and (listp plist) (plist-get plist :slant))))
               (row-height nil))
          (when default-map
            (dolist (spec (cdr default-map))
              (let ((value (and (listp spec) (plist-get spec :height))))
                (when (numberp value) (setq remap-height value)))))
          (when remap-height
            (setq effective-height (if (floatp remap-height)
                                       (* effective-height remap-height)
                                     remap-height)))
          (setq size (max 1.0 (/ (* effective-height dpi) 720.0)))
          ;; GNU Emacs opens a font at whole pixels.
          (setq size (float (floor size)))
          (unless (= size (round renderer-size))
            (setq row-height
                  (or (condition-case nil
                          (emacs-frame-pixels-query
                           :font-height family size
                           (if (memq weight '(bold semi-bold extra-bold ultra-bold heavy black)) 700 400)
                           (if (memq slant '(italic oblique)) 2 0))
                        (error nil))
                      (max 1 (round (* (emacs-frame-frame-char-height frame)
                                       (/ (float size) (max 1.0 renderer-size)))))))
            (unless (/= row-height (emacs-frame-frame-char-height frame))
              (setq row-height nil)))
          (let ((padding (emacs-redisplay--face-box-padding face)))
            (when (> padding 0)
              (setq row-height (+ (or row-height (emacs-frame-frame-char-height frame))
                                  (* 2 padding)))))
          (let ((result (list family size row-height)))
            (when emacs-redisplay--rebuild-pixel-face-cache
              (puthash key result emacs-redisplay--rebuild-pixel-face-cache))
            result))))))

(defun emacs-redisplay--glyph-vector-pixel-height (glyphs default-height)
  "Return GLYPHS' tallest pixel height, or nil when it is DEFAULT-HEIGHT.
Images add to the row's ascent and descent separately, as in GNU."
  (let ((height default-height) (i 0) (ascent nil) (descent nil))
    (while (< i (length glyphs))
      (let* ((glyph (aref glyphs i))
             (glyph-height (and glyph (emacs-redisplay-glyph-pixel-height glyph)))
             (display (and glyph (emacs-redisplay-glyph-display-spec glyph))))
        (when glyph-height (setq height (max height glyph-height)))
        (when (and (eq (car-safe display) 'image)
                   emacs-redisplay--pixel-cell-width)
          (let ((metrics (emacs-redisplay--image-metrics display default-height)))
            (when metrics
              (unless ascent
                (setq ascent (emacs-redisplay--font-ascent)
                      descent (- default-height ascent)))
              (setq ascent (max ascent (nth 2 metrics))
                    descent (max descent
                                 (- (nth 1 metrics) (nth 2 metrics))))))))
      (setq i (1+ i)))
    (when ascent (setq height (max height (+ ascent descent))))
    (unless (= height default-height) height)))

(defun emacs-redisplay--entry-pixel-height (entry default-height)
  (or (and entry (emacs-redisplay--glyph-vector-pixel-height
                  (or (car entry) []) default-height))
      default-height))

(defun emacs-redisplay--entries-visible-pixel-count
    (entries default-count default-height limit &optional body-pixels)
  "Count visual ENTRIES starting within DEFAULT-COUNT default rows of pixels."
  (let ((capacity (or body-pixels (* default-count default-height)))
        (offset 0) (count 0))
    (while (and entries (< count limit) (< offset capacity))
      (setq offset (+ offset (emacs-redisplay--entry-pixel-height
                              (car entries) default-height))
            count (1+ count)
            entries (cdr entries)))
    count))

(defun emacs-redisplay--matrix-pixel-row-offsets (matrix default-height)
  "Compute cumulative text row offsets, or nil for the all-default fast path."
  (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
         (inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
         (height (length rows)) (offsets (make-vector height 0))
         (offset 0) (variable nil))
    (dotimes (i height)
      (let* ((input (and inputs (< i (length inputs)) (aref inputs i)))
             (mode (eq (car-safe input) :mode))
             (row (aref rows i))
             (row-height (or (emacs-redisplay-glyph-row-pixel-height row)
                             default-height)))
        (aset offsets i (if mode 0 offset))
        (unless mode
          (unless (= row-height default-height) (setq variable t))
          (setq offset (+ offset (- row-height default-height))))))
    (and variable offsets)))

(defun emacs-redisplay--matrix-visible-pixel-row-count
    (matrix default-count default-height)
  "Count rows in MATRIX whose top starts within its pixel viewport."
  (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
         (inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
         (capacity (* default-count default-height)) (offset 0) (count 0))
    (dotimes (i (length rows))
      (let* ((input (and inputs (< i (length inputs)) (aref inputs i)))
             (special (memq (car-safe input) '(:tab :header :mode)))
             (row (aref rows i))
             (height (or (emacs-redisplay-glyph-row-pixel-height row)
                         default-height)))
        (unless special
          (when (< offset capacity) (setq count (1+ count)))
          (setq offset (+ offset height)))))
    count))

(defun emacs-redisplay--matrix-scroll-start (matrix start row-offset)
  "Return MATRIX's source position ROW-OFFSET display rows from START."
  (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
         (inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
         (positions nil) (current 0) (found nil))
    (dotimes (i (length rows))
      (let* ((input (and inputs (< i (length inputs)) (aref inputs i)))
             (special (memq (car-safe input) '(:tab :header :mode)))
             (position (emacs-redisplay-glyph-row-start-pos (aref rows i))))
        (unless special
          (when (integerp position)
            (push position positions)
            (when (and (null found) (>= position start))
              (setq current (1- (length positions)) found t))))))
    (setq positions (nreverse positions))
    (when positions
      (let ((index (max 0 (+ current row-offset))))
        (and (< index (length positions)) (nth index positions))))))

(defvar emacs-redisplay--pixel-font-cache (make-hash-table :test 'equal)
  "Memo of `emacs-redisplay--measure-pixel-font' results.
Each lookup resolves face attributes and asks the GUI font backend; the
answer depends only on CHAR, FACE, the face generation and the GUI font
configuration, all of which are part of the key.")

(defvar emacs-redisplay--pixel-font-cache-key nil)
(defvar emacs-redisplay--pixel-font-cache-config-change-count 0)
(defvar emacs-redisplay--pixel-ascii-font-at-cache (make-hash-table :test 'equal))
(defconst emacs-redisplay--pixel-ascii-font-at-miss
  (make-symbol "pixel-ascii-font-at-miss"))
(defconst emacs-redisplay--pixel-ascii-font-at-no-result
  (make-symbol "pixel-ascii-font-at-no-result"))

(defun emacs-redisplay--measure-pixel-font (char &optional face buffer)
  "Return (ADVANCE . FAMILY) for CHAR from the active realized GUI font.
This is enabled only while a graphical pixel renderer builds its matrix;
all other redisplay paths retain their cell-based behavior.  Results are
memoized per face generation and font configuration.  Within one window
rebuild the configuration is fixed, so the rebuild cache answers a repeated
CHAR and FACE before the configuration is assembled."
  (when emacs-redisplay--pixel-cell-width
    (let* ((fast-key (and emacs-redisplay--rebuild-pixel-font-cache
                          (cons char face)))
           (fast (if fast-key
                     (gethash fast-key emacs-redisplay--rebuild-pixel-font-cache
                              'emacs-redisplay--cache-miss)
                   'emacs-redisplay--cache-miss)))
      (if (not (eq fast 'emacs-redisplay--cache-miss))
          fast
        (let ((value (emacs-redisplay--measure-pixel-font-config char face buffer)))
          (when fast-key
            (puthash fast-key value emacs-redisplay--rebuild-pixel-font-cache))
          value)))))

(defun emacs-redisplay--measure-pixel-font-config (char face buffer)
  "Measure CHAR in FACE through the configuration-keyed metric caches."
      (let* ((default-monospace
              (and (boundp 'nelisp-gui-pango--default-monospace-p)
                   (symbol-value 'nelisp-gui-pango--default-monospace-p)))
             (ascii-monospace
              (and default-monospace
                   (integerp char) (<= ?\s char) (<= char ?~)
                   (not (and buffer (boundp 'face-remapping-alist)
                             (condition-case nil
                                 (buffer-local-value 'face-remapping-alist buffer)
                               (error nil))))))
             (config (list emacs-redisplay--face-generation
                        (and (boundp 'emacs-cc-font-1--cache-generation)
                             emacs-cc-font-1--cache-generation)
                        (and (boundp 'nelisp-gui-pango--realized-font-size)
                             nelisp-gui-pango--realized-font-size)
                        (and buffer (boundp 'face-remapping-alist)
                             (condition-case nil
                                 (buffer-local-value 'face-remapping-alist buffer)
                               (error nil)))
                        emacs-redisplay--pixel-cell-width
                        (and (boundp 'nelisp-gui-pango-font) nelisp-gui-pango-font)
                        (and (boundp 'nelisp-gui-pango-font-size)
                             nelisp-gui-pango-font-size)
                        (and (boundp 'nelisp-gui-pango-dpi) nelisp-gui-pango-dpi)
                        default-monospace)))
      (unless (equal config emacs-redisplay--pixel-font-cache-key)
        (clrhash emacs-redisplay--pixel-font-cache)
        (clrhash emacs-redisplay--pixel-ascii-font-at-cache)
        (setq emacs-redisplay--pixel-font-cache-key config
              emacs-redisplay--pixel-font-cache-config-change-count
              (1+ emacs-redisplay--pixel-font-cache-config-change-count)))
      ;; A generic monospace default has one advance across printable ASCII.
      ;; Resolve it once from M per face; remapped faces keep exact per-char
      ;; font lookup.
      (let* ((metric-char (if ascii-monospace ?M char))
             ;; Keep the established ASCII cache key and lookup path.  Only
             ;; non-ASCII metrics need distinct entries per painted frame.
             (metric-frame
              (and (integerp metric-char) (>= metric-char #x2e80)
                   (or (and (boundp 'nelisp-gui-pango--painting-frame)
                            nelisp-gui-pango--painting-frame)
                       (and (fboundp 'selected-frame) (selected-frame)))))
             (key (if metric-frame (list metric-char face metric-frame)
                    (list metric-char face)))
             (rebuild-key key)
             (rebuild-cached
              (and emacs-redisplay--rebuild-pixel-font-cache
                   (gethash rebuild-key emacs-redisplay--rebuild-pixel-font-cache
                            'emacs-redisplay--cache-miss)))
             (cached (if (and emacs-redisplay--rebuild-pixel-font-cache
                              (not (eq rebuild-cached
                                       'emacs-redisplay--cache-miss)))
                         rebuild-cached
                       (gethash key emacs-redisplay--pixel-font-cache 'miss))))
        (if (not (eq cached 'miss))
            cached
          (let ((value (emacs-redisplay--measure-pixel-font-1
                        metric-char face buffer)))
            (when emacs-redisplay--rebuild-pixel-font-cache
              (puthash rebuild-key value emacs-redisplay--rebuild-pixel-font-cache))
            (puthash key value emacs-redisplay--pixel-font-cache)
            value)))))

(defun emacs-redisplay--measure-ascii-font-at (char family size frame)
  "Return cached numeric `font-at' metrics for printable ASCII CHAR.
The STRING form ignores face appearance.  FAMILY is the ambient renderer
family that the nested `font-at' call actually observes."
  (let* ((key (list family size char frame
                    (and (boundp 'nelisp-gui-pango--font-weight)
                         nelisp-gui-pango--font-weight)
                    (and (boundp 'nelisp-gui-pango--font-style)
                         nelisp-gui-pango--font-style)))
         (cached (gethash key emacs-redisplay--pixel-ascii-font-at-cache
                          emacs-redisplay--pixel-ascii-font-at-miss)))
    (if (not (eq cached emacs-redisplay--pixel-ascii-font-at-miss))
        (unless (eq cached emacs-redisplay--pixel-ascii-font-at-no-result)
          cached)
      (let* ((font (emacs-redisplay--trace-builder-time 0
                     (font-at 0 nil (string char))))
             (advance (and font (font-get font :advance)))
             (actual-family (and font (font-get font :family)))
             (value (if (and (numberp advance) (> advance 0)
                             (stringp actual-family))
                        (cons advance actual-family)
                      emacs-redisplay--pixel-ascii-font-at-no-result)))
        ;; This table owns only numeric metrics and keeps its size bounded.
        (when (>= (hash-table-count emacs-redisplay--pixel-ascii-font-at-cache)
                  1024)
          (clrhash emacs-redisplay--pixel-ascii-font-at-cache))
        (puthash key value emacs-redisplay--pixel-ascii-font-at-cache)
        (unless (eq value emacs-redisplay--pixel-ascii-font-at-no-result)
          value)))))

(defun emacs-redisplay--cjk-character-p (char)
  "Return non-nil for CJK and fullwidth characters handled by the GUI fallback."
  (and (integerp char)
       (or (<= #x2e80 char #x2fff) (<= #x3000 char #x303f)
           (<= #x3040 char #x30ff) (<= #x3100 char #x312f)
           (<= #x31a0 char #x31bf) (<= #x3400 char #x4dbf)
           (<= #x4e00 char #x9fff) (<= #xac00 char #xd7af)
           (<= #xf900 char #xfaff) (<= #xff01 char #xffef)
           (<= #x20000 char #x323af))))

(defun emacs-redisplay--cjk-face-default-font-attributes-p
    (face-plist renderer-family)
  "Whether FACE-PLIST keeps the family of the default font.
RENDERER-FAMILY is captured before temporarily binding the Pango font.
Weight and slant do not count: they leave the width of CJK glyphs as it is.
The caller measures at the height of the face."
  (let ((default-plist nil) (default-ready nil) (unset '(unspecified unspecified-fg unspecified-bg)))
    (catch 'different
      ;; Resolve default only when this face has a resolved font attribute.
      (dolist (attribute '(:family :width :foundry :font :fontset))
        (let ((value (plist-get face-plist attribute)))
          (unless (or (null value) (memq value unset))
            (unless default-ready
              (setq default-plist
                    (emacs-redisplay--face-resolve-spec 'default 0 nil)
                    default-ready t))
            (let ((default-value (plist-get default-plist attribute)))
              (when (memq default-value unset) (setq default-value nil))
              (when (and (null default-value) (eq attribute :family))
                (setq default-value renderer-family))
              (unless (equal value default-value)
                (throw 'different nil))))))
      t)))

(defun emacs-redisplay--measure-cjk-pixel-font (char)
  "Return CHAR's configured CJK fallback metric, or nil when unavailable."
  (when (fboundp 'emacs-cc-font-1--font-object-for-char)
    (let* ((script (and (fboundp 'nelisp-gui-pango--cjk-script)
                        (nelisp-gui-pango--cjk-script char)))
           (families
            (and script (fboundp 'nelisp-gui-pango--fontconfig-cjk-candidates)
                 (nelisp-gui-pango--fontconfig-cjk-candidates char script))))
      (or (emacs-redisplay--measure-cjk-pixel-font-candidates char families)
          (and script
               (fboundp 'nelisp-gui-pango--fontconfig-cjk-candidates)
               (emacs-redisplay--measure-cjk-pixel-font-candidates
                char (nelisp-gui-pango--fontconfig-cjk-candidates
                      char script t)))))))

(defun emacs-redisplay--measure-cjk-pixel-font-candidates (char candidates)
  "Return CHAR's metric from ordered CANDIDATES, if one covers it."
  (catch 'found
    (dolist (candidate candidates)
      (let* ((family (if (stringp candidate) candidate
                       (plist-get candidate :family)))
             (font (and (stringp candidate)
                        (fboundp 'nelisp-gui-pango--font-object-for-family-char)
                        (nelisp-gui-pango--font-object-for-family-char family char)))
             (candidate-metric
              (and (not (stringp candidate))
                   (or (plist-get candidate :explicit)
                       (and (= (or (plist-get candidate :weight) -1) 80)
                            (= (or (plist-get candidate :slant) -1) 0)
                            (= (or (plist-get candidate :width) -1) 100)))
                   (fboundp 'nelisp-gui-pango--fontconfig-candidate-advance)
                   (nelisp-gui-pango--fontconfig-candidate-advance candidate char)))
             (advance (or (and font (font-get font :advance))
                          (car-safe candidate-metric)))
             (actual-family (or (and font (font-get font :family))
                                (cdr-safe candidate-metric))))
        (when (and (numberp advance) (> advance 0)
                   (stringp actual-family) (string-equal family actual-family))
          (throw 'found (cons advance actual-family)))))))

(defun emacs-redisplay--measure-pixel-font-1 (char &optional face buffer)
  "Uncached body of `emacs-redisplay--measure-pixel-font'."
  (when (and emacs-redisplay--pixel-cell-width
             (integerp char) (>= char #x20) (/= char #x7f)
             (fboundp 'font-at) (fboundp 'font-get)
             (fboundp 'display-graphic-p)
             (condition-case nil (display-graphic-p (selected-frame))
               (error nil)))
    (condition-case nil
        (let* ((frame (selected-frame))
               (renderer-family nelisp-gui-pango-font)
               (face-plist (and face
                                (emacs-redisplay--face-resolve-spec face 0 nil)))
               (face-family
                (or (and face (symbolp face) (fboundp 'face-attribute)
                         (let ((value (face-attribute face :family frame nil)))
                           (and (stringp value) value)))
                    (plist-get face-plist :family)))
               (face-height
                (or (and face (symbolp face) (fboundp 'face-attribute)
                         (let ((value (face-attribute face :height frame nil)))
                           (and (numberp value) value)))
                    (plist-get face-plist :height)))
               (weight
                (or (and face (symbolp face) (fboundp 'face-attribute)
                         (face-attribute face :weight frame nil))
                    (plist-get face-plist :weight)))
               (slant
                (or (and face (symbolp face) (fboundp 'face-attribute)
                         (face-attribute face :slant frame nil))
                    (plist-get face-plist :slant)))
               (styled (or (memq weight '(bold semi-bold extra-bold ultra-bold heavy black))
                           (memq slant '(italic oblique))))
               ;; A face with a height is measured at it in every layout: the
               ;; answer is cached, and only a paint binds this variable.
               (emacs-redisplay--pixel-variable-row-height-p
                (or emacs-redisplay--pixel-variable-row-height-p
                    (and (numberp face-height)
                         (not (eql face-height
                                   (face-attribute 'default :height frame nil))))))
               (font-metrics (and emacs-redisplay--pixel-variable-row-height-p
                                  (emacs-redisplay--pixel-face-metrics face buffer)))
               (requested-family (or face-family
                                     (and font-metrics (car font-metrics))
                                     nelisp-gui-pango-font))
               (renderer-size (if (and (boundp 'nelisp-gui-pango--realized-font-size)
                                       (numberp nelisp-gui-pango--realized-font-size))
                                  nelisp-gui-pango--realized-font-size
                                nelisp-gui-pango-font-size))
               (size (or (and font-metrics (nth 1 font-metrics))
                         (if (and (numberp face-height) (> face-height 0)
                                  (boundp 'nelisp-gui-pango-dpi)
                                  (numberp nelisp-gui-pango-dpi))
                             (let ((pixels (/ (* face-height nelisp-gui-pango-dpi) 720.0)))
                               ;; The renderer keeps a fractional size, so a
                               ;; face of its height must not be rounded.
                               (if (< (abs (- pixels renderer-size)) 0.05)
                                   renderer-size
                                 (max 1 (round pixels))))
                           nelisp-gui-pango-font-size)))
               (face-advance
                (and font-metrics (/= size renderer-size)
                     (condition-case nil
                         (emacs-frame-pixels-query
                          :font-width requested-family size
                          (if (memq weight '(bold semi-bold extra-bold ultra-bold heavy black))
                              700 400)
                          (if (memq slant '(italic oblique)) 2 0))
                       (error nil))))
               (nelisp-gui-pango-font requested-family)
               (nelisp-gui-pango-font-size size)
               (cjk-character-p
                (and (>= char #x2e80)
                     (emacs-redisplay--cjk-character-p char)))
               (ascii-character-p
                (and (integerp char) (<= ?\s char) (<= char ?~)))
               (font-at-result
                (and (not face-advance) (not styled) (= size renderer-size)
                     (equal requested-family nelisp-gui-pango-font)
                     (if ascii-character-p
                         (emacs-redisplay--measure-ascii-font-at
                          char renderer-family size frame)
                       (emacs-redisplay--trace-builder-time 0
                         (font-at 0 nil (string char))))))
               (font (and font-at-result
                          (or (not cjk-character-p)
                              (equal (font-get font-at-result :family)
                                     requested-family))
                          font-at-result))
               (fontset-family
                (and cjk-character-p
                     (fboundp 'nelisp-gui-pango--cached-frame-fontset-rules)
                     (fboundp 'emacs-cc-fontset-1--family-for-char-in-rules)
                     (let ((rules
                            (condition-case nil
                                (nelisp-gui-pango--cached-frame-fontset-rules frame)
                              (error nil))))
                       (and rules
                            (emacs-cc-fontset-1--family-for-char-in-rules
                             char rules)))))
               (cjk-metric
                (and cjk-character-p
                     ;; Full-width glyphs are one em wide in every weight.
                     (or fontset-family
                         (and (null font)
                              (or (null face) (eq face 'default)
                                  (and (equal requested-family renderer-family)
                                       (emacs-redisplay--cjk-face-default-font-attributes-p
                                        face-plist renderer-family)))))
                     (emacs-redisplay--measure-cjk-pixel-font char)))
               ;; FACE-ADVANCE is the width of the face's own, Latin font.
               (advance (or (and face-advance (car-safe cjk-metric))
                            face-advance
                            (and fontset-family (car-safe cjk-metric))
                            (and font (if ascii-character-p
                                          (car-safe font)
                                        (font-get font :advance)))
                            (car-safe cjk-metric)))
               (family (or (and face-advance (cdr-safe cjk-metric))
                           (and face-advance requested-family)
                           (and fontset-family (cdr-safe cjk-metric))
                           (and font (if ascii-character-p
                                         (cdr-safe font)
                                       (font-get font :family)))
                           (cdr-safe cjk-metric))))
          (and (numberp advance) (> advance 0)
               (stringp family)
               (or (equal family requested-family) cjk-metric)
               ;; No answer for what the renderer draws without one: a named
               ;; family would make it switch fonts for every plain run.
               (not (and (null cjk-metric) (not face-advance) (not styled)
                         (equal family renderer-family) (= size renderer-size)
                         (eql advance nelisp-gui-pango-cell-width)))
               (cons advance family)))
      (error nil))))
(defvar emacs-redisplay--tab-line-start nil
  "Where the line being tokenized starts, or nil.
GNU Emacs measures tab stops from the left edge of the line prefix.")

(defun emacs-redisplay--tab-prefix-size (buffer)
  "Return (CELLS . PIXELS) of the prefix of the tokenized line in BUFFER."
  (let* ((start emacs-redisplay--tab-line-start)
         (prefix (and start
                      (let ((emacs-redisplay--tab-line-start nil)
                            (emacs-redisplay--token-pixel-x nil))
                        (emacs-redisplay--prefix-glyphs start buffer nil 1000)))))
    (if prefix
        (cons (apply #'+ (mapcar #'emacs-redisplay-glyph-width prefix))
              (if emacs-redisplay--pixel-cell-width
                  (emacs-redisplay--pixel-glyph-sequence-width
                   prefix emacs-redisplay--pixel-cell-width)
                0))
      '(0 . 0))))

(defun emacs-redisplay--tab-glyphs (pos face display buffer overlays col)
  "Return (GLYPHS . COLUMN) for a tab at POS that starts in column COL.
GLYPHS are the spaces up to the next tab stop, last one first."
  (let ((tab (max 1 emacs-redisplay-default-tab-width)) (out nil)
        (prefix (emacs-redisplay--tab-prefix-size buffer)))
    (if (and emacs-redisplay--token-pixel-x
             (numberp emacs-redisplay--pixel-cell-width)
             (> emacs-redisplay--pixel-cell-width 0))
        (let* ((space-glyph (emacs-redisplay--make-text-glyph
                             ?\s pos face display buffer overlays))
               (space-pixels (or (emacs-redisplay-glyph-pixel-advance space-glyph)
                                 emacs-redisplay--pixel-cell-width))
               (stop (* tab space-pixels))
               (advance (- stop (% (+ (cdr prefix) emacs-redisplay--token-pixel-x)
                                   stop))))
          ;; GNU xdisp advances to the next pixel tab stop, then skips
          ;; that stop if less than one font space remains.
          (when (< advance space-pixels)
            (setq advance (+ advance stop)))
          (let ((spaces (/ (+ advance space-pixels -1) space-pixels)))
            (dotimes (index spaces)
              (let ((glyph (if (= index (1- spaces)) space-glyph
                             (emacs-redisplay--make-text-glyph
                              ?\s pos face display buffer overlays))))
                (setf (emacs-redisplay-glyph-pixel-advance glyph)
                      (if (= index (1- spaces))
                          (- advance (* index space-pixels))
                        space-pixels))
                (push glyph out)))
            (setq col (+ col spaces)
                  emacs-redisplay--token-pixel-x
                  (+ emacs-redisplay--token-pixel-x advance))))
      (let ((spaces (- tab (% (+ (car prefix) col) tab))))
        (dotimes (_ spaces)
          (push (emacs-redisplay--make-text-glyph
                 ?\s pos face display buffer overlays) out))
        (setq col (+ col spaces))))
    (cons out col)))

(defun emacs-redisplay--display-image (display)
  "Return the image to draw for `display' property value DISPLAY, or nil."
  (and (fboundp 'emacs-cc-image-1-display-image)
       (emacs-cc-image-1-display-image display)))

(defun emacs-redisplay--font-ascent ()
  "Return the ascent of the default font in a pixel layout."
  (or (bound-and-true-p nelisp-gui-pango-baseline) 0))

(defun emacs-redisplay--image-metrics (image default-height)
  "Return the geometry of IMAGE in rows of DEFAULT-HEIGHT pixels."
  (let ((ascent (emacs-redisplay--font-ascent)))
    (emacs-cc-image-1-image-metrics
     image ascent (- default-height ascent) emacs-redisplay--pixel-cell-width)))

(defun emacs-redisplay--image-glyph (image pos face buffer overlays)
  "Return the one glyph that shows IMAGE at POS and advance the pixel column.
An image wider than the whole row is cut off at the row's width."
  (let* ((glyph (emacs-redisplay--make-text-glyph
                 ?\s pos face image buffer overlays))
         (width (car (emacs-redisplay--image-metrics
                      image (or (bound-and-true-p nelisp-gui-pango-line-height)
                                0))))
         (cell emacs-redisplay--pixel-cell-width))
    (when (and (numberp emacs-redisplay--pixel-row-capacity)
               (> emacs-redisplay--pixel-row-capacity 0))
      (setq width (min width (truncate emacs-redisplay--pixel-row-capacity))))
    (setf (emacs-redisplay-glyph-width glyph) (max 1 (ceiling width cell))
          (emacs-redisplay-glyph-pixel-advance glyph) width
          (emacs-redisplay-glyph-display-spec glyph) image)
    (when emacs-redisplay--token-pixel-x
      (setq emacs-redisplay--token-pixel-x
            (+ emacs-redisplay--token-pixel-x width)))
    glyph))

(defun emacs-redisplay--image-shown-p (buffer start end overlays)
  "Return non-nil when an image is displayed in BUFFER from START to END.
OVERLAYS are the overlays of that range, whose strings may hold images too."
  (let ((position start) (found nil))
    (while (and (< position end) (not found))
      (let ((value (get-text-property position 'display buffer)))
        (when (and value (emacs-redisplay--display-image value))
          (setq found t)))
      (setq position (or (next-single-property-change
                          position 'display buffer end)
                         end)))
    (dolist (overlay overlays)
      (let ((value (emacs-redisplay--ovly-prop overlay 'display)))
        (when (and value (emacs-redisplay--display-image value))
          (setq found t)))
      (dolist (property '(before-string after-string))
        (let ((string (emacs-redisplay--ovly-prop overlay property)))
          (when (stringp string)
            (let ((i 0))
              (while (< i (length string))
                (let ((value (get-text-property i 'display string)))
                  (when (and value (emacs-redisplay--display-image value))
                    (setq found t)))
                (setq i (next-single-property-change
                         i 'display string (length string)))))))))
    found))

(defun emacs-redisplay--string-tokens (string pos face display buffer overlays col)
  "Return (REVERSED-TOKENS . COLUMN) for a display STRING anchored at POS."
  (let ((out nil) (previous nil) (i 0))
    (while (< i (length string))
      (let* ((ch (aref string i))
             (image (and emacs-redisplay--pixel-cell-width
                         (let ((value (get-text-property i 'display string)))
                           (and value (emacs-redisplay--display-image value)))))
             (own-face (emacs-redisplay--string-face-at string i face))
             (display (if (and (eq display 'overlay-string)
                               (get-text-property i 'cursor string))
                          'overlay-cursor
                        display)))
        (cond
         (image
          (let ((glyph (emacs-redisplay--image-glyph
                        image pos own-face buffer overlays)))
            (push glyph out)
            (setq col (+ col (emacs-redisplay-glyph-width glyph))
                  previous nil
                  i (1- (next-single-property-change
                         i 'display string (length string))))))
         ((= ch ?\n)
          (push (cons 'newline pos) out)
          (setq col 0 previous nil)
          (when emacs-redisplay--token-pixel-x
            (setq emacs-redisplay--token-pixel-x 0)))
         ((and previous (emacs-redisplay--combining-mark-p ch))
          (setf (emacs-redisplay-glyph-composition previous)
                (append (emacs-redisplay-glyph-composition previous) (list ch))))
         ((= ch ?\t)
          (let ((tab (emacs-redisplay--tab-glyphs
                      pos own-face display buffer overlays col)))
            (setq out (append (car tab) out) col (cdr tab))))
         (t
          (setq previous (emacs-redisplay--make-text-glyph
                          ch pos own-face display buffer overlays))
          (push previous out)
          (setq col (+ col (emacs-redisplay-glyph-width previous)))
          (when emacs-redisplay--token-pixel-x
            (setq emacs-redisplay--token-pixel-x
                  (+ emacs-redisplay--token-pixel-x
                     (or (emacs-redisplay-glyph-pixel-advance previous)
                         (* (max 1 (emacs-redisplay-glyph-width previous))
                            emacs-redisplay--pixel-cell-width))))))))
      (setq i (1+ i)))
    (cons out col)))

(defun emacs-redisplay--reversed-token-pixel-width (tokens cell-width)
  "Return the pixel advance before the current position in reversed TOKENS."
  (when (and (numberp cell-width) (> cell-width 0))
    (let ((rest tokens) (pixels 0))
      (while (and rest (not (emacs-redisplay--token-newline-p (car rest))))
        (let ((glyph (car rest)))
          (when (emacs-redisplay-glyph-p glyph)
            (setq pixels
                  (+ pixels
                     (or (emacs-redisplay-glyph-pixel-advance glyph)
                         (* (max 1 (emacs-redisplay-glyph-width glyph))
                            cell-width)))))
          (setq rest (cdr rest))))
      pixels)))

(defun emacs-redisplay--overlay-string-events (overlays)
  "Index OVERLAYS' before/after strings by buffer position.
The three event lists at each position are nonempty after-strings, before-
strings, and empty-overlay after-strings, in the order redisplay emits them."
  (when overlays
    (let ((events (make-hash-table :test 'eql)))
      (dolist (overlay overlays)
        (let* ((bounds (emacs-redisplay--ovly-bounds overlay))
               (before (emacs-redisplay--ovly-prop overlay 'before-string))
               (after (emacs-redisplay--ovly-prop overlay 'after-string)))
          (when (and bounds (stringp before) (> (length before) 0))
            (let* ((position (car bounds))
                   (entry (or (gethash position events)
                              (vector nil nil nil))))
              (aset entry 1 (cons (cons overlay before) (aref entry 1)))
              (puthash position entry events)))
          (when (and bounds (stringp after) (> (length after) 0))
            (let* ((position (cdr bounds))
                   (entry (or (gethash position events)
                              (vector nil nil nil)))
                   (index (if (= (car bounds) (cdr bounds)) 2 0)))
              (aset entry index (cons (cons overlay after) (aref entry index)))
              (puthash position entry events)))))
      (maphash
       (lambda (_position entry)
         (dotimes (index 3)
           (aset entry index
                 (sort (nreverse (aref entry index))
                       (lambda (left right)
                         (< (emacs-redisplay--ovly-priority (car left))
                            (emacs-redisplay--ovly-priority (car right))))))))
       events)
      events)))

(defun emacs-redisplay--active-overlays-at (position buffer overlays)
  "Return the overlays from OVERLAYS active at POSITION in BUFFER."
  (when overlays
    (if (emacs-redisplay--standard-buffer-p buffer)
        (let ((active (if (eq (current-buffer) buffer)
                          (overlays-at position)
                        (with-current-buffer buffer (overlays-at position)))))
          ;; With a paint layer, OVERLAYS can omit face-only overlays that are
          ;; drawn after layout; keep them out of the glyph faces.
          (if emacs-redisplay--xcb-paint-overlay-layer
              (cl-remove-if-not (lambda (overlay) (memq overlay overlays)) active)
            active))
      (cl-loop for overlay in overlays
               for bounds = (emacs-redisplay--ovly-bounds overlay)
               when (and bounds (<= (car bounds) position)
                         (< position (cdr bounds)))
               collect overlay))))

(defun emacs-redisplay--display-overlay (active)
  "Return the overlay of ACTIVE whose `display' value wins, or nil."
  (let (winner best)
    (dolist (overlay active)
      (when (emacs-redisplay--ovly-prop overlay 'display)
        (let ((priority (emacs-redisplay--ovly-prop overlay 'priority)))
          (unless (numberp priority) (setq priority 0))
          (when (or (not winner) (> priority best))
            (setq winner overlay best priority)))))
    winner))

(defun emacs-redisplay--next-render-boundary (position limit buffer overlays)
  "Return the next character-property or overlay boundary in BUFFER."
  (let* ((property-change
          (cond
           ;; A facade buffer has no property-change search: every
           ;; character is its own run.
           ((not (emacs-redisplay--standard-buffer-p buffer)) (1+ position))
           ((fboundp 'next-char-property-change)
            (with-current-buffer buffer
              (next-char-property-change position limit)))))
         (overlay-change
          (cond
           ((and overlays (emacs-redisplay--standard-buffer-p buffer)
                 (fboundp 'next-overlay-change))
            (with-current-buffer buffer
              (next-overlay-change position)))
           (overlays
            (let ((next limit))
              (dolist (overlay overlays)
                (let ((bounds (emacs-redisplay--ovly-bounds overlay)))
                  (when bounds
                    (when (> (car bounds) position)
                      (setq next (min next (car bounds))))
                    (when (> (cdr bounds) position)
                      (setq next (min next (cdr bounds)))))))
              next))))
         (region-change
          (when (and (emacs-redisplay--standard-buffer-p buffer)
                     (emacs-redisplay--ml-local 'mark-active buffer nil)
                     (emacs-redisplay--ml-local 'transient-mark-mode buffer nil)
                     (or (null emacs-redisplay--mode-line-window)
                         (eq emacs-redisplay--mode-line-window
                             (emacs-window-selected-window))))
            (with-current-buffer buffer
              (let* ((mark (ignore-errors (mark t)))
                     (point (point))
                     (lower (and mark (min mark point)))
                     (upper (and mark (max mark point))))
                (cond ((and lower (> lower position)) lower)
                      ((and upper (> upper position)) upper))))))
         (next (min limit (or property-change limit)
                    (or overlay-change limit)
                    (or region-change limit))))
    (if (> next position) next (min limit (1+ position)))))

(defun emacs-redisplay--next-text-property-change
    (position property limit buffer)
  "Return the next text-only change of PROPERTY in BUFFER."
  (let ((next
         (and (emacs-redisplay--standard-buffer-p buffer)
              (fboundp 'next-single-property-change)
              (next-single-property-change position property buffer limit))))
    (if (and (integerp next) (> next position)) next (min limit (1+ position)))))

(defun emacs-redisplay--display-table-entry (table character)
  "Return TABLE's display mapping for CHARACTER, if one is defined."
  (let ((entry
         (cond
          ((and table (fboundp 'char-table-p) (char-table-p table))
           (aref table character))
          ((and (vectorp table) (< character (length table)))
           (aref table character))
          ((and (stringp table) (< character (length table)))
           (aref table character)))))
    (and entry (or (stringp entry) (vectorp entry)) entry)))

(defun emacs-redisplay--effective-display-table (buffer)
  "Return BUFFER's display table or the standard display table."
  (or (emacs-redisplay--ml-local 'buffer-display-table buffer nil)
      (and emacs-redisplay--xcb-window-p (boundp 'standard-display-table)
           standard-display-table)))

(defun emacs-redisplay--display-table-style (buffer)
  "Return the GUI display table and its mutation counters for BUFFER."
  (let ((table (emacs-redisplay--effective-display-table buffer)))
    (if (and emacs-redisplay--xcb-window-p table)
        (list table (and (boundp 'nelisp--chartab-lisp-epoch)
                         (symbol-value 'nelisp--chartab-lisp-epoch))
              (and (fboundp 'nelisp--char-table-epoch)
                   (nelisp--char-table-epoch)))
      table)))

(defun emacs-redisplay--ellipsis-tokens (pos buffer overlays col)
  "Return the tokens of the ellipsis for text hidden from POS in BUFFER.
As in GNU it looks like the character before POS, not like the hidden text.
OVERLAYS are the window's layout overlays; COL is the current column."
  (let* ((before (and (> pos (if (emacs-redisplay--standard-buffer-p buffer)
                                 (with-current-buffer buffer (point-min))
                               1))
                      (1- pos)))
         (emacs-redisplay--glyph-run-state nil)
         ;; Faces are resolved at the position, so lay it out there first.
         (laid (emacs-redisplay--string-tokens
                "..." (or before pos)
                (and before (emacs-redisplay--face-at before buffer)) nil buffer
                (and before (emacs-redisplay--active-overlays-at
                             before buffer overlays))
                col)))
    (dolist (glyph (car laid))
      (setf (emacs-redisplay-glyph-buf-pos glyph) pos))
    laid))

(defun emacs-redisplay--escapes-p ()
  "Non-nil if control characters and raw bytes show as escapes.
A terminal shows them as XCB windows do (xdisp.c get_next_display_element)."
  (or emacs-redisplay--xcb-window-p (not (display-graphic-p))))

(defun emacs-redisplay--control-escape (char caret &optional unibyte)
  "Return CHAR's GUI escape using CARET notation for C0 and DEL.
UNIBYTE means character codes 128 through 255 are raw bytes."
  (cond
   ((or (<= #x3fff80 char #x3fffff)
        (and unibyte (<= 128 char 255)))
    (format "\\%03o" (logand char #xff)))
   ((and (or (< char 32) (= char 127)) (/= char ?\t) (/= char ?\n))
    (if caret (string ?^ (logxor char 64)) (format "\\%03o" char)))))

(defvar emacs-redisplay--hidden-before-text nil
  "Visibility state of the text just before the text being tokenized.
Bound when a line is laid out alone: hidden text that began on an earlier
line has drawn its ellipsis there.")

(defun emacs-redisplay--display-tokens-current
    (text start buffer overlays &optional suppress-end-event)
  "Convert TEXT to glyph/newline tokens before choosing visual row breaks.
Visible characters are processed in runs bounded by property and overlay
changes.  Source positions remain absolute even when display text shrinks."
  (let* ((out nil) (i 0) (col 0) (previous nil)
         (hidden-before emacs-redisplay--hidden-before-text)
         (emacs-redisplay--tab-line-start
          (and (emacs-redisplay--standard-buffer-p buffer)
               (with-current-buffer buffer
                 (or (<= start (point-min)) (eq (char-before start) ?\n)))
               start))
         (emacs-redisplay--token-pixel-x
          (and (numberp emacs-redisplay--pixel-cell-width)
               (> emacs-redisplay--pixel-cell-width 0) 0))
         (n (length text))
         (limit (+ start (length text)))
         (display-table (emacs-redisplay--effective-display-table buffer))
         (caret (and (emacs-redisplay--escapes-p)
                     (emacs-redisplay--ml-local 'ctl-arrow buffer t)))
         (unibyte (and (emacs-redisplay--escapes-p)
                       (not (emacs-redisplay--ml-local
                             'enable-multibyte-characters buffer t))))
         (events (emacs-redisplay--overlay-string-events overlays))
         (event-positions
          (let (positions)
            (when events
              (maphash (lambda (position _event) (push position positions)) events))
            (vconcat (sort positions #'<))))
         (event-index 0)
         (iterations 0)
         (overlay-boundaries
          (emacs-redisplay--overlay-invisibility-boundaries overlays)))
    ;; Every outer pass must consume at least one source character, or the
    ;; end boundary.  A malformed display-width result must fail locally
    ;; instead of pinning redisplay in this token walk.
    (while (and (<= i n) (< iterations (+ n 2)))
      (setq iterations (1+ iterations))
      (let* ((pos (+ start i))
             (event (and events
                         (or (< i n) (not suppress-end-event))
                         (gethash pos events))))
        ;; Nonempty after-strings precede before-strings at a shared boundary;
        ;; empty overlays' after-strings follow their before-strings.
        (when event
          (dolist (entry (append (aref event 0) (aref event 1) (aref event 2)))
            (let ((laid (emacs-redisplay--string-tokens
                         (cdr entry) pos
                         (emacs-redisplay--ovly-prop (car entry) 'face)
                         'overlay-string buffer nil col)))
              (setq out (append (car laid) out) col (cdr laid)))))
        (while (and (< event-index (length event-positions))
                    (<= (aref event-positions event-index) pos))
          (setq event-index (1+ event-index)))
        (when (< i n)
          (let* ((active (emacs-redisplay--active-overlays-at
                          pos buffer overlays))
                 (hidden (emacs-redisplay--invisible-at-p pos buffer active)))
            (if hidden
                (progn
                  (when (and (eq hidden 2) (not hidden-before))
                    (let ((laid (emacs-redisplay--ellipsis-tokens
                                 pos buffer overlays col)))
                      (setq out (append (car laid) out) col (cdr laid))))
                  (setq hidden-before hidden)
                  ;; Jump over folded text directly to an invisible overlay or
                  ;; text-property edge.  Still visit string events inside the
                  ;; hidden range so overlay decorations keep their semantics.
                  (let* ((boundary
                          (emacs-redisplay--invisibility-boundary
                           pos buffer nil limit overlay-boundaries))
                         (next-event
                          (and (< event-index (length event-positions))
                               (aref event-positions event-index)))
                         (target (if (and next-event (< next-event boundary))
                                     next-event boundary)))
                    (when (and target (> target pos))
                      (setq i (1- (min n (- target start)))))))
              (let* ((run-limit
                  (emacs-redisplay--next-render-boundary
                   pos limit buffer overlays))
                 (run-limit-i (max (1+ i) (min n (- run-limit start))))
                 (ch (aref text i))
                 (face (emacs-redisplay--face-at pos buffer))
                 (covering (emacs-redisplay--display-overlay active))
                 (display (if covering
                              (emacs-redisplay--ovly-prop covering 'display)
                            (emacs-redisplay--text-property-at
                             pos 'display buffer)))
                 (spec (and display (emacs-redisplay--resolve-display display nil)))
                 (image (and display emacs-redisplay--pixel-cell-width
                             (emacs-redisplay--display-image display)))
                 (space (and display (not image)
                             (emacs-redisplay--space-display-width
                              spec col
                              (and emacs-redisplay--pixel-cell-width
                                   (emacs-redisplay--space-display-align-to-p spec)
                                   (emacs-redisplay--reversed-token-pixel-width
                                    out emacs-redisplay--pixel-cell-width))
                              emacs-redisplay--pixel-cell-width ch face)))
                 (replacement (and (not space)
                                   (emacs-redisplay--display-replacement-string spec))))
            (cond
             (hidden
              (when (and (eq hidden 2) (not hidden-before))
                (let ((laid (emacs-redisplay--ellipsis-tokens
                             pos buffer overlays col)))
                  (setq out (append (car laid) out) col (cdr laid))))
              (setq hidden-before hidden)
              ;; Folded Org bodies can span thousands of characters.  Skip
              ;; to the next property/overlay boundary instead of inspecting
              ;; every hidden character.
              (let ((boundary (emacs-redisplay--invisibility-boundary
                               pos buffer nil limit)))
                (when (and boundary (> boundary pos))
                  (setq i (1- (min n (- boundary start)))))))
             ((or image space (stringp replacement))
              ;; A replacement is emitted once for the whole contiguous
              ;; `display' run.  `next-single-property-change' avoids reading
              ;; the value at every covered position.
              (let* ((display-end
                      (if covering
                          (min limit (cdr (emacs-redisplay--ovly-bounds covering)))
                        (emacs-redisplay--next-text-property-change
                         pos 'display limit buffer)))
                     (end-index (max (1+ i)
                                     (min n (- display-end start))))
                     (space-width (if (consp space) (car space) space))
                     (space-pixel-width (and (consp space) (cdr space)))
                     (laid
                      (cond
                       (image
                        (let ((glyph (emacs-redisplay--image-glyph
                                      image pos face buffer active)))
                          (cons (list glyph)
                                (+ col (emacs-redisplay-glyph-width glyph)))))
                       (space
                          (let* ((glyph (emacs-redisplay--make-text-glyph
                                         ?\s pos face display buffer active))
                                 (pixel-advance
                                  (or space-pixel-width
                                      (emacs-redisplay-glyph-pixel-advance glyph)
                                      (and (numberp emacs-redisplay--pixel-cell-width)
                                           (> emacs-redisplay--pixel-cell-width 0)
                                           (* space-width
                                              emacs-redisplay--pixel-cell-width)))))
                            (setf (emacs-redisplay-glyph-width glyph) space-width
                                  (emacs-redisplay-glyph-pixel-advance glyph)
                                  pixel-advance)
                            (when emacs-redisplay--token-pixel-x
                              (setq emacs-redisplay--token-pixel-x
                                    (+ emacs-redisplay--token-pixel-x pixel-advance)))
                            (if (or emacs-redisplay--pixel-cell-width
                                    (< space-width 2))
                                (cons (list glyph) (+ col space-width))
                              ;; A terminal paints one cell per glyph.
                              (setf (emacs-redisplay-glyph-width glyph) 1)
                              (let ((blanks (list glyph)))
                                (dotimes (_ (1- space-width))
                                  (let ((blank (emacs-redisplay--make-text-glyph
                                                ?\s pos face display buffer active)))
                                    (setf (emacs-redisplay-glyph-width blank) 1)
                                    (push blank blanks)))
                                (cons blanks (+ col space-width))))))
                       (t
                        (emacs-redisplay--string-tokens
                         replacement pos face display buffer active col)))))
                (setq out (append (car laid) out) col (cdr laid)
                      i (1- end-index) hidden-before nil previous nil)))
             (t
              ;; Face, display and mouse-face resolution is constant throughout
              ;; this run.  The inner loop still emits one glyph per character,
              ;; but no longer repeats property lookups, overlay walks or face
              ;; realization for each glyph.
              (let ((run-state
                     (emacs-redisplay--glyph-run-face-state
                      buffer pos face active)))
                (let ((emacs-redisplay--glyph-run-state run-state))
                  (while (< i run-limit-i)
                    (let* ((char-pos (+ start i))
                           (char (aref text i))
                           (table-entry
                            (and display-table (/= char ?\n)
                                 (emacs-redisplay--display-table-entry
                                  display-table char)))
                           (escaped nil))
                      (cond
                       ((= char ?\n)
                        (push (list 'newline (1+ char-pos)
                                    (emacs-redisplay--region-face
                                     buffer char-pos face)) out)
                        (setq col 0 hidden-before nil previous nil)
                        (when emacs-redisplay--tab-line-start
                          (setq emacs-redisplay--tab-line-start (1+ char-pos)))
                        (when emacs-redisplay--token-pixel-x
                          (setq emacs-redisplay--token-pixel-x 0)))
                       ((and previous (or (< char ?\s) (> char ?~))
                             (emacs-redisplay--combining-mark-p char))
                        (setf (emacs-redisplay-glyph-composition previous)
                              (append (emacs-redisplay-glyph-composition previous)
                                      (list char)))
                        (setq hidden-before nil))
                       (table-entry
                        (let ((mapped (if (stringp table-entry)
                                          (append table-entry nil)
                                        (append table-entry nil)))
                              (last-glyph nil))
                          (dolist (mapped-char mapped)
                            ;; `whitespace-mode' shows a tab as a mark and a tab.
                            (when (eq mapped-char ?\t)
                              (let ((tab (emacs-redisplay--tab-glyphs
                                          char-pos face nil buffer active col)))
                                (setq out (append (car tab) out) col (cdr tab)
                                      previous nil hidden-before nil)))
                            (when (and (integerp mapped-char)
                                       (not (memq mapped-char '(?\n ?\t))))
                              (let ((glyph
                                     (emacs-redisplay--make-text-glyph
                                      mapped-char char-pos face nil buffer active)))
                                (push glyph out)
                                (setq col (+ col (emacs-redisplay-glyph-width glyph))
                                      previous glyph last-glyph glyph hidden-before nil)
                                (when emacs-redisplay--token-pixel-x
                                  (setq emacs-redisplay--token-pixel-x
                                        (+ emacs-redisplay--token-pixel-x
                                           (or (emacs-redisplay-glyph-pixel-advance glyph)
                                               (* (max 1 (emacs-redisplay-glyph-width glyph))
                                                  emacs-redisplay--pixel-cell-width))))))))
                          (unless last-glyph (setq previous nil))))
                       ((= char ?\t)
                        (let ((tab (emacs-redisplay--tab-glyphs
                                    char-pos face display buffer active col)))
                          (setq out (append (car tab) out) col (cdr tab)
                                previous nil hidden-before nil)))
                       ((and (or (< char 32) (= char 127) (>= char #x3fff80)
                                 (and unibyte (>= char 128)))
                             (emacs-redisplay--escapes-p)
                             (setq escaped (emacs-redisplay--control-escape
                                            char caret unibyte)))
                        (let* ((emacs-redisplay--glyph-run-state nil)
                               (laid (emacs-redisplay--string-tokens
                                      escaped char-pos (list 'escape-glyph face)
                                      nil buffer active col)))
                          (setq out (append (car laid) out) col (cdr laid)
                                previous (caar laid) hidden-before nil)))
                       (t
                        (let* ((glyph (emacs-redisplay--make-text-glyph
                                       char char-pos face display buffer active))
                               (columns (emacs-redisplay-glyph-width glyph)))
                          (push glyph out)
                          (setq col (+ col columns)
                                previous glyph hidden-before nil)
                          (when emacs-redisplay--token-pixel-x
                            (setq emacs-redisplay--token-pixel-x
                                  (+ emacs-redisplay--token-pixel-x
                                     (or (emacs-redisplay-glyph-pixel-advance glyph)
                                         (* columns emacs-redisplay--pixel-cell-width))))))))
                    (setq i (1+ i))))
                ;; The outer loop advances once after each boundary event.
                (setq i (1- run-limit-i))))))))))
      (setq i (1+ i))))
    (when (<= i n)
      (signal 'emacs-redisplay-error
              (list "Display token walk failed to advance" start i n)))
      (nreverse out)))

(defun emacs-redisplay--display-tokens
    (text start buffer overlays &optional suppress-end-event)
  "Convert TEXT to display tokens in BUFFER, binding it once for the scan."
  (if (and (emacs-redisplay--standard-buffer-p buffer)
           (not (eq (current-buffer) buffer)))
      (with-current-buffer buffer
        (emacs-redisplay--display-tokens-current
         text start buffer overlays suppress-end-event))
    (emacs-redisplay--display-tokens-current
     text start buffer overlays suppress-end-event)))

(defun emacs-redisplay--token-newline-p (token)
  "Non-nil for a source newline boundary TOKEN."
  (and (consp token) (eq (car token) 'newline)))

(defun emacs-redisplay--line-prefix-value (position buffer continuation)
  "Return the effective line or wrap prefix at POSITION in BUFFER."
  (let* ((property (if continuation 'wrap-prefix 'line-prefix))
         (value (emacs-redisplay--text-property-at position property buffer)))
    (or value (emacs-redisplay--ml-local property buffer nil))))

(defun emacs-redisplay--prefix-glyphs (position buffer continuation width)
  "Render a bounded prefix for POSITION, or nil when none applies."
  (if (not (and buffer (not (stringp buffer))))
      nil
    (let* ((value (emacs-redisplay--line-prefix-value position buffer continuation))
         (string (and (stringp value) value))
         (glyphs
          (cond
           (string
            (nreverse (car (emacs-redisplay--string-tokens
                            string position nil nil buffer nil 0))))
           ((and (consp value) (eq (car value) 'space))
            (let* ((space (emacs-redisplay--space-display-width
                           value 0 0 emacs-redisplay--pixel-cell-width ?\s nil))
                   (cells (if (consp space) (car space) space))
                   (pixels (and (consp space) (cdr space))))
              (when (numberp cells)
                (list (emacs-redisplay--mint-glyph
                       :char ?\s :width (max 1 cells) :buf-pos position
                       :display-spec value :pixel-advance pixels))))))))
    (when glyphs
      (let* ((limit (max 0 (- (emacs-redisplay--wrap-capacity width) 2)))
             (pixel-limit
              (and emacs-redisplay--pixel-cell-width
                   (max 0 (- (or (and (numberp emacs-redisplay--pixel-row-capacity)
                                     (> emacs-redisplay--pixel-row-capacity 0)
                                     emacs-redisplay--pixel-row-capacity)
                                (* (emacs-redisplay--wrap-capacity width)
                                   emacs-redisplay--pixel-cell-width))
                             (* 2 emacs-redisplay--pixel-cell-width)))))
             (used 0) (pixel-used 0) (out nil))
        ;; Keep room for a wide source glyph so an overlong prefix cannot
        ;; force empty continuation rows without advancing the source cursor.
        (dolist (glyph glyphs)
          ;; Prefix glyphs are visual decorations anchored at POSITION, not
          ;; source glyphs.  Leaving that position on the prefix would make
          ;; hit testing place the source cursor before the prefix.
          (setf (emacs-redisplay-glyph-buf-pos glyph) nil
                (emacs-redisplay-glyph-synthetic glyph) t)
          (let ((pixels (or (emacs-redisplay-glyph-pixel-advance glyph)
                            (and emacs-redisplay--pixel-cell-width
                                 (* (emacs-redisplay-glyph-width glyph)
                                    emacs-redisplay--pixel-cell-width)))))
          (when (and (<= (+ used (emacs-redisplay-glyph-width glyph)) limit)
                     (or (null pixel-limit)
                         (and pixels (<= (+ pixel-used pixels) pixel-limit))))
            (push glyph out)
            (setq used (+ used (emacs-redisplay-glyph-width glyph))
                  pixel-used (+ pixel-used (or pixels 0))))))
        (nreverse out))))))

(defun emacs-redisplay--window-xcb-p (window)
  "Whether WINDOW belongs to the shared XCB frame."
  (let ((frame (and (fboundp 'emacs-window-window-frame)
                    (condition-case nil
                        (emacs-window-window-frame window)
                      (error nil)))))
    (or (and frame (fboundp 'emacs-frame-p) (emacs-frame-p frame)
             (fboundp 'emacs-frame-backend)
             (eq (emacs-frame-backend frame) 'xcb))
        ;; The current XCB frontend still owns one implicit shared window
        ;; frame whose FRAME slot is the compatibility sentinel.
        (and (boundp 'nelisp-gui-frontend--xcb)
             nelisp-gui-frontend--xcb))))

(defun emacs-redisplay--mini-window-layout-supported-p (window)
  "Whether shared automatic mini-window layout applies to WINDOW."
  (or (emacs-redisplay--window-xcb-p window)
      ;; A terminal grows its echo area and minibuffer too.
      (and (not noninteractive)
           (fboundp 'display-graphic-p)
           (not (display-graphic-p)))
      (let* ((window-frame
              (and (fboundp 'emacs-window-window-frame)
                   (condition-case nil
                       (emacs-window-window-frame window)
                     (error nil))))
             (frame
              (if (eq window-frame 'emacs-window--default-frame)
                  (and (fboundp 'emacs-frame-selected-frame)
                       (condition-case nil
                           (emacs-frame-selected-frame)
                         (error nil)))
                window-frame)))
        (and frame (fboundp 'emacs-frame-p) (emacs-frame-p frame)
             (fboundp 'emacs-frame-backend)
             (eq (emacs-frame-backend frame) 'win32)))))

(defun emacs-redisplay--wrap-capacity (width)
  "Return source-cell capacity for WIDTH under the active display backend."
  (if emacs-redisplay-truncate-lines
      width
    (max 1 (- width (if emacs-redisplay--xcb-window-p 0 1)))))

(defun emacs-redisplay--partial-width-window-p (window width)
  "Whether WINDOW is narrower than its frame, using its own frame geometry."
  (let* ((owner (and (fboundp 'emacs-window-window-frame)
                     (condition-case nil
                         (emacs-window-window-frame window)
                       (error nil))))
         (frame (and (fboundp 'emacs-frame-window-frame)
                     (condition-case nil
                         (emacs-frame-window-frame owner)
                       (error nil))))
         (frame-width
          (and frame (fboundp 'emacs-frame-p) (emacs-frame-p frame)
               (fboundp 'emacs-frame-width)
               (emacs-frame-width frame))))
    (and (integerp frame-width) (> frame-width 0) (< width frame-width))))

(defun emacs-redisplay--truncate-partial-width-p (window width)
  "Whether WINDOW cuts lines although its buffer does not ask for it.
Honor `truncate-partial-width-windows' with GNU's nil/t/integer rules.  As in
GNU Emacs a window that is scrolled horizontally never wraps lines."
  (let ((setting (if (boundp 'truncate-partial-width-windows)
                     truncate-partial-width-windows
                   nil)))
    (or (> (emacs-redisplay--window-hscroll window) 0)
        (and setting
             (emacs-redisplay--partial-width-window-p window width)
             (if (integerp setting)
                 (< width setting)
               t)))))

(defun emacs-redisplay--glyph-list-vector (glyphs width &optional indicator)
  "Pack GLYPHS into cells, adding INDICATOR through any wrap-edge gap."
  (let* ((pixel-row-p (and emacs-redisplay--pixel-cell-width
                           emacs-redisplay--xcb-window-p))
         (glyph-capacity
          (if pixel-row-p
              (cl-loop for glyph in glyphs
                       sum (max 1 (emacs-redisplay--glyph-slot glyph width)))
            width))
         (vec (make-vector (max width glyph-capacity) nil))
         (col 0) (marker-added nil))
    (dolist (g glyphs)
      (let ((w (emacs-redisplay--glyph-slot g width)))
        (when (<= (+ col w) (length vec))
          (aset vec col g)
          (setq col (+ col w)))))
    (when (and pixel-row-p emacs-redisplay--pixel-truncation-glyph
               (eq indicator ?$))
      ;; Pixel rows can contain many narrow glyphs beyond nominal WIDTH.
      ;; Keep the measured truncation glyph in the shared row vector without
      ;; assigning it a buffer position or a hit-map cell.
      (let* ((metrics (emacs-redisplay--measure-pixel-font indicator 'default))
             (advance (or (car-safe metrics) emacs-redisplay--pixel-cell-width))
             (marker (emacs-redisplay--mint-glyph
                      :char indicator :width 1 :face 'default :synthetic t
                      :realized-face (emacs-redisplay-realize-face 'default)
                      :pixel-advance advance
                      :pixel-family (cdr-safe metrics)))
             (occupied (make-vector (1+ col) nil)))
        ;; GLYPH-CAPACITY reserves at least WIDTH cells for row padding.  The
        ;; special glyph belongs after occupied cells, not after that padding.
        (dotimes (i col) (aset occupied i (aref vec i)))
        (aset occupied col marker)
        (setq marker-added t
              vec occupied)))
      (when (and (not (and pixel-row-p emacs-redisplay--pixel-truncation-glyph
                           (eq indicator ?$)))
                 indicator)
        ;; A terminal shows its continuation and truncation glyphs in the
        ;; default face.
        (let ((face (if emacs-redisplay--xcb-window-p 'escape-glyph 'default)))
          (while (< col width)
            (aset vec col (emacs-redisplay--mint-glyph
                           :char indicator :width 1 :face face
                           :synthetic t
                           :realized-face (emacs-redisplay-realize-face face)))
            (setq col (1+ col)))))
    ;; Keep `used' as occupied cells; nil wide-glyph tails remain in the vector.
    (if (or marker-added (= col width)) vec
      (let ((out (make-vector col nil)))
        (dotimes (i col) (aset out i (aref vec i)))
        out))))

(defun emacs-redisplay--token-line-directions (tokens)
  "Return base directions for token paragraphs in TOKENS, including empties."
  (let ((direction emacs-redisplay--pixel-paragraph-direction)
        (directions nil) (previous-newline nil))
    (dolist (token tokens)
      (if (emacs-redisplay--token-newline-p token)
          (progn
            (push (or direction 'left-to-right) directions)
            ;; A single newline keeps the enclosing GNU bidi paragraph's
            ;; direction.  Adjacent newlines represent its blank separator.
            (when previous-newline (setq direction nil))
            (setq previous-newline t))
        (setq previous-newline nil)
        (when (and (null direction) (emacs-redisplay-glyph-p token))
          (let ((class (emacs-redisplay--char-bidi-class
                        (emacs-redisplay-glyph-char token))))
            (cond ((eq class 'L) (setq direction 'left-to-right))
                  ((memq class '(R AL)) (setq direction 'right-to-left)))))))
    (push (or direction 'left-to-right) directions)
    (nreverse directions)))

;;;; Horizontal scroll

(defvar emacs-redisplay--hscroll nil
  "Horizontal scroll of the window being laid out, or nil when it has none.
Otherwise a vector [COLUMNS START END OTHERS]: the line that starts in
START..END is scrolled by COLUMNS and every other line by OTHERS.  A nil START
means all lines.")

(defun emacs-redisplay--window-hscroll (window)
  "Return WINDOW's horizontal scroll in columns."
  (cond
   ;; Every paint asks several times; `window-hscroll' costs ten times this.
   ((emacs-window-p window)
    (or (cdr (assq 'ccore-hscroll (emacs-window-parameters window))) 0))
   ((fboundp 'window-hscroll)
    (condition-case nil (or (window-hscroll window) 0) (error 0)))
   (t 0)))

(defun emacs-redisplay--hscroll-state (window buffer)
  "Return the value of `emacs-redisplay--hscroll' for WINDOW showing BUFFER."
  (let ((columns (if emacs-redisplay-truncate-lines
                     (emacs-redisplay--window-hscroll window)
                   0)))
    (when (> columns 0)
      (if (and (emacs-redisplay--standard-buffer-p buffer)
               (eq (emacs-redisplay--ml-local 'auto-hscroll-mode buffer t)
                   'current-line)
               (fboundp 'emacs-window-builtins--visible-line-start))
          (with-current-buffer buffer
            (let* ((point (emacs-redisplay--hscroll-point window))
                   (start (emacs-window-builtins--visible-line-start point t)))
              (vector columns start
                      (or (emacs-redisplay--hscroll-line-end buffer start)
                          (1+ (point-max)))
                      (or (emacs-window-window-parameter window 'ccore-min-hscroll)
                          0))))
        (vector columns nil nil columns)))))

(defsubst emacs-redisplay--line-hscroll (position)
  "Return the scroll in columns of the line that starts at POSITION."
  (let ((state emacs-redisplay--hscroll))
    (cond ((null state) 0)
          ((or (null (aref state 1))
               (and (<= (aref state 1) position) (< position (aref state 2))))
           (aref state 0))
          (t (aref state 3)))))

(defun emacs-redisplay--hscroll-point (window)
  "Return the point of WINDOW; its buffer must be current."
  (max (point-min)
       (min (point-max)
            (if (eq window (emacs-window-selected-window))
                (point)
              (or (emacs-window-window-point window) (point))))))

(defun emacs-redisplay--hscroll-line-end (buffer start)
  "Return the start of the visible line after the one at START in BUFFER.
Return nil when that line ends the buffer without a newline."
  (let ((next (emacs-redisplay--move-by-visible-lines buffer start 1)))
    (and (integerp next) (> next start)
         (or (< next (point-max)) (eq (char-before next) ?\n))
         next)))

(defun emacs-redisplay--clip-left (glyph skip pixels)
  "Scroll GLYPH out of a row that still hides SKIP units at its left.
A unit is a pixel if PIXELS, else a column.  Return (SKIP . GLYPHS): the units
still to hide, and what is left of GLYPH.  GNU Emacs shows the right part of a
glyph cut by the edge; here blank space of that width keeps the rest in place.
In a terminal GNU Emacs shows a wide character that is cut as a whole."
  (let* ((columns (emacs-redisplay-glyph-width glyph))
         (advance (if pixels
                      (or (emacs-redisplay-glyph-pixel-advance glyph)
                          (* columns pixels))
                    columns)))
    (cond
     ((>= skip advance) (cons (- skip advance) nil))
     ((and (null pixels) (= columns 2)
           (not (memq (emacs-redisplay-glyph-char glyph) '(?\s ?\t))))
      (cons 0 (list glyph)))
     (t
      (let ((rest (- advance skip)) (glyphs nil))
        (dotimes (_ (if pixels 1 rest))
          (let ((blank (emacs-redisplay--copy-glyph-with-char glyph ?\s)))
            (setf (emacs-redisplay-glyph-width blank) 1)
            (when pixels
              (setf (emacs-redisplay-glyph-pixel-advance blank) rest))
            (push blank glyphs)))
        (cons 0 glyphs))))))

(defun emacs-redisplay--mark-left-truncation (vec)
  "Return the terminal row VEC, marked to show that text is hidden at its left.
A wide character at the edge is replaced by two marks."
  (let* ((first (and (> (length vec) 0) (aref vec 0)))
         (wide (and first (> (emacs-redisplay-glyph-width first) 1)))
         (mark (if first (emacs-redisplay--copy-glyph-with-char first ?$)
                 (emacs-redisplay--mint-glyph :char ?$ :width 1 :synthetic t))))
    (setf (emacs-redisplay-glyph-width mark) 1)
    (if (= (length vec) 0)
        (vector mark)
      (aset vec 0 mark)
      (when (and wide (> (length vec) 1)) (aset vec 1 mark))
      vec)))

(defvar emacs-redisplay--hscroll-checked nil
  "The window whose scroll the paint in progress has already checked.")

(declare-function emacs-window-builtins--scrolled-out-p "emacs-window-builtins")
(defvar emacs-redisplay--hscroll-pending nil
  "Column that the painted cursor must not reach, or nil if that is known.")

(defun emacs-redisplay--auto-hscroll (window &optional late)
  "Scroll WINDOW horizontally so that point is visible, as GNU Emacs does.
Return non-nil if the scroll changed.  This is `hscroll_window_tree' of
xdisp.c for text that runs from left to right: a scroll set by hand stays until
point moves.  With LATE, a line that fits as plain text is left to
`emacs-redisplay--late-hscroll' after the paint."
  (unless (eq window emacs-redisplay--hscroll-checked)
    (let ((buffer (emacs-window-window-buffer window)))
      (when (and (fboundp 'set-window-hscroll)
                 (fboundp 'emacs-window-builtins--auto-hscroll))
        ;; The current buffer is always a standard buffer.
        (cond ((eq buffer (current-buffer))
               (emacs-window-builtins--auto-hscroll window buffer late))
              ((emacs-redisplay--standard-buffer-p buffer)
               (with-current-buffer buffer
                 (emacs-window-builtins--auto-hscroll window buffer late))))))))

(defun emacs-redisplay--late-hscroll (handle window limit)
  "Scroll WINDOW if its painted cursor reaches column LIMIT.
Prefixes, display strings and large faces count here: the layout knows them.
Return non-nil if the scroll changed and HANDLE must paint again."
  (let* ((matrix (emacs-redisplay--get-matrix handle window))
         (cursor (and matrix (emacs-redisplay-glyph-matrix-cursor matrix)))
         (rows (and cursor (emacs-redisplay-glyph-matrix-rows matrix))))
    (unless (and cursor (< (cdr cursor) limit) (< (car cursor) (length rows))
                 ;; In a row of another height the columns are no cells.
                 (not (emacs-redisplay-glyph-row-pixel-height
                       (aref rows (car cursor)))))
      (let ((emacs-redisplay--hscroll-checked nil))
        (emacs-redisplay--auto-hscroll window)))))

(defun emacs-redisplay--line-end-cut-p (col width truncated pixel-capacity)
  "Non-nil if a truncated line of COL columns leaves no room for its end.
A terminal needs a column after the text for point, so a line exactly
WIDTH wide is cut too."
  (and emacs-redisplay-truncate-lines (not truncated) (not pixel-capacity)
       (not emacs-redisplay--xcb-window-p)
       (> width 0) (>= col width)))

(defun emacs-redisplay--token-rows (tokens start end width &optional buffer)
  "Wrap TOKENS into (GLYPHS START END CONTINUATION-P) visual rows.
Terminal continuation marks occupy the final column; XCB GUI rows use the
full text width and leave the continuation decoration to their fringe."
  (let* ((rows nil) (glyphs nil) (col 0) (pixel-col 0) (row-start start)
        (continuation nil) (truncated nil) (truncation-marker nil)
        (left-truncated nil) (right-truncated nil)
        (pixel-truncation-p
         (and emacs-redisplay--pixel-cell-width emacs-redisplay--xcb-window-p
              emacs-redisplay-truncate-lines
              emacs-redisplay--pixel-truncation-glyph))
        (directions (and pixel-truncation-p
                         (emacs-redisplay--token-line-directions tokens)))
        (remaining-directions (cdr directions))
        (paragraph-direction (or emacs-redisplay--pixel-paragraph-direction
                                 (car directions) 'left-to-right))
        (capacity (emacs-redisplay--wrap-capacity width))
        (pixel-capacity (and emacs-redisplay--pixel-cell-width
                             emacs-redisplay--xcb-window-p
                             (if (and (numberp emacs-redisplay--pixel-row-capacity)
                                      (> emacs-redisplay--pixel-row-capacity 0))
                                 emacs-redisplay--pixel-row-capacity
                               (* (emacs-redisplay--wrap-capacity width)
                                  emacs-redisplay--pixel-cell-width))))
        (truncation-reserve
         (and pixel-capacity
              (emacs-redisplay--pixel-row-truncation-reserve paragraph-direction)))
        (row-pixel-capacity
         (and pixel-capacity
              (max 1 (- pixel-capacity (or truncation-reserve 0)))))
         (skip-unit (and pixel-capacity emacs-redisplay--pixel-cell-width))
         ;; What the horizontal scroll still hides at the left of this line.
         (skip (* (emacs-redisplay--line-hscroll start) (or skip-unit 1)))
         (clip (lambda (line-glyphs)
                 (let ((kept nil))
                   (dolist (glyph line-glyphs)
                     (if (<= skip 0) (push glyph kept)
                       (let ((part (emacs-redisplay--clip-left glyph skip skip-unit)))
                         (setq skip (car part) left-truncated t)
                         (dolist (g (cdr part)) (push g kept)))))
                   (nreverse kept))))
         (initial-prefix (emacs-redisplay--prefix-glyphs start buffer nil width)))
    (when (> skip 0) (setq initial-prefix (funcall clip initial-prefix)))
    (setq glyphs (reverse initial-prefix)
          col (apply #'+ 0 (mapcar #'emacs-redisplay-glyph-width initial-prefix))
          pixel-col (if pixel-capacity
                        (emacs-redisplay--pixel-glyph-sequence-width
                         initial-prefix emacs-redisplay--pixel-cell-width)
                      0))
    (dolist (token tokens)
      (cond
       ((emacs-redisplay--token-newline-p token)
        ;; An empty line that is scrolled counts as cut too.
        (when (> skip 0) (setq left-truncated t))
        (when (emacs-redisplay--line-end-cut-p col width truncated pixel-capacity)
          (setq col (- col (emacs-redisplay-glyph-width (car glyphs)))
                glyphs (cdr glyphs)
                truncated t right-truncated t truncation-marker ?$))
        (let* ((next (if (integerp (cdr token)) (cdr token) (cadr token)))
               (face (and (consp (cdr token)) (nth 2 token)))
               (vec (emacs-redisplay--glyph-list-vector
                     (nreverse glyphs) width (and truncation-marker ?$))))
          (when (and face (not truncated) (< col width))
            (when (<= (length vec) col)
              (setq vec (vconcat vec (make-vector (1+ (- col (length vec))) nil))))
            (aset vec col (emacs-redisplay--mint-glyph
                           :char ?\s :width 1 :buf-pos (1- next) :face face
                           :realized-face (emacs-redisplay-realize-face face))))
          (when (and left-truncated (null pixel-capacity))
            (setq vec (emacs-redisplay--mark-left-truncation vec)))
          (push (append (list vec row-start next continuation nil nil nil
                              left-truncated right-truncated)) rows)
          (setq left-truncated nil
                skip (* (emacs-redisplay--line-hscroll next) (or skip-unit 1)))
          (let ((prefix (emacs-redisplay--prefix-glyphs next buffer nil width)))
            (when (> skip 0) (setq prefix (funcall clip prefix)))
            (setq glyphs (reverse prefix)
                  col (apply #'+ 0 (mapcar #'emacs-redisplay-glyph-width prefix))
                  pixel-col (if pixel-capacity
                                (emacs-redisplay--pixel-glyph-sequence-width
                                 prefix emacs-redisplay--pixel-cell-width)
                              0)))
          (setq row-start next continuation nil truncated nil
                right-truncated nil
                truncation-marker nil
                paragraph-direction (or (pop remaining-directions)
                                        emacs-redisplay--pixel-paragraph-direction
                                        'left-to-right)
                truncation-reserve
                (and pixel-capacity
                     (emacs-redisplay--pixel-row-truncation-reserve paragraph-direction))
                row-pixel-capacity
                (and pixel-capacity
                     (max 1 (- pixel-capacity (or truncation-reserve 0)))))))
       (truncated nil)
       ((and (> skip 0)
             (let ((part (emacs-redisplay--clip-left token skip skip-unit)))
               (setq skip (car part) left-truncated t)
               (dolist (g (cdr part))
                 (push g glyphs)
                 (setq col (+ col (emacs-redisplay-glyph-width g))
                       pixel-col (if pixel-capacity
                                     (+ pixel-col (emacs-redisplay-glyph-pixel-advance g))
                                   0)))
               t)))
       (t
        (let* ((advance (emacs-redisplay--glyph-slot token width))
              (pixel-advance
               (and pixel-capacity
                    (or (emacs-redisplay--glyph-slot token pixel-advance)
                        (* advance emacs-redisplay--pixel-cell-width))))
              (pos (or (emacs-redisplay--glyph-slot token buf-pos) row-start)))
          (when (if row-pixel-capacity
                    (> (+ pixel-col pixel-advance) row-pixel-capacity)
                  (> (+ col advance) capacity))
            (if emacs-redisplay-truncate-lines
                (progn
                  ;; Remove a glyph occupying the final column, including the
                  ;; first half of a wide glyph that spans that column.
                  (when (and (null pixel-capacity) (>= col width))
                    (setq col (- col (emacs-redisplay-glyph-width (car glyphs)))
                          glyphs (cdr glyphs)))
                  (setq truncated t
                        ;; GNU stores line-end clipping in the logical right
                        ;; flag for both normal and reversed rows.  Fringe
                        ;; selection maps that flag through row direction.
                        right-truncated t
                        truncation-marker
                        (or (and (null pixel-capacity) ?$)
                            truncation-reserve)))
              (let ((break-tail (and emacs-redisplay-word-wrap
                                     glyphs
                                     (or (< (emacs-redisplay-glyph-width token) 2)
                                         (memq (emacs-redisplay-glyph-char (car glyphs))
                                               '(?\s ?\t)))
                                     glyphs))
                    (carry nil))
                ;; The latest whitespace ends a word-wrapped row.  Move the
                ;; following word's glyphs intact; no terminal continuation
                ;; mark is needed at an ordinary word boundary.
                (while (and break-tail
                            (not (memq (emacs-redisplay-glyph-char
                                        (car break-tail)) '(?\s ?\t))))
                  (push (car break-tail) carry)
                  (setq break-tail (cdr break-tail)))
                ;; A space of the row's prefix is no break point: breaking
                ;; there would repeat the prefix without advancing.
                (when (and break-tail
                           (emacs-redisplay-glyph-synthetic (car break-tail))
                           (not (emacs-redisplay-glyph-buf-pos (car break-tail))))
                  (setq break-tail nil carry nil))
                (if break-tail
                    (progn
                      (push (list (emacs-redisplay--glyph-list-vector
                                   (nreverse break-tail) width)
                                  row-start
                                  (if carry (emacs-redisplay-glyph-buf-pos
                                             (car carry)) pos)
                                  continuation) rows)
                      (setq row-start (if carry
                                          (emacs-redisplay-glyph-buf-pos (car carry))
                                        pos)
                            col 0)
                      (setq pixel-col 0)
                      (dolist (g carry)
                        (let ((glyph-width (emacs-redisplay-glyph-width g)))
                          (setq col (+ col glyph-width)
                                pixel-col
                                (if pixel-capacity
                                    (+ pixel-col
                                       (or (emacs-redisplay-glyph-pixel-advance g)
                                           (* glyph-width emacs-redisplay--pixel-cell-width)))
                                  0))))
                      (let* ((prefix-position (if carry
                                                  (emacs-redisplay-glyph-buf-pos (car carry))
                                                pos))
                             (prefix (emacs-redisplay--prefix-glyphs
                                      prefix-position buffer t width))
                             (prefix-width (apply #'+ 0 (mapcar #'emacs-redisplay-glyph-width prefix))))
                        (setq glyphs (append (nreverse carry) (reverse prefix))
                              col (+ col prefix-width)
                              pixel-col (if pixel-capacity
                                            (+ pixel-col (emacs-redisplay--pixel-glyph-sequence-width
                                                         prefix emacs-redisplay--pixel-cell-width))
                                          0)
                              continuation t)))
                  (push (list (emacs-redisplay--glyph-list-vector
                               (nreverse glyphs) width
                               (and (not emacs-redisplay--xcb-window-p) ?\\))
                              row-start pos continuation) rows)
                  (let ((prefix (emacs-redisplay--prefix-glyphs pos buffer t width)))
                    (setq glyphs (reverse prefix)
                          col (apply #'+ 0 (mapcar #'emacs-redisplay-glyph-width prefix))
                          pixel-col (if pixel-capacity
                                        (emacs-redisplay--pixel-glyph-sequence-width
                                         prefix emacs-redisplay--pixel-cell-width)
                                      0)
                          row-start pos continuation t))))))
          (unless truncated
            (push token glyphs)
            (setq col (+ col advance)
                  pixel-col (if pixel-capacity
                                (+ pixel-col pixel-advance)
                              0)))))))
    (when (emacs-redisplay--line-end-cut-p col width truncated pixel-capacity)
      (setq glyphs (cdr glyphs)
            right-truncated t truncation-marker ?$))
    (push (append (list (let ((vec (emacs-redisplay--glyph-list-vector
                                    (nreverse glyphs) width
                                    (and truncation-marker ?$))))
                          (if (and left-truncated (null pixel-capacity))
                              (emacs-redisplay--mark-left-truncation vec)
                            vec))
                        row-start end continuation nil nil nil
                        left-truncated right-truncated)) rows)
    (nreverse rows)))

(defun emacs-redisplay--lay-out-line (line buffer-pos buffer overlays width)
  "Lay out LINE into cells, returning (GLYPHS . NEXT-SOURCE-POS).
This single-row query shares visibility and replacement-range semantics with
the window renderer.  Window wrapping happens after display-token creation."
  (let* ((tokens (emacs-redisplay--display-tokens line buffer-pos buffer overlays))
         (glyphs nil) (col 0) (overflow nil) (next (+ buffer-pos (length line))))
    (while (and tokens (not overflow))
      (let ((g (pop tokens)))
        (unless (emacs-redisplay--token-newline-p g)
          (if (> (+ col (emacs-redisplay-glyph-width g)) width)
              (setq overflow t next (emacs-redisplay-glyph-buf-pos g))
            (push g glyphs)
            (setq col (+ col (emacs-redisplay-glyph-width g)))))))
    (when (and overflow emacs-redisplay-truncate-lines (>= col width))
      (setq glyphs (cdr glyphs)))
    (cons (emacs-redisplay--glyph-list-vector
           (nreverse glyphs) width (and overflow emacs-redisplay-truncate-lines ?$))
          next)))

(defun emacs-redisplay--fill-row (row glyph-vec width buffer-pos end-pos)
  "Place GLYPH-VEC into ROW, padding to WIDTH with empty glyphs.
Updates ROW's used / hash / start-pos / end-pos and resets pos-delta."
  (let* ((old-vec (emacs-redisplay-glyph-row-glyphs row))
         (old-used (emacs-redisplay-glyph-row-used row))
         (n (length glyph-vec))
         (size (max width n))
         (vec (if (= (length old-vec) size) old-vec (make-vector size nil))))
    (unless (eq vec old-vec)
      (setf (emacs-redisplay-glyph-row-glyphs row) vec))
    (dotimes (i (min size (max n old-used)))
      (aset vec i
            (if (< i n)
                (aref glyph-vec i)
              nil)))
    (setf (emacs-redisplay-glyph-row-used row) n
          (emacs-redisplay-glyph-row-start-pos row) buffer-pos
          (emacs-redisplay-glyph-row-end-pos row) end-pos
          (emacs-redisplay-glyph-row-pos-delta row) 0
          (emacs-redisplay-glyph-row-left-truncated-p row) nil
          (emacs-redisplay-glyph-row-right-truncated-p row) nil
          (emacs-redisplay-glyph-row-resolved-levels row) nil
          (emacs-redisplay-glyph-row-hash row)
          (emacs-redisplay--row-hash vec n))
    (emacs-redisplay--set-mode-line-row-damage row nil)))

(defun emacs-redisplay--clear-row (row)
  "Reset ROW to empty (all spaces, used = 0)."
  (let ((vec (emacs-redisplay-glyph-row-glyphs row)))
    (dotimes (i (length vec))
      (aset vec i nil))
    (setf (emacs-redisplay-glyph-row-used row) 0
          (emacs-redisplay-glyph-row-start-pos row) nil
          (emacs-redisplay-glyph-row-end-pos row) nil
          (emacs-redisplay-glyph-row-pos-delta row) 0
          (emacs-redisplay-glyph-row-left-truncated-p row) nil
          (emacs-redisplay-glyph-row-right-truncated-p row) nil
          (emacs-redisplay-glyph-row-hash row) 0
          (emacs-redisplay-glyph-row-resolved-levels row) nil)
    (emacs-redisplay--set-mode-line-row-damage row nil)))

(defun emacs-redisplay--split-into-lines (text)
  "Split TEXT into a list of (LINE . NEWLINE-CONSUMED-COUNT) cons cells.
TEXT is consumed sequentially: each non-newline segment becomes one
LINE.  NEWLINE-CONSUMED-COUNT is 1 if a newline immediately followed
the segment, 0 if at end-of-text."
  (let ((result nil)
        (start 0)
        (n (length text)))
    (while (< start n)
      (let ((nl (cl-position ?\n text :start start)))
        (cond
         (nl
          (push (cons (substring text start nl) 1) result)
          (setq start (1+ nl)))
         (t
          (push (cons (substring text start) 0) result)
          (setq start n)))))
    (when (and (> n 0)
               (= (aref text (1- n)) ?\n))
      ;; Trailing newline → one more empty row.
      (push (cons "" 0) result))
    (when (zerop n)
      (push (cons "" 0) result))
    (nreverse result)))

(defvar emacs-redisplay-word-wrap nil
  "If non-nil, wrapped lines break at word boundaries (whitespace) rather
than at exact column boundaries, mirroring Emacs `word-wrap' /
`visual-line-mode'.  Only consulted when `emacs-redisplay-truncate-lines' is
nil (Doc 06 E1).")

(defun emacs-redisplay--wrap-line-segments (line width &optional wrap-words)
  "Split LINE into a list of substrings, each occupying at most WIDTH display
columns (TAB- and CJK-width aware).  Char-wrap by default; with WRAP-WORDS
non-nil, break at the last whitespace that fits rather than mid-word (falling
back to char-wrap for a word longer than WIDTH).  A LINE that already fits
within WIDTH returns a one-element list (Doc 06 E1)."
  (let ((n (length line))
        (rd-tab (max 1 emacs-redisplay-default-tab-width)))
    (if (or (<= width 0) (= n 0))
        (list line)
      (let ((segs nil) (seg-start 0) (i 0) (col 0))
        (while (< i n)
          (let* ((ch (aref line i))
                 (cw (emacs-redisplay--char-width ch))
                 (adv (if (eq cw -1)
                          (- (* (1+ (/ col rd-tab)) rd-tab) col)
                        (max 1 cw))))
            (if (<= (+ col adv) width)
                ;; Fits on the current visual row.
                (setq col (+ col adv) i (1+ i))
              ;; Overflow: cut a segment ending before char I.
              (let ((cut i))
                ;; Word-wrap: only back up to the last fitting whitespace when
                ;; the char-wrap boundary would split a word — i.e. both sides
                ;; of the boundary are non-whitespace.  If either side is
                ;; whitespace the char-wrap cut is already a clean break.
                (when (and wrap-words (> i seg-start)
                           (not (memq (aref line i) '(?\s ?\t)))
                           (not (memq (aref line (1- i)) '(?\s ?\t))))
                  (let ((j (1- i)) (space nil))
                    (while (and (>= j seg-start) (not space))
                      (when (memq (aref line j) '(?\s ?\t))
                        (setq space j))
                      (setq j (1- j)))
                    (when space (setq cut (1+ space)))))
                ;; Never emit an empty segment (word/char wider than WIDTH).
                (when (<= cut seg-start) (setq cut (1+ seg-start)))
                (push (substring line seg-start cut) segs)
                (setq seg-start cut i cut col 0)))))
        (push (substring line seg-start) segs)
        (nreverse segs)))))

(defun emacs-redisplay--split-into-visual-lines (text width)
  "Like `emacs-redisplay--split-into-lines', but when
`emacs-redisplay-truncate-lines' is nil expand each over-WIDTH logical line
into several visual rows.  Returns a list of (LINE NL-CONSUMED CONTINUATION-P)
3-element lists; CONTINUATION-P is non-nil for visual rows that continue the
previous row of the same logical line (Doc 06 E1)."
  (let ((logical (emacs-redisplay--split-into-lines text))
        (out nil))
    (dolist (entry logical)
      (let ((line (car entry)) (nl (cdr entry)))
        (if emacs-redisplay-truncate-lines
            (push (list line nl nil) out)
          (let ((segs (emacs-redisplay--wrap-line-segments
                       line width emacs-redisplay-word-wrap)))
            (if (= (length segs) 1)
                (push (list line nl nil) out)
              (let ((k 0) (m (length segs)))
                (dolist (seg segs)
                  (push (list seg (if (= k (1- m)) nl 0) (> k 0)) out)
                  (setq k (1+ k)))))))))
    (nreverse out)))

;;; B. redisplay drivers

(defun emacs-redisplay--pixel-default-face-signature ()
  "Return the active GUI default-face font attributes during pixel redisplay."
  (when (and emacs-redisplay--pixel-cell-width
             (fboundp 'selected-frame) (fboundp 'face-attribute))
    (let ((frame (selected-frame)))
      (mapcar (lambda (attribute)
                (condition-case nil
                    (face-attribute 'default attribute frame nil)
                  (error nil)))
              '(:family :height :weight :slant)))))

(defun emacs-redisplay--tab-line-spans (window buffer width)
  "Return a tagged tab-line layout for WINDOW, when it has a tab line."
  (when (and (emacs-redisplay--escapes-p)
             (> (emacs-window--tab-line-rows window) 0))
    (let ((format (or (emacs-window-window-parameter window 'tab-line-format)
                      (emacs-redisplay--ml-local 'tab-line-format buffer nil)))
          (emacs-redisplay--mode-line-window window))
      ;; GNU's tab-line functions use the displayed window's history,
      ;; including when that window is not selected.
      (cons :tab
            (with-selected-window window
              (emacs-redisplay--ml-spans format buffer 'tab-line width 0))))))

(defun emacs-redisplay--tab-line-glyphs (spans buffer width)
  "Build GUI tab glyphs from SPANS, retaining their face font and box."
  (let ((glyphs (emacs-redisplay--format-line-glyph-spans
                 buffer width 'tab-line spans))
        (emacs-redisplay--pixel-variable-row-height-p t)
        (metrics-by-face (make-hash-table :test #'equal))
        (capacity (* width (or emacs-redisplay--pixel-cell-width 1)))
        (used 0))
    ;; A terminal row has no metrics to measure.
    (dotimes (column (if emacs-redisplay--xcb-window-p (length glyphs) 0))
      (let ((glyph (aref glyphs column)))
        (when glyph
          ;; The formatted-line cache shares glyphs with other windows.
          (setq glyph (emacs-redisplay--copy-glyph-with-char
                       glyph (emacs-redisplay-glyph-char glyph)))
          (aset glyphs column glyph)
          (let* ((face (emacs-redisplay-glyph-face glyph))
                 (data
                  (or (gethash face metrics-by-face)
                      (let* ((metrics (emacs-redisplay--pixel-face-metrics face buffer))
                             (attributes (emacs-redisplay--face-resolve-spec face 0 nil))
                             (box (plist-get attributes :box))
                             (edges (if (consp box) (plist-get box :line-width) box))
                             (vertical (if (consp edges) (cdr edges) edges))
                             (padding (if (integerp vertical) (max 0 vertical) 0)))
                        (puthash face (list metrics box padding) metrics-by-face))))
                 (metrics (car data))
                 (box (cadr data))
                 (padding (nth 2 data))
                 (advance (emacs-redisplay--measure-pixel-font
                           (emacs-redisplay-glyph-char glyph) face buffer)))
            (setq used (+ used (or (car-safe advance)
                                  (* (emacs-redisplay-glyph-width glyph)
                                     (or emacs-redisplay--pixel-cell-width 1)))))
            (when (> used capacity)
              (aset glyphs column nil))
            (setf (emacs-redisplay-glyph-pixel-family glyph)
                  (or (car metrics) (cdr-safe advance))
                  (emacs-redisplay-glyph-pixel-size glyph) (nth 1 metrics)
                  (emacs-redisplay-glyph-pixel-advance glyph) (car-safe advance)
                  (emacs-redisplay-glyph-pixel-height glyph)
                  (or (nth 2 metrics) (+ (emacs-frame-frame-char-height)
                                         (* 2 padding))))
            (when box
              (push (cons :box box) (emacs-redisplay-glyph-realized-face glyph)))))))
    glyphs))


(defun emacs-redisplay--visible-overlay-fingerprint (buffer start end)
  "Snapshot overlays whose state is represented in the matrix."
  (when (and (emacs-redisplay--standard-buffer-p buffer)
             (integerp start) (integerp end) (<= start end))
    (if emacs-redisplay--xcb-paint-overlay-layer
        (let ((partition (emacs-redisplay--split-xcb-overlays
                          start (1+ end) buffer t)))
          (when (eq emacs-redisplay--xcb-paint-overlay-snapshot :capture)
            (setq emacs-redisplay--xcb-paint-overlay-snapshot (cdr partition)))
          (car partition))
      (mapcar #'emacs-redisplay--overlay-snapshot
              (emacs-redisplay--overlays-in start (1+ end) buffer)))))

(defun emacs-redisplay--overlay-snapshot (overlay)
  "Return OVERLAY's bounds and a copy of its properties."
  (list (overlay-start overlay) (overlay-end overlay)
        (emacs-redisplay--copy-property-list (overlay-properties overlay))))

(defun emacs-redisplay--copy-property-list (properties)
  "Return overlay PROPERTIES in a form that later changes cannot alter.
PROPERTIES must be a fresh list, as `overlay-properties' returns it."
  (let ((rest properties))
    (while (and rest (atom (car rest)))
      (setq rest (cdr rest)))
    (if rest (copy-tree properties) properties)))

(defun emacs-redisplay--snapshot-fingerprint (window buffer width height &optional defer-lines)
  "Cheap fingerprint of inputs that affect WINDOW's glyph-matrix output.
Two consecutive redisplays with `equal' fingerprints can reuse the
cached matrix and skip the rebuild (= Phase 3.B.5 short-circuit).
Captures: buffer identity + size + point + narrow bounds + modification
tick (including property changes for native buffers),
plus window start/point/width/height and the state of the visible overlays,
so their movement and property changes can invalidate retained rows."
  (let ((buf-size 0)
        (buf-point 0)
        (buf-narrow-start nil)
        (buf-narrow-end nil)
        (buf-tick 0)
        (buf-chars-tick nil)
        ;; Read this once for the window; the option details below only affect
        ;; the fingerprint when the buffer actually displays line numbers.
        (number-mode
         (emacs-redisplay--ml-local 'display-line-numbers buffer nil)))
    (cond
     ((null buffer))
     ((stringp buffer)
      (setq buf-size (length buffer)))
     ((emacs-redisplay--standard-buffer-p buffer)
      (with-current-buffer buffer
        (setq buf-size (buffer-size) buf-point (point)
              buf-narrow-start (point-min) buf-narrow-end (point-max)
              ;; Property changes affect layout even when character text is
              ;; unchanged.  Keep the text cache's chars-only tick separate.
              buf-tick (buffer-modified-tick)
              buf-chars-tick (and (fboundp 'buffer-chars-modified-tick)
                                  (buffer-chars-modified-tick)))))
     (t
      (setq buf-size  (nelisp-ec-buffer-size  buffer)
            buf-point (nelisp-ec-buffer-point buffer)
            buf-narrow-start (nelisp-ec-buffer-narrow-start buffer)
            buf-narrow-end   (nelisp-ec-buffer-narrow-end   buffer)
            buf-tick (list (nelisp-ec-buffer-text-tick buffer)
                           (or (emacs-buffer-buffer-chars-modified-tick buffer) 0))
            buf-chars-tick (or (emacs-buffer-buffer-chars-modified-tick buffer) 0))))
    (vector buffer buf-size buf-point buf-narrow-start buf-narrow-end
            buf-tick
            (or (emacs-window-start window) 1)
            (or (emacs-window-point window) buf-point)
            width height emacs-redisplay-truncate-lines
            emacs-redisplay-word-wrap emacs-redisplay-default-tab-width
            (emacs-redisplay--ml-local 'buffer-invisibility-spec buffer t)
            (emacs-redisplay--mode-line-format buffer window)
            (emacs-redisplay--header-line-format buffer window)
            number-mode
            (and number-mode
                 (emacs-redisplay--ml-local 'display-line-numbers-width buffer nil))
            (emacs-redisplay--ml-local 'selective-display buffer nil)
            (emacs-redisplay--ml-local 'selective-display-ellipses buffer t)
            (emacs-redisplay--ml-local 'mark-active buffer nil)
            (emacs-redisplay--ml-local 'transient-mark-mode buffer nil)
            (and (emacs-redisplay--standard-buffer-p buffer)
                 (with-current-buffer buffer (ignore-errors (mark t))))
            (unless defer-lines
              ;; While the selected buffer point is moving, the window record
              ;; can still hold its previous point.  The mode line belongs to
              ;; the pending point that produced this fingerprint.
              (emacs-redisplay--snapshot-line-spans
               window buffer width nil
               (if (eq window (emacs-window-selected-window))
                   buf-point
                 (or (emacs-window-window-point window) buf-point))))
            emacs-redisplay--face-generation (eq window (emacs-window-selected-window))
            emacs-redisplay--xcb-window-p
            (emacs-redisplay--pixel-default-face-signature)
            emacs-redisplay--pixel-row-capacity
            emacs-redisplay--pixel-truncation-glyph
            emacs-redisplay--pixel-truncation-width
            emacs-redisplay--pixel-left-fringe-hidden
            emacs-redisplay--pixel-right-fringe-hidden
            (emacs-redisplay--ml-local 'line-prefix buffer nil)
            (emacs-redisplay--ml-local 'wrap-prefix buffer nil)
            (emacs-redisplay--explicit-buffer-paragraph-direction buffer)
            (emacs-redisplay--buffer-bidi-reordering-enabled-p buffer)
            ;; Native child scrollbars reserve body columns without changing
            ;; the logical window edges or the mode/header line width.
            (emacs-window-window-parameter
             window 'emacs-redisplay-native-body-columns-reserved)
            ;; Horizontal scroll changes the rendered source slice even when
            ;; buffer text, point, and the vertical viewport are unchanged.
            (let ((columns (emacs-redisplay--window-hscroll window)))
              (if (and emacs-redisplay--hscroll (aref emacs-redisplay--hscroll 1))
                  ;; Only one line is scrolled: it matters which.
                  (cons columns (aref emacs-redisplay--hscroll 1))
                columns))
            ;; Appended so existing private fingerprint indices stay stable.
            buf-chars-tick emacs-redisplay--line-face-generation
            (and number-mode
                 (emacs-redisplay--ml-local 'display-line-numbers-widen buffer nil))
            (and number-mode
                 (emacs-redisplay--ml-local
                  'display-line-numbers-current-absolute buffer t))
            (and number-mode
                 (emacs-redisplay--ml-local 'display-line-numbers-offset buffer 0))
            (and number-mode
                 (emacs-redisplay--ml-local 'display-line-numbers-major-tick buffer 0))
            (and number-mode
                 (emacs-redisplay--ml-local 'display-line-numbers-minor-tick buffer 0))
            (and emacs-redisplay--xcb-window-p
                 (emacs-redisplay--ml-local 'ctl-arrow buffer t))
            (and emacs-redisplay--xcb-window-p
                 (emacs-redisplay--display-table-style buffer))
            (emacs-redisplay--tab-line-spans window buffer width)
            ;; An overlay changes without any buffer tick.
            (emacs-redisplay--visible-overlay-fingerprint
             buffer (emacs-window-start window)
             (emacs-window-window-parameter
              window 'emacs-redisplay-window-end))
            (and emacs-redisplay--xcb-window-p (boundp 'face-remapping-alist)
                 (copy-tree
                  (emacs-redisplay--ml-local 'face-remapping-alist buffer nil)))
            (and emacs-redisplay--xcb-window-p
                 (emacs-redisplay--standard-buffer-p buffer)
                 (with-current-buffer buffer
                   (list (buffer-name) major-mode mode-name buffer-read-only
                         (buffer-modified-p)
                         (and (boundp 'global-mode-string) global-mode-string)
                         (and (boundp 'mode-line-position) mode-line-position)))))))

(defun emacs-redisplay--mode-line-point-independent-eval-p (form)
  "Whether a known built-in mode-line FORM cannot depend on point."
  (or (equal form '(if (display-graphic-p) " " "-"))
      (equal form '(car mode-line-modes-delimiters))
      (equal form '(cdr mode-line-modes-delimiters))
      (equal form '(mode-line-eol-desc))
      (equal form '(mode-line-window-control))
      (equal form '(mode-line-frame-control))
      (equal form '(unless (display-graphic-p) "-%-"))
      (equal form '(mode-line--minor-modes))
      (equal form '(emacs-redisplay--minor-modes))
      (and (consp form)
           (eq (car form) 'if)
           (equal (cadr form) '(frame-parameter nil 'client)))))

(defun emacs-redisplay--mode-line-point-codes
    (format buffer &optional seen depth dependency-cell)
  "Return point-sensitive percent codes in FORMAT, or :dynamic for :eval."
  (if (> (or depth 0) 50)
      (progn
        (setq emacs-redisplay--ml-cache-dynamic-seen t)
        emacs-redisplay--mode-line-cache-dynamic)
    (cond
     ((stringp format)
      (let ((i 0) (length (length format)) codes)
        (while (< i length)
          (if (= (aref format i) ?%)
              (let ((j (1+ i)))
                (while (and (< j length)
                            (or (and (>= (aref format j) ?0) (<= (aref format j) ?9))
                                (memq (aref format j) '(?- ?_ ?^ ?!))))
                  (setq j (1+ j)))
                (when (< j length)
                  (when (memq (aref format j) '(?p ?P ?l ?c ?C))
                    (cl-pushnew (aref format j) codes)))
                ;; "-%-" ends inside the construct: leave it in any case.
                (setq i (1+ j)))
            (setq i (1+ i))))
        codes))
     ((symbolp format)
      (if (memq format seen)
          nil
        (let ((value (emacs-redisplay--ml-local format buffer nil)))
          ;; Keep the live value: an unchanged variable then compares `eq'
          ;; instead of walking a copied keymap-laden tree on every key.
          (when (and dependency-cell
                     (not (assq format (car dependency-cell))))
            (setcar dependency-cell
                    (cons (cons format value)
                          (car dependency-cell))))
          (if (or (null value) (eq value format)) nil
            (emacs-redisplay--mode-line-point-codes
             value buffer (cons format seen) (1+ (or depth 0))
             dependency-cell)))))
     ((consp format)
      (cond
       ((eq (car format) :eval)
        (unless (emacs-redisplay--mode-line-point-independent-eval-p
                 (cadr format))
          :dynamic))
       ((eq (car format) :propertize)
        (emacs-redisplay--mode-line-point-codes
         (cadr format) buffer seen (1+ (or depth 0)) dependency-cell))
       ;; Mode-line conditional forms are (VARIABLE THEN ELSE).  Follow only
       ;; the active arm; otherwise an inactive column-number branch can hide
       ;; the line-number format in ELSE and reuse a stale line label.
       ((and (symbolp (car format)) (cdr format))
        (let* ((value (emacs-redisplay--ml-local (car format) buffer nil))
               (arm (if value (cadr format) (nth 2 format))))
          (when (and dependency-cell
                     (not (assq (car format) (car dependency-cell))))
            (setcar dependency-cell
                    (cons (cons (car format) value)
                          (car dependency-cell))))
          (when arm
            (emacs-redisplay--mode-line-point-codes
             arm buffer seen (1+ (or depth 0)) dependency-cell))))
       (t
        (let ((parts (if (eq (car format) :propertize) (list (cadr format)) format))
              codes dynamic)
          (while (and parts (not dynamic))
            (let ((found (emacs-redisplay--mode-line-point-codes
                          (car parts) buffer seen (1+ (or depth 0))
                          dependency-cell)))
              (if (eq found :dynamic) (setq dynamic t)
                (setq codes (nconc codes found))))
            (setq parts (cdr parts)))
          (if dynamic :dynamic (delete-dups codes)))))))))

(defvar-local emacs-redisplay--mode-line-point-code-cache nil
  "Small per-buffer cache of point-code analysis and its variable inputs.")

(defun emacs-redisplay--mode-line-point-codes-cached (format buffer)
  "Return FORMAT's point codes, reusing analysis while its inputs are stable."
  (if (null format)
      ;; No mode or header line: nothing can depend on point.
      nil
  (with-current-buffer buffer
    (let* ((entry
            (let ((entries emacs-redisplay--mode-line-point-code-cache)
                  (found nil))
              (while (and entries (not found))
                (when (equal (car (car entries)) format)
                  (setq found (car entries)))
                (setq entries (cdr entries)))
              found))
           (dependencies (and entry (nth 2 entry)))
           ;; BUFFER is current here, so a standard buffer's value is its
           ;; symbol value; avoid a per-variable buffer-type dispatch.
           (standard (emacs-redisplay--standard-buffer-p buffer))
           (valid
            (and entry
                 (let ((rest dependencies) (same t))
                   (while (and same rest)
                     (let* ((dependency (car rest))
                            (symbol (car dependency))
                            (value (if standard
                                       (and (boundp symbol)
                                            (symbol-value symbol))
                                     (emacs-redisplay--ml-local
                                      symbol buffer nil))))
                       ;; Nearly every value is still the same object.
                       (unless (or (eq value (cdr dependency))
                                   (equal value (cdr dependency)))
                         (setq same nil)))
                     (setq rest (cdr rest)))
                   same)))
           (cache-hit-p valid))
      (if cache-hit-p
          (progn
            ;; Keep recently used formats first; a mode line splits into
            ;; several cached sub-formats per redisplay.
            (unless (eq entry (car emacs-redisplay--mode-line-point-code-cache))
              (setq emacs-redisplay--mode-line-point-code-cache
                    (cons entry (delq entry emacs-redisplay--mode-line-point-code-cache))))
            (cadr entry))
        (let* ((dependency-cell (list nil))
               (codes (emacs-redisplay--mode-line-point-codes
                       format buffer nil 0 dependency-cell)))
          ;; `:dynamic' describes the format's structure, not its evaluated
          ;; result. Cache that analysis too; the actual :eval form still runs
          ;; when line spans are refreshed after point moves.
          ;; Key on the live format, as the redisplay fingerprint does, so
          ;; the usual unchanged format matches by `eq'.
          (push (list format codes
                      (nreverse (car dependency-cell)))
                emacs-redisplay--mode-line-point-code-cache)
          ;; The default mode line alone caches seven sub-formats; four
          ;; entries evicted each before its next use.
          (when (> (length emacs-redisplay--mode-line-point-code-cache) 16)
            (setcdr (nthcdr 15 emacs-redisplay--mode-line-point-code-cache) nil))
          codes))))))

(defun emacs-redisplay--mode-line-point-values
    (format buffer point end width &optional codes)
  "Return FORMAT's point-dependent fields at POINT, or :dynamic for :eval.
When CODES is supplied, reuse the analysis shared by the old/new comparison."
  (let ((codes (or codes
                   (with-current-buffer buffer
                     (emacs-redisplay--mode-line-point-codes format buffer)))))
    (if (eq codes :dynamic)
        :dynamic
      (with-current-buffer buffer
        (save-excursion
          (goto-char point)
          (let ((emacs-redisplay--mode-line-end end)
                (emacs-redisplay--ml-point-override point)
                (out nil))
            (dolist (code codes)
              ;; The text `emacs-redisplay--ml-spans' gives for "%CODE".
              (push (cons code (emacs-redisplay--ml-escape code buffer width))
                    out))
            (nreverse out)))))))

(defun emacs-redisplay--mode-line-point-values-equal-except-code-p
    (format buffer old-point new-point end width codes ignored-code)
  "Whether FORMAT's point fields other than IGNORED-CODE stay unchanged."
  (if (not (listp codes))
      nil
    (let ((codes (if ignored-code
                     (delq ignored-code (copy-sequence codes))
                   codes)))
      (if (null codes)
          t
        (let ((old-values (emacs-redisplay--mode-line-point-values
                           format buffer old-point end width codes))
              (new-values (emacs-redisplay--mode-line-point-values
                           format buffer new-point end width codes)))
          (and (not (eq old-values :dynamic))
               (not (eq new-values :dynamic))
               (equal (cl-remove-if (lambda (entry)
                                      (eq (car entry) ignored-code))
                                    old-values)
                      (cl-remove-if (lambda (entry)
                                      (eq (car entry) ignored-code))
                                    new-values))))))))

(defun emacs-redisplay--point-line-column-equal-p (buffer old-point new-point)
  "Whether OLD-POINT and NEW-POINT display the same line and column in BUFFER."
  (and (emacs-redisplay--standard-buffer-p buffer)
       (fboundp 'line-number-at-pos)
       (fboundp 'current-column)
       (with-current-buffer buffer
         (let ((old-position
                (cons (let ((emacs-redisplay--ml-point-override old-point))
                        (emacs-redisplay--ml-line buffer))
                      (save-excursion
                        (goto-char old-point)
                        (current-column))))
               (new-position
                (cons (let ((emacs-redisplay--ml-point-override new-point))
                        (emacs-redisplay--ml-line buffer))
                      (save-excursion
                        (goto-char new-point)
                        (current-column)))))
           (equal old-position new-position)))))

(defun emacs-redisplay--point-line-number-equal-p (buffer old-point new-point)
  "Whether OLD-POINT and NEW-POINT have the same `%l' value in BUFFER."
  (and (emacs-redisplay--standard-buffer-p buffer)
       (with-current-buffer buffer
         (let ((old-line (let ((emacs-redisplay--ml-point-override old-point))
                           (emacs-redisplay--ml-line buffer)))
               (new-line (let ((emacs-redisplay--ml-point-override new-point))
                           (emacs-redisplay--ml-line buffer))))
           (= old-line new-line)))))

(defun emacs-redisplay--line-spans-mode-text (line-spans)
  "Return the joined mode-line text of LINE-SPANS, or nil without spans.
A patched span list leaves the text out, because joining propertized
strings costs more than the patch and only a full evaluation reads it."
  (and line-spans
       (or (nth 2 line-spans)
           (mapconcat #'car (car line-spans) ""))))

(defun emacs-redisplay--cursor-only-mode-line-number-spans
    (window old-spans old-line new-line new-point)
  "Patch one `%l' field in OLD-SPANS from OLD-LINE to NEW-LINE.
Return the updated spans with a precise field-damage descriptor, or nil when
the cached location cannot safely represent the new text."
  (let* ((locators (nth 6 old-spans))
         (locator (and (consp locators) (null (cdr locators)) (car locators)))
         (number-text (number-to-string new-line))
         (old-text (and locator (aref locator 5)))
         (span-index (and locator (aref locator 0)))
         (offset (and locator (aref locator 1)))
         (field-width (and locator (aref locator 2)))
         (spans (car old-spans))
         (span (and (integerp span-index) (nth span-index spans)))
         (span-text (and span (car span)))
         (end (and (integerp offset) (integerp field-width)
                   (+ offset field-width))))
    (when (and locator span-text (stringp span-text)
               (integerp offset) (integerp field-width)
               (stringp old-text)
               (= field-width (length old-text))
               (or (= field-width (length number-text))
                   (and (= end (length span-text))
                        (= (abs (- (length number-text) field-width)) 1)))
               (<= end (length span-text))
               (equal old-text (substring-no-properties span-text offset end))
               (equal old-text (number-to-string old-line))
               (equal (aref locator 6)
                      (and window
                           (emacs-window-window-parameter
                            window 'emacs-redisplay-mode-line-generation)))
               (= (aref locator 7) emacs-redisplay--line-face-generation))
      (let* ((width-delta (- (length number-text) field-width))
             (field-padding (and (> (length locator) 8) (aref locator 8)))
             (new-padding (and (integerp field-padding)
                               (- field-padding width-delta)))
             (padding-index (and (> (length locator) 9) (aref locator 9)))
             (different-width-p (/= width-delta 0))
             ;; An equal-width field replaces one span and shares the rest.
             (new-spans (if different-width-p
                            (mapcar (lambda (span) (cons (car span) (cdr span)))
                                    spans)
                          (copy-sequence spans)))
             (pad-span (and (integerp padding-index)
                            (nth padding-index new-spans)))
             (pad-text (and pad-span (car pad-span)))
             (padding-valid
              (or (not different-width-p)
                  (cond
                   ((eq field-padding :truncated) nil)
                   ((not (integerp new-padding)) nil)
                   ((< new-padding 0) nil)
                   ((= field-padding 0) (null pad-span))
                   (t (and pad-span (stringp pad-text)
                           (= (length pad-text) field-padding)
                           (string-match-p "\\` *\\'" pad-text)
                           (= padding-index (1+ span-index)))))))
             ;; An equal-width field keeps every old character's properties
             ;; in place, so copy the old field and change only its digits.
             (same-width-p (not different-width-p))
             (replacement (if same-width-p
                              (substring span-text offset end)
                            (copy-sequence number-text)))
             (new-span-text nil)
             (new-locator (if (>= (length locator) 10)
                              (copy-sequence locator)
                            (vconcat locator
                                     (make-vector (- 10 (length locator)) nil))))
             (new-locators (list new-locator))
             (damage (vector span-index offset field-width (aref locator 3)
                             old-text number-text (aref locator 4))))
        (when (and padding-valid (not same-width-p))
          (dotimes (index (length replacement))
            (let* ((old-index (min index (1- field-width)))
                   (properties (text-properties-at (+ offset old-index)
                                                    span-text)))
              (when properties
                (set-text-properties index (1+ index) properties replacement)))))
        ;; Keep every field property (including mouse-face and the `%l' tag)
        ;; from the old characters while changing only their character codes.
        (dotimes (index (min field-width (length number-text)))
          (aset replacement index (aref number-text index)))
        (setq new-span-text
              (concat (substring span-text 0 offset)
                      replacement (substring span-text end)))
        (if same-width-p
            (setcar (nthcdr span-index new-spans)
                    (cons new-span-text (cdr span)))
          (setcar (nth span-index new-spans) new-span-text))
        (aset new-locator 2 (length number-text))
        (aset new-locator 5 number-text)
        (when different-width-p
          (cond
           ((and (integerp new-padding) (> new-padding 0))
            (if pad-span
                (setcar pad-span (make-string new-padding ?\s))
              (let ((new-pad (cons (make-string new-padding ?\s)
                                   (cdr (nth span-index new-spans))))
                    (prefix (cl-subseq new-spans 0 (1+ span-index)))
                    (suffix (cl-subseq new-spans (1+ span-index))))
                (setq new-spans (append prefix (list new-pad) suffix)))))
           ((and pad-span (integerp new-padding) (= new-padding 0))
            (setq new-spans (delq pad-span new-spans))))
          (aset new-locator 6
                (and window
                     (emacs-window-window-parameter
                      window 'emacs-redisplay-mode-line-generation)))
          (aset new-locator 7 emacs-redisplay--line-face-generation)
          (aset new-locator 8
                (if (integerp field-padding) new-padding field-padding))
          (aset new-locator 9
                (and (integerp new-padding) (> new-padding 0)
                     (1+ span-index))))
        (when padding-valid
          (list new-spans (cadr old-spans)
                nil (nth 3 old-spans)
                (nth 4 old-spans) (nth 5 old-spans) new-locators damage
                (nth 8 old-spans) new-point
                ;; `%p' locators stay valid while the span list keeps its shape.
                (and (= (length new-spans) (length spans))
                     (nth 10 old-spans))))))))

(defun emacs-redisplay--mode-line-point-values-equal-p
    (window buffer old-point new-point width)
  "Whether point movement leaves all %-formatted position fields unchanged."
  (let* ((end (and window
                   (emacs-window-window-parameter
                    window 'emacs-redisplay-window-end)))
         (emacs-redisplay--mode-line-window window)
         (emacs-redisplay--mode-line-end end)
         (mode-format (emacs-redisplay--mode-line-format buffer window))
         (header-format (emacs-redisplay--header-line-format buffer window))
         ;; The mode and header formats are identical at OLD-POINT and
         ;; NEW-POINT. Analyze their escapes once, then evaluate the fields
         ;; at both positions. This avoids four recursive walks of mode-line
         ;; structure on every cursor move.
         ;; %p and %P read the window start and end, never point, so they
         ;; cannot differ between the two positions.
         ;; Nor can %l differ when no newline lies between them.
         (same-line
          (and (emacs-redisplay--standard-buffer-p buffer)
               (with-current-buffer buffer
                 (let ((low (min old-point new-point))
                       (high (max old-point new-point)))
                   (and (<= (point-min) low) (<= high (point-max))
                        (save-excursion
                          (goto-char low)
                          (not (search-forward "\n" high t))))))))
         (point-codes
          (lambda (format)
            (let ((codes (emacs-redisplay--mode-line-point-codes-cached
                          format buffer)))
              (if (consp codes)
                  (let ((left (remq ?p (remq ?P codes))))
                    (if same-line (remq ?l left) left))
                codes))))
         (mode-codes (funcall point-codes mode-format))
         (header-codes (funcall point-codes header-format))
         (mode-old (and mode-codes
                        (emacs-redisplay--mode-line-point-values
                         mode-format buffer old-point end width mode-codes)))
         (mode-new (and mode-codes
                        (emacs-redisplay--mode-line-point-values
                         mode-format buffer new-point end width mode-codes)))
         (header-old (and header-codes
                          (emacs-redisplay--mode-line-point-values
                           header-format buffer old-point end width header-codes)))
         (header-new (and header-codes
                          (emacs-redisplay--mode-line-point-values
                           header-format buffer new-point end width header-codes))))
    (let ((dynamic-p (or (eq mode-old :dynamic)
                         (eq header-old :dynamic))))
      (or (and (not dynamic-p)
               (equal mode-old mode-new)
               (equal header-old header-new))
          ;; GNU refreshes opaque :eval formats for line/column changes, but
          ;; a pure point move on the same displayed position reuses spans.
          (and dynamic-p
               (emacs-redisplay--point-line-column-equal-p
                buffer old-point new-point))))))

(defun emacs-redisplay--formatted-line-spans (text default-face)
  "Split formatted TEXT into spans with its realized FACE properties."
  (let ((i 0) (start 0) (n (length text)) (face nil) out)
    (while (< i n)
      (let ((next-face (or (get-text-property i 'face text) default-face)))
        (when (and (> i start) (not (equal next-face face)))
          (push (cons (substring text start i) face) out)
          (setq start i))
        (setq face next-face))
      (setq i (1+ i)))
    (when (< start n)
      (push (cons (substring text start n) face) out))
    (nreverse out)))

(defconst emacs-redisplay--mode-line-cache-dynamic
  'emacs-redisplay--mode-line-cache-dynamic)
(defvar emacs-redisplay--standard-mode-line-format-cache :uninitialized)

(defconst emacs-redisplay--standard-mode-line-format
  '("%e" mode-line-front-space mode-line-mule-info mode-line-client
    mode-line-modified mode-line-remote mode-line-window-dedicated
    mode-line-frame-identification mode-line-buffer-identification "   "
    mode-line-position (project-mode-line project-mode-line-format)
    (vc-mode vc-mode) "  " mode-line-modes mode-line-misc-info
    mode-line-end-spaces))

(defun emacs-redisplay--standard-mode-line-format-p (format)
  "Whether FORMAT is the unchanged GNU default whose dependencies are known."
  (when (eq emacs-redisplay--standard-mode-line-format-cache :uninitialized)
    (let ((default (and (boundp 'mode-line-format)
                        (default-value 'mode-line-format))))
      (setq emacs-redisplay--standard-mode-line-format-cache
            (if (equal default emacs-redisplay--standard-mode-line-format)
                default :unsupported))))
  (eq format emacs-redisplay--standard-mode-line-format-cache))

(defun emacs-redisplay--ml-cache-visual-string-key (text)
  "Return TEXT and its face runs, the mode-line properties that affect paint."
  (let ((length (length text)) (position 0) runs)
    (while (< position length)
      (let* ((face (get-text-property position 'face text))
             (next (next-single-property-change position 'face text length)))
        (push (list position next face) runs)
        (setq position next)))
    (list :string (substring-no-properties text) (nreverse runs))))

(defun emacs-redisplay--ml-cache-value-key (value)
  "Make a small snapshot of a mode-line value."
  (cond
   ((stringp value)
    (emacs-redisplay--ml-cache-visual-string-key value))
   ((or (null value) (symbolp value) (numberp value) (characterp value))
    value)
   (t (list :identity value))))

(defun emacs-redisplay--ml-cache-value-list-equal-p (left right)
  "Compare mode-line variable values, keeping opaque objects by identity."
  (let ((a left) (b right) (same t))
    (while (and same (consp a) (consp b))
      (let ((av (cdr (car a))) (bv (cdr (car b))))
        (setq same
              (and (eq (car (car a)) (car (car b)))
                   (if (and (consp av) (eq (car av) :identity)
                            (consp bv) (eq (car bv) :identity))
                       (eq (cadr av) (cadr bv))
                     (equal av bv)))))
      (setq a (cdr a) b (cdr b)))
    (and same (null a) (null b))))

(defun emacs-redisplay--ml-cache-key-equal-p (left right)
  "Compare compact mode-line keys without walking opaque values."
  (cond
   ((and (vectorp left) (vectorp right)
         (> (length left) 0) (> (length right) 0)
         (eq (aref left 0) :standard)
         (eq (aref right 0) :standard)
         (= (length left) (length right)))
    (let ((index 0) (same t))
      (while (and same (< index (length left)))
        (setq same
              (if (= index 16)
                  (emacs-redisplay--ml-cache-value-list-equal-p
                   (aref left index) (aref right index))
                (equal (aref left index) (aref right index))))
        (setq index (1+ index)))
      same))
   (t (equal left right))))

(defun emacs-redisplay--ml-cache-minor-mode-key (buffer)
  "Capture active minor-mode switches used by the standard mode line."
  (let ((alist (emacs-redisplay--ml-local 'minor-mode-alist buffer nil)) out)
    (when (listp alist)
      (dolist (entry alist)
        (let ((mode (car-safe entry)))
          (when (symbolp mode)
            (push (cons mode
                        (and (emacs-redisplay--ml-local mode buffer nil) t))
                  out)))))
    (nreverse out)))

(defun emacs-redisplay--ml-cache-default-key (buffer width face)
  "Return a compact key for the known default mode line."
  (let* ((position-format
          (emacs-redisplay--ml-local 'mode-line-position buffer nil))
         (point (if (integerp emacs-redisplay--ml-point-override)
                    emacs-redisplay--ml-point-override
                  (if emacs-redisplay--mode-line-window
                      (emacs-window-point emacs-redisplay--mode-line-window)
                    (with-current-buffer buffer (point)))))
         (mode-line-variables
          '(mode-line-front-space mode-line-mule-info mode-line-client
            mode-line-modified mode-line-remote mode-line-window-dedicated
            mode-line-frame-identification mode-line-buffer-identification
            mode-line-position project-mode-line project-mode-line-format
            vc-mode mode-line-modes mode-line-misc-info mode-line-end-spaces
            mode-line-modes-delimiters global-mode-string))
         (static-format-p
          (cl-every
           (lambda (symbol)
             (not (eq (emacs-redisplay--mode-line-point-codes-cached
                       (emacs-redisplay--ml-local symbol buffer nil) buffer)
                      :dynamic)))
           '(mode-line-client mode-line-window-dedicated mode-line-position
             project-mode-line vc-mode mode-line-modes mode-line-misc-info)))
         (mode-line-values
          (mapcar (lambda (symbol)
                    (cons symbol
                          (emacs-redisplay--ml-cache-value-key
                           (emacs-redisplay--ml-local symbol buffer nil))))
                  mode-line-variables))
         (position-values
          (emacs-redisplay--mode-line-point-values
           position-format buffer point emacs-redisplay--mode-line-end width))
         (frame (and emacs-redisplay--mode-line-window
                     (fboundp 'emacs-window-window-frame)
                     (emacs-window-window-frame
                      emacs-redisplay--mode-line-window))))
    (when (and static-format-p
               (not (eq position-values :dynamic))
               (not (and (emacs-redisplay--ml-local 'mode-line-process buffer nil)
                         (not (stringp (emacs-redisplay--ml-local
                                        'mode-line-process buffer nil))))))
      (with-current-buffer buffer
        (vector :standard width face
              (buffer-name) buffer-file-name major-mode mode-name
              (buffer-modified-p) buffer-read-only
              (emacs-redisplay--ml-narrowed-p buffer)
              (and line-number-mode (emacs-redisplay--ml-line buffer))
              (and column-number-mode (emacs-redisplay--ml-column buffer))
              (and size-indication-mode (buffer-size))
              default-directory buffer-file-coding-system
              (emacs-redisplay--ml-cache-minor-mode-key buffer)
              mode-line-values position-values
              (and frame (ignore-errors (emacs-frame-name frame)))
              (and frame (ignore-errors (emacs-frame-parameter frame 'client)))
              (and (fboundp 'frame-parameter)
                   (ignore-errors (frame-parameter nil 'client))))))))

(defun emacs-redisplay--mode-line-dynamic-cache-key (format buffer width face)
  "Return known inputs for a custom line FORMAT without evaluating it.
Opaque values read by :eval forms are refreshed by `force-mode-line-update'."
  (let* ((window emacs-redisplay--mode-line-window)
         (buffer-state
          (cond
           ((emacs-redisplay--standard-buffer-p buffer)
            (with-current-buffer buffer
              (list (if (integerp emacs-redisplay--ml-point-override)
                        emacs-redisplay--ml-point-override
                      (point))
                    (point-min) (point-max) (buffer-modified-tick)
                    (and (fboundp 'buffer-chars-modified-tick)
                         (buffer-chars-modified-tick))
                    (buffer-name) buffer-file-name major-mode mode-name
                    (buffer-modified-p) buffer-read-only default-directory
                    (and mark-active t) (ignore-errors (mark t))
                    (and (boundp 'transient-mark-mode) transient-mark-mode))))
           ((and buffer (fboundp 'nelisp-ec-buffer-p)
                 (nelisp-ec-buffer-p buffer))
            (list (nelisp-ec-buffer-point buffer)
                  (nelisp-ec-buffer-size buffer)
                  (nelisp-ec-buffer-narrow-start buffer)
                  (nelisp-ec-buffer-narrow-end buffer)
                  (nelisp-ec-buffer-text-tick buffer)
                  (or (and (fboundp 'emacs-buffer-buffer-chars-modified-tick)
                           (emacs-buffer-buffer-chars-modified-tick buffer)) 0)
                  (emacs-redisplay--ml-local 'buffer-name buffer nil)
                  (emacs-redisplay--ml-local 'buffer-file-name buffer nil)
                  (emacs-redisplay--ml-local 'major-mode buffer nil)
                  (emacs-redisplay--ml-local 'mode-name buffer nil)
                  (emacs-redisplay--ml-local 'buffer-read-only buffer nil)
                  (emacs-redisplay--ml-local 'default-directory buffer nil)))
           ((stringp buffer) (list :string buffer))
           (t nil)))
         (window-state
          (when window
            (list (emacs-window-window-start window)
                  (if (integerp emacs-redisplay--ml-point-override)
                      emacs-redisplay--ml-point-override
                    (emacs-window-window-point window))
                  (emacs-window-window-parameter
                   window 'emacs-redisplay-window-end)
                  (emacs-window-window-width window)
                  (emacs-window-window-height window)
                  (eq window (emacs-window-selected-window))
                  (emacs-window-window-parameter
                   window 'emacs-redisplay-mode-line-generation)
                  (let ((frame (and (fboundp 'emacs-window-window-frame)
                                    (emacs-window-window-frame window))))
                    (and frame
                         (list (and (fboundp 'emacs-frame-name)
                                    (ignore-errors (emacs-frame-name frame)))
                               (and (fboundp 'emacs-frame-frame-parameter)
                                    (ignore-errors
                                      (emacs-frame-frame-parameter frame 'client))))))))))
    (vector :dynamic format buffer width face buffer-state window-state)))

(defvar emacs-redisplay--ml-prefix-cache nil
  "Last result of `emacs-redisplay--standard-mode-line-prefix'.
A list (FORMAT DEFAULT TAIL . PREFIX).")

(defun emacs-redisplay--standard-mode-line-prefix (format)
  "Return t when FORMAT is the GNU default, or the elements in front of it.
Input methods and similar modes put a state variable in front of the
default mode line.  Each such element must be a string without `%' or
text properties, or a symbol; the symbol values are checked when the key
is made.  Return nil for any other FORMAT."
  (if (emacs-redisplay--standard-mode-line-format-p format)
      t
    (let ((default emacs-redisplay--standard-mode-line-format-cache)
          (cache emacs-redisplay--ml-prefix-cache))
      (when (and (consp default) (consp format))
        (if (and (eq (car cache) format) (eq (cadr cache) default)
                 ;; The format list may have been changed in place.
                 (let ((rest format) (prefix (cdddr cache)))
                   (while (and prefix (eq (car-safe rest) (car prefix)))
                     (setq rest (cdr rest) prefix (cdr prefix)))
                   (and (null prefix) (eq rest (nth 2 cache)))))
            (cdddr cache)
          (let ((rest format) (prefix nil) (ok t))
            (while (and ok (consp rest) (not (equal rest default)))
              (let ((element (car rest)))
                (setq ok (or (and (stringp element)
                                  (not (string-match-p "%" element))
                                  (or (equal element "")
                                      (and (null (text-properties-at 0 element))
                                           (null (next-property-change 0 element)))))
                             (and element (symbolp element) (not (eq element t))
                                  (not (keywordp element))))))
              (push (car rest) prefix)
              (setq rest (cdr rest)))
            (let ((result (and ok prefix (consp rest) (nreverse prefix))))
              (setq emacs-redisplay--ml-prefix-cache
                    (cons format (cons default (cons rest result))))
              result)))))))

(defun emacs-redisplay--ml-key-with-prefix (key prefix buffer)
  "Return standard KEY extended by the PREFIX elements and their values.
Return nil when a PREFIX symbol's value is neither nil nor a string, as
only such a value is shown without further evaluation."
  (let ((entries (list (cons :prefix prefix))) (ok t) (rest prefix))
    (while (and ok rest)
      (when (symbolp (car rest))
        (let ((value (emacs-redisplay--ml-local (car rest) buffer nil)))
          (if (or (null value) (stringp value))
              (push (cons (car rest) (emacs-redisplay--ml-cache-value-key value))
                    entries)
            (setq ok nil))))
      (setq rest (cdr rest)))
    (when ok
      (let ((extended (copy-sequence key)))
        ;; After the standard entries, so the insert path's check of the
        ;; standard variables never takes such a key as unchanged.
        (aset extended 16 (append (aref key 16) (nreverse entries)))
        extended))))

(defun emacs-redisplay--mode-line-cache-key (format buffer width face)
  "Return a compact key for standard or custom line formats."
  (let ((prefix (and format (emacs-redisplay--standard-buffer-p buffer)
                     (emacs-redisplay--standard-mode-line-prefix format))))
    (cond
     ((null format) (vector :empty width face))
     (prefix
      (or (let ((key (emacs-redisplay--ml-cache-default-key buffer width face)))
            (if (or (eq prefix t) (null key))
                key
              (emacs-redisplay--ml-key-with-prefix key prefix buffer)))
          (emacs-redisplay--mode-line-dynamic-cache-key
           format buffer width face)))
     (t (emacs-redisplay--mode-line-dynamic-cache-key
         format buffer width face)))))

(defvar emacs-redisplay--frame-line-span-cache nil
  "Mode/header spans already evaluated for the current GUI paint frame.")
(defvar emacs-redisplay--frame-title-update-needed t
  "Non-nil when redisplay state requires reconsidering the GUI frame title.")
(defvar emacs-redisplay--formatted-line-glyph-cache
  (make-hash-table :test #'equal)
  "Bounded cache of mode/header glyph vectors keyed by evaluated spans.")

(defvar emacs-redisplay--formatted-line-span-glyph-cache
  (make-hash-table :test #'equal)
  "Bounded cache of mode/header glyph runs keyed by individual spans.")

(defun emacs-redisplay--format-line-span-glyphs (span _buffer width face)
  "Render SPAN into a WIDTH-cell vector without padding its tail."
  (let* ((emacs-redisplay--face-resolution-key
          (or emacs-redisplay--face-resolution-key
              (emacs-redisplay--face-resolution-context-key)))
         (base (or (emacs-redisplay--face-resolve-spec face 0 nil)
                   (and (memq face '(mode-line mode-line-inactive))
                        '(:inverse-video t))))
         (text (car span))
         (resolved (or (emacs-redisplay--face-resolve-spec (cdr span) 0 nil)
                       base))
         (realized (emacs-redisplay-realize-face resolved))
         (vector (make-vector (max 0 width) nil))
         (column 0) (index 0))
    (while (and (< index (length text)) (< column width))
      (let ((advance (max 1 (emacs-redisplay--char-width (aref text index)))))
        (when (<= (+ column advance) width)
          (aset vector column
                (emacs-redisplay--mint-glyph
                 :char (aref text index) :width advance
                 :face (if (eq (cdr span) 'header-line) 'header-line resolved)
                 :realized-face realized
                 :mouse-face (get-text-property index 'mouse-face text))))
        (setq column (+ column advance)
              index (1+ index))))
    (cons vector (min width column))))

(defun emacs-redisplay--cached-line-span-glyphs (span buffer width face)
  "Return cached glyph cells for SPAN, shaping it only when its inputs change."
  (let* ((key (list width face emacs-redisplay--line-face-generation span))
         (cached (gethash key emacs-redisplay--formatted-line-span-glyph-cache
                          :missing)))
    (if (not (eq cached :missing))
        cached
      (when (>= (hash-table-count emacs-redisplay--formatted-line-span-glyph-cache)
                512)
        (clrhash emacs-redisplay--formatted-line-span-glyph-cache))
      (puthash key
               (emacs-redisplay--format-line-span-glyphs span buffer width face)
               emacs-redisplay--formatted-line-span-glyph-cache))))

(defun emacs-redisplay--format-line-glyph-spans (buffer width face spans)
  "Compose WIDTH cells from cached SPANS, reusing unchanged glyph runs."
  (let* ((emacs-redisplay--face-resolution-key
          (or emacs-redisplay--face-resolution-key
              (emacs-redisplay--face-resolution-context-key)))
         (base (or (emacs-redisplay--face-resolve-spec face 0 nil)
                   (and (memq face '(mode-line mode-line-inactive))
                        '(:inverse-video t))))
         (realized (emacs-redisplay-realize-face base))
         (vector (make-vector (max 0 width) nil))
         (column 0))
    (setq spans (emacs-redisplay--expand-space-spans spans buffer))
    (while (and spans (< column width))
      (let* ((run (emacs-redisplay--cached-line-span-glyphs
                   (car spans) buffer width face))
             (run-vector (car run))
             (run-width (cdr run))
             (index 0))
        (while (and (< index run-width) (< column width))
          (let ((glyph (aref run-vector index)))
            (when (and glyph
                       (<= (+ column (emacs-redisplay-glyph-width glyph)) width))
              (aset vector column glyph)))
          (setq index (1+ index)
                column (1+ column))))
      (setq spans (cdr spans)))
    (while (< column width)
      (aset vector column
            (emacs-redisplay--mint-glyph
             :char ?\s :width 1 :face base :realized-face realized))
      (setq column (1+ column)))
    vector))

(defun emacs-redisplay--frame-line-span-key
    (window buffer width mode-format header-format mode-face &optional line-point)
  "Return inputs that invalidate WINDOW's spans inside one GUI frame.
LINE-POINT, when supplied, is the cursor point being installed by redisplay."
  (let ((buffer-state
         (cond
          ((emacs-redisplay--standard-buffer-p buffer)
           (with-current-buffer buffer
             (list (buffer-modified-tick)
                   (and (fboundp 'buffer-chars-modified-tick)
                        (buffer-chars-modified-tick)))))
          ((and buffer (fboundp 'nelisp-ec-buffer-p)
                (nelisp-ec-buffer-p buffer))
           (list (nelisp-ec-buffer-text-tick buffer)
                 (or (and (fboundp 'emacs-buffer-buffer-chars-modified-tick)
                          (emacs-buffer-buffer-chars-modified-tick buffer)) 0)))
          (t nil))))
    (vector buffer mode-format header-format width mode-face
            (or line-point (emacs-window-window-point window))
            (emacs-window-window-start window) buffer-state
            (emacs-window-window-parameter
             window 'emacs-redisplay-mode-line-generation)
            emacs-redisplay--line-face-generation
            (eq window (emacs-window-selected-window)))))

(defun emacs-redisplay--frame-line-span-cache-get (window key)
  "Return the line spans retained for WINDOW and KEY, if any."
  (let ((entry (assq window emacs-redisplay--frame-line-span-cache)))
    (and entry (equal key (cadr entry)) (caddr entry))))

(defun emacs-redisplay--frame-line-span-cache-put (window key spans)
  "Remember SPANS for WINDOW until the GUI paint frame ends."
  (let ((entry (assq window emacs-redisplay--frame-line-span-cache)))
    (if entry
        (setcdr entry (list key spans))
      (push (list window key spans) emacs-redisplay--frame-line-span-cache)))
  spans)

(defun emacs-redisplay--mode-line-number-field-locators (spans window)
  "Return rendered `%l' locations in SPANS for WINDOW.
Each vector records its span index, character offset, character width, row
column, face, current text, the mode-line/face generations that validated
the rendered field, and any fixed-width wrapper padding."
  (let ((span-index 0) (column 0) locators)
    (dolist (span spans)
      (let ((text (car span)) (offset 0) (length (length (car span))))
        (while (< offset length)
          (if (eq (get-text-property
                   offset 'emacs-redisplay--ml-line-number-field text)
                  t)
              (let ((start offset) (start-column column))
                (while (and (< offset length)
                            (eq (get-text-property
                                 offset 'emacs-redisplay--ml-line-number-field
                                 text)
                                t))
                  (setq column
                        (+ column
                           (max 1 (emacs-redisplay--char-width
                                   (aref text offset)))))
                  (setq offset (1+ offset)))
                (let* ((field-padding
                        (get-text-property
                         start 'emacs-redisplay--ml-line-number-field-padding text))
                       (padding-span
                        (and (integerp field-padding) (> field-padding 0)
                             (nth (1+ span-index) spans)))
                       (padding-index
                        (and padding-span
                             (eq (get-text-property
                                  0 'emacs-redisplay--ml-line-number-padding
                                  (car padding-span))
                                 t)
                             (1+ span-index)))
                       (locator
                        (vector span-index start (- offset start) start-column
                                (cdr span)
                                (substring-no-properties text start offset)
                                (and window
                                     (emacs-window-window-parameter
                                      window 'emacs-redisplay-mode-line-generation))
                                emacs-redisplay--line-face-generation
                                field-padding padding-index)))
                  (push locator locators)))
            (setq column
                  (+ column (max 1 (emacs-redisplay--char-width
                                    (aref text offset)))))
            (setq offset (1+ offset))))
        (setq span-index (1+ span-index))))
    (nreverse locators)))

(defun emacs-redisplay--mode-line-percent-field-locators (spans window)
  "Return rendered `%p' locations in SPANS for WINDOW.
Each vector records its span index, character offset, current text, and the
mode-line/face generations that validated the rendered field."
  (let ((span-index 0) locators)
    (dolist (span spans)
      (let* ((text (car span)) (size (length text)) (offset 0))
        (while (< offset size)
          (let ((next (or (next-single-property-change
                           offset 'emacs-redisplay--ml-percent-field text size)
                          size)))
            (when (eq (get-text-property
                       offset 'emacs-redisplay--ml-percent-field text)
                      t)
              (push (vector span-index offset
                            (substring-no-properties text offset next)
                            (and window
                                 (emacs-window-window-parameter
                                  window 'emacs-redisplay-mode-line-generation))
                            emacs-redisplay--line-face-generation)
                    locators))
            (setq offset next))))
      (setq span-index (1+ span-index)))
    (nreverse locators)))

(defun emacs-redisplay--ml-standard-keys-differ-in-position-p (old new)
  "Whether standard mode-line keys OLD and NEW differ only in point fields.
Slot 10 holds the `%l' number and slot 17 the point-dependent field values."
  (and (vectorp old) (vectorp new)
       (= (length old) (length new)) (= (length old) 21)
       (eq (aref old 0) :standard) (eq (aref new 0) :standard)
       (let ((index 1) (same t))
         (while (and same (< index 21))
           (unless (memq index '(10 17))
             (setq same
                   (if (= index 16)
                       (emacs-redisplay--ml-cache-value-list-equal-p
                        (aref old index) (aref new index))
                     (equal (aref old index) (aref new index)))))
           (setq index (1+ index)))
         same)))

(defun emacs-redisplay--position-patched-line-spans
    (window old-spans mode-key header-key new-point)
  "Patch OLD-SPANS when only the `%p' and `%l' fields of the line changed.
Return new spans keyed by MODE-KEY and HEADER-KEY, or nil when any other
input changed or a cached field location no longer matches its text."
  (let ((old-key (nth 4 old-spans)))
    (when (and (emacs-redisplay--ml-standard-keys-differ-in-position-p
                old-key mode-key)
               (emacs-redisplay--ml-cache-key-equal-p
                header-key (nth 5 old-spans)))
      ;; Decide from the displayed field text, not from OLD-KEY: a cursor-only
      ;; `%l' patch keeps the previous key while the row shows the new line.
      (let ((old-values (aref old-key 17)) (new-values (aref mode-key 17))
            (valid t) percent-code line-code old-percent new-percent old-l new-l)
        (setq valid (and (listp old-values) (listp new-values)
                         (= (length old-values) (length new-values))))
        (while (and valid old-values)
          (let ((old-entry (car old-values)) (new-entry (car new-values)))
            (setq valid (and (consp old-entry) (consp new-entry)
                             (eq (car old-entry) (car new-entry))))
            (when valid
              (cond
               ((memq (car old-entry) '(?p ?P))
                (if (and percent-code
                         (not (equal new-percent (cdr new-entry))))
                    (setq valid nil)
                  (setq percent-code t
                        old-percent (cdr old-entry)
                        new-percent (cdr new-entry))))
               ((eq (car old-entry) ?l)
                (setq line-code t old-l (cdr old-entry) new-l (cdr new-entry)))
               (t (setq valid (equal (cdr old-entry) (cdr new-entry)))))))
          (setq old-values (cdr old-values)
                new-values (cdr new-values)))
        (when valid
          (let* ((spans (mapcar (lambda (span) (cons (car span) (cdr span)))
                                (car old-spans)))
                 (generation (and window
                                  (emacs-window-window-parameter
                                   window 'emacs-redisplay-mode-line-generation)))
                 (locators (nth 10 old-spans))
                 (new-locators nil)
                 (shown-line (and (nth 6 old-spans)
                                  (emacs-redisplay--cursor-only-cached-line-number
                                   old-spans)))
                 (new-line (and (stringp new-l)
                                (string-match-p "\\`[0-9]+\\'" new-l)
                                (string-to-number new-l)))
                 (patch-line nil))
            (cond
             ((nth 6 old-spans)
              (if (and line-code shown-line new-line)
                  (setq patch-line (/= shown-line new-line))
                (setq valid nil)))
             ((and line-code (not (equal old-l new-l))) (setq valid nil)))
            (when (and valid percent-code)
              (if (null locators)
                  (setq valid (equal old-percent new-percent))
                (setq valid (stringp new-percent))
                (dolist (locator locators)
                  (when valid
                    (let* ((span (nth (aref locator 0) spans))
                           (text (car-safe span))
                           (shown (aref locator 2))
                           (offset (aref locator 1))
                           (end (and (stringp shown) (+ offset (length shown)))))
                      (setq valid (and (stringp text) (stringp shown)
                                       (= (length shown) (length new-percent))
                                       (equal (aref locator 3) generation)
                                       (eql (aref locator 4)
                                            emacs-redisplay--line-face-generation)
                                       (<= end (length text))
                                       (equal shown
                                              (substring-no-properties
                                               text offset end))))
                      (when (and valid (not (equal shown new-percent)))
                        ;; Keep the field's properties; change only its characters.
                        (let ((replacement (substring text offset end)))
                          (dotimes (index (length new-percent))
                            (aset replacement index (aref new-percent index)))
                          (setcar span (concat (substring text 0 offset)
                                               replacement
                                               (substring text end)))))
                      (when valid
                        (let ((new-locator (copy-sequence locator)))
                          (aset new-locator 2 new-percent)
                          (push new-locator new-locators))))))
                (setq locators (nreverse new-locators))))
            (when valid
              (let ((result
                     (list spans (cadr old-spans)
                           nil (nth 3 old-spans)
                           mode-key header-key (nth 6 old-spans) nil
                           (nth 8 old-spans) new-point locators)))
                (if (not patch-line)
                    result
                  (let ((patched
                         (emacs-redisplay--cursor-only-mode-line-number-spans
                          window result shown-line new-line new-point)))
                    (when patched
                      ;; Like a full evaluation, carry no field damage: the
                      ;; row is rebuilt from the patched spans.
                      (list (nth 0 patched) (nth 1 patched) (nth 2 patched)
                            (nth 3 patched) mode-key header-key (nth 6 patched)
                            nil (nth 8 patched) new-point
                            (and (= (length (car patched)) (length spans))
                                 locators)))))))))))))

(defun emacs-redisplay--clear-frame-line-span-cache ()
  "Discard evaluated mode/header spans after the GUI frame has been painted."
  (setq emacs-redisplay--frame-line-span-cache nil))

(defun emacs-redisplay--line-spans-set-point (spans point)
  "Return SPANS carrying POINT as their rendered `%l' anchor."
  (cond
   ((not (consp spans)) spans)
   ((and (> (length spans) 9) (equal (nth 9 spans) point))
    spans)
   (t
    (let ((result (copy-sequence spans)))
      (if (> (length result) 9)
          (setf (nth 9 result) point)
        (setq result (append result (list point))))
      result))))

(defun emacs-redisplay--cached-format-line-glyphs (format buffer width face spans)
  "Reuse formatted line glyphs for unchanged evaluated SPANS."
  (if (null spans)
      (emacs-redisplay--format-line-glyphs format buffer width face)
    (let* ((key (list width face emacs-redisplay--line-face-generation spans))
           (cached (gethash key emacs-redisplay--formatted-line-glyph-cache :missing)))
      (if (not (eq cached :missing))
          cached
        (when (>= (hash-table-count emacs-redisplay--formatted-line-glyph-cache) 128)
          (clrhash emacs-redisplay--formatted-line-glyph-cache))
        (puthash key
                 (emacs-redisplay--format-line-glyph-spans
                  buffer width face
                  (mapcar (lambda (span)
                            (cons (car span) (or (cdr span) face)))
                          spans))
                 emacs-redisplay--formatted-line-glyph-cache)))))

(defun emacs-redisplay--snapshot-line-spans
    (window buffer width &optional old-spans line-point)
  "Evaluate line formats only when their visible inputs change.
OLD-SPANS stores the rendered strings and their lightweight format keys."
  (let* ((emacs-redisplay--mode-line-window window)
         ;; The window record can still hold the old cursor while redisplay
         ;; formats the pending point's mode line.  `%l' and other position
         ;; fields must use the point being installed in this matrix.
         (emacs-redisplay--ml-point-override
          (or line-point emacs-redisplay--ml-point-override))
         (rendered-point
          (and (emacs-redisplay--standard-buffer-p buffer)
               (or (and (integerp emacs-redisplay--ml-point-override)
                        emacs-redisplay--ml-point-override)
                   (and window (emacs-window-point window))
                   (with-current-buffer buffer (point)))))
         (emacs-redisplay--mode-line-end
          (and window (emacs-window-window-parameter
                       window 'emacs-redisplay-window-end)))
         (mode-format (emacs-redisplay--mode-line-format buffer window))
         (header-format (emacs-redisplay--header-line-format buffer window))
         (mode-face (if (and window
                             (eq window (emacs-window-selected-window)))
                        'mode-line 'mode-line-inactive))
         (frame-key
          (and emacs-redisplay--xcb-window-p
               (emacs-redisplay--frame-line-span-key
                window buffer width mode-format header-format mode-face
                line-point)))
         ;; Spans already evaluated in this paint frame need no format keys.
         (cached (and frame-key
                      (emacs-redisplay--frame-line-span-cache-get
                       window frame-key)))
         (mode-key
          (let ((started (and emacs-redisplay--trace-enabled (float-time))))
            (prog1 (and (not cached)
                        (emacs-redisplay--mode-line-cache-key
                         mode-format buffer width mode-face))
              (when started
                (setq emacs-redisplay--trace-mode-key-ms
                      (+ emacs-redisplay--trace-mode-key-ms
                         (* 1000.0 (- (float-time) started))))))))
         (header-key
          (let ((started (and emacs-redisplay--trace-enabled (float-time))))
            (prog1 (and (not cached)
                        (emacs-redisplay--mode-line-cache-key
                         header-format buffer width 'header-line))
              (when started
                (setq emacs-redisplay--trace-header-key-ms
                      (+ emacs-redisplay--trace-header-key-ms
                         (* 1000.0 (- (float-time) started)))))))))
    (let ((patched nil))
      (if cached
          (emacs-redisplay--line-spans-set-point cached rendered-point)
        (let ((result
               (if (or (and old-spans
             (not (eq mode-key emacs-redisplay--mode-line-cache-dynamic))
             (not (eq header-key emacs-redisplay--mode-line-cache-dynamic))
             (emacs-redisplay--ml-cache-key-equal-p mode-key (nth 4 old-spans))
             (emacs-redisplay--ml-cache-key-equal-p header-key (nth 5 old-spans)))
                       (and old-spans
                            (setq patched
                                  (emacs-redisplay--position-patched-line-spans
                                   window old-spans mode-key header-key
                                   rendered-point))))
        (or patched old-spans)
      (let* ((mode-fallback nil) (header-fallback nil)
             ;; format-mode-line selects WINDOW internally.  Calling it from
             ;; redisplay can re-enter window selection, so use the existing
             ;; span walker for dynamic formats and evaluate each :eval once.
             (mode-text
              (progn
                (setq mode-fallback
                      (let ((started (and emacs-redisplay--trace-enabled (float-time))))
                        (prog1
                            (let ((emacs-redisplay--ml-public nil)
                                  (emacs-redisplay--ml-record-line-number-field t)
                                  (emacs-redisplay--ml-element-number 0)
                                  (emacs-redisplay--ml-call-depth 0)
                                  (emacs-redisplay--ml-risky nil)
                                  (emacs-redisplay--ml-trace-active emacs-redisplay--trace-enabled)
                                  (emacs-redisplay--ml-trace-layer 0)
                                  (emacs-redisplay--ml-trace-top-index -1)
                                  (emacs-redisplay--ml-trace-path nil)
                                  (emacs-redisplay--mode-line-window window)
                                  (emacs-redisplay--mode-line-end
                                   (and window (emacs-window-window-parameter
                                                window 'emacs-redisplay-window-end))))
                              (emacs-redisplay--ml-spans
                               mode-format buffer mode-face width 0))
                          (when started
                            (setq emacs-redisplay--trace-mode-eval-ms
                                  (+ emacs-redisplay--trace-mode-eval-ms
                                     (* 1000.0 (- (float-time) started))))))))
                (mapconcat #'car mode-fallback "")))
             (header-text
              (if (null header-format)
                  ""
                (setq header-fallback
                      (let ((started (and emacs-redisplay--trace-enabled (float-time))))
                        (prog1
                            (let ((emacs-redisplay--ml-trace-active emacs-redisplay--trace-enabled)
                                  (emacs-redisplay--ml-trace-layer 1)
                                  (emacs-redisplay--ml-trace-top-index -1)
                                  (emacs-redisplay--ml-trace-path nil))
                              (emacs-redisplay--ml-spans header-format buffer
                                                        'header-line width 0))
                          (when started
                            (setq emacs-redisplay--trace-header-eval-ms
                                  (+ emacs-redisplay--trace-header-eval-ms
                                     (* 1000.0 (- (float-time) started))))))))
                (mapconcat #'car header-fallback "")))
             (old-mode-text (emacs-redisplay--line-spans-mode-text old-spans))
             (old-header-text (and old-spans (nth 3 old-spans)))
             (mode-spans
              (cond
               ((and old-spans
                     (equal-including-properties mode-text old-mode-text))
                (car old-spans))
               (mode-fallback mode-fallback)
               (t (emacs-redisplay--formatted-line-spans mode-text mode-face))))
             (header-spans
              (cond
               ((and old-spans
                     (equal-including-properties header-text old-header-text))
                (cadr old-spans))
               (header-fallback header-fallback)
               (t (emacs-redisplay--formatted-line-spans
                   header-text 'header-line)))))
        (let* ((line-number-locators
                (emacs-redisplay--mode-line-number-field-locators
                 mode-spans window))
               (percent-locators
                (emacs-redisplay--mode-line-percent-field-locators
                 mode-spans window)))
          ;; The locator is cache metadata, not a display property.  Remove
          ;; the temporary marker after recording it so glyph rows and their
          ;; hashes keep exactly the normal mode-line properties.
          (dolist (span mode-spans)
            (let ((text (car span)))
              (when (> (length text) 0)
                (remove-text-properties
                 0 (length text)
                 '(emacs-redisplay--ml-line-number-field nil
                   emacs-redisplay--ml-line-number-field-padding nil
                   emacs-redisplay--ml-line-number-padding nil
                   emacs-redisplay--ml-percent-field nil)
                 text))))
          (when (> (length mode-text) 0)
            (remove-text-properties
             0 (length mode-text)
             '(emacs-redisplay--ml-line-number-field nil
               emacs-redisplay--ml-line-number-field-padding nil
               emacs-redisplay--ml-line-number-padding nil
               emacs-redisplay--ml-percent-field nil)
             mode-text))
          (list mode-spans header-spans mode-text header-text mode-key header-key
                line-number-locators nil buffer nil percent-locators))))))
          (setq result
                (emacs-redisplay--line-spans-set-point result rendered-point))
          (when frame-key
            (emacs-redisplay--frame-line-span-cache-put window frame-key result))
          result)))))

(defun emacs-redisplay--cursor-only-line-spans
    (window buffer old-spans width old-point new-point)
  "Reuse OLD-SPANS when point leaves every displayed position field unchanged."
  ;; Compare `%l' through the per-window line cache before other point fields.
  ;; The rendered `%l' is an exact line anchor for its recorded point.  Keep
  ;; that point with the spans because a later fingerprint can be newer than
  ;; the mode-line paint after a redisplay short-circuit.
  (let* ((standard-buffer-p (emacs-redisplay--standard-buffer-p buffer))
         (mode-format (and standard-buffer-p
                           (emacs-redisplay--mode-line-format buffer window)))
         (header-format (and standard-buffer-p
                             (emacs-redisplay--header-line-format buffer window)))
         (emacs-redisplay--mode-line-window window)
         (mode-codes (and standard-buffer-p
                          (emacs-redisplay--mode-line-point-codes-cached
                           mode-format buffer)))
         (header-codes (and standard-buffer-p
                            (emacs-redisplay--mode-line-point-codes-cached
                             header-format buffer)))
         ;; These two fields describe the unchanged viewport, independently
         ;; of point. Avoid formatting them twice for each cursor move.
         (mode-codes (if (and emacs-redisplay--xcb-window-p (listp mode-codes))
                         (remq ?p (remq ?P mode-codes)) mode-codes))
         (header-codes (if (and emacs-redisplay--xcb-window-p (listp header-codes))
                           (remq ?p (remq ?P header-codes)) header-codes))
         (line-number-codes-p
          (and (listp mode-codes) (memq ?l mode-codes)))
         (mode-end (and window
                        (emacs-window-window-parameter
                         window 'emacs-redisplay-window-end)))
         (old-line
          (and line-number-codes-p (integerp old-point)
               (or (and old-spans
                        (or (null (nth 8 old-spans))
                            (eq buffer (nth 8 old-spans)))
                        (emacs-redisplay--cursor-only-cached-line-number
                         old-spans))
                   (let ((emacs-redisplay--ml-point-override old-point))
                     (emacs-redisplay--ml-line buffer)))))
         (old-anchor
          (and line-number-codes-p (integerp old-point)
               (or (and old-spans (> (length old-spans) 9)
                        (integerp (nth 9 old-spans))
                        (nth 9 old-spans))
                   old-point)))
         (new-line
          (and line-number-codes-p (integerp new-point)
               (or (and (integerp old-line) (integerp old-anchor)
                        (<= (abs (- new-point old-anchor)) 4096)
                        (+ old-line
                           (with-current-buffer buffer
                             (save-restriction
                               (emacs-redisplay--ml-newlines-between
                                old-anchor new-point)))))
                   (let ((emacs-redisplay--ml-point-override new-point))
                     (emacs-redisplay--ml-line buffer)))))
         (line-number-format-p
          (or (eq mode-codes :dynamic) (eq header-codes :dynamic)
              (and (listp mode-codes) (memq ?l mode-codes))
              (and (listp header-codes) (memq ?l header-codes))))
         (line-number-unchanged
          (if line-number-codes-p
              (and (integerp old-line) (integerp new-line) (= old-line new-line))
            (or (not line-number-format-p)
                (emacs-redisplay--point-line-number-equal-p
                 buffer old-point new-point))))
         ;; A prior redisplay short-circuit can advance the fingerprint point
         ;; without replacing stale line spans.  Equal stored points therefore
         ;; need one snapshot before those spans can be trusted again.
         (same-point-line-field
          (and line-number-format-p
               (integerp old-point) (integerp new-point)
               (= old-point new-point)))
         (line-number-other-fields-equal
          (and standard-buffer-p old-spans
               (or (null (nth 8 old-spans)) (eq buffer (nth 8 old-spans)))
               line-number-codes-p
               (not line-number-unchanged)
               (emacs-redisplay--mode-line-point-values-equal-except-code-p
                mode-format buffer old-point new-point mode-end width
                mode-codes ?l)
               (emacs-redisplay--mode-line-point-values-equal-except-code-p
                header-format buffer old-point new-point mode-end width
                header-codes nil)))
         (point-fields-equal
          (and standard-buffer-p old-spans
               (or (not emacs-redisplay--xcb-window-p)
                   (and (not (eq mode-codes :dynamic))
                        (not (eq header-codes :dynamic))))
               (or (null (nth 8 old-spans)) (eq buffer (nth 8 old-spans)))
               line-number-unchanged
               (or (and emacs-redisplay--xcb-window-p
                        (or (null mode-codes) (equal mode-codes '(?l)))
                        (null header-codes))
                   (emacs-redisplay--mode-line-point-values-equal-p
                    window buffer old-point new-point width)))))
    ;; A full snapshot can be needed when another point field (for example
    ;; `%p') changes with `%l'.  Seed its line lookup from the nearby value
    ;; above so that snapshot does not fall back to counting from a buffer edge.
    (when (and line-number-codes-p (integerp new-point) (integerp new-line)
               (not same-point-line-field))
      (with-current-buffer buffer
        (emacs-redisplay--ml-line-cache-put
         window new-point new-line
         (if (fboundp 'buffer-chars-modified-tick)
             (buffer-chars-modified-tick)
           (buffer-modified-tick))
         (point-min))))
    (cond
     ((and standard-buffer-p line-number-other-fields-equal
           (not line-number-unchanged) (not same-point-line-field))
      (or (emacs-redisplay--cursor-only-mode-line-number-spans
           window old-spans old-line new-line new-point)
          (emacs-redisplay--snapshot-line-spans
           window buffer width old-spans new-point)))
     ((and standard-buffer-p point-fields-equal
           (not same-point-line-field))
      old-spans)
     (t
      (emacs-redisplay--snapshot-line-spans
       window buffer width
       (unless (and same-point-line-field line-number-codes-p) old-spans)
       new-point)))))

(defun emacs-redisplay--cursor-only-cached-line-number (spans)
  "Return the numeric `%l' field in SPANS, or nil when it is not usable."
  (let* ((locators (nth 6 spans))
         (locator (and (consp locators) (null (cdr locators)) (car locators)))
         (text (and locator (aref locator 5))))
    (and (stringp text)
         (string-match-p "\\`[0-9]+\\'" text)
         (string-to-number text))))

(defun emacs-redisplay--fingerprints-equal-except-indices
    (old-fp new-fp ignored-indices)
  "Compare fingerprint sequences without copying, skipping IGNORED-INDICES."
  (when (and old-fp new-fp (= (length old-fp) (length new-fp)))
    (let ((index 0)
          (same t)
          (vectors (and (vectorp old-fp) (vectorp new-fp)))
          (length (length old-fp))
          old new)
      (while (and same (< index length))
        ;; Nearly every element is the same object in both; test that first.
        (if vectors
            (setq old (aref old-fp index) new (aref new-fp index))
          (setq old (elt old-fp index) new (elt new-fp index)))
        (unless (or (eq old new) (memq index ignored-indices))
          (setq same (equal old new)))
        (setq index (1+ index)))
      same)))

(defun emacs-redisplay--cursor-only-inputs-equal-p (old-fp new-fp)
  "Whether OLD-FP and NEW-FP differ only in buffer/window point fields."
  (when (and (vectorp old-fp) (vectorp new-fp) (> (length old-fp) 23)
             (= (length old-fp) (length new-fp))
             (equal (aref old-fp 5) (aref new-fp 5))
             (equal (aref old-fp 6) (aref new-fp 6)))
    (let ((comparison (copy-sequence new-fp)))
      (aset comparison 2 (aref old-fp 2))
      (aset comparison 7 (aref old-fp 7))
      (aset comparison 23 (aref old-fp 23))
      (equal old-fp comparison))))

(defun emacs-redisplay--cursor-only-line-spans-unchanged-p (old new)
  "Whether OLD and NEW contain equal rendered mode/header span lists."
  (and (consp old) (consp new)
       (equal (car old) (car new))
       (equal (cadr old) (cadr new))))

(defun emacs-redisplay--edit-shifted-bound-p (old new start old-end delta)
  "Whether bound NEW is OLD moved by replacing [START, OLD-END) with DELTA more.
Bounds before the edit stay, bounds after it shift by DELTA, and bounds
inside it may land anywhere in the replacement."
  (and (integerp old) (integerp new)
       (cond ((< old start) (= new old))
             ((> old old-end) (= new (+ old delta)))
             (t (and (>= new start) (<= new (+ old-end delta)))))))

(defun emacs-redisplay--overlay-fingerprint-shifted-p
    (old new start old-end delta)
  "Whether overlay snapshot NEW is OLD after one edit of [START, OLD-END).
DELTA is the edit's length change.  Only the bounds may move, and only
as the edit moves them."
  (and (listp old) (listp new) (= (length old) (length new))
       (catch 'differs
         (while old
           (let ((o (pop old)) (n (pop new)))
             (unless (and (emacs-redisplay--edit-shifted-bound-p
                           (nth 0 o) (nth 0 n) start old-end delta)
                          (emacs-redisplay--edit-shifted-bound-p
                           (nth 1 o) (nth 1 n) start old-end delta)
                          (equal (nth 2 o) (nth 2 n)))
               (throw 'differs nil))))
         t)))

(defun emacs-redisplay--edit-fingerprints-equal-p (old-fp new-fp region)
  "Whether OLD-FP and NEW-FP differ only as the edit in REGION moves them.
REGION is `emacs-redisplay--edit-region' for the edit since OLD-FP.  Fold
overlays after or around the edit move with it; the incremental rebuild
re-reads the overlays of the rows it rebuilds."
  (if (and (> (length old-fp) 49) (> (length new-fp) 49)
           (vectorp region) (= (length region) 14)
           (integerp (aref region 0)) (integerp (aref region 1))
           (integerp (aref region 4)))
      (and (emacs-redisplay--fingerprints-equal-except-indices
            old-fp new-fp '(1 2 4 5 7 23 39 49 51))
           (let ((old (aref old-fp 49)) (new (aref new-fp 49)))
             (or (equal old new)
                 (emacs-redisplay--overlay-fingerprint-shifted-p
                  old new (aref region 0) (aref region 1) (aref region 4))))
           ;; The first edit after a save flips only the modified flag; the
           ;; rebuild re-evaluates the mode line spans.
           (or (<= (length old-fp) 51)
               (equal (aref old-fp 51) (aref new-fp 51))
               (emacs-redisplay--buffer-state-modified-only-p
                (aref old-fp 51) (aref new-fp 51))))
    (emacs-redisplay--fingerprints-equal-except-indices
     old-fp new-fp '(1 2 4 5 7 23 39))))

(defun emacs-redisplay--buffer-state-modified-only-p (old new)
  "Whether buffer-state snapshots OLD and NEW differ only in the modified flag.
The first edit of an unmodified buffer flips it; the mode line is then
re-evaluated by the caller."
  (and (consp old) (consp new) (= (length old) 7) (= (length new) 7)
       (not (equal (nth 4 old) (nth 4 new)))
       (equal (butlast old 3) (butlast new 3))
       (equal (nthcdr 5 old) (nthcdr 5 new))))

(defun emacs-redisplay--modified-state-only-p
    (buffer window matrix new-fp width height)
  "Refresh WINDOW's status lines when only BUFFER's modified flag changed.
Saving or `set-buffer-modified-p' changes the mode line but no text row.
Return non-nil after installing NEW-FP in MATRIX."
  (let ((old-fp (emacs-redisplay-glyph-matrix-fingerprint matrix)))
    (when (and (vectorp old-fp) (vectorp new-fp)
               (> (length old-fp) 51) (= (length old-fp) (length new-fp))
               (eq (aref old-fp 0) buffer)
               (consp (aref old-fp 23))
               (emacs-redisplay--buffer-state-modified-only-p
                (aref old-fp 51) (aref new-fp 51))
               (emacs-redisplay--fingerprints-equal-except-indices
                old-fp new-fp '(23 51)))
      (let ((spans (emacs-redisplay--snapshot-line-spans
                    window buffer width (aref old-fp 23))))
        (unless (emacs-redisplay--cursor-only-line-spans-unchanged-p
                 (aref old-fp 23) spans)
          (emacs-redisplay--refresh-cursor-only-lines
           matrix window buffer width height spans)
          (setq emacs-redisplay--frame-title-update-needed t))
        (aset new-fp 23 spans)
        (setf (emacs-redisplay-glyph-matrix-fingerprint matrix) new-fp)
        t))))

(defun emacs-redisplay--insert-fingerprints-equal-p (old-fp new-fp)
  "Whether OLD-FP and NEW-FP differ only as one insertion at point moves them.
Inserting inside or before a folded body moves the fold overlays, so the
visible overlay snapshot may differ by exactly that shift."
  (if (and (> (length old-fp) 49) (> (length new-fp) 49))
      (and (emacs-redisplay--fingerprints-equal-except-indices
            old-fp new-fp '(1 2 4 5 7 23 39 49 51))
           (let ((old (aref old-fp 49)) (new (aref new-fp 49)))
             (or (equal old new)
                 (and (integerp (aref old-fp 2))
                      (emacs-redisplay--overlay-fingerprint-shifted-p
                       old new (aref old-fp 2) (aref old-fp 2) 1))))
           (or (<= (length old-fp) 51)
               (equal (aref old-fp 51) (aref new-fp 51))
               (emacs-redisplay--buffer-state-modified-only-p
                (aref old-fp 51) (aref new-fp 51))))
    (emacs-redisplay--fingerprints-equal-except-indices
     old-fp new-fp '(1 2 4 5 7 23 39))))

(defun emacs-redisplay--hidden-insert-only-p
    (buffer window matrix old-fp new-fp width height)
  "Handle one printable insertion when both points stay in hidden text.
Visible glyphs remain unchanged; shift row source positions lazily and refresh
only point-sensitive mode/header lines."
  (when (and (emacs-redisplay--standard-buffer-p buffer)
             old-fp new-fp (> (length old-fp) 39)
             (= (length old-fp) (length new-fp))
             (eq (aref old-fp 0) buffer)
             (eq window (emacs-window-selected-window))
             (eq buffer (emacs-window-window-buffer window))
             (equal (aref old-fp 6) (aref new-fp 6))
             (integerp (aref old-fp 1)) (integerp (aref new-fp 1))
             (= 1 (- (aref new-fp 1) (aref old-fp 1)))
             (integerp (aref old-fp 2)) (integerp (aref new-fp 2))
             (= 1 (- (aref new-fp 2) (aref old-fp 2)))
             (emacs-redisplay--point-hidden-p buffer (aref old-fp 2))
             (emacs-redisplay--point-hidden-p buffer (aref new-fp 2))
             (integerp (aref old-fp 4)) (integerp (aref new-fp 4))
             (= 1 (- (aref new-fp 4) (aref old-fp 4)))
             (integerp (aref old-fp 5)) (integerp (aref new-fp 5))
             (integerp (aref old-fp 39)) (integerp (aref new-fp 39))
             (or (emacs-redisplay--visible-insert-ticks-ok-p
                  buffer (- (aref new-fp 5) (aref old-fp 5))
                  (- (aref new-fp 39) (aref old-fp 39)))
                 ;; Preserve the hidden-insert case where font-lock advances
                 ;; the character tick without advancing the buffer tick.
                 (and (= 1 (- (aref new-fp 5) (aref old-fp 5)))
                      (= 2 (- (aref new-fp 39) (aref old-fp 39)))))
             (or (= 1 (- (aref new-fp 7) (aref old-fp 7)))
                 ;; The selected buffer point can advance before the window
                 ;; record is synchronized at the command-loop boundary.
                 (and (= (aref new-fp 7) (aref old-fp 7))
                      (= (aref new-fp 2) (1+ (aref old-fp 2)))))
             (emacs-redisplay--insert-fingerprints-equal-p old-fp new-fp))
    (let* ((old-point (aref old-fp 2))
           (new-point (aref new-fp 2))
           (text (with-current-buffer buffer
                   (buffer-substring-no-properties old-point new-point)))
           (safe-text (and (= (length text) 1)
                           (let ((char (aref text 0)))
                             (and (>= char 32) (<= char 126)))))
           (rows (emacs-redisplay-glyph-matrix-rows matrix))
           (updates nil)
           (safe-rows-p t))
      (dotimes (index (length rows))
        (let* ((row (aref rows index))
               (start (emacs-redisplay-glyph-row-start-pos row))
               (end (emacs-redisplay-glyph-row-end-pos row)))
          (when (and (integerp start) (integerp end))
            (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
                   (used (emacs-redisplay-glyph-row-used row))
                   (before nil) (after nil) (after-glyphs nil))
              (dotimes (column used)
                (let* ((glyph (aref glyphs column))
                       (position (and glyph
                                      (emacs-redisplay--effective-buf-pos row glyph))))
                  (when (integerp position)
                    (if (>= position old-point)
                        (setq after t after-glyphs (cons glyph after-glyphs))
                      (setq before t)))))
              (let ((shape-code
                     (+ (if (and (>= start old-point) before) 1 0)
                        (if (and (<= end old-point) after) 2 0))))
                (when (> shape-code 0)
                  (setq safe-rows-p nil)
                  (when (and emacs-redisplay--trace-enabled
                             (= emacs-redisplay--trace-shape-row -1))
                    (setq emacs-redisplay--trace-shape-row index
                          emacs-redisplay--trace-shape-code shape-code))))
              (let* ((delta (if (or (and after (not before))
                                   (and (>= start old-point) (not before)))
                               1 0))
                     (new-start (if (>= start old-point) (1+ start) start))
                     (new-end (if (> end old-point) (1+ end) end))
                     (glyph-shifts (and before after after-glyphs)))
                (push (list row delta new-start new-end glyph-shifts) updates))))))
      (when (and emacs-redisplay--trace-enabled
                 (not (and safe-text safe-rows-p)))
        (setq emacs-redisplay--trace-hi-site (if safe-text 24 23)))
      (when (and safe-text safe-rows-p)
        (dolist (update updates)
          (let ((row (nth 0 update)) (delta (nth 1 update)))
            (emacs-redisplay--shift-row-positions
             row delta (nth 2 update) (nth 3 update))
            (dolist (glyph (nth 4 update))
              (let ((position (emacs-redisplay-glyph-buf-pos glyph)))
                (when (integerp position)
                  (setf (emacs-redisplay-glyph-buf-pos glyph) (1+ position)))))))
        (let ((old-window-end
               (emacs-window-window-parameter
                window 'emacs-redisplay-window-end)))
          (when (and (integerp old-window-end) (>= old-window-end old-point))
            (emacs-window-set-window-parameter
             window 'emacs-redisplay-window-end (1+ old-window-end))))
        ;; A rebuild after scrolling must not reuse source rows with positions
        ;; from before the hidden insertion.  The painted matrix stays valid.
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-source-cache nil)
        ;; The visible glyph rows and their relative input keys did not change.
        ;; Keep the painter's keys so it redraws only a changed mode line;
        ;; the source cache above still forces a rebuild after later scrolling.
        (unless (= (aref new-fp 7) new-point)
          (emacs-window-set-window-point window new-point)
          (aset new-fp 7 new-point))
        (let* ((line-spans
                (if (and (> (length old-fp) 51)
                         (not (equal (aref old-fp 51) (aref new-fp 51))))
                    ;; The modified flag flipped: evaluate the whole mode
                    ;; line, as the visible-insert path does.
                    (emacs-redisplay--snapshot-line-spans
                     window buffer width (aref old-fp 23))
                  (emacs-redisplay--cursor-only-line-spans
                   window buffer (aref old-fp 23) width old-point new-point))))
          (unless (equal (aref old-fp 23) line-spans)
            (emacs-redisplay--refresh-cursor-only-lines
             matrix window buffer width height line-spans))
          (aset new-fp 23 line-spans)
          (setf (emacs-redisplay-glyph-matrix-cursor matrix) nil
                (emacs-redisplay-glyph-matrix-fingerprint matrix) new-fp))
        t))))

(defun emacs-redisplay--hidden-insert-reject-site
    (buffer window old-fp new-fp)
  "Return the numeric first failed guard for the hidden-insert fast path.
Sites 1–22 map to its ordered preconditions; 23 and 24 cover text and row
shape rejection after those preconditions pass."
  (cond
   ((not (emacs-redisplay--standard-buffer-p buffer)) 1)
   ((not old-fp) 2)
   ((not new-fp) 3)
   ((not (> (length old-fp) 39)) 4)
   ((/= (length old-fp) (length new-fp)) 5)
   ((not (eq (aref old-fp 0) buffer)) 6)
   ((not (eq window (emacs-window-selected-window))) 7)
   ((not (eq buffer (emacs-window-window-buffer window))) 8)
   ((not (equal (aref old-fp 6) (aref new-fp 6))) 9)
   ((not (and (integerp (aref old-fp 1)) (integerp (aref new-fp 1)))) 10)
   ((/= 1 (- (aref new-fp 1) (aref old-fp 1))) 11)
   ((not (and (integerp (aref old-fp 2)) (integerp (aref new-fp 2)))) 12)
   ((/= 1 (- (aref new-fp 2) (aref old-fp 2))) 13)
   ((not (emacs-redisplay--point-hidden-p buffer (aref old-fp 2))) 14)
   ((not (emacs-redisplay--point-hidden-p buffer (aref new-fp 2))) 15)
   ((not (and (integerp (aref old-fp 4)) (integerp (aref new-fp 4)))) 16)
   ((/= 1 (- (aref new-fp 4) (aref old-fp 4))) 17)
   ((not (and (integerp (aref old-fp 5)) (integerp (aref new-fp 5)))) 18)
   ((not (and (integerp (aref old-fp 39)) (integerp (aref new-fp 39)))) 19)
   ((not (or (emacs-redisplay--visible-insert-ticks-ok-p
              buffer (- (aref new-fp 5) (aref old-fp 5))
              (- (aref new-fp 39) (aref old-fp 39)))
             (and (= 1 (- (aref new-fp 5) (aref old-fp 5)))
                  (= 2 (- (aref new-fp 39) (aref old-fp 39)))))) 20)
   ((not (or (= 1 (- (aref new-fp 7) (aref old-fp 7)))
             (and (= (aref new-fp 7) (aref old-fp 7))
                  (= (aref new-fp 2) (1+ (aref old-fp 2)))))) 21)
   ((not (emacs-redisplay--insert-fingerprints-equal-p old-fp new-fp)) 22)
   (t 0)))
(defun emacs-redisplay--ml-cache-values-current-p (entries symbols buffer)
  "Whether ENTRIES still hold the cache keys of SYMBOLS' values in BUFFER.
ENTRIES is an alist in the order of SYMBOLS."
  (let ((same t))
    (while (and same symbols)
      (let ((value (emacs-redisplay--ml-local (car symbols) buffer nil))
            (key (cdr (car entries))))
        (setq same (and (eq (car-safe (car entries)) (car symbols))
                        (or (and (eq (car-safe key) :identity)
                                 (eq (cadr key) value))
                            (equal key (emacs-redisplay--ml-cache-value-key value))))
              symbols (cdr symbols)
              entries (cdr entries))))
    (and same (null entries))))

(defun emacs-redisplay--visible-insert-line-spans-stable-p
    (window buffer old-spans width old-point new-point)
  "Whether a printable insertion leaves cached standard mode/header lines intact."
  (let* ((mode-key (nth 4 old-spans))
         (header-key (nth 5 old-spans))
         (mode-face (if (eq window (emacs-window-selected-window))
                        'mode-line 'mode-line-inactive))
         (header-format (emacs-redisplay--header-line-format buffer window))
         (variables
          ;; The order in which the key was built.
          '(mode-line-front-space mode-line-mule-info mode-line-client
            mode-line-modified mode-line-remote mode-line-window-dedicated
            mode-line-frame-identification mode-line-buffer-identification
            mode-line-position project-mode-line project-mode-line-format
            vc-mode mode-line-modes mode-line-misc-info mode-line-end-spaces
            mode-line-modes-delimiters global-mode-string)))
    (and (vectorp mode-key) (> (length mode-key) 20)
         (eq (aref mode-key 0) :standard)
         (= (aref mode-key 1) width)
         (eq (aref mode-key 2) mode-face)
         (equal (aref mode-key 3) (buffer-name buffer))
         (equal (aref mode-key 4) (emacs-redisplay--ml-local 'buffer-file-name buffer nil))
         (eq (aref mode-key 5) (emacs-redisplay--ml-local 'major-mode buffer nil))
         (equal (aref mode-key 6) (emacs-redisplay--ml-local 'mode-name buffer nil))
         (equal (aref mode-key 7) (buffer-modified-p buffer))
         (equal (aref mode-key 8) (emacs-redisplay--ml-local 'buffer-read-only buffer nil))
         (equal (aref mode-key 9) (emacs-redisplay--ml-narrowed-p buffer))
         (not (emacs-redisplay--ml-local 'column-number-mode buffer nil))
         (not (emacs-redisplay--ml-local 'size-indication-mode buffer nil))
         (equal (aref mode-key 13) (emacs-redisplay--ml-local 'default-directory buffer nil))
         (equal (aref mode-key 14)
                (emacs-redisplay--ml-local 'buffer-file-coding-system buffer nil))
         (equal (aref mode-key 15)
                (emacs-redisplay--ml-cache-minor-mode-key buffer))
         (emacs-redisplay--ml-cache-values-current-p
          (aref mode-key 16) variables buffer)
         (and (null header-format)
              (vectorp header-key) (= (length header-key) 3)
              (eq (aref header-key 0) :empty)
              (= (aref header-key 1) width))
         (emacs-redisplay--mode-line-point-values-equal-p
          window buffer old-point new-point width))))

(defun emacs-redisplay--visible-insert-ticks-ok-p (buffer tick-delta chars-delta)
  "Whether BUFFER's one-character insert ticks match a fast-path-safe edit."
  (or (and (= tick-delta 1) (= chars-delta 1))
      ;; In the command loop, font-lock/JIT can advance the buffer tick twice
      ;; while the character tick records only the single inserted character.
      (and (= tick-delta 2) (= chars-delta 1)
           (buffer-local-value (intern "font-lock-mode") buffer)
           (buffer-local-value (intern "jit-lock-mode") buffer))
      ;; Font lock can also add one or two character-tick increments while
      ;; decorating the inserted character, with one extra buffer-tick step.
      (and (= tick-delta 2)
           (memq chars-delta '(2 3))
           (buffer-local-value (intern "font-lock-mode") buffer)
           (buffer-local-value (intern "jit-lock-mode") buffer))
      ;; In the command loop, insertion can advance the buffer tick once while
      ;; font-lock/JIT apply two property updates to the inserted character.
      (and (= tick-delta 1)
           (= chars-delta 3)
           (buffer-local-value (intern "font-lock-mode") buffer)
           (buffer-local-value (intern "jit-lock-mode") buffer))))

(defun emacs-redisplay--overlay-string-enters-row-p
    (overlays buffer row-start old-point new-point)
  "Whether an overlay string may reach the row at ROW-START from the row above.
Such a string wraps, so the row cannot be rendered from ROW-START alone.
An insertion at ROW-START may already have moved the string from OLD-POINT
to NEW-POINT."
  (and overlays
       (let ((before (with-current-buffer buffer (char-before row-start))))
         (and before (not (= before ?\n))))
       (or (emacs-redisplay--overlays-with-before-string-at overlays row-start)
           (emacs-redisplay--overlays-with-after-string-ending-at
            overlays row-start)
           (and (= old-point row-start)
                (or (emacs-redisplay--overlays-with-before-string-at
                     overlays new-point)
                    (emacs-redisplay--overlays-with-after-string-ending-at
                     overlays new-point))))
       t))

(defun emacs-redisplay--visible-insert-empty-tail-p (entry end)
  "Whether ENTRY is the empty terminal row at END, ignoring number columns.
A `line-prefix' property at END leaves source-less prefix glyphs in it."
  (and entry
       (= (nth 1 entry) end)
       (= (nth 2 entry) end)
       (let* ((glyphs (car entry))
              (column (or (nth 9 entry) 0))
              (empty t))
         (while (and empty (< column (length glyphs)))
           (let ((glyph (aref glyphs column)))
             (when (and glyph (emacs-redisplay-glyph-buf-pos glyph))
               (setq empty nil)))
           (setq column (1+ column)))
         empty)))

;; Folded viewports are tokenized in one pass, so they leave no per-line
;; token cache.  This snapshot records the rendering properties of their
;; visible source lines instead, for the silent-edit confinement check.
(defun emacs-redisplay--fold-line-spans (buffer start end overlays)
  "Return confinement entries for the visible source of BUFFER's START..END.
Every source line outside invisible overlays, cut at their edges, yields
one entry ((FROM TEXT SPANS)); each hidden run yields ((FROM :hidden
LENGTH)), whose text draws nothing while the overlays only move.  Entries
are in buffer order and cover START..END."
  (let ((hidden nil) (out nil))
    (with-current-buffer buffer
      (dolist (overlay overlays)
        (let ((value (emacs-redisplay--ovly-prop overlay 'invisible))
              (bounds (emacs-redisplay--ovly-bounds overlay)))
          (when (and value bounds (invisible-p value))
            (push bounds hidden))))
      (setq hidden (sort hidden (lambda (a b) (< (car a) (car b)))))
      (let ((pos start))
        (dolist (range (append hidden (list (cons end end))))
          (let ((stop (min end (max pos (car range)))))
            (while (< pos stop)
              (let ((to (or (save-excursion
                              (goto-char pos)
                              (search-forward "\n" stop t))
                            stop)))
                (push (list (list pos (buffer-substring-no-properties pos to)
                                  (emacs-redisplay--line-property-spans
                                   buffer pos to)))
                      out)
                (setq pos to)))
            (let ((hidden-end (min end (cdr range))))
              (when (< pos hidden-end)
                (push (list (list pos :hidden (- hidden-end pos))) out)
                (setq pos hidden-end)))))))
    (nreverse out)))

(defun emacs-redisplay--confinement-entry-end (key)
  "Return the end of confinement entry KEY, or nil when it is malformed."
  (let ((from (car-safe key)) (text (nth 1 key)))
    (and (integerp from)
         (cond ((stringp text) (+ from (length text)))
               ((and (eq text :hidden) (integerp (nth 2 key)))
                (+ from (nth 2 key)))))))

(defun emacs-redisplay--fold-line-spans-outside-edit (entries start end delta)
  "Keep fold snapshot ENTRIES outside the edited START..END, shifted by DELTA.
START..END is the current range; entries before START stay and entries
from the old end on move by DELTA."
  (let ((old-end (- end delta)) (out nil))
    (dolist (entry entries)
      (let* ((key (car entry)) (from (car key))
             (to (emacs-redisplay--confinement-entry-end key)))
        (cond ((null to))
              ((<= to start) (push entry out))
              ((>= from old-end)
               (push (list (cons (+ from delta) (cdr key))) out)))))
    (nreverse out)))

(defun emacs-redisplay--confinement-lines (window tick)
  "Return the source-line entries describing WINDOW's rows built at TICK.
A folded viewport's snapshot wins over the token cache; one recorded at
another buffer tick is stale, so nothing is returned and the caller
rebuilds."
  (let ((fold (emacs-window-window-parameter
               window 'emacs-redisplay-fold-line-spans)))
    (if (eq (car-safe fold) :fold)
        (and (eql (car-safe (cdr fold)) tick) (cddr fold))
      (emacs-window-window-parameter window 'emacs-redisplay-token-cache))))

(defun emacs-redisplay--fold-line-spans-after-insert
    (entries buffer point overlays)
  "Move snapshot ENTRIES past one character inserted at POINT in BUFFER.
The entry that holds POINT is read again; OVERLAYS are the window's."
  (let ((out nil) (done nil))
    (dolist (entry entries)
      (let* ((key (car entry)) (from (car key))
             (to (emacs-redisplay--confinement-entry-end key)))
        (cond
         ((null to))
         ((< to point) (push entry out))
         ((> from point) (push (list (cons (1+ from) (cdr key))) out))
         ;; A line ending at POINT grows only when it is the last one;
         ;; after a newline the next entry holds POINT.
         ((and (= to point) (stringp (nth 1 key))
               (string-suffix-p "\n" (nth 1 key)))
          (push entry out))
         ((and (not done) (stringp (nth 1 key)))
          (setq done t)
          (dolist (new (emacs-redisplay--fold-line-spans
                        buffer from (1+ to) overlays))
            (push new out)))
         ((= from point) (push (list (cons (1+ from) (cdr key))) out)))))
    (nreverse out)))

(defconst emacs-redisplay--text-outside-row-limit 20000
  "Longest visible text, in characters, kept to compare after a typed key.")

(defun emacs-redisplay--visible-text-runs (window tick from to)
  "Return the runs (START . END) of FROM..TO that WINDOW's folds do not hide.
The fold snapshot of TICK names the hidden runs.  They draw nothing while
their overlays only move, which the overlay snapshot proves.  Without a
snapshot that covers FROM..TO, the answer is the whole range."
  (let ((fold (emacs-window-window-parameter
               window 'emacs-redisplay-fold-line-spans))
        (position from) (runs nil))
    (when (and (eq (car-safe fold) :fold) (eql (cadr fold) tick))
      (dolist (entry (cddr fold))
        (let* ((key (car entry)) (start (max from (car key)))
               (end (emacs-redisplay--confinement-entry-end key)))
          (setq end (and end (min end to)))
          (when (and end position (< start end))
            (cond ((/= start position) (setq position nil))
                  (t (when (stringp (nth 1 key))
                       (if (and runs (= (cdar runs) start))
                           (setcdr (car runs) end)
                         (push (cons start end) runs)))
                     (setq position end)))))))
    (cond ((eql position to) (nreverse runs))
          ((< from to) (list (cons from to))))))

(defun emacs-redisplay--text-pieces (runs base)
  "Return a vector of (OFFSET . TEXT) for RUNS of the current buffer.
OFFSET counts from BASE, so the pieces stay right when they move with it."
  (vconcat (mapcar (lambda (run)
                     (cons (- (car run) base)
                           (buffer-substring (car run) (cdr run))))
                   runs)))

(defun emacs-redisplay--text-pieces-equal-p (pieces base)
  "Whether the current buffer still has PIECES, with properties, at BASE."
  (let ((index 0) (same t))
    (while (and same (< index (length pieces)))
      (let* ((piece (aref pieces index)) (start (+ base (car piece)))
             (end (+ start (length (cdr piece)))))
        (setq same (and (<= (point-min) start) (<= end (point-max))
                        (equal-including-properties
                         (cdr piece) (buffer-substring start end)))
              index (1+ index))))
    same))

(defun emacs-redisplay--text-outside-row-unchanged-p
    (window buffer tick row-start old-row-end)
  "Whether WINDOW's text outside one row kept its characters and properties.
One character was inserted between ROW-START and OLD-ROW-END of BUFFER.  The
answer is nil unless the last key was typed in that row and recorded the text
around it at TICK."
  (let ((state (emacs-window-window-parameter
                window 'emacs-redisplay-text-outside-row)))
    (and (vectorp state) (aref state 5) (eql (aref state 0) tick)
         (eql (aref state 2) row-start) (eql (aref state 3) old-row-end)
         (with-current-buffer buffer
           (and (<= (point-min) (aref state 1))
                (<= (1+ (aref state 4)) (point-max))
                (emacs-redisplay--text-pieces-equal-p (aref state 5) row-start)
                (emacs-redisplay--text-pieces-equal-p
                 (aref state 6) (1+ old-row-end)))))))

(defun emacs-redisplay--record-text-outside-row
    (window buffer rows old-tick new-tick row-start row-end)
  "Keep BUFFER's visible text around the row ROW-START..ROW-END of WINDOW.
ROWS now show the buffer at NEW-TICK.  A record of the same row from OLD-TICK
was just found unchanged, so it only moves by the inserted character.  The
row's own text is always kept, the text around it only when it is short.
Hidden text is not kept: in a folded buffer it is most of the text."
  (let ((state (emacs-window-window-parameter
                window 'emacs-redisplay-text-outside-row)))
    (if (and (vectorp state) (aref state 5) (eql (aref state 0) old-tick)
             (eql (aref state 2) row-start) (eql (aref state 3) (1- row-end)))
        (progn (aset state 0 new-tick)
               (aset state 3 row-end)
               (aset state 4 (1+ (aref state 4)))
               (aset state 7 (with-current-buffer buffer
                               (buffer-substring row-start row-end))))
      (let ((from row-start) (to row-end) (index 0))
        (while (< index (length rows))
          (let* ((row (aref rows index))
                 (start (and row (emacs-redisplay-glyph-row-start-pos row)))
                 (end (and row (emacs-redisplay-glyph-row-end-pos row))))
            (when (and (integerp start) (integerp end))
              (setq from (min from start) to (max to end))))
          (setq index (1+ index)))
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-text-outside-row
         (with-current-buffer buffer
           (setq from (max from (point-min)) to (min to (point-max)))
           (and (<= from row-start) (<= row-end to)
                (let* ((before (emacs-redisplay--visible-text-runs
                                window new-tick from row-start))
                       (after (emacs-redisplay--visible-text-runs
                               window new-tick row-end to))
                       (size (- row-end row-start))
                       (short nil))
                  (dolist (run before)
                    (setq size (+ size (- (cdr run) (car run)))))
                  (dolist (run after)
                    (setq size (+ size (- (cdr run) (car run)))))
                  (setq short (<= size emacs-redisplay--text-outside-row-limit))
                  (vector new-tick from row-start row-end to
                          (and short (emacs-redisplay--text-pieces
                                      before row-start))
                          (and short (emacs-redisplay--text-pieces
                                      after row-end))
                          (buffer-substring row-start row-end))))))))))

(defun emacs-redisplay--keep-unchanged-text-tick (window buffer matrix old-fp)
  "Advance OLD-FP to BUFFER's tick when WINDOW's text did not change.
`jit-lock-force-redisplay' clears and sets `fontified' after a key, which
moves the tick and leaves every character and property as it was painted.
The text recorded with the last typed key is compared; when it holds only the
typed row of MATRIX, the lines around it are compared as they were laid out."
  (let ((state (emacs-window-window-parameter
                window 'emacs-redisplay-text-outside-row))
        (old-tick (and old-fp (> (length old-fp) 39) (aref old-fp 5))))
    (when (and (vectorp state) (eql (aref state 0) old-tick)
               (eq buffer (aref old-fp 0)))
      (with-current-buffer buffer
        (let ((tick (buffer-modified-tick)))
          (when (and (/= tick old-tick)
                     (eql (buffer-chars-modified-tick) (aref old-fp 39))
                     (eql (point-min) (aref old-fp 3))
                     (<= (point-min) (aref state 1))
                     (<= (aref state 4) (point-max))
                     (equal-including-properties
                      (aref state 7)
                      (buffer-substring (aref state 2) (aref state 3)))
                     (if (aref state 5)
                         (and (emacs-redisplay--text-pieces-equal-p
                               (aref state 5) (aref state 2))
                              (emacs-redisplay--text-pieces-equal-p
                               (aref state 6) (aref state 3)))
                       (let ((start (aref state 2)) (end (aref state 3)))
                         (emacs-redisplay--edit-properties-confined-p
                          buffer matrix (vector start end start end 0) start end
                          (emacs-redisplay--confinement-lines window old-tick)))))
            (let ((fold (emacs-window-window-parameter
                         window 'emacs-redisplay-fold-line-spans)))
              (when (and (eq (car-safe fold) :fold) (eql (cadr fold) old-tick))
                (emacs-window-set-window-parameter
                 window 'emacs-redisplay-fold-line-spans
                 (cons :fold (cons tick (cddr fold))))))
            (aset state 0 tick)
            (aset old-fp 5 tick)))))))

(defun emacs-redisplay--visible-insert-silent-region (buffer old-fp new-fp)
  "Return BUFFER's edit record when a hook moved its tick past the insert.
A hook such as an `org-indent-mode' prefix refresh can change text
properties with modification hooks inhibited.  The buffer tick then passes
the record of the one-character insert while every character change, and
the edit bounds, are still recorded.  The caller must prove that no
property outside the rebuilt row changed."
  (let ((region (with-current-buffer buffer emacs-redisplay--edit-region)))
    (and (vectorp region) (= (length region) 14)
         ;; Slot 13, an edge of invisible text at the edit, is no obstacle:
         ;; the whole row is laid out again and the others are compared.
         (not (aref region 11)) (not (aref region 12))
         (eql (aref region 4) 1)
         (integerp (aref region 2)) (integerp (aref region 3))
         (integerp (aref region 6)) (integerp (aref new-fp 5))
         (< (aref region 6) (aref new-fp 5))
         ;; Properties may also have changed between the paint and the key;
         ;; the caller compares the text itself with what was painted.
         (integerp (aref region 5)) (integerp (aref old-fp 5))
         (>= (aref region 5) (aref old-fp 5))
         (eql (aref region 7) (aref old-fp 39))
         (eql (aref region 8) (aref new-fp 39))
         region)))

(defsubst emacs-redisplay--moved-plain-glyph (glyph char position)
  "Return a glyph like the plain GLYPH, for CHAR at POSITION.
`copy-sequence' on a record costs many times this constructor call."
  (emacs-redisplay--mint-glyph
   :char char :buf-pos position
   :face (emacs-redisplay--glyph-slot glyph face)
   :realized-face (emacs-redisplay--glyph-slot glyph realized-face)
   :face-id (emacs-redisplay--glyph-slot glyph face-id) :width 1
   :mouse-face (emacs-redisplay--glyph-slot glyph mouse-face)
   :pixel-advance (emacs-redisplay--glyph-slot glyph pixel-advance)
   :pixel-family (emacs-redisplay--glyph-slot glyph pixel-family)
   :pixel-height (emacs-redisplay--glyph-slot glyph pixel-height)))

(defun emacs-redisplay--fill-spliced-row (row vec at width start end)
  "Fill ROW with VEC like `emacs-redisplay--fill-row', given a one-glyph splice.
VEC equals ROW's glyphs up to index AT.  The hash is a polynomial over the
cells, so the cells before AT contribute the same before and after."
  (let* ((old (emacs-redisplay-glyph-row-glyphs row))
         (size (length old))
         (old-used (emacs-redisplay-glyph-row-used row))
         (n (length vec)))
    (if (/= size (max width n))
        (emacs-redisplay--fill-row row vec width start end)
      (let ((hash (- (emacs-redisplay-glyph-row-hash row)
                     (emacs-redisplay--row-hash-suffix old at old-used)))
            (i at))
        (while (< i n)
          (aset old i (aref vec i))
          (setq i (1+ i)))
        (setf (emacs-redisplay-glyph-row-used row) n
              (emacs-redisplay-glyph-row-start-pos row) start
              (emacs-redisplay-glyph-row-end-pos row) end
              (emacs-redisplay-glyph-row-pos-delta row) 0
              (emacs-redisplay-glyph-row-resolved-levels row) nil
              (emacs-redisplay-glyph-row-hash row)
              (logand #x3FFFFFFF
                      (+ hash (emacs-redisplay--row-hash-suffix old at n))))
        (emacs-redisplay--set-mode-line-row-damage row nil)))))

(defun emacs-redisplay--spliced-row-input-key (key vec at start)
  "Return the input key of VEC at START, reusing KEY of the row before a splice.
VEC has one more glyph than that row and equals it up to index AT."
  (if (and (consp (car-safe key)) (= (length key) (1- (length vec))))
      (nconc (take at key)
             (emacs-redisplay--row-input-key (substring vec at) start))
    (emacs-redisplay--row-input-key vec start)))

(defun emacs-redisplay--splice-inserted-glyph
    (row point start end char buffer width)
  "Return ROW's glyphs with CHAR inserted at POINT, or nil to rebuild the row.
START and END bound the row's text after the insertion in BUFFER, the current
buffer.  Only a row that shows each source character as one plain ASCII glyph
qualifies, and only when CHAR has the properties of the character before it;
its glyph is then a copy of that neighbour's.  Glyphs before POINT are reused
and those after it copied, since other rows may hold the same records."
  (let* ((old (emacs-redisplay-glyph-row-glyphs row))
         (delta (emacs-redisplay-glyph-row-pos-delta row))
         (line-end (if (eq (char-before end) ?\n) (1- end) end))
         (n (- line-end start))         ; glyphs after the insertion
         (at (- point start)))
    (when (and (= (emacs-redisplay-glyph-row-used row) (1- n))
               (> at 0) (= delta 0)
               (or (< line-end end) (= end (point-max)))
               (not mark-active)
               ;; A GUI frame always has a display table, usually an empty one.
               (not (emacs-redisplay--display-table-remaps-ascii-p
                     (emacs-redisplay--effective-display-table buffer)))
               (emacs-redisplay--pixel-ascii-run-p buffer)
               (equal (emacs-redisplay--properties-at point buffer)
                      (emacs-redisplay--properties-at (1- point) buffer))
               ;; Well inside the row, so no wrap or truncation can start.
               (< (+ n 2) (emacs-redisplay--wrap-capacity width))
               ;; Glyphs without a measured advance wrap by columns alone.
               (or (null (emacs-redisplay--glyph-slot
                          (aref old (1- at)) pixel-advance))
                   (not (numberp emacs-redisplay--pixel-row-capacity))
                   (<= emacs-redisplay--pixel-row-capacity 0)
                   (< (* (+ n 2) emacs-redisplay--pixel-cell-width)
                      emacs-redisplay--pixel-row-capacity)))
      (let ((new (make-vector n nil)) (i 0) (plain t))
        (while (and plain (< i (1- n)))
          (let* ((g (aref old i))
                 (c (and g (emacs-redisplay--glyph-slot g char))))
            (if (and (integerp c) (<= 32 c) (<= c 126)
                     (eql (emacs-redisplay--glyph-slot g buf-pos) (+ start i))
                     (eql (emacs-redisplay--glyph-slot g width) 1)
                     (null (emacs-redisplay--glyph-slot g display-spec))
                     (null (emacs-redisplay--glyph-slot g composition))
                     (null (emacs-redisplay--glyph-slot g synthetic))
                     (null (emacs-redisplay--glyph-slot g pixel-size))
                     ;; A wider font could overflow the row in pixels.
                     (<= (or (emacs-redisplay--glyph-slot g pixel-advance) 0)
                         emacs-redisplay--pixel-cell-width))
                (if (< i at) (aset new i g)
                  (aset new (1+ i) (emacs-redisplay--moved-plain-glyph
                                    g c (+ start i 1))))
              (setq plain nil)))
          (setq i (1+ i)))
        (when plain
          (aset new at (emacs-redisplay--moved-plain-glyph
                        (aref new (1- at)) char point))
          new)))))

;; SKK and similar input methods show pending keys as an overlay string at
;; point that changes on every key.  Such a change is redrawn with its row
;; when the overlays involved show nothing but plain ASCII strings.

(defun emacs-redisplay--metric-neutral-face-p (face)
  "Whether FACE, a face name or a list of them, keeps the default font metrics.
None of the attributes that choose the font or the row height may be
specified, inherited ones included; colours and underlines may."
  (let* ((faces (if (and face (symbolp face)) (list face) face)) (ok (consp faces)))
    (while (and ok faces)
      (let ((name (car faces)))
        (setq ok (and name (symbolp name) (facep name)))
        (dolist (attribute '(:family :foundry :font :height :width :weight
                             :slant :box))
          (when ok
            (setq ok (eq (face-attribute name attribute nil t) 'unspecified)))))
      (setq faces (cdr faces)))
    ok))

(defun emacs-redisplay--plain-overlay-string-p (value)
  "Whether VALUE is a printable ASCII string drawn in the default font metrics.
Its only text property may be a face that `emacs-redisplay--metric-neutral-face-p'
accepts."
  (and (stringp value)
       (string-match-p "\\`[ -~]*\\'" value)
       (let ((position 0) (length (length value)) (ok t))
         (while (and ok (< position length))
           (let ((properties (text-properties-at position value)))
             (while (and ok properties)
               (setq ok (and (eq (car properties) 'face)
                             (or (null (cadr properties))
                                 (emacs-redisplay--metric-neutral-face-p
                                  (cadr properties))))
                     properties (cddr properties))))
           (setq position (or (next-property-change position value) length)))
         ok)))

(defun emacs-redisplay--string-only-overlay-entry-p (entry)
  "Whether overlay snapshot ENTRY only shows plain printable ASCII strings.
Its properties may be `before-string' and `after-string' only, each nil or
a string that `emacs-redisplay--plain-overlay-string-p' accepts, so neither
the font, the height nor the line structure of its row changes."
  (let ((ok (and (consp entry) (integerp (nth 0 entry)) (integerp (nth 1 entry))))
        (props (nth 2 entry)))
    (while (and ok props)
      (let ((value (cadr props)))
        (setq ok (and (memq (car props) '(before-string after-string))
                      (or (null value)
                          (emacs-redisplay--plain-overlay-string-p value)))))
      (setq props (cddr props)))
    ok))

(defun emacs-redisplay--overlay-entries-shifted-p (old new point delta)
  "Whether overlay snapshot entry NEW is OLD after DELTA characters at POINT."
  (and (consp old) (consp new)
       (emacs-redisplay--edit-shifted-bound-p (nth 0 old) (nth 0 new) point point delta)
       (emacs-redisplay--edit-shifted-bound-p (nth 1 old) (nth 1 new) point point delta)
       (equal (nth 2 old) (nth 2 new))))

(defun emacs-redisplay--overlay-snapshot-string-change (old new point delta)
  "Return (LO . HI) when overlay snapshots OLD and NEW differ by string overlays.
NEW is OLD after DELTA characters were inserted at POINT, except for at
most two entries that were added, removed or changed.  Each of those must
satisfy `emacs-redisplay--string-only-overlay-entry-p'.  LO and HI bound
them in new buffer positions.  Return nil otherwise."
  (let ((ok (and (listp old) (listp new))) (changes 0) (lo nil) (hi nil))
    (while (and ok (or old new))
      (let ((o (car old)) (n (car new)) (changed nil))
        (cond
         ((and old new (emacs-redisplay--overlay-entries-shifted-p o n point delta))
          (setq old (cdr old) new (cdr new)))
         ((and old (emacs-redisplay--string-only-overlay-entry-p o)
               (or (null new)
                   (and (cdr old)
                        (emacs-redisplay--overlay-entries-shifted-p
                         (cadr old) n point delta))))
          (setq changed (list (nth 0 o) (+ (nth 1 o) (max delta 0))) old (cdr old)))
         ((and new (emacs-redisplay--string-only-overlay-entry-p n)
               (or (null old)
                   (and (cdr new)
                        (emacs-redisplay--overlay-entries-shifted-p
                         o (cadr new) point delta))))
          (setq changed (list (nth 0 n) (nth 1 n)) new (cdr new)))
         ((and old new (emacs-redisplay--string-only-overlay-entry-p o)
               (emacs-redisplay--string-only-overlay-entry-p n))
          (setq changed (list (min (nth 0 o) (nth 0 n))
                              (max (+ (nth 1 o) (max delta 0)) (nth 1 n)))
                old (cdr old) new (cdr new)))
         (t (setq ok nil)))
        (when changed
          (setq changes (1+ changes)
                lo (if lo (min lo (car changed)) (car changed))
                hi (if hi (max hi (cadr changed)) (cadr changed)))
          (when (> changes 2) (setq ok nil)))))
    (and ok lo (cons lo hi))))

(defun emacs-redisplay--visible-insert-char-p (char)
  "Whether CHAR, typed alone, may take the one-row insertion path.
Printable ASCII always may.  Another character may when it is one or two
columns wide and neither a control, format or combining character nor one
that the composition table may join to its neighbours; its row is then
tokenized again rather than spliced."
  (or (and (>= char 32) (<= char 126))
      (and (> char 127)
           (memq (char-width char) '(1 2))
           (not (memq (get-char-code-property char 'general-category)
                      '(Cc Cf Cs Co Cn Mn Mc Me Zl Zp)))
           (not (and (boundp 'composition-function-table)
                     (char-table-p composition-function-table)
                     (aref composition-function-table char))))))

(defun emacs-redisplay--visible-row-insert-only-p
    (buffer window matrix old-fp new-fp width height)
  "Update one visible row after a printable single-character insertion."
  (let ((silent nil) (overlay-range nil))
    (when (and (emacs-redisplay--standard-buffer-p buffer)
               old-fp new-fp (> (length old-fp) 39)
               (= (length old-fp) (length new-fp))
               (eq (aref old-fp 0) buffer)
               (eq window (emacs-window-selected-window))
               (eq buffer (emacs-window-window-buffer window))
               (= 1 (- (aref new-fp 1) (aref old-fp 1)))
               (= 1 (- (aref new-fp 2) (aref old-fp 2)))
               (= 1 (- (aref new-fp 4) (aref old-fp 4)))
               (integerp (aref old-fp 5)) (integerp (aref new-fp 5))
               (integerp (aref old-fp 39)) (integerp (aref new-fp 39))
               (or (emacs-redisplay--visible-insert-ticks-ok-p
                    buffer (- (aref new-fp 5) (aref old-fp 5))
                    (- (aref new-fp 39) (aref old-fp 39)))
                   (setq silent (emacs-redisplay--visible-insert-silent-region
                                 buffer old-fp new-fp)))
               (or (= 1 (- (aref new-fp 7) (aref old-fp 7)))
                   ;; The selected buffer point can advance before the window
                   ;; record is synchronized by the command loop.  Accept that
                   ;; one-character stale-window-point case and sync it below.
                   (and (= (aref new-fp 7) (aref old-fp 7))
                        (= (aref new-fp 2) (1+ (aref old-fp 2)))))
               (= (aref old-fp 6) (aref new-fp 6))
               (or (= (aref new-fp 2) (aref new-fp 7))
                   (and (= (aref new-fp 7) (aref old-fp 7))
                        (= (aref new-fp 2) (1+ (aref old-fp 2)))))
               (or (emacs-redisplay--insert-fingerprints-equal-p old-fp new-fp)
                   ;; Pending input-method keys shown as an overlay string.
                   (and (> (length old-fp) 49)
                        (emacs-redisplay--fingerprints-equal-except-indices
                         old-fp new-fp '(1 2 4 5 7 23 39 49 51))
                        (or (<= (length old-fp) 51)
                            (equal (aref old-fp 51) (aref new-fp 51))
                            (emacs-redisplay--buffer-state-modified-only-p
                             (aref old-fp 51) (aref new-fp 51)))
                        (setq overlay-range
                              (emacs-redisplay--overlay-snapshot-string-change
                               (aref old-fp 49) (aref new-fp 49) (aref old-fp 2) 1)))))
      (let* ((old-point (aref old-fp 2))
             (new-point (aref new-fp 2))
             (inserted (with-current-buffer buffer
                         (buffer-substring-no-properties old-point new-point)))
             (cursor (emacs-redisplay--cursor-for-point matrix old-point))
             (row-index (car-safe cursor))
             (rows (emacs-redisplay-glyph-matrix-rows matrix))
             (row (and (integerp row-index) (>= row-index 0)
                       (< row-index (length rows)) (aref rows row-index)))
             (row-start (and row (emacs-redisplay-glyph-row-start-pos row)))
             (old-row-end (and row (emacs-redisplay-glyph-row-end-pos row)))
             (new-row-end (and (integerp old-row-end) (1+ old-row-end)))
             (simple-layout
              (and
               ;; A wrapped continuation row is safe when tokenization below
               ;; proves the insertion still occupies exactly this rendered
               ;; row.  Numbered rows are rebuilt with the same local slice.
               (not (emacs-redisplay--ml-local 'line-prefix buffer nil))
               (not (emacs-redisplay--ml-local 'wrap-prefix buffer nil))
               (not (emacs-redisplay--right-divider-p window))
               (not (emacs-redisplay--window-margin-columns window))
               (or (not (fboundp 'window-hscroll))
                   (zerop (emacs-redisplay--window-hscroll window)))
               (not (eq (emacs-redisplay--explicit-buffer-paragraph-direction buffer)
                        'right-to-left)))))
        (when (and (= (length inserted) 1)
                   (emacs-redisplay--visible-insert-char-p (aref inserted 0))
                   ;; The typed character shows.  Hidden text may follow it, as
                   ;; at the end of a folded heading; its row ends after it.
                   (not (emacs-redisplay--point-hidden-p buffer old-point))
                   row (integerp row-start) (integerp old-row-end)
                   (<= row-start old-point) (<= old-point old-row-end)
                   (eq (emacs-redisplay-glyph-row-direction row) 'left-to-right)
                   ;; A truncated row is rejected below whatever the new
                   ;; tokens are; test it before tokenizing a long line.
                   (not (emacs-redisplay-glyph-row-left-truncated-p row))
                   (not (emacs-redisplay-glyph-row-right-truncated-p row))
                   simple-layout
                   ;; Changed overlay strings stay inside this row.
                   (or (null overlay-range)
                       (and (>= (car overlay-range) row-start)
                            (<= (cdr overlay-range) new-row-end)))
                   ;; A silent property change must stay inside the row that
                   ;; is tokenized again below.
                   (or (null silent)
                       (and (>= (aref silent 2) row-start)
                            (<= (aref silent 3) new-row-end)
                            (or (emacs-redisplay--text-outside-row-unchanged-p
                                 window buffer (aref old-fp 5) row-start old-row-end)
                                (emacs-redisplay--edit-properties-confined-p
                                 buffer matrix silent row-start new-row-end
                                 (emacs-redisplay--confinement-lines
                                  window (aref old-fp 5)))))))
          (let* ((numbers
                  (emacs-redisplay--ml-local 'display-line-numbers buffer nil))
                 (margin (if numbers
                             (emacs-redisplay--line-number-columns buffer)
                           0))
                 (reserved
                  (emacs-window-window-parameter
                   window 'emacs-redisplay-native-body-columns-reserved))
                 (body-width
                  (max 1 (- width
                            margin
                            (if (and (integerp reserved) (> reserved 0)) reserved 0))))
                 ;; Only this row is drawn again.  One character more on each
                 ;; side finds the strings that end or start at its edges.  A
                 ;; folded buffer has thousands of overlays further down.
                 (overlays (emacs-redisplay--overlays-in
                            (max (aref new-fp 3) (1- row-start))
                            (min (aref new-fp 4) (1+ new-row-end))
                            buffer))
                 (text (with-current-buffer buffer
                         (buffer-substring-no-properties row-start new-row-end)))
                 ;; Glyphs of a row of its own height carry its font size.
                 (emacs-redisplay--pixel-variable-row-height-p
                  (or emacs-redisplay--pixel-variable-row-height-p
                      (and (emacs-redisplay-glyph-row-pixel-height row) t)))
                 (emacs-redisplay--rebuild-pixel-face-cache
                  (or emacs-redisplay--rebuild-pixel-face-cache
                      (and emacs-redisplay--pixel-variable-row-height-p
                           (make-hash-table :test #'equal))))
                 (spliced
                  (and (null numbers) (null silent) (null overlays)
                       (null overlay-range)
                       (eq buffer (current-buffer))
                       ;; Splicing builds an ASCII glyph; others are tokenized.
                       (<= (aref inserted 0) 126)
                       (emacs-redisplay--splice-inserted-glyph
                        row old-point row-start new-row-end (aref inserted 0)
                        buffer body-width)))
                 (entries
                  (if spliced
                      (list (list spliced row-start new-row-end nil nil nil nil
                                  nil nil))
                    (emacs-redisplay--token-rows
                     (emacs-redisplay--display-tokens
                      text row-start buffer overlays)
                     row-start new-row-end body-width buffer)))
                 (_numbered
                  (when numbers
                    (setq entries
                          (emacs-redisplay--numbered-rows
                           entries buffer width margin new-point))))
                 (entry (car entries))
                 (tail (cadr entries))
                 (single-row-p
                  (and entry (= (nth 1 entry) row-start)
                       (= (nth 2 entry) new-row-end)
                       (or (null tail)
                           (emacs-redisplay--visible-insert-empty-tail-p
                            tail new-row-end))
                       (not (emacs-redisplay--overlay-string-enters-row-p
                             overlays buffer row-start old-point new-point)))))
            (when (and single-row-p
                       (not (nth 7 entry)) (not (nth 8 entry))
                       (not (emacs-redisplay--contains-rtl-strong-p text))
                       ;; Another font can draw a non-ASCII character: the row
                       ;; keeps its height only when its tallest glyph is the
                       ;; same and it does not become a tall row of Japanese
                       ;; text, or the row and those below would move.
                       (or (<= (aref inserted 0) 126)
                           (and (equal (emacs-redisplay--glyph-vector-pixel-height
                                        (car entry) 0)
                                       (emacs-redisplay--glyph-vector-pixel-height
                                        (emacs-redisplay-glyph-row-glyphs row) 0))
                                (or (not (emacs-redisplay--tall-fallback-text-p
                                          buffer old-point new-point))
                                    (emacs-redisplay--tall-fallback-text-p
                                     buffer row-start old-point)
                                    (emacs-redisplay--tall-fallback-text-p
                                     buffer new-point new-row-end)))))
              ;; A terminal newline emits an empty sentinel row; the previous
              ;; painted row remains the sole changed row.
              (setf (nth 3 entry)
                    (emacs-redisplay-glyph-row-continuation-p row))
              (let* ((vec (car entry))
                     (old-hash (emacs-redisplay-glyph-row-hash row))
                     (key (or (nth 4 entry)
                              (if spliced
                                  (emacs-redisplay--spliced-row-input-key
                                   (aref (emacs-redisplay-glyph-matrix-line-cache
                                          matrix)
                                         row-index)
                                   vec (- old-point row-start) row-start)
                                (emacs-redisplay--row-input-key vec row-start))))
                     (line-spans nil))
                (if spliced
                    (emacs-redisplay--fill-spliced-row
                     row vec (- old-point row-start) width row-start new-row-end)
                  (emacs-redisplay--fill-row row vec width row-start new-row-end))
                (when numbers
                  (emacs-redisplay--record-line-number-row-state
                   row (nth 9 entry) (nth 10 entry) (nth 11 entry) (nth 12 entry)))
                (setf (emacs-redisplay-glyph-row-continuation-p row) (nth 3 entry)
                      (emacs-redisplay-glyph-row-direction row) 'left-to-right
                      (emacs-redisplay-glyph-row-left-truncated-p row) (nth 7 entry)
                      (emacs-redisplay-glyph-row-right-truncated-p row) (nth 8 entry)
                      (emacs-redisplay-glyph-row-hash row)
                      (logxor (emacs-redisplay-glyph-row-hash row)
                              (if (nth 7 entry) #x40000000 0)
                              (if (nth 8 entry) #x80000000 0)))
                (aset (emacs-redisplay-glyph-matrix-line-cache matrix) row-index key)
                (aset (emacs-redisplay-glyph-matrix-dirty-set matrix) row-index
                      (/= old-hash (emacs-redisplay-glyph-row-hash row)))
                (let ((index (1+ row-index)))
                  (while (< index (length rows))
                    (let* ((after (aref rows index))
                           (after-start (emacs-redisplay-glyph-row-start-pos after))
                           (after-end (emacs-redisplay-glyph-row-end-pos after)))
                      (when (and (integerp after-start) (integerp after-end)
                                 (>= after-start old-row-end))
                        (emacs-redisplay--shift-row-positions
                         after 1 (1+ after-start) (1+ after-end))))
                    (setq index (1+ index))))
                (let ((old-window-end
                       (emacs-window-window-parameter
                        window 'emacs-redisplay-window-end)))
                  (when (and (integerp old-window-end) (>= old-window-end old-point))
                    (emacs-window-set-window-parameter
                     window 'emacs-redisplay-window-end (1+ old-window-end))))
                (unless (= (aref new-fp 7) new-point)
                  (emacs-window-set-window-point window new-point)
                  (aset new-fp 7 new-point))
                (setq line-spans
                      (if (emacs-redisplay--visible-insert-line-spans-stable-p
                           window buffer (aref old-fp 23) width old-point new-point)
                          (aref old-fp 23)
                        (emacs-redisplay--snapshot-line-spans
                         window buffer width (aref old-fp 23))))
                (unless (equal (aref old-fp 23) line-spans)
                  (emacs-redisplay--refresh-cursor-only-lines
                   matrix window buffer width height line-spans))
                (aset new-fp 23 line-spans)
                (let ((fold (emacs-window-window-parameter
                             window 'emacs-redisplay-fold-line-spans)))
                  (when (eq (car-safe fold) :fold)
                    (emacs-window-set-window-parameter
                     window 'emacs-redisplay-fold-line-spans
                     (and (eql (cadr fold) (aref old-fp 5))
                          (cons :fold
                                (cons (aref new-fp 5)
                                      (emacs-redisplay--fold-line-spans-after-insert
                                       (cddr fold) buffer old-point overlays)))))))
                (when silent
                  (emacs-redisplay--record-text-outside-row
                   window buffer rows (aref old-fp 5) (aref new-fp 5)
                   row-start new-row-end)
                  ;; Keep later cached lines at their new positions so the
                  ;; next silent insert can verify them again.
                  (emacs-window-set-window-parameter
                   window 'emacs-redisplay-token-cache
                   (emacs-redisplay--token-cache-outside-edit
                    (emacs-window-window-parameter
                     window 'emacs-redisplay-token-cache)
                    old-point new-point 1)))
                (setf (emacs-redisplay-glyph-matrix-cursor matrix)
                      ;; In a spliced row point follows the new glyph.
                      (if (and spliced (eql (cdr cursor) (- old-point row-start)))
                          (cons row-index (1+ (cdr cursor)))
                        (emacs-redisplay--cursor-for-point matrix new-point))
                      (emacs-redisplay-glyph-matrix-fingerprint matrix) new-fp)
                t))))))))

(defun emacs-redisplay--overlay-string-row-only-p
    (buffer window matrix old-fp new-fp width height)
  "Redraw the row at point when only a plain overlay string there changed.
An input method shows a pending key this way without changing the text.
Every other input of the window must be unchanged."
  (when (and (emacs-redisplay--standard-buffer-p buffer)
             old-fp new-fp (> (length old-fp) 49)
             (= (length old-fp) (length new-fp))
             (eq (aref old-fp 0) buffer)
             (eq window (emacs-window-selected-window))
             (eq buffer (emacs-window-window-buffer window))
             (integerp (aref new-fp 2))
             (not (equal (aref old-fp 49) (aref new-fp 49)))
             ;; Slot 23, the mode and header line spans, is filled below.
             (emacs-redisplay--fingerprints-equal-except-indices
              old-fp new-fp '(23 49))
             (not (emacs-redisplay--ml-local 'display-line-numbers buffer nil))
             (not (emacs-redisplay--ml-local 'line-prefix buffer nil))
             (not (emacs-redisplay--ml-local 'wrap-prefix buffer nil))
             (not (emacs-redisplay--right-divider-p window))
             (or (not (fboundp 'window-hscroll))
                 (zerop (emacs-redisplay--window-hscroll window)))
             (not (eq (emacs-redisplay--explicit-buffer-paragraph-direction buffer)
                      'right-to-left)))
    (let* ((point (aref new-fp 2))
           (range (emacs-redisplay--overlay-snapshot-string-change
                   (aref old-fp 49) (aref new-fp 49) point 0))
           (cursor (and range (emacs-redisplay--cursor-for-point matrix point)))
           (row-index (car-safe cursor))
           (rows (emacs-redisplay-glyph-matrix-rows matrix))
           (row (and (integerp row-index) (>= row-index 0)
                     (< row-index (length rows)) (aref rows row-index)))
           (row-start (and row (emacs-redisplay-glyph-row-start-pos row)))
           (row-end (and row (emacs-redisplay-glyph-row-end-pos row))))
      (when (and row (integerp row-start) (integerp row-end)
                 (<= row-start (car range)) (<= (cdr range) row-end)
                 (<= row-start point) (<= point row-end)
                 (not (emacs-redisplay--point-hidden-p buffer point))
                 (eq (emacs-redisplay-glyph-row-direction row) 'left-to-right)
                 (not (emacs-redisplay-glyph-row-left-truncated-p row))
                 (not (emacs-redisplay-glyph-row-right-truncated-p row)))
        (let* ((reserved
                (emacs-window-window-parameter
                 window 'emacs-redisplay-native-body-columns-reserved))
               (body-width
                (max 1 (- width (if (and (integerp reserved) (> reserved 0))
                                    reserved 0))))
               (overlays (emacs-redisplay--overlays-in
                          (max (aref new-fp 3) (1- row-start))
                          (min (aref new-fp 4) (1+ row-end))
                          buffer))
               (text (with-current-buffer buffer
                       (buffer-substring-no-properties row-start row-end)))
               (emacs-redisplay--pixel-variable-row-height-p
                (or emacs-redisplay--pixel-variable-row-height-p
                    (and (emacs-redisplay-glyph-row-pixel-height row) t)))
               (emacs-redisplay--rebuild-pixel-face-cache
                (or emacs-redisplay--rebuild-pixel-face-cache
                    (and emacs-redisplay--pixel-variable-row-height-p
                         (make-hash-table :test #'equal))))
               (entries (emacs-redisplay--token-rows
                         (emacs-redisplay--display-tokens
                          text row-start buffer overlays)
                         row-start row-end body-width buffer))
               (entry (car entries))
               (tail (cadr entries)))
          (when (and entry (= (nth 1 entry) row-start) (= (nth 2 entry) row-end)
                     (or (null tail)
                         (emacs-redisplay--visible-insert-empty-tail-p tail row-end))
                     (not (emacs-redisplay--overlay-string-enters-row-p
                           overlays buffer row-start point point))
                     (not (nth 7 entry)) (not (nth 8 entry))
                     (not (emacs-redisplay--contains-rtl-strong-p text))
                     ;; The row keeps its height, so no other row moves.
                     (equal (emacs-redisplay--glyph-vector-pixel-height
                             (car entry) 0)
                            (emacs-redisplay--glyph-vector-pixel-height
                             (emacs-redisplay-glyph-row-glyphs row) 0)))
            (setf (nth 3 entry) (emacs-redisplay-glyph-row-continuation-p row))
            (let ((vec (car entry))
                  (old-hash (emacs-redisplay-glyph-row-hash row)))
              (emacs-redisplay--fill-row row vec width row-start row-end)
              (setf (emacs-redisplay-glyph-row-continuation-p row) (nth 3 entry)
                    (emacs-redisplay-glyph-row-direction row) 'left-to-right
                    (emacs-redisplay-glyph-row-left-truncated-p row) nil
                    (emacs-redisplay-glyph-row-right-truncated-p row) nil)
              (aset (emacs-redisplay-glyph-matrix-line-cache matrix) row-index
                    (or (nth 4 entry)
                        (emacs-redisplay--row-input-key vec row-start)))
              (aset (emacs-redisplay-glyph-matrix-dirty-set matrix) row-index
                    (/= old-hash (emacs-redisplay-glyph-row-hash row)))
              ;; An input method may show its state in the mode line.
              (let ((line-spans (emacs-redisplay--snapshot-line-spans
                                 window buffer width (aref old-fp 23))))
                (unless (equal (aref old-fp 23) line-spans)
                  (emacs-redisplay--refresh-cursor-only-lines
                   matrix window buffer width height line-spans))
                (aset new-fp 23 line-spans))
              (setf (emacs-redisplay-glyph-matrix-cursor matrix)
                    (emacs-redisplay--cursor-for-point matrix point)
                    (emacs-redisplay-glyph-matrix-fingerprint matrix) new-fp)
              t)))))))

(defun emacs-redisplay--point-hidden-p (buffer position)
  "Whether POSITION is hidden by text or overlay invisibility in BUFFER."
  (when (and (emacs-redisplay--standard-buffer-p buffer)
             (integerp position))
    (with-current-buffer buffer
      (let ((probe (if (= position (point-max)) (1- position) position)))
        (and (<= (point-min) probe) (< probe (point-max))
             (emacs-redisplay--invisible-at-p
              probe buffer (overlays-at probe buffer)))))))

(defun emacs-redisplay--source-entries-contain-point-p (entries point height)
  "Whether POINT belongs to a rendered source row within HEIGHT."
  (let ((row 0) found)
    (dolist (entry entries)
      (when (and (not found) (< row height)
                 (integerp (nth 1 entry)) (integerp (nth 2 entry))
                 (<= (nth 1 entry) point) (<= point (nth 2 entry)))
        (setq found t))
      (setq row (1+ row)))
    found))

(defun emacs-redisplay--recenter-target-row (text-height)
  "Return GNU's zero-based middle row for TEXT-HEIGHT text rows."
  (/ (1- (max 1 text-height)) 2))

(defun emacs-redisplay--copy-glyph-with-char (glyph char)
  "Copy GLYPH with CHAR, leaving any shared cached glyph unchanged."
  (emacs-redisplay--mint-glyph
   :char char
   :face (emacs-redisplay-glyph-face glyph)
   :realized-face (emacs-redisplay-glyph-realized-face glyph)
   :face-id (emacs-redisplay-glyph-face-id glyph)
   :width (emacs-redisplay-glyph-width glyph)
   :composition (emacs-redisplay-glyph-composition glyph)
   :display-spec (emacs-redisplay-glyph-display-spec glyph)
   :mouse-face (emacs-redisplay-glyph-mouse-face glyph)
   :buf-pos (emacs-redisplay-glyph-buf-pos glyph)
   :synthetic (emacs-redisplay-glyph-synthetic glyph)
   :pixel-advance (emacs-redisplay-glyph-pixel-advance glyph)
   :pixel-family (emacs-redisplay-glyph-pixel-family glyph)
   :pixel-size (emacs-redisplay-glyph-pixel-size glyph)
   :pixel-height (emacs-redisplay-glyph-pixel-height glyph)))

(defun emacs-redisplay--refresh-mode-line-number-cells (row line-spans)
  "Patch one equal-width `%l' field in ROW and record its changed cells."
  (let* ((damage (nth 7 line-spans))
         (column (and (vectorp damage) (> (length damage) 6)
                      (aref damage 3)))
         (old-text (and (vectorp damage) (> (length damage) 6)
                        (aref damage 4)))
         (new-text (and (vectorp damage) (> (length damage) 6)
                        (aref damage 5)))
         (glyphs (emacs-redisplay-glyph-row-glyphs row))
         (used (emacs-redisplay-glyph-row-used row))
         (end (and (integerp column) (stringp new-text)
                   (+ column (length new-text))))
         changed)
    (when (and (stringp old-text) (stringp new-text)
               (= (length old-text) (length new-text))
               (integerp column) (<= end used) (<= end (length glyphs)))
      (let ((valid t) (index 0)
            (hash (emacs-redisplay-glyph-row-hash row)))
        (while (and valid (< index (length old-text)))
          (let ((glyph (aref glyphs (+ column index))))
            (unless (and glyph (= (emacs-redisplay-glyph-width glyph) 1)
                         (= (emacs-redisplay-glyph-char glyph)
                            (aref old-text index)))
              (setq valid nil)))
          (setq index (1+ index)))
        (when valid
          (dotimes (offset (length new-text))
            (let* ((cell (+ column offset))
                   (glyph (aref glyphs cell))
                   (char (aref new-text offset)))
              (unless (= (emacs-redisplay-glyph-char glyph) char)
                (let ((old-hash (emacs-redisplay--row-hash-range glyphs cell (1+ cell))))
                  (aset glyphs cell (emacs-redisplay--copy-glyph-with-char glyph char))
                  (setq hash
                        (logand #x3FFFFFFF
                                (+ hash (* (- (emacs-redisplay--row-hash-range glyphs cell (1+ cell))
                                              old-hash)
                                           (emacs-redisplay--row-hash-power-31
                                            (- (length glyphs) (1+ cell))))))))
                (push cell changed))))
          (when changed
            (setf (emacs-redisplay-glyph-row-hash row) hash)
            (emacs-redisplay--set-mode-line-row-damage
             row (sort (delete-dups
                        (append (emacs-redisplay-glyph-row-mode-line-damage row)
                                changed))
                       #'<))
            t))))))

(defun emacs-redisplay--mode-line-digit-damage (row glyphs)
  "Return changed digit cells if GLYPHS match ROW in every other respect."
  (let ((old (emacs-redisplay-glyph-row-glyphs row))
        (index 0) changed)
    (when (= (length old) (length glyphs))
      (catch 'incompatible
        (while (< index (length glyphs))
          (let ((before (aref old index)) (after (aref glyphs index)))
            (unless (equal before after)
              (unless (and before after
                           (<= ?0 (emacs-redisplay-glyph-char before) ?9)
                           (<= ?0 (emacs-redisplay-glyph-char after) ?9)
                           (= (emacs-redisplay-glyph-width after) 1)
                           (equal (emacs-redisplay--copy-glyph-with-char
                                   before (emacs-redisplay-glyph-char after))
                                  after))
                (throw 'incompatible nil))
              (push index changed)))
          (setq index (1+ index)))
        (nreverse changed)))))

(defun emacs-redisplay--refresh-cursor-only-lines
    (matrix window buffer width height line-spans &optional column-move-p)
  "Refresh only WINDOW's mode/header rows in MATRIX from LINE-SPANS.
COLUMN-MOVE-P permits equal-width digit damage on same-row cursor moves."
  (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
         (cache (emacs-redisplay-glyph-matrix-line-cache matrix))
         (dirty (emacs-redisplay-glyph-matrix-dirty-set matrix))
         (minibuffer-p (emacs-window-window-parameter window 'minibuffer))
         (mode-p (and (not minibuffer-p) emacs-redisplay-paint-mode-line-p
                      (> height 1) (emacs-redisplay--mode-line-format buffer window)))
         (header-index (if (eq (car-safe (aref cache 0)) :tab) 1 0))
         (header-p (and (not minibuffer-p)
                        (> height (+ header-index (if mode-p 2 1)))
                        (emacs-redisplay--header-line-enabled-p buffer window)))
         (numbers (emacs-redisplay--ml-local 'display-line-numbers buffer nil))
         ;; As in GNU the mode and header lines span the window's total width.
         (footer-width (max 1 (- (+ width (emacs-window-decoration-cols window))
                                 (if (emacs-redisplay--right-divider-p window) 1 0))))
         (emacs-redisplay--mode-line-window window)
         (emacs-redisplay--mode-line-end
          (emacs-window-window-parameter window 'emacs-redisplay-window-end)))
    (when mode-p
      (let* ((r (1- height)) (row (aref rows r))
             (face (if (eq window (emacs-window-selected-window))
                       'mode-line 'mode-line-inactive))
             (spans (car line-spans))
             (key (list :mode spans face emacs-redisplay--line-face-generation)))
        (unless (equal key (aref cache r))
          (unless (emacs-redisplay--refresh-mode-line-number-cells
                   row line-spans)
            (let* ((glyphs (emacs-redisplay--cached-format-line-glyphs
                            (emacs-redisplay--mode-line-format buffer window) buffer
                            footer-width face spans))
                   (damage (and emacs-redisplay--xcb-window-p
                                (not (aref dirty r))
                                ;; The default line-number field already has
                                ;; a locator. Scan glyphs for equal-width
                                ;; column updates and custom numeric formats.
                                column-move-p
                                (equal (cddr key) (cddr (aref cache r)))
                                (emacs-redisplay--mode-line-digit-damage row glyphs))))
              (emacs-redisplay--fill-row row glyphs width nil nil)
              (emacs-redisplay--set-mode-line-row-damage row damage))
            (when numbers (emacs-redisplay--clear-line-number-row-state row)))
          (aset cache r key)
          ;; A changed format key means the painted row needs reconciliation,
          ;; even if its glyph hash collides with the previous row.
          (aset dirty r t))))
    (when header-p
      (let* ((row (aref rows header-index))
             (spans (cadr line-spans))
             (key (list :header spans emacs-redisplay--line-face-generation)))
        (unless (equal key (aref cache header-index))
          (emacs-redisplay--fill-row
           row (emacs-redisplay--cached-format-line-glyphs
                (emacs-redisplay--header-line-format buffer window) buffer footer-width
                'header-line spans)
           width nil nil)
          (when numbers (emacs-redisplay--clear-line-number-row-state row))
          (aset cache header-index key)
          (aset dirty header-index t))))))

(defun emacs-redisplay--line-number-source-position
    (glyphs used pos-delta fallback)
  "Find the first source glyph position in GLYPHS, or return FALLBACK."
  (let ((i 0) (limit (min (length glyphs) (max 0 used))) position)
    (while (and (< i limit) (null position))
      (let* ((glyph (aref glyphs i))
             (source (and glyph (emacs-redisplay-glyph-buf-pos glyph))))
        (when (and (integerp source)
                   (not (emacs-redisplay-glyph-synthetic glyph)))
          (setq position (+ source (or pos-delta 0)))))
      (setq i (1+ i)))
    (or position fallback)))

(defun emacs-redisplay--cursor-only-numbered-point-line-cached
    (rows buffer point widen)
  "Return POINT's line from complete cached row state, or nil if incomplete."
  (let ((point-line nil) (point-line-at-end nil) (all-cached t))
    (dotimes (index (length rows))
      (let* ((row (aref rows index))
             (state (emacs-redisplay--line-number-row-state row))
             (columns (if state (aref state 0) 0))
             (line (and state (aref state 3)))
             (start (emacs-redisplay-glyph-row-start-pos row))
             (end (emacs-redisplay-glyph-row-end-pos row)))
        (when (and state (> columns 0))
          (unless (integerp line) (setq all-cached nil))
          (when (and (integerp line) (integerp start) (integerp end))
            (cond
             ((and (null point-line) (<= start point) (< point end))
              (setq point-line line))
             ((and (null point-line-at-end) (= point end))
              (setq point-line-at-end line)))))))
    (when all-cached
      (or point-line point-line-at-end
          (emacs-redisplay--line-number-at buffer point widen)))))

(defun emacs-redisplay--cursor-only-numbered-point-line
    (rows buffer point widen)
  "Return POINT's line using cached row numbers and one nearby anchor.
Fill missing row-line cache slots by incrementing across displayed rows, so a
cursor-only refresh does not count from point-min once per visible row."
  (or (emacs-redisplay--cursor-only-numbered-point-line-cached
       rows buffer point widen)
      (let ((previous-position nil) (previous-line nil)
            (point-line nil) (point-line-at-end nil))
    (dotimes (index (length rows))
      (let* ((row (aref rows index))
             (state (emacs-redisplay--line-number-row-state row))
             (columns (if state (aref state 0) 0))
             (start (emacs-redisplay-glyph-row-start-pos row))
             (end (emacs-redisplay-glyph-row-end-pos row))
             (position
              (and state (> columns 0)
                   (let ((offset (aref state 4)))
                     (if (and (integerp offset) (integerp start))
                         (+ start offset)
                       (emacs-redisplay--line-number-source-position
                        (emacs-redisplay-glyph-row-glyphs row)
                        (emacs-redisplay-glyph-row-used row)
                        (emacs-redisplay-glyph-row-pos-delta row) start)))))
             (line
              (and (integerp position)
                   (or (and state (aref state 3))
                       (emacs-redisplay--line-number-after
                        buffer previous-position previous-line position widen)))))
        (when (and state (> columns 0) (null (aref state 3))
                   (integerp line))
          (aset state 3 line))
        (when (and (null point-line) (integerp line)
                   (integerp start) (integerp end))
          (cond
           ((and (<= start point) (< point end))
            (setq point-line line))
           ((and (null point-line-at-end) (= point end))
            (setq point-line-at-end line))))
        (when (and (integerp position) (integerp line))
          (setq previous-position position
                previous-line line))))
        (or point-line point-line-at-end
            (emacs-redisplay--line-number-at buffer point widen)))))

(defvar emacs-redisplay--cursor-number-face-cache (make-hash-table :test #'eq))
(defvar emacs-redisplay--cursor-number-face-cache-generation -1)
(defvar emacs-redisplay--cursor-number-label-only nil
  "When non-nil, leave cursor-number glyphs for the GUI gutter painter.")

(defun emacs-redisplay--cursor-number-face-data (face)
  "Return cached realized-face and hash data for line-number FACE."
  (unless (= emacs-redisplay--cursor-number-face-cache-generation
             emacs-redisplay--face-generation)
    (clrhash emacs-redisplay--cursor-number-face-cache)
    (setq emacs-redisplay--cursor-number-face-cache-generation
          emacs-redisplay--face-generation))
  (or (gethash face emacs-redisplay--cursor-number-face-cache)
      (let* ((realized (emacs-redisplay-realize-face face))
             (value (vector realized (logand #x3FFFFFFF
                                             (sxhash-equal (or realized face))))))
        (puthash face value emacs-redisplay--cursor-number-face-cache)
        value)))

(defun emacs-redisplay--sync-cursor-number-row-glyphs (row)
  "Copy ROW's cached number label into its glyph prefix and refresh its hash.
Return non-nil when the glyph prefix changed."
  (let* ((state (emacs-redisplay--line-number-row-state row))
         (label (and state (aref state 6)))
         (columns (and state (min (aref state 0)
                                  (emacs-redisplay-glyph-row-used row))))
         (glyphs (emacs-redisplay-glyph-row-glyphs row)))
    (when (and (integerp columns) (> columns 0)
               (vectorp label) (> (length label) 3)
               (stringp (aref label 0)))
      (let* ((text (aref label 0))
             (face (aref label 1))
             (realized (aref label 2))
             (face-hash (aref (emacs-redisplay--cursor-number-face-data face) 1))
             (prefix-hash 0)
             (changed nil))
        (dotimes (column columns)
          (let* ((char (if (< column (length text))
                           (aref text column) ?\s))
                 (old (aref glyphs column)))
            (unless (and old
                         (= char (emacs-redisplay-glyph-char old))
                         (eq face (emacs-redisplay-glyph-face old))
                         (eq realized (emacs-redisplay-glyph-realized-face old)))
              (setq changed t)
              (if old
                  (progn
                    (aset old 1 char)
                    (aset old 2 face)
                    (aset old 3 realized))
                (aset glyphs column
                      (emacs-redisplay--mint-glyph
                       :char char :width 1 :face face
                       :realized-face realized :synthetic t))))
            (setq prefix-hash
                  (logand #x3FFFFFFF
                          (+ (* prefix-hash 31)
                             (logxor char face-hash))))))
        (when changed
          (let ((hash (emacs-redisplay--line-number-row-hash
                       row prefix-hash)))
            (setf (emacs-redisplay-glyph-row-hash row)
                  (logxor hash
                          (if (emacs-redisplay-glyph-row-left-truncated-p row)
                              #x40000000 0)
                          (if (emacs-redisplay-glyph-row-right-truncated-p row)
                              #x80000000 0)))))
        changed))))

(defun emacs-redisplay--refresh-cursor-numbered-row
    (row index state columns position row-line visual-index context dirty)
  "Refresh one active numbered ROW using CONTEXT and cached LABEL state."
  (let* ((start (emacs-redisplay-glyph-row-start-pos row))
         (end (emacs-redisplay-glyph-row-end-pos row))
         (point (aref context 1))
         (point-line (aref context 2))
         (old-point (aref context 3))
         (mode (aref context 4))
         (relative-p (aref context 5))
         (current-absolute (aref context 6))
         (major-tick (aref context 7))
         (minor-tick (aref context 8))
         (offset (aref context 9))
         (widen (aref context 10))
         (point-row (aref context 11))
         (label-only-p (and emacs-redisplay--cursor-number-label-only
                            (eq mode 'relative)))
         (active-row-p
          (or relative-p
              (and (integerp start) (integerp end)
                   (<= start point) (<= point end))
              (and (integerp old-point) (integerp start) (integerp end)
                   (<= start old-point) (<= old-point end)))))
    (when (and state (> columns 0) active-row-p (integerp row-line))
      (let* ((buffer (aref context 0))
             (disabled (aref state 5))
             (continuation (emacs-redisplay-glyph-row-continuation-p row))
             (active (= row-line point-line))
             (label-face
              (if (eq mode 'relative)
                  (let* ((number (if active
                                     (if current-absolute row-line 0)
                                   (abs (- row-line point-line))))
                         (label (if (or continuation disabled) ""
                                  (number-to-string number)))
                         (absolute row-line)
                         (face
                          (cond
                           (active 'line-number-current-line)
                           ((and (integerp major-tick) (> major-tick 0)
                                 (= (% absolute major-tick) 0))
                            'line-number-major-tick)
                           ((and (integerp minor-tick) (> minor-tick 0)
                                 (= (% absolute minor-tick) 0))
                            'line-number-minor-tick)
                           (t 'line-number))))
                    (cons label face))
                (emacs-redisplay--line-number-label-and-face
                 buffer position continuation visual-index point-row point-line
                 mode offset widen current-absolute major-tick minor-tick
                 row-line disabled t)))
             (label (car label-face))
             (face (cdr label-face))
             (text (concat (make-string
                            (max 0 (- columns 1 (length label))) ?\s)
                           label " "))
             (glyphs (emacs-redisplay-glyph-row-glyphs row))
             (previous (emacs-redisplay-glyph-row-number-label-state row))
             (changed
              (and (not (and label-only-p continuation))
               (if (and (vectorp previous) (> (length previous) 3))
                  (not (and (equal text (aref previous 0))
                            (eq face (aref previous 1))
                            (= (aref previous 3)
                               emacs-redisplay--face-generation)))
                (let ((different nil))
                  (dotimes (column columns)
                    (let* ((char (if (< column (length text))
                                     (aref text column) ?\s))
                           (old (aref glyphs column)))
                      (unless (and old
                                   (= char (emacs-redisplay-glyph-char old))
                                   (eq face (emacs-redisplay-glyph-face old))
                                   (emacs-redisplay-glyph-realized-face old))
                        (setq different t))))
                  different)))))
        (when changed
          (if label-only-p
              ;; The XCB painter derives the new label from its cursor context
              ;; and paints only this gutter. Keep the core glyphs untouched.
              (progn
                (aset state 2 t)
                (aset dirty index t))
            (let* ((face-data (emacs-redisplay--cursor-number-face-data face))
                   (realized (aref face-data 0))
                   (face-hash (aref face-data 1))
                   (prefix-hash 0))
              (dotimes (column columns)
                (let* ((char (if (< column (length text))
                                 (aref text column) ?\s))
                       (old (aref glyphs column)))
                  (if old
                      (progn
                        (aset old 1 char)
                        (aset old 2 face)
                        (aset old 3 realized))
                    (aset glyphs column
                          (emacs-redisplay--mint-glyph
                           :char char :width 1 :face face
                           :realized-face realized :synthetic t)))
                  (setq prefix-hash
                        (logand #x3FFFFFFF
                                (+ (* prefix-hash 31)
                                   (logxor char face-hash)))))
              (let ((hash (emacs-redisplay--line-number-row-hash
                           row prefix-hash)))
                (setf (emacs-redisplay-glyph-row-hash row)
                      (logxor hash
                              (if (emacs-redisplay-glyph-row-left-truncated-p row)
                                  #x40000000 0)
                              (if (emacs-redisplay-glyph-row-right-truncated-p row)
                                  #x80000000 0)))
                (aset state 2 t)
                (aset state 6 (vector text face realized
                                      emacs-redisplay--face-generation))
                (aset dirty index t))))))))))

(defun emacs-redisplay--refresh-cursor-only-numbered-rows
    (matrix buffer point &optional cursor)
  "Update line-number prefixes or current-line faces in MATRIX after POINT moves.
The content glyphs and their positions remain untouched; changed rows are
marked so the XCB painter can repaint only their number columns."
  (let* ((mode (emacs-redisplay--ml-local 'display-line-numbers buffer nil))
         (rows (emacs-redisplay-glyph-matrix-rows matrix))
         (dirty (emacs-redisplay-glyph-matrix-dirty-set matrix)))
    (when mode
      (let* ((widen (emacs-redisplay--line-number-widen-p buffer))
             (offset (or (emacs-redisplay--ml-local
                          'display-line-numbers-offset buffer 0) 0))
             (fingerprint (emacs-redisplay-glyph-matrix-fingerprint matrix))
             (old-point
              (and (vectorp fingerprint) (> (length fingerprint) 7)
                   (aref fingerprint 7)))
             (relative-p (memq mode '(relative visual)))
             (current-absolute
              (not (null (emacs-redisplay--ml-local
                          'display-line-numbers-current-absolute buffer t))))
             (major-tick (emacs-redisplay--ml-local
                          'display-line-numbers-major-tick buffer 0))
             (minor-tick (emacs-redisplay--ml-local
                          'display-line-numbers-minor-tick buffer 0))
             (context (vector buffer point nil old-point mode relative-p
                              current-absolute major-tick minor-tick offset widen nil))
             (previous-position nil)
             (previous-line nil)
             (point-line-at-end nil)
             (point-row-at-end nil)
             (pending nil)
             (visual-index 0)
             (cursor-line
              (and emacs-redisplay--cursor-number-label-only
                   (memq mode '(t relative))
                   (consp cursor) (integerp (car cursor))
                   (<= 0 (car cursor)) (< (car cursor) (length rows))
                   (let* ((row (aref rows (car cursor)))
                          (state (emacs-redisplay--line-number-row-state row))
                          (columns (and state (aref state 0)))
                          (line (and state (aref state 3))))
                     (and (integerp columns) (> columns 0)
                          (integerp line) line)))))
        (if cursor-line
            (progn
              ;; The cursor-only branch already found this displayed row.  Its
              ;; cached logical line is the point line; no full row walk is
              ;; needed for a matrix whose row inputs did not change.
              (aset context 2 cursor-line)
              (if (eq mode 't)
                  (when (arrayp dirty) (fillarray dirty t))
                (let ((visual-index 0))
                  (dotimes (index (length rows))
                    (let* ((row (aref rows index))
                           (state (emacs-redisplay--line-number-row-state row))
                           (columns (if state (aref state 0) 0))
                           (line (and state (aref state 3))))
                      (when (and state (> columns 0))
                        (when (integerp line)
                          (emacs-redisplay--refresh-cursor-numbered-row
                           row index state columns nil line visual-index context dirty))
                        (setq visual-index (1+ visual-index))))))))
          (progn
        ;; Find POINT's line while visiting the rows that need cursor labels.
        ;; Rows before it are deferred briefly so relative labels can use the
        ;; discovered line without a separate full-matrix scan.
        (dotimes (index (length rows))
          (let* ((row (aref rows index))
                 (state (emacs-redisplay--line-number-row-state row))
                 (columns (if state (aref state 0) 0))
                 (start (emacs-redisplay-glyph-row-start-pos row))
                 (end (emacs-redisplay-glyph-row-end-pos row))
                 (position
                  (and state (> columns 0)
                       (or (not (and emacs-redisplay--cursor-number-label-only
                                     (memq mode '(t relative))))
                           (null (aref state 3)))
                       (let ((position-offset (aref state 4)))
                         (if (and (integerp position-offset) (integerp start))
                             (+ start position-offset)
                           (emacs-redisplay--line-number-source-position
                            (emacs-redisplay-glyph-row-glyphs row)
                            (emacs-redisplay-glyph-row-used row)
                            (emacs-redisplay-glyph-row-pos-delta row) start)))))
                 (row-line
                  (and state (> columns 0)
                       (or (aref state 3)
                           (and (integerp position)
                                (emacs-redisplay--line-number-after
                                 buffer previous-position previous-line position
                                 widen)))))
                 (this-visual-index visual-index))
            (when (and state (> columns 0) (null (aref state 3))
                       (integerp row-line))
              (aset state 3 row-line))
            (when (and (integerp position) (integerp row-line))
              (setq previous-position position
                    previous-line row-line))
            (when (and (integerp start) (integerp end)
                       (<= start point) (< point end))
              (aset context 2 row-line)
              (when (eq mode 'visual)
                (aset context 11 this-visual-index)))
            (when (and (integerp end) (= point end) (null point-line-at-end))
              (setq point-line-at-end row-line)
              (when (eq mode 'visual)
                (setq point-row-at-end this-visual-index)))
            (when (and state (> columns 0))
              (setq visual-index (1+ visual-index))
              (unless (and emacs-redisplay--cursor-number-label-only
                           (eq mode 't))
                (let* ((active-row-p
                        (or relative-p
                            (and (integerp start) (integerp end)
                                 (<= start point) (<= point end))
                            (and (integerp old-point)
                                 (integerp start) (integerp end)
                                 (<= start old-point) (<= old-point end))))
                       (entry (list row index state columns position row-line
                                    this-visual-index)))
                  (when active-row-p
                    (if (aref context 2)
                        (progn
                          (when pending
                            (dolist (saved (nreverse pending))
                              (emacs-redisplay--refresh-cursor-numbered-row
                               (nth 0 saved) (nth 1 saved) (nth 2 saved)
                               (nth 3 saved) (nth 4 saved) (nth 5 saved)
                               (nth 6 saved) context dirty))
                            (setq pending nil))
                          (emacs-redisplay--refresh-cursor-numbered-row
                           row index state columns position row-line
                           this-visual-index context dirty))
                      (push entry pending))))))))
        (unless (aref context 2)
          (aset context 2
                (or point-line-at-end
                    (emacs-redisplay--line-number-at buffer point widen)))
          (when (and (eq mode 'visual) (null (aref context 11)))
            (aset context 11 point-row-at-end))
          (unless (and emacs-redisplay--cursor-number-label-only
                       (eq mode 't))
            (dolist (saved (nreverse pending))
              (emacs-redisplay--refresh-cursor-numbered-row
               (nth 0 saved) (nth 1 saved) (nth 2 saved) (nth 3 saved)
               (nth 4 saved) (nth 5 saved) (nth 6 saved) context dirty))))
        (when (and emacs-redisplay--cursor-number-label-only
                   (eq mode 't)
                   (integerp (aref context 2))
                   (arrayp dirty))
          (fillarray dirty t))))))))

(defvar emacs-redisplay--trace-pending nil)
(defvar emacs-redisplay--trace-rows-built 0)
(defvar emacs-redisplay--trace-rows-reused 0)
(defvar emacs-redisplay--trace-builder-ms 0.0)
(defvar emacs-redisplay--trace-rebuild-ms 0.0)
(defvar emacs-redisplay--trace-font-lock-ms 0.0)
(defvar emacs-redisplay--trace-overlay-ms 0.0)

(defvar emacs-redisplay--trace-overlay-count 0)
(defvar emacs-redisplay--trace-variable-height nil)
(defvar emacs-redisplay--trace-overlay-mask 0)
(defvar emacs-redisplay--trace-display-property nil)
(defvar emacs-redisplay--trace-mode-eval-ms 0.0)
(defvar emacs-redisplay--trace-header-eval-ms 0.0)
(defvar emacs-redisplay--trace-mode-key-ms 0.0)
(defvar emacs-redisplay--trace-header-key-ms 0.0)
(defvar emacs-redisplay--trace-mode-constructs nil)
(defvar emacs-redisplay--trace-shape-row -1)
(defvar emacs-redisplay--trace-shape-code 0)
(defvar emacs-redisplay--trace-hi-site nil)
(defvar emacs-redisplay--trace-fingerprint-ms 0.0)
(defvar emacs-redisplay--trace-short-check-ms 0.0)
(defvar emacs-redisplay--trace-cursor-check-ms 0.0)
(defvar emacs-redisplay--trace-cursor-lines-ms 0.0)
(defvar emacs-redisplay--trace-cursor-lookup-ms 0.0)
(defvar emacs-redisplay--trace-cursor-hidden-ms 0.0)
(defvar emacs-redisplay--trace-cursor-inputs-ms 0.0)
(defvar emacs-redisplay--trace-cursor-spans-ms 0.0)
(defvar emacs-redisplay--trace-cursor-guard-ms 0.0)
(defvar emacs-redisplay--trace-cursor-refresh-ms 0.0)
(defvar emacs-redisplay--trace-cursor-numbers-ms 0.0)
(defvar emacs-redisplay--trace-cursor-window-samples nil)
(defvar emacs-redisplay--trace-cursor-update-ms 0.0)
(defvar emacs-redisplay--trace-cursor-other-ms 0.0)
(defvar emacs-redisplay--trace-gc-ms 0.0)
(defvar emacs-redisplay--trace-gc-count 0)

(defun emacs-redisplay--trace-diff-indices (old new)
  "Return only numeric indices that differ between OLD and NEW."
  (when (and (vectorp old) (vectorp new))
    (let ((i 0) (limit (min (length old) (length new))) out)
      (while (< i limit)
        (unless (equal (aref old i) (aref new i)) (push i out))
        (setq i (1+ i)))
      (when (/= (length old) (length new)) (push limit out))
      (nreverse out))))

(defun emacs-redisplay--trace-face-count (matrix)
  "Count distinct face values in MATRIX without exposing their names."
  (let ((seen (make-hash-table :test #'equal))
        (rows (and matrix (emacs-redisplay-glyph-matrix-rows matrix))))
    (when rows
      (dotimes (i (length rows))
        (let* ((row (aref rows i))
               (glyphs (emacs-redisplay-glyph-row-glyphs row))
               (used (emacs-redisplay-glyph-row-used row)))
          (dotimes (j used)
            (let ((glyph (aref glyphs j)))
              (when glyph
                (puthash (emacs-redisplay-glyph-face glyph) t seen)))))))
    (hash-table-count seen)))

(defun emacs-redisplay--trace-mode-constructs-string (constructs)
  "Serialize numeric construct indices and milliseconds from CONSTRUCTS."
  (mapconcat
   (lambda (entry)
     (format "%d:%d:%d:%s:%.3f"
             (nth 0 entry) (nth 1 entry) (nth 2 entry)
             (mapconcat #'number-to-string (nth 3 entry) ".")
             (nth 4 entry)))
   (nreverse (copy-sequence constructs)) ","))

(defun emacs-redisplay--trace-cursor-number-fallback-reasons (reasons)
  "Serialize REASONS as compact name:count pairs for the GUI trace."
  (if (consp reasons)
      (mapconcat (lambda (entry)
                   (format "%s:%d" (symbol-name (car entry)) (cdr entry)))
                 (reverse (copy-sequence reasons)) ",")
    "-"))

(defun emacs-redisplay--trace-window-sample-value (sample index)
  "Return one numeric GC/timing value from SAMPLE, or -1 when unavailable."
  (let ((value (nth index sample)))
    (if (numberp value) value -1)))

(defun emacs-redisplay--trace-cursor-window-fields (samples)
  "Serialize cursor GC/timing SAMPLES as privacy-safe numeric fields."
  (let ((check (assq 'cursor-check samples))
        (numbers (assq 'cursor-numbers samples))
        (empty (assq 'cursor-empty samples)))
    (format
     "cursor_check_gc_count_start=%d cursor_check_gc_elapsed_start=%.6f cursor_check_gc_count_end=%d cursor_check_gc_elapsed_end=%.6f cursor_numbers_gc_count_start=%d cursor_numbers_gc_elapsed_start=%.6f cursor_numbers_gc_count_end=%d cursor_numbers_gc_elapsed_end=%.6f cursor_numbers_window_ms=%.3f cursor_empty_gc_count_start=%d cursor_empty_gc_elapsed_start=%.6f cursor_empty_gc_count_end=%d cursor_empty_gc_elapsed_end=%.6f cursor_empty_ms=%.3f"
     (emacs-redisplay--trace-window-sample-value check 1)
     (emacs-redisplay--trace-window-sample-value check 2)
     (emacs-redisplay--trace-window-sample-value check 3)
     (emacs-redisplay--trace-window-sample-value check 4)
     (emacs-redisplay--trace-window-sample-value numbers 1)
     (emacs-redisplay--trace-window-sample-value numbers 2)
     (emacs-redisplay--trace-window-sample-value numbers 3)
     (emacs-redisplay--trace-window-sample-value numbers 4)
     (emacs-redisplay--trace-window-sample-value numbers 5)
     (emacs-redisplay--trace-window-sample-value empty 1)
     (emacs-redisplay--trace-window-sample-value empty 2)
     (emacs-redisplay--trace-window-sample-value empty 3)
     (emacs-redisplay--trace-window-sample-value empty 4)
     (emacs-redisplay--trace-window-sample-value empty 5))))

(defun emacs-redisplay--trace-write (path record paint-ms shaped &optional paint-fields)
  "Append one privacy-safe numeric RECORD line to PATH."
  (let* ((fields (or paint-fields [0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0
                                  0.0 0.0 0.0 0 0 0 0
                                  0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0 nil 0 0 0]))
         (line
                  (format "branch=%s reject=%s diff=%s rows=%d/%d shaped=%d rebuild_ms=%.3f builder_ms=%.3f font_ms=%.3f overlay_ms=%.3f paint_ms=%.3f number_paint_ms=%.3f scene_ms=%.3f mode_eval_ms=%.3f mode_paint_ms=%.3f header_eval_ms=%.3f header_paint_ms=%.3f toolbar_ms=%.3f menu_bar_ms=%.3f fringes_ms=%.3f scrollbar_ms=%.3f echo_ms=%.3f text_rows_ms=%.3f text_rows_count=%d gutter_only_paints=%d fringe_paints=%d cursor_ms=%.3f flush_ms=%.3f upload_bytes=%d upload_rects=%d frame_width=%d frame_height=%d shape_row=%d shape_code=%d variable=%d overlays=%d faces=%d prefix=%d ovmask=%d display=%d hidden=%d insert=%d remap=%d mode_key_ms=%.3f header_key_ms=%.3f mode_constructs=%s ml_fn=%s clear_ms=%.3f window_setup_ms=%.3f matrix_save_ms=%.3f damage_consume_ms=%.3f menu_ms=%.3f tooltip_ms=%.3f paint_other_ms=%.3f matrix_ms=%.3f fingerprint_ms=%.3f short_check_ms=%.3f cursor_check_ms=%.3f cursor_lines_ms=%.3f cursor_lookup_ms=%.3f cursor_hidden_ms=%.3f cursor_inputs_ms=%.3f cursor_spans_ms=%.3f cursor_guard_ms=%.3f cursor_refresh_ms=%.3f cursor_numbers_ms=%.3f cursor_update_ms=%.3f cursor_other_ms=%.3f gc_ms=%.3f gc_count=%d hi_site=%d hi_btick=%d hi_ctick=%d font_lookup_ms=%.3f face_realize_ms=%.3f overlay_string_ms=%.3f fallback_ms=%.3f shaping_ms=%.3f face_generation=%d font_cache_entries=%d font_cache_resets=%d cursor_number_fast_fallbacks=%d cursor_number_fallback_reasons=%s %s matrix_other_ms=%.3f source_key_ms=%.3f source_font_sig_ms=%.3f source_lookup_ms=%.3f source_value_ms=%.3f source_tokens_ms=%.3f source_rows_ms=%.3f source_plain_check_ms=%.3f source_line_total_ms=%.3f source_line_pre_value_ms=%.3f source_line_post_value_ms=%.3f source_explicit_direction_ms=%.3f source_bidi_enabled_ms=%.3f source_paragraph_direction_ms=%.3f pango_preflight_ms=%.3f pango_window_other_ms=%.3f rebuild_other_ms=%.3f frame_other_ms=%.3f\n"
                  (nth 0 record) (or (nth 1 record) "-")
                  (or (mapconcat #'number-to-string (nth 2 record) ",") "-")
                  (nth 3 record) (nth 4 record) (or shaped 0)
                  (nth 5 record) (nth 6 record) (nth 7 record) (nth 8 record)
                  (or paint-ms 0.0) (aref fields 25) (aref fields 0) (or (nth 18 record) 0.0)
                  (aref fields 1) (or (nth 19 record) 0.0) (aref fields 2)
                  (aref fields 3) (aref fields 4) (aref fields 5) (aref fields 6)
                  (aref fields 7) (aref fields 8)
                  (if (> (length fields) 28) (aref fields 28) 0)
                  (if (> (length fields) 29) (aref fields 29) 0)
                  (if (> (length fields) 30) (aref fields 30) 0)
                  (aref fields 9) (aref fields 10)
                  (aref fields 11) (aref fields 12) (aref fields 13) (aref fields 14)
                  (or (nth 20 record) -1) (or (nth 21 record) 0)
                  (if (nth 9 record) 1 0)
                  (nth 10 record) (nth 11 record) (nth 12 record)
                  (nth 13 record) (if (nth 14 record) 1 0)
                  (nth 15 record) (nth 16 record) (nth 17 record)
                  (or (nth 22 record) 0.0) (or (nth 23 record) 0.0)
                  (emacs-redisplay--trace-mode-constructs-string
                   (nth 24 record))
                  (emacs-redisplay--trace-mode-eval-index-string
                   (nth 24 record))
                  (aref fields 15) (aref fields 16) (aref fields 17)
                  (aref fields 18) (aref fields 19) (aref fields 20)
                  (aref fields 21) (aref fields 22)
                  (or (nth 25 record) 0.0) (or (nth 26 record) 0.0)
                  (or (nth 27 record) 0.0) (or (nth 28 record) 0.0)
                  (or (nth 29 record) 0.0) (or (nth 30 record) 0.0)
                  (or (nth 31 record) 0.0) (or (nth 32 record) 0.0)
                  (or (nth 36 record) 0.0) (or (nth 37 record) 0.0)
                  (or (nth 43 record) 0.0) (or (nth 38 record) 0.0)
                  (or (nth 39 record) 0.0)
                  (or (nth 40 record) 0.0) (or (nth 41 record) 0)
                  (or (nth 33 record) 0) (or (nth 34 record) 0)
                  (or (nth 35 record) 0)
                  (or (aref (or (nth 42 record) [0.0 0.0 0.0]) 0) 0.0)
                  (or (aref (or (nth 42 record) [0.0 0.0 0.0]) 1) 0.0)
                  (or (aref (or (nth 42 record) [0.0 0.0 0.0]) 2) 0.0)
                  (or (aref fields 23) 0.0) (or (aref fields 24) 0.0)
                  emacs-redisplay--face-generation
                  (hash-table-count emacs-redisplay--pixel-font-cache)
                  emacs-redisplay--pixel-font-cache-config-change-count
                  (if (and (vectorp fields) (> (length fields) 26)
                           (integerp (aref fields 26)))
                      (aref fields 26) 0)
                  (emacs-redisplay--trace-cursor-number-fallback-reasons
                   (and (vectorp fields) (> (length fields) 27)
                        (aref fields 27)))
                  (emacs-redisplay--trace-cursor-window-fields
                   (nth 44 record))
                  (or (nth 46 record) 0.0)
                  (or (aref (or (nth 45 record) [0.0 0.0 0.0 0.0 0.0 0.0]) 0) 0.0)
                  (or (aref (or (nth 45 record) [0.0 0.0 0.0 0.0 0.0 0.0]) 1) 0.0)
                  (or (aref (or (nth 45 record) [0.0 0.0 0.0 0.0 0.0 0.0]) 2) 0.0)
                  (or (aref (or (nth 45 record) [0.0 0.0 0.0 0.0 0.0 0.0]) 3) 0.0)
                  (or (aref (or (nth 45 record) [0.0 0.0 0.0 0.0 0.0 0.0]) 4) 0.0)
                  (or (aref (or (nth 45 record) [0.0 0.0 0.0 0.0 0.0 0.0]) 5) 0.0)
                  (if (> (length (or (nth 45 record) [])) 6)
                      (aref (nth 45 record) 6) 0.0)
                  (if (> (length (or (nth 45 record) [])) 7)
                      (aref (nth 45 record) 7) 0.0)
                  (if (> (length (or (nth 45 record) [])) 8)
                      (aref (nth 45 record) 8) 0.0)
                  (if (> (length (or (nth 45 record) [])) 9)
                      (aref (nth 45 record) 9) 0.0)
                  (if (> (length (or (nth 45 record) [])) 10)
                      (aref (nth 45 record) 10) 0.0)
                  (if (> (length (or (nth 45 record) [])) 11)
                      (aref (nth 45 record) 11) 0.0)
                  (if (> (length (or (nth 45 record) [])) 12)
                      (aref (nth 45 record) 12) 0.0)
                  (if (> (length fields) 31) (aref fields 31) 0.0)
                  (if (> (length fields) 32) (aref fields 32) 0.0)
                  (max 0.0 (- (or (nth 5 record) 0.0)
                              (or (nth 6 record) 0.0)
                              (or (nth 7 record) 0.0)
                              (or (nth 8 record) 0.0)))
                  (max 0.0 (- (or paint-ms 0.0)
                              (or (nth 5 record) 0.0)
                              (or (aref fields 8) 0.0))))))
    (condition-case nil
        (write-region line nil path t 'silent)
      (error nil))))

(defun emacs-redisplay--trace-prefix-mask (buffer)
  "Return bits for non-nil line-prefix and wrap-prefix, without their values."
  (+ (if (emacs-redisplay--ml-local 'line-prefix buffer nil) 1 0)
     (if (emacs-redisplay--ml-local 'wrap-prefix buffer nil) 2 0)))

(defun emacs-redisplay--trace-overlay-mask (overlays)
  "Return presence bits for selected overlay properties, never their values."
  (let ((mask 0))
    (dolist (overlay overlays)
      (when (emacs-redisplay--ovly-prop overlay 'before-string)
        (setq mask (logior mask 1)))
      (when (emacs-redisplay--ovly-prop overlay 'after-string)
        (setq mask (logior mask 2)))
      (when (emacs-redisplay--ovly-prop overlay 'display)
        (setq mask (logior mask 4)))
      (when (emacs-redisplay--ovly-prop overlay 'invisible)
        (setq mask (logior mask 8)))
      (when (emacs-redisplay--ovly-prop overlay 'face)
        (setq mask (logior mask 16))))
    mask))

(defun emacs-redisplay--trace-display-property-p (buffer start end)
  "Whether BUFFER's displayed range has a display property."
  (when (and (emacs-redisplay--standard-buffer-p buffer)
             (integerp start) (integerp end))
    (with-current-buffer buffer
      (let ((position start) found)
        (while (and (< position end) (not found))
          (if (get-text-property position 'display)
              (setq found t)
            (setq position (or (next-single-property-change
                               position 'display buffer end) end))))
        found))))

(defun emacs-redisplay--trace-insert-class (buffer old-fp new-fp)
  "Return 0 for no one-character insert, 1 for ASCII, 2 for other chars."
  (let ((old-point (and (vectorp old-fp) (> (length old-fp) 2) (aref old-fp 2)))
        (new-point (and (vectorp new-fp) (> (length new-fp) 2) (aref new-fp 2))))
    (if (and (emacs-redisplay--standard-buffer-p buffer)
             (integerp old-point) (integerp new-point)
             (= 1 (- new-point old-point)))
        (with-current-buffer buffer
          (if (and (= (point-max) (aref new-fp 4))
                   (= 1 (- (buffer-size) (aref old-fp 1)))
                   (let ((char (char-before new-point)))
                     (and char (>= char 32) (<= char 126))))
              1 2))
      0)))

(defun emacs-redisplay--trace-point-hidden-mask (buffer old-fp new-fp)
  "Return bit 0 for the old point and bit 1 for the new point being hidden."
  (+ (if (and (vectorp old-fp) (> (length old-fp) 2)
              (emacs-redisplay--point-hidden-p buffer (aref old-fp 2)))
         1 0)
     (if (and (vectorp new-fp) (> (length new-fp) 2)
              (emacs-redisplay--point-hidden-p buffer (aref new-fp 2)))
         2 0)))

(defun emacs-redisplay--trace-reject-codes
    (branch old-fp new-fp prefix-mask overlay-mask display-p hidden-mask insert-class
            &optional incremental-reason)
  "Return fixed short reason codes for the fast paths preceding BRANCH."
  (when (eq branch 'rebuild)
    (let ((codes
           (format "SC:%s,CO:%s,HI:%s,VI:%s"
                   (if old-fp "FP" "EMPTY")
                   (if (and old-fp new-fp
                            (emacs-redisplay--cursor-only-inputs-equal-p old-fp new-fp))
                       "CURSOR" "INPUT")
                   (if (and (/= hidden-mask 0) (> insert-class 0)) "SHAPE" "POINT")
                   (cond ((/= prefix-mask 0) "PREFIX")
                         ((> insert-class 1) "CHAR")
                         (display-p "DISPLAY")
                         ((/= hidden-mask 0) "HIDDEN")
                         ((/= overlay-mask 0) "OVERLAY")
                         (t "CHECK")))))
      (if (and (integerp incremental-reason) (> incremental-reason 0))
          (format "%s,IR:%d" codes incremental-reason)
        codes))))

(defun emacs-redisplay--trace-pending (window record)
  "Queue privacy-safe RECORD until the matching GUI paint is measured."
  (when emacs-redisplay--trace-enabled
    (let ((old (assq window emacs-redisplay--trace-pending)))
      (when old
        (emacs-redisplay--trace-write (getenv-internal "NELISP_REDISPLAY_TRACE")
                                      (cdr old) 0.0 0)
        (setq emacs-redisplay--trace-pending
              (delq old emacs-redisplay--trace-pending))))
    (push (cons window record) emacs-redisplay--trace-pending)))

(defun emacs-redisplay--trace-finish-paint (paint-ms shaped &optional paint-fields)
  "Flush pending trace records with the measured GUI paint time."
  (when (and emacs-redisplay--trace-pending
             (getenv-internal "NELISP_REDISPLAY_TRACE"))
    (let ((path (getenv-internal "NELISP_REDISPLAY_TRACE")))
      (dolist (entry emacs-redisplay--trace-pending)
        (emacs-redisplay--trace-write path (cdr entry) paint-ms shaped paint-fields))
      (setq emacs-redisplay--trace-pending nil))))

(defvar emacs-redisplay-window-branch-hook nil
  "Hook called with WINDOW and the actual branch after redisplay selection.
The hook is normally nil; tests can observe behavior without enabling trace.")

(defun emacs-redisplay--row-starting-at-p (matrix position)
  "Whether MATRIX has a row that starts at POSITION."
  (let* ((rows (and matrix (emacs-redisplay-glyph-matrix-rows matrix)))
         (count (if (vectorp rows) (length rows) 0))
         (index 0) (found nil))
    (while (and (not found) (< index count))
      (let ((row (aref rows index)))
        (when (and row (eql (emacs-redisplay-glyph-row-start-pos row) position))
          (setq found t)))
      (setq index (1+ index)))
    found))

(defun emacs-redisplay--point-outside-possible-p (window buffer old new
                                                         &optional matrix)
  "Whether point may lie outside WINDOW, which shows BUFFER.
OLD is the painted fingerprint or nil and NEW the current one.  A nil answer
needs no row count: the painted rows still show point's line.
MATRIX is the painted matrix.  At the end of the buffer, point's line can
begin exactly at the window end; it was shown when MATRIX has a row that
starts there, as the empty last line of a window not yet full."
  (let ((start (aref new 6)) (point (aref new 7))
        (end (emacs-window-window-parameter window 'emacs-redisplay-window-end)))
    (not (and old (eq (aref old 0) buffer) (integerp end)
              (<= start point)
              (or (= start point)
                  (and (integerp (aref old 6)) (>= start (aref old 6))
                       (or (< point end)
                           (let ((line-start
                                  (with-current-buffer buffer
                                    (save-excursion
                                      (goto-char point)
                                      (line-beginning-position)))))
                             (or (< line-start end)
                                 (and (= line-start end)
                                      (emacs-redisplay--row-starting-at-p
                                       matrix end)))))))))))

(defun emacs-redisplay--pixel-rows (window position before after)
  "Return (ABOVE . BELOW), the rows of WINDOW around POSITION, or nil.
A row is (START . PIXEL-HEIGHT).  BELOW starts with the row of POSITION, and
ABOVE holds the rows above it, nearest first; they cover BEFORE and AFTER
visible lines.  The value is nil when all these rows have the default height,
so that rows can be counted.  The current buffer must be WINDOW's."
  (when (emacs-redisplay--gui-rows-p window)
    (let* ((buffer (current-buffer))
           (emacs-redisplay--pixel-cell-width
            (or emacs-redisplay--pixel-cell-width
                (bound-and-true-p nelisp-gui-pango-cell-width)))
           ;; Not `emacs-window-builtins--visible-line-start': across
           ;; hidden bodies it would go back to the first heading.
           (line (save-excursion (goto-char position) (line-beginning-position)))
           (from (if (> before 0)
                     (or (emacs-redisplay--move-by-visible-lines
                          buffer line (- before))
                         (point-min))
                   line))
           (to (or (emacs-redisplay--move-by-visible-lines buffer line after)
                   (point-max))))
      (when (and (< from to)
                 (emacs-redisplay--buffer-variable-row-height-p
                  buffer from to
                  (emacs-redisplay--overlays-in from to buffer)))
        (let ((rows (emacs-redisplay--screen-row-starts window from to t))
              (above nil))
          ;; The empty line after a final newline is a row too.
          (when (and (= to (point-max)) (eq (char-before to) ?\n)
                     (not (invisible-p (1- to))))
            (setq rows (nconc rows (list (cons to (emacs-frame-frame-char-height))))))
          (while (and (cdr rows) (<= (car (cadr rows)) position))
            (push (pop rows) above))
          (cons above rows))))))

(defun emacs-redisplay--pixel-start-above (rows pixels &optional excess)
  "Return the start of the row PIXELS above the first row below in ROWS.
ROWS is a value of `emacs-redisplay--pixel-rows'.  The distance is at least
PIXELS, but a row that passes it by more than EXCESS pixels is left out."
  (let ((start (car (cadr rows))) (above (car rows)) (sum 0))
    (while (and above (< sum pixels)
                (or (null excess)
                    (<= (+ sum (cdar above)) (+ pixels excess))))
      (setq sum (+ sum (cdar above)) start (car (pop above))))
    start))

(defun emacs-redisplay--pixel-start-below (rows pixels)
  "Return the start of the row that is PIXELS below the top of ROWS' BELOW."
  (let ((below (cdr rows)) (sum 0))
    (while (and below (<= (+ sum (cdar below)) pixels))
      (setq sum (+ sum (cdr (pop below)))))
    (if below (caar below) (point-max))))

(defun emacs-redisplay--entries-full-count (entries default-count default-height)
  "Count visual ENTRIES that fit in DEFAULT-COUNT default rows of pixels."
  (let ((pixels (* default-count default-height)) (count 0) (height 0))
    (while (and entries
                (<= (setq height (emacs-redisplay--entry-pixel-height
                                  (car entries) default-height))
                    pixels))
      (setq pixels (- pixels height) count (1+ count) entries (cdr entries)))
    (max 1 (if entries count default-count))))

(defun emacs-redisplay--full-row-count (window start height)
  "Return how many rows from START fit in WINDOW, HEIGHT default rows tall.
A row that is cut off at the bottom does not count, nor does GNU Emacs leave
point there."
  (let ((rows (cdr (emacs-redisplay--pixel-rows window start 0 (1+ height)))))
    (if (null rows) height
      (let* ((default (emacs-frame-frame-char-height))
             (pixels (* height default)) (count 0))
        (while (and rows (<= (cdar rows) pixels))
          (setq pixels (- pixels (cdr (pop rows))) count (1+ count)))
        (max 1 (if rows count (+ count (/ pixels default))))))))

(defun emacs-redisplay--pixel-bottom-start (window point height lines)
  "Return the start that puts POINT on line LINES from the bottom, or nil.
WINDOW is HEIGHT default rows tall.  It is nil if no row is taller."
  (let ((rows (emacs-redisplay--pixel-rows window point (1+ height) lines)))
    (when rows
      (let* ((default (emacs-frame-frame-char-height))
             (pixels (* height default)) (below (cdr rows)))
        ;; The row of point and those wanted below it, shown or not.
        (dotimes (_ lines)
          (setq pixels (- pixels (if below (cdr (pop below)) default))))
        (emacs-redisplay--pixel-start-above rows pixels 0)))))

(defun emacs-redisplay--cut-row-index (matrix)
  "Return the index of the text row that MATRIX shows cut off at the bottom.
Return nil when every row is shown whole or rows have the default height."
  (let ((offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix)))
    (when offsets
      (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
             (inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
             (default (emacs-frame-frame-char-height))
             (pixels 0) (sum 0) (cut nil))
        (dotimes (i (length rows))
          (unless (eq (car-safe (and inputs (aref inputs i))) :mode)
            (setq pixels (+ pixels default))))
        (dotimes (i (length rows))
          (let ((row (aref rows i)))
            (setq sum (+ sum (or (emacs-redisplay-glyph-row-pixel-height row) default)))
            (when (and (not cut) (> sum pixels)
                       (emacs-redisplay-glyph-row-start-pos row))
              (setq cut i))))
        cut))))

(defun emacs-redisplay--point-in-cut-row-p (matrix point)
  "Whether POINT is on or after a row that MATRIX shows cut off at the bottom."
  (let ((cut (emacs-redisplay--cut-row-index matrix)))
    (and cut
         (>= point (emacs-redisplay-glyph-row-start-pos
                    (aref (emacs-redisplay-glyph-matrix-rows matrix) cut))))))

(defun emacs-redisplay--centered-start (window point height)
  "Return the start that puts POINT in the middle of HEIGHT rows of WINDOW.
The current buffer must be WINDOW's.  When a line above point wraps, GNU
31.1 leaves one row more above point if HEIGHT is odd.

GNU measures the upper half in pixels; see `emacs-redisplay--pixel-rows'."
  ;; This rule is fitted to GNU's output, not taken from xdisp.c.  It gives
  ;; GNU's start in 719 of 720 cases: windows of 20 to 25 rows over 40 texts
  ;; of short lines mixed with lines of 60 to 389 characters, with point sent
  ;; to the end, the middle and near the end.  A probe must wait until the
  ;; frame has its new height: GNU resizes late, and an earlier fit to wrongly
  ;; labelled heights had a special case for the end of the buffer.
  (let* ((rows (/ height 2))
         (tall (emacs-redisplay--pixel-rows window point (1+ rows) 1))
         (start (if tall
                    (emacs-redisplay--pixel-start-above
                     tall (/ (* height (emacs-frame-frame-char-height)) 2))
                  (car (emacs-window-builtins--gui-motion-scan point (- rows) window))))
         (line (and (not tall) (= 1 (% height 2))
                    (emacs-redisplay--move-by-visible-lines
                     (current-buffer)
                     (emacs-window-builtins--visible-line-start point t)
                     (- rows)))))
    ;; A row start found by pixels is kept as it is: moving it to a visible
    ;; line start would cross hidden bodies back to the first heading.
    (if tall start
     (emacs-window-builtins--visible-line-start
     (cond
      ((and line (< line start))
       (car (emacs-window-builtins--gui-motion-scan point (- (1+ rows)) window)))
      (t start))))))


(defun emacs-redisplay--painted-row (window matrix old new height)
  "Return the screen row of point in WINDOW from its painted MATRIX.
OLD is the fingerprint of that paint and NEW the current one.  The value is
\(ROW . MORE); MORE tells whether a screen row HEIGHT, counted from 0, exists.
Return nil unless the painted rows are known to hold still, which takes equal
inputs, or one character inserted at point; then that line is laid out again.
The current buffer must be WINDOW's buffer."
  (let* ((point (aref new 7))
         (inserted (and (> (length old) 39)
                        (eql (aref new 1) (1+ (aref old 1)))
                        (eql (aref new 2) (1+ (aref old 2)))
                        (eql (aref new 2) point)
                        (eq window (emacs-window-selected-window))
                        (not (memq (char-before point) '(?\n ?\r)))))
         (rows (emacs-redisplay-glyph-matrix-rows matrix))
         (count (min (length rows) (emacs-redisplay-glyph-matrix-height matrix)))
         (first 0) (index 0) (starts nil) (last nil) (plain t) (done nil) (ended nil))
    ;; The tab line and the header line are rows above the text.
    (while (and (< first count)
                (null (emacs-redisplay-glyph-row-start-pos (aref rows first))))
      (setq first (1+ first)))
    (setq index first)
    (when (and (>= (- count first) height)
               (if inserted
                   (and (integerp (aref old 5)) (integerp (aref new 5))
                        (integerp (aref old 39)) (integerp (aref new 39))
                        (or (emacs-redisplay--visible-insert-ticks-ok-p
                             (current-buffer) (- (aref new 5) (aref old 5))
                             (- (aref new 39) (aref old 39)))
                            (emacs-redisplay--visible-insert-silent-region
                             (current-buffer) old new))
                        (emacs-redisplay--insert-fingerprints-equal-p old new))
                 (emacs-redisplay--cursor-only-inputs-equal-p old new)))
      (while (and plain (not done) (< index count))
        (let* ((row (aref rows index))
               (start (emacs-redisplay-glyph-row-start-pos row)))
          (cond ((emacs-redisplay-glyph-row-pixel-height row) (setq plain nil))
                ((null start) (setq done t))
                ;; Overlapping rows were not laid out together.
                ((and last (< start (or (emacs-redisplay-glyph-row-end-pos last) start)))
                 (setq plain nil))
                (t (push start starts) (setq last row index (1+ index))))))
      (setq starts (nreverse starts)
            last (and last (emacs-redisplay-glyph-row-end-pos last)))
      (when (integerp last)
        ;; A row that could not be shown is empty in the matrix, as are rows
        ;; after the text, so the last row has to reach the end.
        (let ((end (- (point-max) (max 0 (- (aref old 4) last)))))
          (setq ended (or (and (= end (point-max))
                               ;; An empty last line is a row of its own.
                               (or (eql (car (last starts)) (aref old 4))
                                   (not (eq (char-before end) ?\n))
                                   (invisible-p (1- end))))
                          (and (invisible-p end)
                               (= (next-single-char-property-change end 'invisible)
                                  (point-max)))))))
      (when (and plain (integerp last) (eql (car starts) (aref new 6))
                 (or ended (>= (- index first) height)))
        (when inserted
          (let* ((line (emacs-window-builtins--visible-line-start point t))
                 (end (or (emacs-redisplay--move-by-visible-lines
                           (current-buffer) line 1)
                          (point-max)))
                 (before nil))
            (if (or (< line (car starts)) (not (memql line starts)))
                (setq starts nil)
              (while (and starts (< (car starts) line))
                (push (pop starts) before))
              (while (and starts (or (= (car starts) line)
                                     (< (car starts) (1- end))))
                (pop starts))
              (setq starts (nconc (nreverse before)
                                  (emacs-redisplay--screen-row-starts window line end)
                                  (mapcar #'1+ starts))))))
        ;; A paint gives the end of a full last line a row for the cursor; a
        ;; layout does not count it.
        (when (and (eql (car (last starts)) (point-max)) (cdr starts)
                   (not (eq (char-before (point-max)) ?\n)))
          (setq starts nil))
        (when (and starts (<= (car starts) point))
          (let ((row -1) (total (length starts)))
            (while (and starts (<= (car starts) point))
              (setq row (1+ row) starts (cdr starts)))
            (and (or starts ended)
                 (cons row (or (not ended) (> total height))))))))))

;; With values: a declaration without one joins the lexical environment of
;; every closure made later, and each call that prepares one walks that list.
(defvar emacs-window-builtins--shared-rows nil)
(defun emacs-redisplay--margin-last-row (window start height margin painted)
  "Return the last row of WINDOW from START that is above its bottom margin.
WINDOW is HEIGHT whole default rows tall and MARGIN rows of margin.  A row is
above the margin when its top is above the body's pixels less the margin, so
a partly shown last row counts, as GNU keeps point there.  PAINTED is non-nil
when the rows are known to have the default height; otherwise taller rows
from START are measured."
  (let* ((default (emacs-frame-frame-char-height))
         (pixels (window-body-height window t))
         (bound (and (integerp pixels) (> default 0) (- pixels (* margin default)))))
    (if (not (and bound (> bound 0)))
        (if painted (- height margin 1)
          (1- (emacs-redisplay--full-row-count window start (- height margin))))
      (let ((rows (and (not painted)
                       (cdr (emacs-redisplay--pixel-rows
                             window start 0 (1+ height)))))
            (top 0) (count 0))
        ;; Rows of their own height first, then default rows.
        (while (and rows (< top bound))
          (setq top (+ top (cdr (pop rows))) count (1+ count)))
        (when (< top bound)
          (setq count (+ count (ceiling (- bound top) default))))
        (max 0 (min (1- height) (1- count)))))))

(defun emacs-redisplay--scroll-margin-start
    (window start point height margin &optional painted)
  "Return a new WINDOW start when POINT enters its scroll margin.
PAINTED is the value of `emacs-redisplay--painted-row', or nil.
The current buffer must be WINDOW's buffer."
  (let* ((emacs-window-builtins--shared-rows (list nil))
         (start (max (point-min) (min (point-max) start)))
         ;; GNU measures the bottom margin in default rows of pixels.
         (last-row (if painted (- height margin 1)
                     (1- (emacs-redisplay--full-row-count
                          window start (- height margin)))))
         (conservative (if (boundp 'scroll-conservatively) scroll-conservatively 0))
         (step (if (boundp 'scroll-step) scroll-step 0))
         (limit (if (> conservative 100) 0 (max conservative step)))
         ;; Point above the window start, as after a fold above it, is
         ;; above the first row.
         (row (cond ((< point start) -1)
                    ((car painted))
                    (t (emacs-window-builtins--gui-screen-row
                        start point window (max height (+ last-row limit 1))))))
         (target
          (cond
           ((and (< row margin) (> start (point-min))) margin)
           ;; As in GNU, also when the window already shows the end of the
           ;; buffer.  A last row shown in part may still be above the
           ;; margin; it is measured only when point is below the whole rows.
           ((> row last-row)
            (let ((last (emacs-redisplay--margin-last-row
                         window start height margin painted)))
              (and (> row last) last))))))
    (when target
      (let* ((distance (- row target))
             (new-start
              (car (cond
                    ((or (> conservative 100) (<= (abs distance) conservative))
                     (let ((bottom (and (> distance 0)
                                        (emacs-redisplay--pixel-bottom-start
                                         window point (- height margin) 1))))
                       (if bottom (list bottom)
                         (emacs-window-builtins--gui-motion-scan point (- target) window))))
                    ((<= (abs distance) step)
                     (emacs-window-builtins--gui-motion-scan
                      start (if (< distance 0) (- step) step) window))
                    (t (list (emacs-redisplay--centered-start window point height)))))))
        (emacs-window-builtins--visible-line-start new-start)))))

(defun emacs-redisplay--line-spans-point (window fingerprint)
  "Return the point that WINDOW's mode line describes in FINGERPRINT.
Another window on the same buffer has its own point; the buffer's point is
that of the selected window."
  (aref fingerprint (if (eq window (emacs-window-selected-window)) 2 7)))

(defun emacs-redisplay--xcb-cursor-line-spans (window buffer width old new)
  "Refresh XCB line spans for the transition from OLD to NEW point."
  (let ((mode (aref new 14))
        (header (aref new 15))
        (old-spans (aref old 23)))
    (cond
     ((and (or (null mode) (and (stringp mode) (not (string-search "%" mode))))
           (or (null header) (and (stringp header) (not (string-search "%" header)))))
      old-spans)
     ((eq mode (default-value 'mode-line-format))
      (emacs-redisplay--cursor-only-line-spans
       window buffer old-spans width
       (emacs-redisplay--line-spans-point window old)
       (emacs-redisplay--line-spans-point window new)))
     (t
      (emacs-redisplay--snapshot-line-spans
       window buffer width old-spans
       (emacs-redisplay--line-spans-point window new))))))

(defun emacs-redisplay--try-xcb-cursor-move (handle window)
  "Update WINDOW's retained matrix when a visible cursor move is independent."
  (let* ((matrix (emacs-redisplay--get-matrix handle window))
         (old (and matrix (emacs-redisplay-glyph-matrix-fingerprint matrix)))
         (buffer (emacs-window-window-buffer window))
         (position (and old (emacs-window-point window)))
         (end (and old (emacs-window-window-parameter window 'emacs-redisplay-window-end))))
    (when (and old
               (eq buffer (aref old 0)) (eq buffer (current-buffer))
               (eq window (emacs-window-selected-window))
               (not (= (point) (aref old 2)))
               (integerp position) (integerp end)
               (<= (aref old 6) position end)
               (= (emacs-window-start window) (aref old 6))
               (not (eq (aref old 16) 'visual))
               (not (aref old 48))
               (not (emacs-window-window-parameter window 'minibuffer))
               (not (> (or (emacs-redisplay--ml-local 'scroll-margin buffer 0) 0) 0))
               (not (and mark-active transient-mark-mode))
               ;; GNU scrolls when point reaches a row shown cut off.
               (not (emacs-redisplay--point-in-cut-row-p matrix position)))
      (let* ((width (emacs-window-window-width window))
             (height (emacs-window-window-height window))
             (emacs-redisplay--xcb-window-p (emacs-redisplay--window-xcb-p window))
             (emacs-redisplay-truncate-lines
              (or truncate-lines
                  (emacs-redisplay--truncate-partial-width-p
                   window (emacs-window-total-cols window))))
             (emacs-redisplay-word-wrap word-wrap)
             (emacs-redisplay-default-tab-width tab-width)
             (emacs-redisplay--hscroll (emacs-redisplay--hscroll-state window buffer))
             (new (emacs-redisplay--snapshot-fingerprint window buffer width height t)))
        (when (emacs-redisplay--cursor-only-inputs-equal-p old new)
          (let ((cursor (emacs-redisplay--cursor-for-point
                         matrix position
                         (car-safe (emacs-redisplay-glyph-matrix-cursor matrix)))))
            (when cursor
              (let* ((old-spans (aref old 23))
                     (spans (emacs-redisplay--xcb-cursor-line-spans
                             window buffer width old new)))
                (unless (emacs-redisplay--cursor-only-line-spans-unchanged-p old-spans spans)
                  (emacs-redisplay--refresh-cursor-only-lines
                   matrix window buffer width height spans
                   (eql (car cursor)
                        (car-safe (emacs-redisplay-glyph-matrix-cursor matrix)))))
                (when (aref new 16)
                  (emacs-redisplay--refresh-cursor-only-numbered-rows matrix buffer
                                                                    position cursor))
                (aset new 23 spans)
                (setf (emacs-redisplay-glyph-matrix-cursor matrix) cursor
                      (emacs-redisplay-glyph-matrix-fingerprint matrix) new)
                (when emacs-redisplay-window-branch-hook
                  (run-hook-with-args 'emacs-redisplay-window-branch-hook window 'cursor))
                matrix))))))))

(defun emacs-redisplay--xcb-window-inputs-unchanged-p (window old cell-width)
  "Whether the selected WINDOW's redisplay inputs still equal fingerprint OLD.
The current buffer must be OLD's buffer and point must be unchanged.  The
line formats are not evaluated.  CELL-WIDTH is the frame's cell width in
pixels.  Return a list of the paint overlay snapshot when equal, else nil."
  (let* ((emacs-redisplay--xcb-window-p (emacs-redisplay--window-xcb-p window))
         (emacs-redisplay-truncate-lines
          (or truncate-lines
              (emacs-redisplay--truncate-partial-width-p
               window (emacs-window-total-cols window))))
         (emacs-redisplay-word-wrap word-wrap)
         (emacs-redisplay-default-tab-width tab-width)
         (emacs-redisplay--xcb-paint-overlay-layer t)
         (emacs-redisplay--xcb-paint-overlay-snapshot :capture)
         (emacs-redisplay--pixel-cell-width cell-width)
         (emacs-redisplay--pixel-row-capacity (aref old 28))
         (emacs-redisplay--pixel-truncation-glyph (aref old 29))
         (emacs-redisplay--pixel-truncation-width (aref old 30))
         (emacs-redisplay--pixel-left-fringe-hidden (aref old 31))
         (emacs-redisplay--pixel-right-fringe-hidden (aref old 32))
         (new (emacs-redisplay--snapshot-fingerprint
               window (aref old 0) (emacs-window-window-width window)
               (emacs-window-window-height window) t)))
    (and (emacs-redisplay--cursor-only-inputs-equal-p old new)
         (list (unless (eq emacs-redisplay--xcb-paint-overlay-snapshot :capture)
                 emacs-redisplay--xcb-paint-overlay-snapshot)))))

(defun emacs-redisplay--rebuild-inputs (window)
  "Return the cheap inputs that identify a rebuild of WINDOW's matrix."
  (let ((buffer (emacs-window-window-buffer window)))
    (with-current-buffer buffer
      (list buffer (buffer-modified-tick) (point) (point-min) (point-max)
            (emacs-window-window-start window) emacs-redisplay--face-generation
            (emacs-window-window-edges window)))))

(defun emacs-redisplay--rebuilt-matrix
    (rebuild window capacity truncate-p truncation-width left-fringe right-fringe)
  "Return the matrix in REBUILD if it is still right for WINDOW, or nil.
REBUILD is nil or (MATRIX WINDOW INPUTS), with INPUTS from
`emacs-redisplay--rebuild-inputs'.  The painter's pixel CAPACITY, TRUNCATE-P,
TRUNCATION-WIDTH, LEFT-FRINGE and RIGHT-FRINGE must be those the matrix was
built with."
  (let* ((matrix (car rebuild))
         (fp (and matrix (emacs-redisplay-glyph-matrix-fingerprint matrix))))
    (and (vectorp fp)
         (eq window (nth 1 rebuild))
         (equal (nth 2 rebuild) (emacs-redisplay--rebuild-inputs window))
         (equal capacity (aref fp 28))
         (eq (and truncate-p t) (and (aref fp 29) t))
         (equal truncation-width (aref fp 30))
         (eq (= left-fringe 0) (and (aref fp 31) t))
         (eq (= right-fringe 0) (and (aref fp 32) t))
         matrix)))

;;;###autoload
(defun emacs-redisplay-redisplay-window (handle window)
  "Run a redisplay pass on WINDOW under HANDLE.
Returns the (possibly newly built) glyph-matrix.  Does NOT flush to
backend — call `emacs-redisplay-flush-frame' for the actual emit.

Phase 3.B.5 short-circuit: when a cached matrix already exists and
its `fingerprint' (buffer size/point/narrow + window start/point/
dim) is `equal' to the current snapshot, the rebuild is skipped and
the cached matrix is returned with its current dirty bits intact.
Callers that mutate state outside the fingerprint (overlays /
face registry) must invoke
`emacs-redisplay-mark-window-dirty' or
`emacs-redisplay-force-mode-line-update' to drop the cache."
  (emacs-redisplay--check-handle handle)
  (unless (emacs-window-p window)
    (signal 'wrong-type-argument (list 'emacs-window-p window)))
  ;; Ask about the fallback font before any row is built: asking Fontconfig
  ;; in the middle of a build left the visible text unfontified.  The answer
  ;; is kept until the font or the faces change.  A buffer of ASCII text
  ;; needs no fallback font: its byte and character counts are equal.
  (unless (or (emacs-redisplay--tall-fallback-kept-p)
              (not (emacs-redisplay--window-xcb-p window))
              (emacs-redisplay--ascii-buffer-p (emacs-window-buffer window)))
    (emacs-redisplay--tall-fallback-p))
  (let* ((trace-path (getenv-internal "NELISP_REDISPLAY_TRACE"))
         (trace-window-start (and trace-path (float-time)))
         (emacs-redisplay--trace-enabled trace-path)
         (emacs-redisplay--trace-rows-built 0)
         (emacs-redisplay--trace-rows-reused 0)
         (emacs-redisplay--trace-builder-ms 0.0)
         (emacs-redisplay--trace-rebuild-ms 0.0)
         (emacs-redisplay--trace-font-lock-ms 0.0)
         (emacs-redisplay--trace-overlay-ms 0.0)
         (emacs-redisplay--trace-builder-details (vector 0.0 0.0 0.0))
         (emacs-redisplay--trace-source-build-details
          (and trace-path (vector 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0
                                  0.0 0.0 0.0)))
         (emacs-redisplay--trace-overlay-count 0)
         (emacs-redisplay--trace-variable-height nil)
         (emacs-redisplay--trace-overlay-mask 0)
         (emacs-redisplay--trace-display-property nil)
         (emacs-redisplay--trace-mode-eval-ms 0.0)
         (emacs-redisplay--trace-header-eval-ms 0.0)
         (emacs-redisplay--trace-mode-key-ms 0.0)
         (emacs-redisplay--trace-header-key-ms 0.0)
         (emacs-redisplay--trace-mode-constructs nil)
         (emacs-redisplay--trace-shape-row -1)
         (emacs-redisplay--trace-shape-code 0)
         (emacs-redisplay--trace-hi-site nil)
         (emacs-redisplay--trace-fingerprint-ms 0.0)
         (emacs-redisplay--trace-short-check-ms 0.0)
         (emacs-redisplay--trace-cursor-check-ms 0.0)
         (emacs-redisplay--trace-cursor-lines-ms 0.0)
         (emacs-redisplay--trace-cursor-lookup-ms 0.0)
         (emacs-redisplay--trace-cursor-hidden-ms 0.0)
         (emacs-redisplay--trace-cursor-inputs-ms 0.0)
         (emacs-redisplay--trace-cursor-spans-ms 0.0)
         (emacs-redisplay--trace-cursor-guard-ms 0.0)
         (emacs-redisplay--trace-cursor-refresh-ms 0.0)
         (emacs-redisplay--trace-cursor-numbers-ms 0.0)
         (emacs-redisplay--trace-cursor-window-samples nil)
         (emacs-redisplay--trace-cursor-update-ms 0.0)
         (emacs-redisplay--trace-cursor-other-ms 0.0)
         (emacs-redisplay--trace-gc-ms 0.0)
         (emacs-redisplay--trace-gc-count 0)
         (trace-old-fp (and trace-path
                            (let ((old (emacs-redisplay--get-matrix handle window)))
                              (and old (emacs-redisplay-glyph-matrix-fingerprint old)))))
         (trace-branch 'rebuild)
         (trace-incremental-reason 0)
         (buffer (emacs-window-window-buffer window))
         (standard (emacs-redisplay--standard-buffer-p buffer))
         (emacs-redisplay--xcb-window-p
          (emacs-redisplay--window-xcb-p window))
         ;; Motion commands ask for the matrix too; without the width it
         ;; would lose its row heights and be built again for display.
         (emacs-redisplay--pixel-cell-width
          (or emacs-redisplay--pixel-cell-width
              (and emacs-redisplay--xcb-window-p
                   (bound-and-true-p nelisp-gui-pango-cell-width))))
         (margins (emacs-redisplay--window-margin-columns window))
         ;; The matrix covers the margins as well as the text area.
         (width  (+ (emacs-window-window-width window)
                    (if margins (+ (car margins) (cdr margins)) 0)))
         (height (emacs-window-window-height window))
         (minibuffer-p (emacs-window-window-parameter window 'minibuffer))
         ;; Whether lines wrap depends on the scroll.
         (_scrolled (and standard (emacs-redisplay--auto-hscroll window)))
         (emacs-redisplay-truncate-lines
          (if (and minibuffer-p (> height 1)
                   (emacs-redisplay--mini-window-layout-supported-p window)
                   (boundp 'resize-mini-windows) resize-mini-windows)
              nil
            (or (if standard (buffer-local-value 'truncate-lines buffer)
                  emacs-redisplay-truncate-lines)
                (emacs-redisplay--truncate-partial-width-p
                 window (emacs-window-total-cols window)))))
         (emacs-redisplay-word-wrap
          (if standard (buffer-local-value 'word-wrap buffer)
            emacs-redisplay-word-wrap))
         (emacs-redisplay-default-tab-width
          (if standard (buffer-local-value 'tab-width buffer)
            emacs-redisplay-default-tab-width))
         (old-matrix (emacs-redisplay--get-matrix handle window))
         (matrix (emacs-redisplay--ensure-matrix handle window))
         (fresh-matrix-p (null old-matrix))
         ;; Before the snapshot: the faces are inputs of every path below.
         (_fontified
          (and standard old-matrix
               (let ((old-fp (emacs-redisplay-glyph-matrix-fingerprint
                              old-matrix)))
                 (emacs-redisplay--fontify-window window buffer old-fp)
                 (emacs-redisplay--keep-unchanged-text-tick
                  window buffer old-matrix old-fp))))
         (emacs-redisplay--hscroll (emacs-redisplay--hscroll-state window buffer))
         (new-fp
          (let ((trace-start (and trace-path (float-time))))
            (prog1
                (emacs-redisplay--snapshot-fingerprint
                 window buffer width height t)
              (when trace-start
                (setq emacs-redisplay--trace-fingerprint-ms
                      (+ emacs-redisplay--trace-fingerprint-ms
                         (* 1000.0 (- (float-time) trace-start))))))))
         (_clear-stale-line-number-state
          (let ((old-fp (and old-matrix
                             (emacs-redisplay-glyph-matrix-fingerprint old-matrix))))
            ;; A transition from a numbered window to a plain one is rare; clear
            ;; its external row metadata once here so the steady plain path does
            ;; no per-row line-number work.
            (when (and old-fp (> (length old-fp) 16)
                       (aref old-fp 16) (not (aref new-fp 16)))
              (let ((old-rows (emacs-redisplay-glyph-matrix-rows old-matrix)))
                (dotimes (i (length old-rows))
                  (emacs-redisplay--clear-line-number-row-state
                   (aref old-rows i)))))
            nil))
         (_backward-point-scroll
          (let* ((old-fp (and old-matrix
                              (emacs-redisplay-glyph-matrix-fingerprint
                               old-matrix)))
                 (old-start (and old-fp (aref old-fp 6)))
                 (old-point (and old-fp (aref old-fp 7)))
                 (new-start (aref new-fp 6))
                 (new-point (aref new-fp 7))
                 (body-height
                  (and standard (not minibuffer-p) (not noninteractive)
                       (integerp new-start) (integerp new-point)
                       ;; `scroll-margin' and `scroll-conservatively' hold
                       ;; on terminals too.
                       (or (> (emacs-redisplay--ml-local 'scroll-margin buffer 0) 0)
                           (> (emacs-redisplay--ml-local
                               'scroll-conservatively buffer 0) 0)
                           (emacs-redisplay--gui-rows-p window))
                       (window-body-height window)))
                 (margin (and body-height
                              (with-current-buffer buffer
                                (emacs-window-builtins--line-scroll-margin body-height)))))
            (cond
             ((and margin
                   (or (> margin 0)
                       (> (emacs-redisplay--ml-local
                           'scroll-conservatively buffer 0) 0)
                       (emacs-redisplay--point-outside-possible-p
                        window buffer old-fp new-fp old-matrix)
                       (emacs-redisplay--point-in-cut-row-p old-matrix new-point)))
              (when (or (null old-fp) (not (eq (aref old-fp 0) buffer))
                        (= margin 0)
                        (not (eql new-point old-point)))
                (let ((start (with-current-buffer buffer
                               (emacs-redisplay--scroll-margin-start
                                window new-start new-point body-height margin
                                (and (> margin 0) old-fp
                                     (emacs-redisplay--painted-row
                                      window old-matrix old-fp new-fp
                                      body-height))))))
                  (when (and start (/= start new-start))
                    (emacs-window-set-window-start window start)
                    (aset new-fp 6 start)))))
             ;; Preserve explicit scrolling when point is unchanged.  When
             ;; point moves backward beyond the viewport, move the start
             ;; with it so the cursor remains displayable.
             ((and (integerp old-start) (integerp old-point)
                   (integerp new-start) (integerp new-point)
                   (<= old-start old-point)
                   (< new-point old-point)
                   (< new-point new-start))
              (let ((line-start
                     (if standard
                         (with-current-buffer buffer
                           (save-excursion
                             (goto-char new-point)
                             (line-beginning-position)))
                       (if (fboundp 'emacs-window--bol)
                           (emacs-window--bol buffer new-point)
                         new-point))))
                (emacs-window-set-window-start window line-start)
                (aset new-fp 6 line-start))))))
         (_long-line-state
          (and buffer (not (stringp buffer))
               ;; The legacy long-line observer reads nelisp-ec slots; native
               ;; buffers own their clipping state through the buffer API.
               (not (emacs-redisplay--standard-buffer-p buffer))
               (emacs-cc-xdisp-1--update-long-line-state
                buffer (emacs-buffer-buffer-text-tick buffer)
                (lambda () (emacs-redisplay--buffer-string buffer)))))
         (short-circuit-p
          (let ((trace-start (and trace-path (float-time))))
            (prog1
                (and (not fresh-matrix-p)
                     (eq matrix old-matrix)
                     (let ((old-fp (emacs-redisplay-glyph-matrix-fingerprint
                                    matrix)))
                       (when (and old-fp (eql (aref old-fp 2) (aref new-fp 2))
                                  (eql (aref old-fp 7) (aref new-fp 7)))
                         ;; Compare all non-format inputs first. Changed text/start
                         ;; needs layout before evaluating %p/%P or arbitrary :eval.
                         (let ((index 0) (same t))
                           ;; Fingerprints are private redisplay vectors.  Compare
                           ;; every input except deferred line spans in place; a
                           ;; 41-slot copy on every idle paint is pure churn.
                           (while (and same (< index (length old-fp)))
                             (unless (= index 23)
                               (unless (equal (aref old-fp index)
                                              (aref new-fp index))
                                 (setq same nil)))
                             (setq index (1+ index)))
                           ;; Every other slot matched above; only the line
                           ;; spans remain to compare.
                           (when same
                             (aset new-fp 23 (emacs-redisplay--snapshot-line-spans
                                              window buffer width (aref old-fp 23)))
                             (and (= (length old-fp) (length new-fp))
                                  (equal (aref old-fp 23) (aref new-fp 23))))))))
              (when trace-start
                (setq emacs-redisplay--trace-short-check-ms
                      (+ emacs-redisplay--trace-short-check-ms
                         (* 1000.0 (- (float-time) trace-start))))))))
         (cursor-only-p
          (let* ((gc-count-start
                  (and trace-path (boundp 'gcs-done) (symbol-value 'gcs-done)))
                 (gc-elapsed-start
                  (and trace-path (boundp 'gc-elapsed) (symbol-value 'gc-elapsed)))
                 (trace-start (and trace-path (float-time)))
                 (guard-recorded nil))
            (prog1
                (and (not short-circuit-p)
                     (not fresh-matrix-p)
                     (eq matrix old-matrix)
                     (not (and (aref new-fp 20) (aref new-fp 21)))
                     (let* ((old-fp
                             (emacs-redisplay-glyph-matrix-fingerprint matrix))
                            (_record-guard-time
                             (when trace-start
                               (setq emacs-redisplay--trace-cursor-guard-ms
                                     (+ emacs-redisplay--trace-cursor-guard-ms
                                        (* 1000.0 (- (float-time) trace-start))))
                               (setq guard-recorded t)))
                            (inputs-start (and trace-path (float-time)))
                            (inputs-equal
                             (and old-fp
                                  (emacs-redisplay--cursor-only-inputs-equal-p
                                   old-fp new-fp))))
                       ;; The cursor-only fingerprint omits its rendered
                       ;; mode/header spans.  Preserve their existing dirty
                       ;; signal for non-point inputs such as a buffer rename
                       ;; or modified-state change, even when the cursor itself
                       ;; does not require a line-span refresh.
                       (when (and old-fp
                                  (= (aref old-fp 2) (aref new-fp 2))
                                  (not (emacs-redisplay--cursor-only-line-spans-unchanged-p
                                        (aref old-fp 23) (aref new-fp 23))))
                         (setq emacs-redisplay--frame-title-update-needed t))
                       (when inputs-start
                         (setq emacs-redisplay--trace-cursor-inputs-ms
                               (+ emacs-redisplay--trace-cursor-inputs-ms
                                  (* 1000.0 (- (float-time) inputs-start)))))
                       (when (and old-fp inputs-equal)
                         (let* ((lines-start (and trace-path (float-time)))
                                (line-spans
                                 (if emacs-redisplay--xcb-window-p
                                     (emacs-redisplay--xcb-cursor-line-spans
                                      window buffer width old-fp new-fp)
                                   (emacs-redisplay--cursor-only-line-spans
                                    window buffer (aref old-fp 23) width
                                    (emacs-redisplay--line-spans-point window old-fp)
                                    (emacs-redisplay--line-spans-point window new-fp))))
                                (_record-lines-time
                                 (when lines-start
                                   (setq emacs-redisplay--trace-cursor-lines-ms
                                         (+ emacs-redisplay--trace-cursor-lines-ms
                                            (* 1000.0 (- (float-time) lines-start))))))
                                (lookup-start (and trace-path (float-time)))
                                (cursor
                                 (let ((cell (emacs-redisplay--cursor-for-point matrix (aref new-fp 7))))
                                   (when (and cell
                                              (or (not (aref new-fp 48))
                                                  (< (car cell)
                                                     (+ (if (aref new-fp 15) 2 1)
                                                        (window-body-height window)))))
                                     cell)))
                                (_record-lookup-time
                                 (when lookup-start
                                   (setq emacs-redisplay--trace-cursor-lookup-ms
                                         (+ emacs-redisplay--trace-cursor-lookup-ms
                                            (* 1000.0 (- (float-time) lookup-start))))))
                                (hidden-start (and trace-path (float-time)))
                                (hidden-point-p
                                 (and (null cursor)
                                      (emacs-redisplay--point-hidden-p
                                       buffer (aref new-fp 7))))
                                (_record-hidden-time
                                 (when hidden-start
                                   (setq emacs-redisplay--trace-cursor-hidden-ms
                                         (+ emacs-redisplay--trace-cursor-hidden-ms
                                            (* 1000.0 (- (float-time) hidden-start)))))))
                           ;; Point may move into a folded body, where GNU keeps
                           ;; the same glyph matrix and simply suppresses the cursor.
                           ;; A changed %l/%p updates the mode line without rebuilding
                           ;; all visible Org rows.
                           (when (or cursor hidden-point-p)
                             (let* ((spans-start (and trace-path (float-time)))
                                    (spans-unchanged
                                     (emacs-redisplay--cursor-only-line-spans-unchanged-p
                                      (aref old-fp 23) line-spans)))
                               (when spans-start
                                 (setq emacs-redisplay--trace-cursor-spans-ms
                                       (+ emacs-redisplay--trace-cursor-spans-ms
                                          (* 1000.0 (- (float-time) spans-start)))))
                               (unless spans-unchanged
                                 (let ((refresh-start
                                        (and trace-path (float-time))))
                                   (emacs-redisplay--refresh-cursor-only-lines
                                    matrix window buffer width height line-spans
                                    (and cursor
                                         (eql (car cursor)
                                              (car-safe (emacs-redisplay-glyph-matrix-cursor matrix)))))
                                   (when refresh-start
                                     (setq emacs-redisplay--trace-cursor-refresh-ms
                                           (+ emacs-redisplay--trace-cursor-refresh-ms
                                              (* 1000.0 (- (float-time)
                                                           refresh-start)))))))
                               (when (emacs-redisplay--ml-local
                                      'display-line-numbers buffer nil)
                                 ;; Empty control window immediately adjacent to
                                 ;; the numbered-row window.  The two clock reads
                                 ;; are consecutive; GC snapshots bracket them.
                                 (when trace-path
                                   (let* ((empty-gc-count-start
                                           (and (boundp 'gcs-done)
                                                (symbol-value 'gcs-done)))
                                          (empty-gc-elapsed-start
                                           (and (boundp 'gc-elapsed)
                                                (symbol-value 'gc-elapsed)))
                                          (empty-start (float-time))
                                          (empty-end (float-time))
                                          (empty-gc-count-end
                                           (and (boundp 'gcs-done)
                                                (symbol-value 'gcs-done)))
                                          (empty-gc-elapsed-end
                                           (and (boundp 'gc-elapsed)
                                                (symbol-value 'gc-elapsed))))
                                     (push (list 'cursor-empty empty-gc-count-start
                                                 empty-gc-elapsed-start
                                                 empty-gc-count-end
                                                 empty-gc-elapsed-end
                                                 (* 1000.0 (- empty-end empty-start)))
                                           emacs-redisplay--trace-cursor-window-samples)))
                                 (let* ((numbers-gc-count-start
                                         (and trace-path (boundp 'gcs-done)
                                              (symbol-value 'gcs-done)))
                                        (numbers-gc-elapsed-start
                                         (and trace-path (boundp 'gc-elapsed)
                                              (symbol-value 'gc-elapsed)))
                                        (numbers-start
                                         (and trace-path (float-time))))
                                   (emacs-redisplay--refresh-cursor-only-numbered-rows
                                    matrix buffer (aref new-fp 7) cursor)
                                   (when numbers-start
                                     (let ((numbers-end (float-time))
                                           (numbers-gc-count-end
                                            (and (boundp 'gcs-done)
                                                 (symbol-value 'gcs-done)))
                                           (numbers-gc-elapsed-end
                                            (and (boundp 'gc-elapsed)
                                                 (symbol-value 'gc-elapsed))))
                                       (setq emacs-redisplay--trace-cursor-numbers-ms
                                             (+ emacs-redisplay--trace-cursor-numbers-ms
                                                (* 1000.0 (- numbers-end numbers-start))))
                                       (push (list 'cursor-numbers
                                                   numbers-gc-count-start
                                                   numbers-gc-elapsed-start
                                                   numbers-gc-count-end
                                                   numbers-gc-elapsed-end
                                                   (* 1000.0 (- numbers-end numbers-start)))
                                             emacs-redisplay--trace-cursor-window-samples)))))
                               (let ((update-start
                                      (and trace-path (float-time))))
                                 (aset new-fp 23 line-spans)
                                 (setf (emacs-redisplay-glyph-matrix-cursor matrix) cursor
                                       (emacs-redisplay-glyph-matrix-fingerprint matrix) new-fp)
                                 (when update-start
                                   (setq emacs-redisplay--trace-cursor-update-ms
                                         (+ emacs-redisplay--trace-cursor-update-ms
                                            (* 1000.0 (- (float-time)
                                                         update-start)))))))
                             t)))))
              (when trace-start
                (setq emacs-redisplay--trace-cursor-check-ms
                      (+ emacs-redisplay--trace-cursor-check-ms
                         (* 1000.0 (- (float-time) trace-start))))
                (unless guard-recorded
                  (setq emacs-redisplay--trace-cursor-guard-ms
                        (+ emacs-redisplay--trace-cursor-guard-ms
                           emacs-redisplay--trace-cursor-check-ms)))
                (let ((gc-count-end
                       (and (boundp 'gcs-done) (symbol-value 'gcs-done)))
                      (gc-elapsed-end
                       (and (boundp 'gc-elapsed) (symbol-value 'gc-elapsed))))
                  (when (and (numberp gc-count-start) (numberp gc-count-end))
                    (setq emacs-redisplay--trace-gc-count
                          (max 0 (- gc-count-end gc-count-start))))
                  (when (and (numberp gc-elapsed-start) (numberp gc-elapsed-end))
                    (setq emacs-redisplay--trace-gc-ms
                          (max 0.0 (* 1000.0
                                      (- gc-elapsed-end gc-elapsed-start)))))
                  (push (list 'cursor-check gc-count-start gc-elapsed-start
                              gc-count-end gc-elapsed-end)
                        emacs-redisplay--trace-cursor-window-samples))
                (let ((covered (+ emacs-redisplay--trace-cursor-guard-ms
                                  emacs-redisplay--trace-cursor-inputs-ms
                                  emacs-redisplay--trace-cursor-lines-ms
                                  emacs-redisplay--trace-cursor-lookup-ms
                                  emacs-redisplay--trace-cursor-hidden-ms
                                  emacs-redisplay--trace-cursor-spans-ms
                                  emacs-redisplay--trace-cursor-refresh-ms
                                  emacs-redisplay--trace-cursor-numbers-ms
                                  emacs-redisplay--trace-cursor-update-ms)))
                  (setq emacs-redisplay--trace-cursor-other-ms
                        (max 0.0 (- emacs-redisplay--trace-cursor-check-ms
                                    covered)))))))))
    (let* ((emacs-redisplay--building-fingerprint new-fp)
           (result
            (cond
             (short-circuit-p
              (setq trace-branch 'short)
              (emacs-redisplay--log "redisplay-window handle=%S w=%S short-circuit"
                                    (emacs-redisplay-handle-id handle)
                                    (emacs-redisplay--cache-key window))
              matrix)
             (cursor-only-p
              (setq trace-branch 'cursor)
              (emacs-redisplay--log "redisplay-window handle=%S w=%S cursor-only"
                                    (emacs-redisplay-handle-id handle)
                                    (emacs-redisplay--cache-key window))
              matrix)
             ((and (not fresh-matrix-p) (eq matrix old-matrix)
                   (emacs-redisplay--modified-state-only-p
                    buffer window matrix new-fp width height))
              (setq trace-branch 'status)
              (emacs-redisplay--log "redisplay-window handle=%S w=%S status-only"
                                    (emacs-redisplay-handle-id handle)
                                    (emacs-redisplay--cache-key window))
              matrix)
             ((emacs-redisplay--hidden-insert-only-p
               buffer window matrix
               (emacs-redisplay-glyph-matrix-fingerprint matrix)
               new-fp width height)
              (setq trace-branch 'hidden-insert)
              (emacs-redisplay--log "redisplay-window handle=%S w=%S hidden-insert"
                                    (emacs-redisplay-handle-id handle)
                                    (emacs-redisplay--cache-key window))
              matrix)
             ((emacs-redisplay--visible-row-insert-only-p
               buffer window matrix
               (emacs-redisplay-glyph-matrix-fingerprint matrix)
               new-fp width height)
              (setq trace-branch 'visible-insert)
              (emacs-redisplay--log "redisplay-window handle=%S w=%S visible-row-insert"
                                    (emacs-redisplay-handle-id handle)
                                    (emacs-redisplay--cache-key window))
              matrix)
             ((emacs-redisplay--overlay-string-row-only-p
               buffer window matrix
               (emacs-redisplay-glyph-matrix-fingerprint matrix)
               new-fp width height)
              (setq trace-branch 'overlay-row)
              matrix)
             (t
              (let* ((reason-box (vector 0))
                     (partial-start (and trace-path (float-time)))
                     (partial (emacs-redisplay--incremental-window-rebuild
                               window matrix old-matrix buffer width height new-fp
                               reason-box)))
                (when partial-start
                  (setq emacs-redisplay--trace-rebuild-ms
                        (+ emacs-redisplay--trace-rebuild-ms
                           (* 1000.0 (- (float-time) partial-start)))))
                (if partial
                    (progn
                      (setq trace-branch 'incremental
                            new-fp (cdr partial))
                      (car partial))
                  (setq trace-branch 'rebuild
                        trace-incremental-reason (aref reason-box 0))
                  ;; A rejected local build may have populated the ordinary
                  ;; source cache with only its slice.  Do not let the full
                  ;; fallback treat that slice as the previous viewport.
                  (when (and standard
                             (or (memq (aref reason-box 0) '(8 10 13))
                                 (with-current-buffer buffer
                                   emacs-redisplay--edit-region)))
                    ;; Fold-edge and row-count fallbacks invalidate row-key
                    ;; snapshots as well as the bounded source cache.  Other
                    ;; bounded fallbacks discard only a partial source slice.
                    (when (or (memq (aref reason-box 0) '(8 10))
                              ;; A newline edit in a plain viewport keeps
                              ;; row keys exact: rows above the edit are
                              ;; reused and shifted rows rebuild by key.
                              (and (eq (aref reason-box 0) 13)
                                   (not (emacs-redisplay--plain-viewport-p
                                         window old-matrix buffer)))
                              (let* ((old-fp
                                      (and old-matrix
                                           (emacs-redisplay-glyph-matrix-fingerprint
                                            old-matrix)))
                                     (old-end
                                      (emacs-window-window-parameter
                                       window 'emacs-redisplay-window-end)))
                                (and old-fp (integerp old-end)
                                     (or (< (aref new-fp 7) (aref old-fp 6))
                                         (>= (aref new-fp 7) old-end)
                                         (< (aref new-fp 2) (aref old-fp 6))
                                         (>= (aref new-fp 2) old-end)))))
                      (setq fresh-matrix-p t))
                    (emacs-redisplay--drop-source-viewport-snapshot window))
                  (let ((trace-start (and trace-path (float-time))))
                    (prog1
                        (emacs-redisplay--redisplay-window-rebuild
                         handle window matrix old-matrix fresh-matrix-p
                         buffer width height new-fp)
                      (when trace-start
                        (setq emacs-redisplay--trace-rebuild-ms
                              (+ emacs-redisplay--trace-rebuild-ms
                                 (* 1000.0 (- (float-time) trace-start)))))))))))))
      (when (and standard
                 (memq trace-branch '(hidden-insert visible-insert incremental rebuild)))
        (with-current-buffer buffer
          (setq emacs-redisplay--edit-region nil)))
      ;; These are the same non-cursor window/buffer changes that send
      ;; redisplay through its mode-line rebuild path.  A short-circuit frame
      ;; and a cursor-only frame with unchanged mode-line spans leave the title
      ;; alone, as GNU does.
      (when (memq trace-branch '(hidden-insert visible-insert incremental rebuild))
        (setq emacs-redisplay--frame-title-update-needed t))
      (when emacs-redisplay-window-branch-hook
        (run-hook-with-args 'emacs-redisplay-window-branch-hook
                            window trace-branch))
      (when trace-path
        (let* ((fingerprint (and result (emacs-redisplay-glyph-matrix-fingerprint result)))
               (diff (emacs-redisplay--trace-diff-indices trace-old-fp fingerprint))
               (prefix-mask (emacs-redisplay--trace-prefix-mask buffer))
               (hidden-mask (emacs-redisplay--trace-point-hidden-mask
                             buffer trace-old-fp new-fp))
               (insert-class (emacs-redisplay--trace-insert-class
                              buffer trace-old-fp new-fp))
               (reject-codes
                (emacs-redisplay--trace-reject-codes
                 trace-branch trace-old-fp new-fp prefix-mask
                 emacs-redisplay--trace-overlay-mask
                 emacs-redisplay--trace-display-property hidden-mask insert-class
                 trace-incremental-reason))
               (hi-site
                (or emacs-redisplay--trace-hi-site
                    (and (stringp reject-codes)
                         (string-search "HI:SHAPE" reject-codes)
                         (emacs-redisplay--hidden-insert-reject-site
                          buffer window trace-old-fp new-fp))
                    0))
               (btick-delta
                (if (and (vectorp trace-old-fp) (> (length trace-old-fp) 5)
                         (vectorp new-fp) (> (length new-fp) 5)
                         (integerp (aref trace-old-fp 5))
                         (integerp (aref new-fp 5)))
                    (- (aref new-fp 5) (aref trace-old-fp 5))
                  0))
               (ctick-delta
                (if (and (vectorp trace-old-fp) (> (length trace-old-fp) 39)
                         (vectorp new-fp) (> (length new-fp) 39)
                         (integerp (aref trace-old-fp 39))
                         (integerp (aref new-fp 39)))
                    (- (aref new-fp 39) (aref trace-old-fp 39))
                  0))
               (record (list trace-branch reject-codes
                             diff
                             emacs-redisplay--trace-rows-built
                             emacs-redisplay--trace-rows-reused
                             emacs-redisplay--trace-rebuild-ms
                             emacs-redisplay--trace-builder-ms
                             emacs-redisplay--trace-font-lock-ms
                             emacs-redisplay--trace-overlay-ms
                             emacs-redisplay--trace-variable-height
                             emacs-redisplay--trace-overlay-count
                             (emacs-redisplay--trace-face-count result)
                             prefix-mask emacs-redisplay--trace-overlay-mask
                             emacs-redisplay--trace-display-property hidden-mask insert-class
                             (if (and (emacs-redisplay--standard-buffer-p buffer)
                                      (boundp 'face-remapping-alist)
                                      (buffer-local-value 'face-remapping-alist buffer))
                                 1 0)
                             emacs-redisplay--trace-mode-eval-ms
                             emacs-redisplay--trace-header-eval-ms
                             emacs-redisplay--trace-shape-row
                             emacs-redisplay--trace-shape-code
                             emacs-redisplay--trace-mode-key-ms
                             emacs-redisplay--trace-header-key-ms
                             emacs-redisplay--trace-mode-constructs
                             emacs-redisplay--trace-fingerprint-ms
                             emacs-redisplay--trace-short-check-ms
                             emacs-redisplay--trace-cursor-check-ms
                             emacs-redisplay--trace-cursor-lines-ms
                             emacs-redisplay--trace-cursor-lookup-ms
                             emacs-redisplay--trace-cursor-hidden-ms
                             emacs-redisplay--trace-cursor-inputs-ms
                             emacs-redisplay--trace-cursor-spans-ms
                             hi-site btick-delta ctick-delta
                             emacs-redisplay--trace-cursor-guard-ms
                             emacs-redisplay--trace-cursor-refresh-ms
                             emacs-redisplay--trace-cursor-update-ms
                             emacs-redisplay--trace-cursor-other-ms
                             emacs-redisplay--trace-gc-ms
                             emacs-redisplay--trace-gc-count
                             emacs-redisplay--trace-builder-details
                             emacs-redisplay--trace-cursor-numbers-ms
                             emacs-redisplay--trace-cursor-window-samples
                             emacs-redisplay--trace-source-build-details
                             (max 0.0
                                  (- (* 1000.0 (- (float-time) trace-window-start))
                                     emacs-redisplay--trace-fingerprint-ms
                                     emacs-redisplay--trace-short-check-ms
                                     emacs-redisplay--trace-cursor-check-ms
                                     emacs-redisplay--trace-rebuild-ms)))))
          (emacs-redisplay--trace-pending window record)))
      result)))

(defun emacs-redisplay--overlays-in-row-range (overlays row-pos row-end)
  "Filter OVERLAYS to those whose range intersects [ROW-POS, ROW-END)."
  (when overlays
    (cl-loop for ov in overlays
             for bounds = (emacs-redisplay--ovly-bounds ov)
             when (and bounds
                       (< (car bounds) row-end)
                       (> (cdr bounds) row-pos))
             collect ov)))

(defun emacs-redisplay--overlay-row-fingerprint (overlays row-pos row-end)
  "Return a stable fingerprint of overlays affecting [ROW-POS, ROW-END).
Returns nil when no overlay intersects the range."
  (let ((subset (emacs-redisplay--overlays-in-row-range
                 overlays row-pos row-end)))
    (when subset
      (mapcar (lambda (ov)
                (list ov
                      (emacs-redisplay--ovly-bounds ov)
                      (emacs-redisplay--ovly-prop ov 'face)
                      (emacs-redisplay--ovly-prop ov 'before-string)
                      (emacs-redisplay--ovly-prop ov 'after-string)
                      (emacs-redisplay--ovly-prop ov 'invisible)
                      (emacs-redisplay--ovly-prop ov 'priority)))
              subset))))

(defun emacs-redisplay--textprop-row-fingerprint (buffer row-pos row-end)
  "Return a stable fingerprint of rendering-relevant text-props in
[ROW-POS, ROW-END).  Captures `face', `font-lock-face', `display', and
`invisible' intervals (= the props that affect glyph layout).  Uses ROW-POS-relative
offsets so position-shift edits don't invalidate unrelated rows.
Returns nil when no relevant interval intersects the range."
  (when (and buffer (not (stringp buffer))
             (fboundp 'emacs-buffer-text-property-view))
    (let (out)
      (dolist (span (emacs-buffer-text-property-view
                     row-pos row-end '(face font-lock-face display invisible) buffer))
        (let ((s (nth 0 span))
              (e (nth 1 span))
              (p (nth 2 span)))
          (push (list (- s row-pos)
                      (- e row-pos)
                      (plist-get p 'face)
                      (plist-get p 'font-lock-face)
                      (plist-get p 'display)
                      (plist-get p 'invisible))
                out)))
      out)))

(defun emacs-redisplay--shift-row-positions (row delta new-start new-end)
  "Reuse ROW's glyph contents but update its position bookkeeping.
Sets `start-pos' / `end-pos' to NEW-START / NEW-END.  DELTA is added
to ROW's `pos-delta' slot — glyphs' `:buf-pos' values stay numerically
stale but are read via the `effective-buf-pos' helper that re-applies
the row's accumulated delta lazily.  This is O(1) per row instead of
O(used cells)."
  (setf (emacs-redisplay-glyph-row-start-pos row) new-start
        (emacs-redisplay-glyph-row-end-pos   row) new-end)
  (unless (zerop delta)
    (cl-incf (emacs-redisplay-glyph-row-pos-delta row) delta)))

(defun emacs-redisplay--effective-buf-pos (row glyph)
  "Return GLYPH's effective buffer position within ROW.
Adds ROW's `pos-delta' to the glyph's stored `:buf-pos'.  Returns nil
when the glyph carries no buffer position (e.g., overlay-string fill
or padding glyphs)."
  (let ((bp (emacs-redisplay-glyph-buf-pos glyph)))
    (and bp (+ bp (emacs-redisplay-glyph-row-pos-delta row)))))

(defun emacs-redisplay--visual-row-neighbor (row direction point)
  "Return the first source position in ROW encountered from DIRECTION.
ROW's glyph vector is already in visual order; ignore decoration glyphs
without a source position and duplicate cells anchored at POINT."
  (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
         (used (emacs-redisplay-glyph-row-used row))
         (i (if (> direction 0) 0 (1- used)))
         (result nil))
    (while (and (not result) (if (> direction 0) (< i used) (>= i 0)))
      (let* ((glyph (aref glyphs i))
             (position (and glyph (emacs-redisplay--effective-buf-pos row glyph))))
        (when (and position (/= position point))
          (setq result position)))
      (setq i (+ i direction)))
    result))

(defun emacs-redisplay--visual-row-newline-caret (row next point buffer)
  "Return the source newline caret when adjacent rows cross a real LF.
Use row source ranges to distinguish a logical newline from a wrapped
continuation.  A trailing newline transitions to point-max."
  (let* ((row-start (emacs-redisplay-glyph-row-start-pos row))
         (row-end (emacs-redisplay-glyph-row-end-pos row))
         (next-start (emacs-redisplay-glyph-row-start-pos next))
         (next-end (emacs-redisplay-glyph-row-end-pos next))
         (boundary (cond ((and row-end next-start (= row-end next-start)) row-end)
                         ((and row-start next-end (= row-start next-end)) row-start))))
    (when (and boundary
               (not (and (= point (point-max)) row-start row-end
                         (= row-start row-end)))
               (not (emacs-redisplay-glyph-row-continuation-p next))
               (> boundary (point-min))
               (eq (aref (emacs-redisplay--buffer-substring
                          buffer (1- boundary) boundary) 0)
                   ?\n))
      (let ((caret (if (and (= boundary (point-max)) (= point (1- boundary)))
                       (point-max)
                     (1- boundary))))
        (and (/= caret point) caret)))))

(defun emacs-redisplay--rtl-row-entry (row)
  "Return the first source position in ROW belonging to its RTL run."
  (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
         (used (emacs-redisplay-glyph-row-used row))
         (i 0) (result nil))
    (while (and (< i used) (null result))
      (let* ((glyph (aref glyphs i))
             (position (and glyph (emacs-redisplay--effective-buf-pos row glyph)))
             (class (and glyph
                         (if (fboundp 'emacs-cc-xdisp-1--bidi-class)
                             (emacs-cc-xdisp-1--bidi-class
                              (emacs-redisplay-glyph-char glyph))
                           (and (fboundp 'get-char-code-property)
                                (get-char-code-property
                                 (emacs-redisplay-glyph-char glyph) 'bidi-class))))))
        (when (and position (memq class '(R AL)))
          (setq result position)))
      (setq i (1+ i)))
    result))

(defun emacs-redisplay--visual-cursor-for-point (matrix point &optional cursor)
  "Return the displayed visual cell for source character at POINT.
Prefer an exact glyph source position; the generic row mapper's logical
lower bound chooses the wrong side of an L/R boundary.  CURSOR, when
non-nil, is the logical cell `emacs-redisplay--cursor-for-point' returned for
POINT on MATRIX's current rows."
  (let* ((cursor (or cursor (emacs-redisplay--cursor-for-point matrix point)))
         (row-index (and cursor (car cursor)))
         (row (and row-index
                   (aref (emacs-redisplay-glyph-matrix-rows matrix) row-index)))
         (glyphs (and row (emacs-redisplay-glyph-row-glyphs row)))
         (used (and row (emacs-redisplay-glyph-row-used row)))
         (column nil) (i 0))
    ;; In a left-to-right row every glyph before the logical cursor column
    ;; precedes POINT, so a glyph there for POINT is the first one.
    (when (and row (not (eq (emacs-redisplay-glyph-row-direction row) 'right-to-left))
               (integerp (cdr cursor)) (< (cdr cursor) used))
      (let ((glyph (aref glyphs (cdr cursor))))
        (when (and glyph (eql (emacs-redisplay--effective-buf-pos row glyph) point))
          (setq column (cdr cursor)))))
    (when row
      (while (and (null column) (< i used))
        (let* ((glyph (aref glyphs i))
               (position (and glyph
                              (not (emacs-redisplay--overlay-string-glyph-p glyph))
                              (emacs-redisplay--effective-buf-pos row glyph))))
          (when (or (eql position point)
                    (and (eq (emacs-redisplay-glyph-row-direction row) 'right-to-left)
                         (let ((composition (and glyph
                                                 (emacs-redisplay-glyph-composition glyph))))
                           (and position composition (> point position)
                                (<= point (+ position (length composition)))))))
            (setq column i)))
        (setq i (1+ i))))
    (and cursor (cons row-index (or column (cdr cursor))))))

(defun emacs-redisplay--row-cells (row)
  "Return a vector of the cells where ROW's glyphs start, and where they end.
The cell after a wide glyph belongs to it."
  (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
         (used (emacs-redisplay-glyph-row-used row))
         (cells (make-vector (1+ used) 0))
         (cell 0) (wide nil) (index 0))
    (while (< index used)
      (let* ((glyph (aref glyphs index))
             (width (if glyph (max 1 (or (emacs-redisplay-glyph-width glyph) 1))
                      (if wide 0 1))))
        (aset cells index cell)
        (setq cell (+ cell width) wide (and glyph (> width 1)) index (1+ index))))
    (aset cells used cell)
    cells))

(defvar emacs-redisplay--ignore-cursor-property nil
  "Non-nil when looking up a position, not the place to draw the cursor.")

(defun emacs-redisplay-position-cell (position window)
  "Return (CELL ROW PIXELS) of POSITION in WINDOW's last paint, or nil.
PIXELS is the distance from the left edge of the text.  Unlike a glyph lookup
this also answers at the end of a line."
  (let* ((handle (or (and (fboundp 'emacs-redisplay-current-handle)
                          (emacs-redisplay-current-handle))
                     (bound-and-true-p nelisp-gui-frontend--redisplay)
                     (bound-and-true-p nemacs-main--redisplay)))
         (matrix (and handle (emacs-redisplay-handlep handle)
                      (emacs-redisplay-handle-alive-p handle)
                      (fboundp 'emacs-window--redisplay-matrix-current-p)
                      (emacs-window--redisplay-matrix-current-p handle window)
                      (emacs-redisplay--get-matrix handle window)))
         (cursor (and matrix
                      (let ((emacs-redisplay--ignore-cursor-property t))
                        (emacs-redisplay--visual-cursor-for-point
                         matrix position)))))
    (when (and cursor (integerp (cdr cursor))
               (not (emacs-window-builtins--scrolled-out-p position window)))
      (let* ((row (aref (emacs-redisplay-glyph-matrix-rows matrix) (car cursor)))
             (glyphs (emacs-redisplay-glyph-row-glyphs row))
             (used (emacs-redisplay-glyph-row-used row))
             (column (min (cdr cursor) used)))
        ;; Blanks that fill the row belong to no character.  The empty slot
        ;; after a wide glyph is its second half.
        (when (= column used)
          (while (and (> column 0)
                      (let ((glyph (aref glyphs (1- column)))
                            (before (and (> column 1) (aref glyphs (- column 2)))))
                        (if glyph
                            (and (null (emacs-redisplay-glyph-buf-pos glyph))
                                 (eq (emacs-redisplay-glyph-char glyph) ?\s))
                          (not (and before (> (or (emacs-redisplay-glyph-width
                                                   before) 1) 1))))))
            (setq column (1- column))))
        ;; GNU's position after hidden text is the last dot of its ellipsis,
        ;; up to and including the first position shown again.
        (let* ((buffer (emacs-window-window-buffer window))
               (end (and (> position 1)
                         (emacs-redisplay--ellipsis-hidden-p (1- position)
                                                             buffer)
                         (emacs-redisplay--ellipsis-end row used position
                                                        buffer))))
          (when end (setq column (1- end))))
        (list (aref (emacs-redisplay--row-cells row) column) (car cursor)
              (emacs-redisplay-glyph-row-pixel-offset
               row column (or emacs-redisplay--pixel-cell-width
                              (frame-char-width))))))))

(declare-function emacs-window-line-height "emacs-window")
(declare-function emacs-window-pos-visible-in-window-p "emacs-window")

(defun emacs-redisplay-posn-from-rows (position window)
  "Return a position list for POSITION in WINDOW without a glyph of its own.
That is the end of a line, an empty line, or any position of a terminal.  The
painted rows answer; without a current paint the text is measured."
  (let* ((gui (bound-and-true-p nelisp-gui-frontend--redisplay))
         (char-width (if gui (frame-char-width) 1))
         (char-height (if gui (frame-char-height) 1))
         (cell (emacs-redisplay-position-cell position window))
         (seen (and (null cell)
                    (not (emacs-window-builtins--scrolled-out-p position window))
                    (emacs-window-pos-visible-in-window-p position window t)))
         (x (cond (cell (if gui (nth 2 cell) (car cell))) (seen (car seen))))
         ;; The painted rows start with the tab line and the header line; as
         ;; in GNU, Y counts from the top of the text area below them.
         (y (cond (cell (- (or (and gui (nth 2 (emacs-window-line-height
                                                (nth 1 cell) window)))
                               (* (nth 1 cell) char-height))
                           (if (fboundp 'window-tab-line-height)
                               (window-tab-line-height window) 0)
                           (if (fboundp 'window-header-line-height)
                               (window-header-line-height window) 0)))
                  (seen (cadr seen)))))
    (when (and x y)
      (list window position (cons x y) 0 nil position
            (cons (/ x char-width) (/ y char-height))
            nil (cons 0 0) (cons char-width char-height)))))

(defvar emacs-redisplay--vertical-move-matrix nil
  "The window whose current matrix `emacs-redisplay-move-point-vertically' used last.
Nil when that call found none; line motion then counts screen rows itself.")

(defun emacs-redisplay-move-point-vertically (column count)
  "Move point by COUNT painted rows to COLUMN using the selected GUI matrix.
Return COUNT when the target row is already in the matrix, or nil when the
caller should use its general vertical-motion fallback."
  (when (and (integerp column) (integerp count)
             (fboundp 'emacs-window-selected-window)
             (emacs-redisplay--standard-buffer-p (current-buffer)))
    (let* ((window (emacs-window-selected-window))
             (handle (or (and (fboundp 'emacs-redisplay-current-handle)
                              (emacs-redisplay-current-handle))
                         (and (boundp 'nelisp-gui-frontend--redisplay)
                              nelisp-gui-frontend--redisplay)
                         (and (boundp 'nemacs-main--redisplay)
                              nemacs-main--redisplay)))
             (matrix (and window handle
                          (emacs-redisplay-handlep handle)
                          (emacs-redisplay-handle-alive-p handle)
                          (fboundp 'emacs-window--redisplay-matrix-current-p)
                          (emacs-window--redisplay-matrix-current-p handle window)
                          (emacs-redisplay--get-matrix handle window)))
             (cursor (and (setq emacs-redisplay--vertical-move-matrix
                                (and matrix window))
                          (emacs-redisplay--visual-cursor-for-point matrix (point))))
             (target-index (and cursor (+ (car cursor) count)))
             (rows (and matrix (emacs-redisplay-glyph-matrix-rows matrix))))
        (when (and target-index rows (>= target-index 0)
                   (< target-index (length rows)))
          (let* ((row (aref rows target-index))
                 (glyphs (emacs-redisplay-glyph-row-glyphs row))
                 (used (emacs-redisplay-glyph-row-used row))
                 (cells (and glyphs (emacs-redisplay--row-cells row)))
                 ;; COLUMN counts from the text, after any line number.
                 (column (+ column (emacs-redisplay--line-number-columns
                                    (window-buffer))))
                 (best-position nil) (best-distance nil) (text-end 0))
            (when (and glyphs (> used 0))
              (dotimes (i used)
                (let* ((glyph (aref glyphs i))
                       (position (and glyph
                                      (emacs-redisplay--effective-buf-pos row glyph)))
                       (cell (aref cells i)) (next (aref cells (1+ i)))
                       (distance (cond ((< column cell) (- cell column))
                                       ((< column next) 0)
                                       (t (- column (1- next))))))
                  (when position (setq text-end next))
                  (when (and position
                             (or (null best-distance) (< distance best-distance)))
                    (setq best-position position best-distance distance))))
            ;; A column past a short line is the end of that line, not its
            ;; last character.
            (when (and best-position (>= column text-end)
                       (< best-position (point-max))
                       (not (eq (char-after best-position) ?\n))
                       (memq (char-after (1+ best-position)) '(nil ?\n)))
              (setq best-position (1+ best-position)))
            (setq best-position
                  (or best-position
                      (emacs-redisplay-glyph-row-start-pos row)))
            (when (and (integerp best-position)
                       (<= (point-min) best-position)
                       (<= best-position (point-max)))
              (goto-char best-position)
              count)))))))

(defun emacs-redisplay-line-is-continued-p ()
  "Return non-nil if POINT's selected-window display row wraps onward.
Read the selected window's own buffer and point, independent of the
current buffer.  Use its redisplay matrix and do not move point or select
another window.  Rows truncated at the window edge and the end of buffer
have no continued following row."
  (let* ((window (and (fboundp 'emacs-window-selected-window)
                      (emacs-window-selected-window)))
         (handle (or (and (boundp 'nelisp-gui-frontend--redisplay)
                          nelisp-gui-frontend--redisplay)
                     (and (boundp 'nemacs-main--redisplay)
                          nemacs-main--redisplay))))
    (when (and window handle
               (emacs-redisplay-handlep handle)
               (emacs-redisplay-handle-alive-p handle))
      (let* ((buffer (emacs-window-window-buffer window))
             (compat-buffer-p (and (fboundp 'nelisp-ec-buffer-p)
                                   (nelisp-ec-buffer-p buffer)))
             (current-window-buffer-p
              (if compat-buffer-p
                  (and (fboundp 'nelisp-ec-current-buffer)
                       (eq buffer (nelisp-ec-current-buffer)))
                (eq buffer (current-buffer))))
             (point (cond (current-window-buffer-p
                           (if compat-buffer-p (nelisp-ec-point) (point)))
                          (t (emacs-window-window-point window))))
             (end (and buffer
                       (if compat-buffer-p
                           (let ((nelisp-ec--current-buffer buffer))
                             (nelisp-ec-point-max))
                         (with-current-buffer buffer (point-max))))))
        (when (and (integerp point) (integerp end) (< point end))
          (let* ((cached (emacs-redisplay--get-matrix handle window))
                 ;; Mode-line :eval forms run inside the window rebuild.
                 ;; Reuse that window's prior matrix there to avoid recursion.
                 (matrix (if (eq emacs-redisplay--mode-line-window window)
                             cached
                           (emacs-redisplay-redisplay-window handle window)))
                 (cursor (and matrix
                              (emacs-redisplay--visual-cursor-for-point
                               matrix point)))
                 (rows (and matrix
                            (emacs-redisplay-glyph-matrix-rows matrix)))
                 (index (car-safe cursor)))
            (when (and (integerp index) rows
                       (>= index 0) (< (1+ index) (length rows)))
              (let* ((row (aref rows index))
                     (next (aref rows (1+ index)))
                     (row-end (emacs-redisplay-glyph-row-end-pos row))
                     (next-start (emacs-redisplay-glyph-row-start-pos next)))
                (and row-end next-start
                     (= row-end next-start)
                     (emacs-redisplay-glyph-row-continuation-p next))))))))))

(defun emacs-redisplay-move-point-visually (direction)
  "Move point to the adjacent source glyph in the selected window's matrix.
Uses only rows in the current shared redisplay matrix; it does not infer
visual order from logical buffer characters."
  (let* ((window (emacs-window-selected-window))
         (handle (or (and (boundp 'nelisp-gui-frontend--redisplay)
                          nelisp-gui-frontend--redisplay)
                     (and (boundp 'nemacs-main--redisplay)
                          nemacs-main--redisplay)))
         (matrix (and handle (emacs-redisplay-handlep handle)
                      (emacs-redisplay-handle-alive-p handle)
                      (emacs-redisplay--get-matrix handle window)))
         (point (point))
         (step (if (> direction 0) 1 -1))
         (cursor (and matrix (emacs-redisplay--visual-cursor-for-point matrix point)))
         (rows (and matrix (emacs-redisplay-glyph-matrix-rows matrix)))
         (row-index (and cursor (car cursor)))
         (row (and row-index (aref rows row-index)))
         (used (and row (emacs-redisplay-glyph-row-used row)))
         (glyphs (and row (emacs-redisplay-glyph-row-glyphs row)))
         (column (and cursor (cdr cursor)))
         (position nil))
    (when (and row glyphs)
      (let* ((glyph (and (>= column 0) (< column used) (aref glyphs column)))
             (base (and glyph (emacs-redisplay--effective-buf-pos row glyph)))
             (composition (and glyph (emacs-redisplay-glyph-composition glyph)))
             (composition-end (and base composition (+ base (length composition)))))
        (cond ((and composition-end (= point base) (> step 0) (< point composition-end)
                    (eq (emacs-redisplay-glyph-row-direction row) 'left-to-right))
               (setq position nil))
              ((and composition-end (= point base) (> step 0) (< point composition-end))
               (setq position (1+ point)))
              ((and composition-end (> point base) (<= point composition-end) (< step 0))
               (setq position (1- point)))))
      (let ((i (+ column step)))
        (while (and (null position) (>= i 0) (< i used))
          (let* ((glyph (aref glyphs i))
                 (candidate (and glyph
                                 (emacs-redisplay--effective-buf-pos row glyph)))
                 (composition (and glyph (emacs-redisplay-glyph-composition glyph))))
            (cond ((and candidate composition (< step 0)
                        (= point (+ candidate 1 (length composition))))
                   (setq position (if (eq (emacs-redisplay-glyph-row-direction row)
                                          'left-to-right)
                                      candidate
                                    (1- point))))
                  ((and candidate (/= candidate point))
                   (setq position candidate))))
          (setq i (+ i step))))
      (unless position
        (let* ((row-direction (emacs-redisplay-glyph-row-direction row))
               (next-index (+ row-index (if (eq row-direction 'right-to-left)
                                            (- step) step))))
          (when (and (>= next-index 0) (< next-index (length rows)))
            (let* ((next-row (aref rows next-index))
                   (next-direction (emacs-redisplay-glyph-row-direction next-row))
                   (next-start (emacs-redisplay-glyph-row-start-pos next-row))
                   (next-end (emacs-redisplay-glyph-row-end-pos next-row))
                   (row-end (emacs-redisplay-glyph-row-end-pos row))
                   (newline-step
                    (if (eq row-direction 'right-to-left)
                        (emacs-redisplay--visual-row-newline-caret
                         row next-row point (current-buffer))
                      (and (> step 0)
                           (eq row-direction 'left-to-right)
                           (not (emacs-redisplay-glyph-row-continuation-p next-row))
                           row-end next-start (= next-start row-end)
                           (< point (1- row-end))
                           (1- row-end))))
                   (special-end (and (not (emacs-redisplay-glyph-row-continuation-p next-row))
                                     (if (> step 0)
                                         (eq next-direction 'right-to-left)
                                       (eq next-direction 'left-to-right))))
                   (end (emacs-redisplay-glyph-row-end-pos next-row)))
              (setq position
                    (cond (newline-step newline-step)
                          ((and special-end (> step 0)
                                (eq next-direction 'right-to-left))
                           (or (emacs-redisplay--rtl-row-entry next-row)
                               (emacs-redisplay--visual-row-neighbor next-row step point)))
                          (special-end (and end (> end (point-min)) (1- end)))
                          (t (emacs-redisplay--visual-row-neighbor next-row step point)))))))))
    (when (and (null position) row (> step 0) (= (1+ point) (point-max)))
      (setq position (point-max)))
    ;; A trailing empty row inherits the preceding paragraph's direction.
    ;; RTL visual-right reaches the source newline; visual-left is logical
    ;; EOB and signals after the row scan found no valid neighbor.
    (when (and row (= point (point-max)) (zerop used) (> row-index 0)
               (eq (emacs-redisplay-glyph-row-direction
                    (aref rows (1- row-index)))
                   'right-to-left))
      (if (< step 0)
          (signal 'end-of-buffer nil)
        (when (and (> point (point-min))
                   (eq (aref (emacs-redisplay--buffer-substring
                              (current-buffer) (1- point) point) 0)
                       ?\n))
          (setq position (1- point)))))
    (unless position
      (let* ((boundary-row (if (and row (zerop used) (> row-index 0))
                               (aref rows (1- row-index))
                             row))
             (logical-step (if (and boundary-row
                                    (eq (emacs-redisplay-glyph-row-direction boundary-row)
                                        'right-to-left))
                               (- step)
                             step)))
        (cond ((and (< logical-step 0) (<= point (point-min)))
               (signal 'beginning-of-buffer nil))
              ((and (> logical-step 0) (>= point (point-max)))
               (signal 'end-of-buffer nil))
              (t (signal 'args-out-of-range (list point point))))))
    (goto-char position)
    position))

(defun emacs-redisplay--row-input-key (vec start)
  "Return a rendering and relative-position key for VEC at START."
  (mapcar (lambda (g)
            (and g (list (emacs-redisplay--glyph-slot g char)
                         (emacs-redisplay--glyph-slot g width)
                         (emacs-redisplay--glyph-slot g realized-face)
                         (emacs-redisplay--glyph-slot g composition)
                         (emacs-redisplay--glyph-slot g display-spec)
                         (emacs-redisplay--glyph-slot g mouse-face)
                         (let ((advance (emacs-redisplay--glyph-slot g pixel-advance)))
                           (and advance
                                (list advance
                                      (emacs-redisplay--glyph-slot g pixel-family))))
                         (emacs-redisplay--glyph-slot g pixel-size)
                         (emacs-redisplay--glyph-slot g pixel-height)
                         (let ((position (emacs-redisplay--glyph-slot g buf-pos)))
                           (and position (- position start))))))
          (append vec nil)))

(defun emacs-redisplay-glyph-row-pixel-offset (row column cell-width)
  "Return ROW's pixel prefix before logical COLUMN.
Use each realized glyph advance where available and CELL-WIDTH for the
remaining glyphs and blank slots."
  (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
         (limit (max 0 column)) (i 0) (pixels 0))
    (while (< i limit)
      (let* ((glyph (and (< i (length glyphs)) (aref glyphs i)))
             (span (if glyph (max 1 (emacs-redisplay--glyph-slot glyph width)) 1))
             (advance (and glyph (emacs-redisplay--glyph-slot glyph pixel-advance))))
        (setq pixels (+ pixels (or advance (* span cell-width)))
              i (+ i span))))
    pixels))

(defvar display-line-numbers-mode nil
  "Non-nil when line numbers are displayed in the current buffer.")

(defun emacs-redisplay-display-line-numbers-mode (&optional arg)
  "Toggle a buffer's line-number gutter, or enable it according to ARG."
  (interactive "P")
  (let ((enabled (if (null arg)
                     (not (emacs-redisplay--ml-local 'display-line-numbers (current-buffer) nil))
                   (> (prefix-numeric-value arg) 0))))
    (dolist (entry (list (cons 'display-line-numbers-mode enabled)
                         (cons 'display-line-numbers
                               (and enabled (if (boundp 'display-line-numbers-type)
                                                display-line-numbers-type t)))))
      (if (and (fboundp 'nelisp--repr)
               (fboundp 'emacs-buffer-set-buffer-local-toplevel-value))
          (emacs-buffer-set-buffer-local-toplevel-value (car entry) (cdr entry))
        (set (make-local-variable (car entry)) (cdr entry))))
    (when (fboundp 'force-mode-line-update) (force-mode-line-update))
    nil))

(defun emacs-redisplay--line-number-at (buffer pos &optional widen)
  "Return the logical line containing absolute POS in BUFFER.
When WIDEN is non-nil, count from the start of the complete buffer."
  (if (emacs-redisplay--standard-buffer-p buffer)
      (with-current-buffer buffer
        (save-restriction
          (when widen (widen))
          (let* ((minimum (point-min))
                 (maximum (point-max))
                 (position (max minimum (min pos maximum)))
                 (emacs-redisplay--ml-point-override position))
            ;; Reuse the mode-line newline count and nearby-position cache.
            ;; Building a sparse index for a gutter width lookup made first
            ;; paint pay an O(buffer-size) cost.
            (let ((emacs-redisplay--ml-defer-cold-count nil))
              (let ((emacs-redisplay--ml-count-is-gutter t))
                (emacs-redisplay--ml-line buffer))))))
    (let* ((text (emacs-redisplay--buffer-string buffer))
           (limit (min (length text) (max 0 (1- pos))))
           (i 0) (line 1))
      (while (< i limit)
        (when (= (aref text i) ?\n) (setq line (1+ line)))
        (setq i (1+ i)))
      line)))

(defun emacs-redisplay--line-number-after
    (buffer previous-position previous-line position widen)
  "Return POSITION's line, incrementing from nearby PREVIOUS-POSITION.
For nearby standard-buffer rows, count only their intervening newlines. Large
jumps use the sparse line index so folded regions do not need a full scan."
  (if (and (emacs-redisplay--standard-buffer-p buffer)
           (integerp previous-position) (integerp previous-line)
           (integerp position) (>= position previous-position)
           (<= (- position previous-position) 256))
      (with-current-buffer buffer
        (save-restriction
          (when widen (widen))
          (let* ((minimum (point-min))
                 (maximum (point-max))
                 (start (max minimum (min previous-position maximum)))
                 (end (max minimum (min position maximum))))
            (+ previous-line (emacs-redisplay--ml-count-newlines start end)))))
    (emacs-redisplay--line-number-at buffer position widen)))

(defun emacs-redisplay--line-number-widen-p (buffer)
  "Whether line numbers for BUFFER use the complete, widened buffer."
  (or (emacs-redisplay--ml-local 'display-line-numbers-widen buffer nil)
      (and (not (memq (emacs-redisplay--ml-local
                       'display-line-numbers buffer nil)
                      '(relative visual)))
           (/= (or (emacs-redisplay--ml-local
                    'display-line-numbers-offset buffer 0) 0)
               0))))

(defun emacs-redisplay--line-number-columns (buffer)
  "Return BUFFER's padded line-number gutter width in character columns."
  (if (null (emacs-redisplay--ml-local 'display-line-numbers buffer nil))
      0
    (let* ((widen (emacs-redisplay--line-number-widen-p buffer))
           (end (if (emacs-redisplay--standard-buffer-p buffer)
                    (with-current-buffer buffer
                      (save-restriction
                        (when widen (widen))
                        (point-max)))
                  (length (emacs-redisplay--buffer-string buffer))))
           (offset (or (emacs-redisplay--ml-local
                        'display-line-numbers-offset buffer 0) 0))
           (absolute-mode
            (not (memq (emacs-redisplay--ml-local
                        'display-line-numbers buffer nil)
                       '(relative visual))))
           (mode-offset (if absolute-mode offset 0))
           (last (+ (emacs-redisplay--line-number-at buffer end widen)
                    mode-offset))
           (first (1+ mode-offset))
           (digits (max 2 (length (number-to-string first))
                        (length (number-to-string last))))
           (minimum (emacs-redisplay--ml-local
                     'display-line-numbers-width buffer nil)))
      ;; GNU reserves a leading and trailing space around a right-aligned
      ;; number field.  WIDTH is the minimum digit field, before that padding.
      (+ 2 (max digits (if (and (integerp minimum) (> minimum 0)) minimum 0))))))

(defun emacs-redisplay--line-number-disabled-p (buffer position)
  "Whether BUFFER suppresses a line number at its first visible POSITION."
  (and (integerp position)
       (if (emacs-redisplay--standard-buffer-p buffer)
           (with-current-buffer buffer
             (and (<= (point-min) position) (< position (point-max))
                  (get-char-property position 'display-line-numbers-disable)))
         (and (stringp buffer) (> position 0)
              (get-text-property (1- position) 'display-line-numbers-disable buffer)))))

(defun emacs-redisplay--line-number-terminal-empty-p (buffer position)
  "Whether POSITION is the empty line after a final newline at true EOB."
  (if (emacs-redisplay--standard-buffer-p buffer)
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (and (> position (point-min))
               (= position (point-max))
               (= (char-before position) ?\n))))
    (and (stringp buffer)
         (> position 1)
         (= position (1+ (length buffer)))
         (= (aref buffer (- position 2)) ?\n))))

(defun emacs-redisplay--line-number-label-and-face
    (buffer position continuation row-index point-row point-line mode offset widen
            current-absolute major-tick minor-tick
            &optional line-number disabled-value disabled-known-p)
  "Return (LABEL . FACE) for one displayed line-number row."
  (let* ((line (or line-number
                   (emacs-redisplay--line-number-at buffer position widen)))
         (active (if (eq mode 'visual)
                     (and (integerp point-row) (= row-index point-row))
                   (= line point-line)))
         (disabled (if disabled-known-p disabled-value
                      (emacs-redisplay--line-number-disabled-p buffer position)))
         (absolute (+ line (if (memq mode '(relative visual)) 0 offset)))
         (number
          (cond
           ((not (memq mode '(relative visual))) absolute)
           (active (if current-absolute absolute 0))
           ((and (eq mode 'visual) (integerp point-row))
            (abs (- row-index point-row)))
           (t (abs (- line point-line)))))
         (label (if (or continuation disabled) ""
                  (number-to-string number)))
         (face
          (cond
           (active 'line-number-current-line)
           ((and (integerp major-tick) (> major-tick 0)
                 (= (% absolute major-tick) 0))
            'line-number-major-tick)
           ((and (integerp minor-tick) (> minor-tick 0)
                 (= (% absolute minor-tick) 0))
            'line-number-minor-tick)
           (t 'line-number))))
    (cons label face)))

(defun emacs-redisplay--window-margin-columns (window)
  "Return (LEFT . RIGHT), the margin columns of WINDOW, or nil without any."
  (let* ((margins (and (fboundp 'emacs-window--margins)
                       (emacs-window--margins window)))
         (left (or (car-safe margins) 0))
         (right (or (cdr-safe margins) 0)))
    (and (> (+ left right) 0) (cons left right))))

(defun emacs-redisplay--margin-strings (buffer start end)
  "Return (LEFT . RIGHT) margin strings shown on the row from START to END."
  (with-current-buffer buffer
    (let ((pos start) left right)
      (cl-flet ((take (spec)
                  (when (eq (car-safe (car-safe spec)) 'margin)
                    (let ((side (car-safe (cdr (car spec))))
                          (value (car-safe (cdr spec))))
                      (when (stringp value)
                        (cond ((eq side 'left-margin)
                               (setq left (concat left value)))
                              ((eq side 'right-margin)
                               (setq right (concat right value)))))))))
        (while (< pos (min end (point-max)))
          (let ((spec (get-text-property pos 'display)))
            (when (and spec (or (= pos (point-min))
                                (not (eq spec (get-text-property
                                               (1- pos) 'display)))))
              (take spec)))
          (setq pos (next-single-property-change pos 'display nil end)))
        (dolist (overlay (overlays-in start (max end (1+ start))))
          (when (and (>= (overlay-start overlay) start)
                     (< (overlay-start overlay) (max end (1+ start))))
            (dolist (property '(before-string after-string))
              (let ((string (overlay-get overlay property)))
                (when (and (stringp string) (> (length string) 0))
                  (take (get-text-property 0 'display string))))))))
      (cons left right))))

(defun emacs-redisplay--margin-glyphs (string position buffer columns)
  "Return COLUMNS columns of margin glyphs showing STRING."
  (let ((used 0) out)
    (when string
      (dolist (glyph (nreverse (car (emacs-redisplay--string-tokens
                                     string position nil nil buffer nil 0))))
        (when (<= (+ used (emacs-redisplay-glyph-width glyph)) columns)
          (setf (emacs-redisplay-glyph-buf-pos glyph) nil
                (emacs-redisplay-glyph-synthetic glyph) t)
          (setq used (+ used (emacs-redisplay-glyph-width glyph)))
          (push glyph out))))
    (while (< used columns)
      (push (emacs-redisplay--mint-glyph :char ?\s :width 1 :synthetic t) out)
      (setq used (1+ used)))
    (nreverse out)))

(defun emacs-redisplay--margin-rows (entries buffer width margins)
  "Put each of ENTRIES between its margin columns, WIDTH columns in all."
  (let ((left (car margins)) (right (cdr margins)) out)
    (dolist (entry entries)
      (let* ((start (nth 1 entry))
             (end (nth 2 entry))
             (strings (and (integerp start) (integerp end)
                           (emacs-redisplay--margin-strings buffer start end)))
             (body (delq nil (append (car entry) nil)))
             (glyphs (append (emacs-redisplay--margin-glyphs
                              (car strings) start buffer left)
                             body)))
        (when (cdr strings)
          (let ((used 0))
            (dolist (glyph glyphs)
              (setq used (+ used (emacs-redisplay-glyph-width glyph))))
            (setq glyphs
                  (append glyphs
                          (emacs-redisplay--margin-glyphs
                           nil start buffer (max 0 (- width right used)))
                          (emacs-redisplay--margin-glyphs
                           (cdr strings) start buffer right)))))
        (let ((vec (make-vector (max width (length glyphs)) nil))
              (i 0))
          (dolist (glyph glyphs)
            (aset vec i glyph)
            (setq i (1+ i)))
          (push (cons vec (cdr entry)) out))))
    (nreverse out)))

(defun emacs-redisplay--extend-face (buffer position)
  "Return the face that fills the rest of the row ending at POSITION, or nil."
  (and
   (bufferp buffer)
   (with-current-buffer buffer
     (when (and (integerp position) (< position (point-max))
                (eq (char-after position) ?\n))
       (let ((face (if (and (bound-and-true-p mark-active)
                            (bound-and-true-p transient-mark-mode) (mark t)
                            (<= (min (point) (mark t)) position)
                            (< position (max (point) (mark t))))
                       'region
                     (get-char-property position 'face))))
         (and face
              (cl-some (lambda (one)
                         (and (symbolp one) (facep one)
                              (eq (face-attribute one :extend nil t) t)))
                       (if (listp face) face (list face)))
              face))))))

(defun emacs-redisplay--may-extend-p (buffer)
  "Return nil when no row of BUFFER can have an extending face."
  (and (bufferp buffer)
       (with-current-buffer buffer
         (or (and (bound-and-true-p mark-active) (mark t))
             ;; Not `text-properties-at': a plist handed out turns off the
             ;; quick answers about fields and syntax for the buffer.
             (nelisp--tp-plist-at
              (1- (point-min))
              (nelisp-buffer-text-properties nelisp--current-buffer))
             (next-property-change (point-min))
             (overlays-at (point-min))
             (< (next-overlay-change (point-min)) (point-max))))))

(defun emacs-redisplay--extend-rows (entries buffer width)
  "Fill each row of ENTRIES whose newline has an extending face to WIDTH."
  (if (not (emacs-redisplay--may-extend-p buffer))
      entries
    (mapcar
     (lambda (entry)
       (let ((face (and (integerp (nth 2 entry))
                        ;; The row ends where the next one starts.
                        (emacs-redisplay--extend-face
                         buffer (max 1 (1- (nth 2 entry)))))))
         (if (not face)
             entry
           (let ((glyphs (delq nil (append (car entry) nil)))
                 (realized (emacs-redisplay-realize-face face))
                 (used 0) pad)
             (dolist (glyph glyphs)
               (setq used (+ used (emacs-redisplay-glyph-width glyph))))
             (while (< used width)
               (push (emacs-redisplay--mint-glyph
                      :char ?\s :width 1 :face face :realized-face realized
                      :synthetic t)
                     pad)
               (setq used (1+ used)))
             (cons (vconcat glyphs pad) (cdr entry))))))
     entries)))

(defun emacs-redisplay--numbered-rows (entries buffer width margin point)
  "Prefix ENTRIES with padded absolute, relative, or visual line numbers."
  (let* ((mode (emacs-redisplay--ml-local 'display-line-numbers buffer nil))
         (widen (emacs-redisplay--line-number-widen-p buffer))
         (offset (or (emacs-redisplay--ml-local
                      'display-line-numbers-offset buffer 0) 0))
         (current (emacs-redisplay--line-number-at buffer point widen))
         (current-absolute
          (not (null (emacs-redisplay--ml-local
                      'display-line-numbers-current-absolute buffer t))))
         (major-tick (emacs-redisplay--ml-local
                      'display-line-numbers-major-tick buffer 0))
         (minor-tick (emacs-redisplay--ml-local
                      'display-line-numbers-minor-tick buffer 0))
         (point-row nil) (row-index 0)
         (previous-position nil) (previous-line nil)
         (realized-faces nil) out)
    (dolist (entry entries)
      (when (and (integerp point)
                 (integerp (nth 1 entry)) (integerp (nth 2 entry))
                 (<= (nth 1 entry) point) (<= point (nth 2 entry)))
        (setq point-row row-index))
      (setq row-index (1+ row-index)))
    (setq row-index 0)
    (dolist (entry entries)
      (let* ((position
              (emacs-redisplay--line-number-source-position
               (car entry) (length (car entry)) (nth 5 entry) (nth 1 entry)))
             (line (emacs-redisplay--line-number-after
                    buffer previous-position previous-line position widen))
             (disabled
              (or (emacs-redisplay--line-number-disabled-p buffer position)
                  (and (= (nth 1 entry) (nth 2 entry))
                       (emacs-redisplay--line-number-terminal-empty-p
                        buffer position))))
             (label-face
              (emacs-redisplay--line-number-label-and-face
               buffer position (nth 3 entry) row-index point-row current mode offset
               widen current-absolute major-tick minor-tick line disabled t))
             (label (car label-face))
             (face (cdr label-face))
             (realized
              (or (cdr (assq face realized-faces))
                  (let ((value (emacs-redisplay-realize-face face)))
                    (push (cons face value) realized-faces)
                    value)))
             (text (concat (make-string (max 0 (- margin 1 (length label))) ?\s)
                           label " "))
             (columns (min margin width))
             (vec (make-vector width nil))
             (body (car entry)))
        (dotimes (i columns)
          (aset vec i
                (emacs-redisplay--mint-glyph
                 :char (if (< i (length text)) (aref text i) ?\s)
                 :width 1 :face face
                 :realized-face realized
                 :synthetic t)))
        (dotimes (i (min (length body) (max 0 (- width margin))))
          (aset vec (+ i margin) (aref body i)))
        ;; Slots 9-12 track gutter width, line number, source position, and the
        ;; disable property for cheap cursor-only updates.
        ;; A wrapped row carries fewer slots than a whole line.
        (push (append (list vec) (cdr entry)
                      (make-list (max 0 (- 9 (length entry))) nil)
                      (list columns line position disabled))
              out)
        (setq previous-position position previous-line line))
      (setq row-index (1+ row-index)))
    (nreverse out)))

(defun emacs-redisplay--region-face (buffer pos face)
  "Merge the active transient region into FACE at POS in BUFFER."
  (if (and (emacs-redisplay--ml-local 'transient-mark-mode buffer nil)
           (emacs-redisplay--ml-local 'mark-active buffer nil)
           (or (null emacs-redisplay--mode-line-window)
               (eq emacs-redisplay--mode-line-window (emacs-window-selected-window)))
           (emacs-redisplay--standard-buffer-p buffer))
      (with-current-buffer buffer
        (let ((mark (ignore-errors (mark t))) (pt (point)))
          (if (and mark (<= (min mark pt) pos) (< pos (max mark pt)))
              (list 'region face) face)))
    face))

(defun emacs-redisplay--overlay-before-p (a b)
  "Whether overlay A precedes B by primary, secondary, then nesting priority."
  (let* ((pa (emacs-redisplay--ovly-prop a 'priority))
         (pb (emacs-redisplay--ovly-prop b 'priority))
         (aa (if (consp pa) (or (car pa) 0) (if (integerp pa) pa 0)))
         (ab (if (consp pb) (or (car pb) 0) (if (integerp pb) pb 0)))
         (sa (if (consp pa) (or (cdr pa) 0) 0))
         (sb (if (consp pb) (or (cdr pb) 0) 0))
         (ba (emacs-redisplay--ovly-bounds a))
         (bb (emacs-redisplay--ovly-bounds b)))
    (or (> aa ab)
        (and (= aa ab)
             (or (> sa sb)
                 (and (= sa sb) ba bb
                      (< (- (cdr ba) (car ba)) (- (cdr bb) (car bb)))))))))

(defun emacs-redisplay--selective-tokens (text start buffer overlays)
  "Tokenize TEXT after GNU selective-display folding, preserving positions."
  (let ((selective (emacs-redisplay--ml-local 'selective-display buffer nil)))
    (if (not (or (eq selective t) (and (integerp selective) (> selective 0))))
        (emacs-redisplay--display-tokens text start buffer overlays)
      (let ((i 0) (n (length text)) (run 0) out)
        (while (< i n)
          (let ((hidden
                 (if (eq selective t) (= (aref text i) ?\r)
                   (and (or (= i 0) (= (aref text (1- i)) ?\n))
                        (let ((j i) (indent 0))
                          (while (and (< j n) (memq (aref text j) '(?\s ?\t)))
                            (setq indent (if (= (aref text j) ?\t)
                                             (* (1+ (/ indent emacs-redisplay-default-tab-width))
                                                emacs-redisplay-default-tab-width)
                                           (1+ indent))
                                  j (1+ j)))
                          (>= indent selective))))))
            (if (not hidden) (setq i (1+ i))
              ;; Indentation folding hides the preceding newline as well.
              (let ((beg (if (and (not (eq selective t)) (> i 0)) (1- i) i)))
                (setq out (append out (emacs-redisplay--display-tokens
                                       (substring text run beg) (+ start run) buffer overlays)))
                (if (eq selective t)
                    (while (and (< i n) (/= (aref text i) ?\n)) (setq i (1+ i)))
                  (let ((again t))
                    (while (and again (< i n))
                      (while (and (< i n) (/= (aref text i) ?\n)) (setq i (1+ i)))
                      (setq i (min n (1+ i)))
                      (let ((j i) (indent 0))
                        (while (and (< j n) (memq (aref text j) '(?\s ?\t)))
                          (setq indent (if (= (aref text j) ?\t)
                                           (* (1+ (/ indent emacs-redisplay-default-tab-width))
                                              emacs-redisplay-default-tab-width)
                                         (1+ indent)) j (1+ j)))
                        (setq again (and (< i n) (>= indent selective)))))))
                (when (emacs-redisplay--ml-local 'selective-display-ellipses buffer t)
                  (setq out (append out (nreverse (car (emacs-redisplay--string-tokens
                                                        "..." (+ start beg) nil nil buffer overlays 0))))))
                (when (and (< i n) (not (eq selective t)))
                  (setq out (append out (list (cons 'newline (+ start i))))))
                (setq run i)))))
        (append out (emacs-redisplay--display-tokens (substring text run) (+ start run) buffer overlays))))))

(defun emacs-redisplay--plain-scroll-start (text start buffer overlays width height point)
  "Return a recentered START for short, unadorned source lines, or nil.
Scan line boundaries before allocating glyphs.  The general token path still
owns wrapping, overlays, properties and folding; this shortcut applies only
when every source line is guaranteed to fit even with double-width glyphs."
  (when (and (null overlays)
             (null (emacs-redisplay--ml-local 'selective-display buffer nil))
             (not emacs-redisplay-word-wrap)
             ;; Probe the first property boundary instead of collecting every
             ;; span of the viewport only to test the result for nil.
             (if (emacs-redisplay--standard-buffer-p buffer)
                 (emacs-redisplay--text-property-free-p buffer start (+ start (length text)))
               (null (emacs-buffer-text-property-view start (+ start (length text)) nil buffer))))
    (let* ((offset 0) (size (length text)) (starts (list start))
           (row-width (- width (if emacs-redisplay--xcb-window-p 0 1)))
           (valid (>= row-width 0)))
      (while (and valid (< offset size))
        (let* ((newline (string-search "\n" text offset))
               (limit (or newline size))
               (next (if newline (1+ newline) size)))
          (setq valid (<= (* 2 (- limit offset)) row-width))
          (when (and newline (<= (+ start next) point))
            (push (+ start next) starts))
          (setq offset next)))
      (when (and valid (not (string-match-p "[\t\r]" text))
                 (> (length starts) height))
        (nth (/ height 2) starts)))))

(defun emacs-redisplay--gui-rows-p (window)
  "Whether scrolling can use the screen rows of WINDOW's GUI layout."
  (and (not noninteractive)
       (fboundp 'emacs-window-builtins--gui-motion-scan)
       (emacs-redisplay--window-xcb-p window)
       (emacs-redisplay--standard-buffer-p (emacs-window-window-buffer window))))

(defun emacs-redisplay--painted-fingerprint (window buffer width)
  "Return the fingerprint of WINDOW's last paint, or nil if it does not fit.
It fits when that paint showed BUFFER at WIDTH with the current truncation."
  (let* ((handle (or (and (fboundp 'emacs-redisplay-current-handle)
                          (emacs-redisplay-current-handle))
                     (and (boundp 'nelisp-gui-frontend--redisplay)
                          nelisp-gui-frontend--redisplay)))
         (matrix (and (emacs-redisplay-handlep handle)
                      (emacs-redisplay--get-matrix handle window)))
         (old (and matrix (emacs-redisplay-glyph-matrix-fingerprint matrix))))
    (and (vectorp old) (> (length old) 32)
         (eq (aref old 0) buffer) (eql (aref old 8) width)
         (eq (aref old 10) emacs-redisplay-truncate-lines)
         old)))

(defun emacs-redisplay--plain-row-starts (window start end width)
  "Return the row starts of START..END in WINDOW if each line is one row.
START begins a line.  Return nil unless the range is printable ASCII without
text properties or overlays, shown as it is in a monospace default font, and
each line is clearly shorter than WIDTH columns.  Then no layout is needed."
  (let ((buffer (emacs-window-window-buffer window)))
    (when (and emacs-redisplay--xcb-window-p
               (bound-and-true-p nelisp-gui-pango--default-monospace-p)
               (emacs-redisplay--text-property-free-p buffer start end)
               (null (emacs-redisplay--ml-local 'face-remapping-alist buffer nil))
               (null (with-current-buffer buffer (overlays-in start end)))
               (emacs-redisplay--plain-source-p buffer start end nil))
      (let* ((text (emacs-redisplay--buffer-substring buffer start end))
             (size (length text)) (offset 0) (rows nil))
        (unless (string-match-p "[^ -~\n]" text)
          (while (and offset (< offset size))
            (let ((next (1+ (or (string-search "\n" text offset) size))))
              (if (or emacs-redisplay-truncate-lines
                      (< (- next offset) (- width 2)))
                  (setq rows (cons (+ start offset) rows) offset next)
                (setq rows nil offset nil))))
          (nreverse rows))))))

;; Defined below; without this the binding here would be lexical.
(defvar emacs-redisplay--visible-rtl-strong-p)

(defun emacs-redisplay--screen-row-starts (window start end &optional heights)
  "Return the start positions of WINDOW's screen rows for START..END.
With HEIGHTS, return (START . PIXEL-HEIGHT) for each row instead.
START must begin a visible line.  The rows come from the layout that paints
the window, so wrapping, hidden text and prefixes count as on the screen.
Outside a paint it uses the pixel widths of the last one; then the lines that
paint laid out are found in the cache instead of being laid out again.
The window's cached layout state is left as it was."
  (let* ((buffer (emacs-window-window-buffer window))
         (emacs-redisplay--xcb-window-p (emacs-redisplay--window-xcb-p window))
         (emacs-redisplay-truncate-lines
          (or (buffer-local-value 'truncate-lines buffer)
              (emacs-redisplay--truncate-partial-width-p
               window (emacs-window-total-cols window))))
         (emacs-redisplay-word-wrap (buffer-local-value 'word-wrap buffer))
         (emacs-redisplay-default-tab-width (buffer-local-value 'tab-width buffer))
         (reserved (emacs-window-window-parameter
                    window 'emacs-redisplay-native-body-columns-reserved))
         (width (max 1 (- (emacs-window-window-width window)
                          (if (emacs-redisplay--right-divider-p window) 1 0)
                          (if (and (integerp reserved) (> reserved 0)) reserved 0)
                          (emacs-redisplay--line-number-columns buffer))))
         (source (emacs-window-window-parameter window 'emacs-redisplay-source-cache))
         (spans (emacs-window-window-parameter window 'emacs-redisplay-fold-line-spans))
         ;; A build keeps the lines it laid out and drops all others, so a
         ;; range of a few rows would cost the next redisplay every line.
         (tokens (emacs-window-window-parameter window 'emacs-redisplay-token-cache))
         (painted (and emacs-redisplay--xcb-window-p
                       (null emacs-redisplay--pixel-cell-width)
                       (emacs-redisplay--painted-fingerprint
                        window buffer (emacs-window-window-width window))))
         (emacs-redisplay--pixel-cell-width
          (if painted
              (and (boundp 'nelisp-gui-pango-cell-width) nelisp-gui-pango-cell-width)
            emacs-redisplay--pixel-cell-width))
         (emacs-redisplay--pixel-row-capacity
          (if painted (aref painted 28) emacs-redisplay--pixel-row-capacity))
         (emacs-redisplay--pixel-truncation-glyph
          (if painted (aref painted 29) emacs-redisplay--pixel-truncation-glyph))
         (emacs-redisplay--pixel-truncation-width
          (if painted (aref painted 30) emacs-redisplay--pixel-truncation-width))
         (emacs-redisplay--pixel-left-fringe-hidden
          (if painted (aref painted 31) emacs-redisplay--pixel-left-fringe-hidden))
         (emacs-redisplay--pixel-right-fringe-hidden
          (if painted (aref painted 32) emacs-redisplay--pixel-right-fringe-hidden))
         ;; Overlays that only colour text do not change the rows.
         (emacs-redisplay--xcb-paint-overlay-layer
          (or emacs-redisplay--xcb-paint-overlay-layer
              emacs-redisplay--xcb-window-p)))
    (or
     (and (not heights)
          (emacs-redisplay--plain-row-starts window start end width))
     (unwind-protect
         (let* ((rows nil)
                (overlays (emacs-redisplay--overlays-in start end buffer))
                (default-height (emacs-frame-frame-char-height))
                (emacs-redisplay--pixel-variable-row-height-p
                 (if heights
                     (emacs-redisplay--buffer-variable-row-height-p
                      buffer start end overlays)
                   emacs-redisplay--pixel-variable-row-height-p))
                (text (emacs-redisplay--buffer-substring buffer start end))
                ;; As in a paint: without right-to-left text in the range, do
                ;; not look for the start of the paragraph at each line.
                (emacs-redisplay--visible-rtl-strong-p (cons :lazy text)))
           (dolist (entry (emacs-redisplay--source-entries-build
                           window text
                           start end width buffer overlays))
             ;; A range that ends in a newline has an empty row at END.
             (when (and (nth 1 entry) (< (nth 1 entry) end))
               (push (if heights
                         (cons (nth 1 entry)
                               (emacs-redisplay--entry-pixel-height
                                entry default-height))
                       (nth 1 entry))
                     rows)))
           (nreverse rows))
       (emacs-window-set-window-parameter window 'emacs-redisplay-source-cache source)
       (emacs-window-set-window-parameter window 'emacs-redisplay-fold-line-spans spans)
       (emacs-window-set-window-parameter window 'emacs-redisplay-token-cache tokens)))))

(defun emacs-redisplay--right-divider-p (window)
  "Whether WINDOW needs a divider column against a leaf to its right.
A graphic window keeps its fringes and scroll bar between the two texts."
  (let ((right (nth 2 (emacs-window-window-edges window))) (found nil))
    (when (= (emacs-window-decoration-cols window) 0)
      (dolist (w (emacs-window-window-list))
        (when (> (nth 2 (emacs-window-window-edges w)) right) (setq found t))))
    found))

(defvar emacs-redisplay--property-spans-inherited nil
  "Set when `emacs-redisplay--source-property-spans' reads a `category'.")

(defvar-local emacs-redisplay--line-property-spans-cache nil
  "Vector [TICK ALIASES TABLE] of rendering properties by line start, or nil.
TABLE maps a start to (END . SPANS) while the buffer's tick stays TICK.")

(defun emacs-redisplay--line-property-spans (buffer start end)
  "Like `emacs-redisplay--source-property-spans' for one line START..END.
A paint reads each line more than once and a scroll shows mostly known
lines, so keep the answers until the buffer's text or properties change."
  (if (or (not (emacs-redisplay--standard-buffer-p buffer)) default-text-properties)
      (emacs-redisplay--source-property-spans buffer start end)
    (with-current-buffer buffer
      (let* ((tick (buffer-modified-tick))
             (cache emacs-redisplay--line-property-spans-cache)
             (table (and cache (eql (aref cache 0) tick)
                         (eq (aref cache 1) char-property-alias-alist)
                         (aref cache 2)))
             (known (and table (gethash start table))))
        (if (and known (= (car known) end))
            (cdr known)
          (let* ((emacs-redisplay--property-spans-inherited nil)
                 (spans (emacs-redisplay--source-property-spans buffer start end)))
            ;; A category's properties change without a buffer tick.
            (unless emacs-redisplay--property-spans-inherited
              (cond ((null table)
                     (setq table (make-hash-table :test 'eql)
                           emacs-redisplay--line-property-spans-cache
                           (vector tick char-property-alias-alist table)))
                    ((> (hash-table-count table) 512) (clrhash table)))
              (puthash start (cons end spans) table))
            spans))))))

(defun emacs-redisplay--source-property-spans (buffer start end)
  "Rendering properties with positions relative to START, including category inheritance."
  (if (emacs-redisplay--standard-buffer-p buffer)
      (with-current-buffer buffer
        (let ((pos start) (out nil)
              ;; Font Lock makes `font-lock-face' stand for `face'.
              (aliases (apply #'append (mapcar #'cdr char-property-alias-alist))))
          (while (< pos end)
            (let* ((next (next-property-change pos nil end)) (props nil)
                   ;; One plist read per span.  A property missing from the
                   ;; plist may still come from `category', an alias or the
                   ;; defaults, so only then ask `get-text-property'.
                   (here (emacs-redisplay--properties-at pos buffer))
                   (inherit default-text-properties)
                   (rest here) (count 0))
              ;; Most spans have one rendering property or none; one walk
              ;; over the plist then gives the result.
              (while rest
                (let ((name (car rest)))
                  (cond ((memq name '(face mouse-face display invisible
                                      line-prefix wrap-prefix))
                         (when (cadr rest)
                           (setq count (1+ count) props (list name (cadr rest)))))
                        ((eq name 'category)
                         (setq inherit t emacs-redisplay--property-spans-inherited t))
                        ((memq name aliases) (setq inherit t))))
                (setq rest (cddr rest)))
              (when (or inherit (> count 1))
                (setq props nil)
                (dolist (property '(face mouse-face display invisible line-prefix wrap-prefix))
                  (let ((value (if (plist-member here property)
                                   (plist-get here property)
                                 (and inherit
                                      (get-text-property pos property buffer)))))
                    (when value (setq props (plist-put props property value))))))
              (when props (push (list (- pos start) (- next start) props) out))
              (setq pos next)))
          (nreverse out)))
    (when (and buffer (not (stringp buffer)))
      (mapcar (lambda (span)
                (list (- (nth 0 span) start) (- (nth 1 span) start) (nth 2 span)))
              (emacs-buffer-text-property-view start end
                                               '(face mouse-face display invisible line-prefix wrap-prefix)
                                               buffer)))))

(defun emacs-redisplay--token-cache-overlays (overlays start end include-end)
  "Return overlays relevant to [START, END), including string events."
  (cl-loop for overlay in overlays
           for bounds = (emacs-redisplay--ovly-bounds overlay)
           for before = (emacs-redisplay--ovly-prop overlay 'before-string)
           for after = (emacs-redisplay--ovly-prop overlay 'after-string)
           for intersects = (and bounds (< (car bounds) end)
                              (> (cdr bounds) start))
           for before-event =
           (and bounds (stringp before) (<= start (car bounds))
                (if include-end (<= (car bounds) end) (< (car bounds) end)))
           for after-event =
           (and bounds (stringp after) (<= start (cdr bounds))
                (if include-end (<= (cdr bounds) end) (< (cdr bounds) end)))
           when (or intersects before-event after-event)
           collect overlay))

(defun emacs-redisplay--token-cache-overlay-sweep (overlays)
  "Build start/end-sorted overlay metadata for one token-cache rebuild."
  (let ((ordinal 0) starts ends)
    (dolist (overlay overlays)
      (let ((bounds (emacs-redisplay--ovly-bounds overlay)))
        (when bounds
          (let ((entry (vector overlay bounds
                               (emacs-redisplay--ovly-prop overlay 'before-string)
                               (emacs-redisplay--ovly-prop overlay 'after-string)
                               ordinal)))
            (push entry starts)
            (push entry ends)))
        (setq ordinal (1+ ordinal))))
    (let* ((before-p
            (lambda (left right)
              (let ((a (aref left 1)) (b (aref right 1)))
                (or (< (car a) (car b))
                    (and (= (car a) (car b)) (< (aref left 4) (aref right 4)))))))
           (after-p
            (lambda (left right)
              (let ((a (aref left 1)) (b (aref right 1)))
                (or (< (cdr a) (cdr b))
                    (and (= (cdr a) (cdr b)) (< (aref left 4) (aref right 4)))))))
           (starts (sort starts before-p))
           (ends (sort ends after-p)))
      ;; The final three slots are the forward cursors and active intervals.
      (vector (vconcat starts) (vconcat ends) 0 0 nil))))

(defun emacs-redisplay--token-cache-overlay-sweep-line
    (sweep start end include-end)
  "Return overlays for [START, END) by advancing SWEEP's interval cursors."
  (let* ((starts (aref sweep 0)) (ends (aref sweep 1))
         (start-index (aref sweep 2)) (end-index (aref sweep 3))
         (active (cl-remove-if
                  (lambda (entry) (<= (cdr (aref entry 1)) start))
                  (aref sweep 4)))
         (before-events nil) (after-events nil) (seen (make-hash-table :test #'eq))
         out)
    (while (and (< start-index (length starts))
                (let ((position (car (aref (aref starts start-index) 1))))
                  (if include-end (<= position end) (< position end))))
      (let* ((entry (aref starts start-index))
             (bounds (aref entry 1))
             (position (car bounds)))
        (when (> (cdr bounds) start)
          (push entry active))
        (when (and (stringp (aref entry 2))
                   (<= start position)
                   (if include-end (<= position end) (< position end)))
          (push entry before-events)))
      (setq start-index (1+ start-index)))
    (while (and (< end-index (length ends))
                (let ((position (cdr (aref (aref ends end-index) 1))))
                  (if include-end (<= position end) (< position end))))
      (let* ((entry (aref ends end-index))
             (position (cdr (aref entry 1))))
        (when (and (stringp (aref entry 3)) (<= start position))
          (push entry after-events)))
      (setq end-index (1+ end-index)))
    (aset sweep 2 start-index)
    (aset sweep 3 end-index)
    (aset sweep 4 active)
    (dolist (entry (append active before-events after-events))
      (let ((overlay (aref entry 0)))
        (unless (gethash overlay seen)
          (puthash overlay t seen)
          (push overlay out))))
    (nreverse out)))

(defun emacs-redisplay--token-cache-overlay-key (overlays)
  "Return rendering properties for OVERLAYS in cache-stable order."
  (mapcar (lambda (overlay)
            (list overlay
                  (emacs-redisplay--ovly-bounds overlay)
                  (emacs-redisplay--ovly-prop overlay 'priority)
                  (emacs-redisplay--ovly-prop overlay 'face)
                  (emacs-redisplay--ovly-prop overlay 'mouse-face)
                  (emacs-redisplay--ovly-prop overlay 'display)
                  (emacs-redisplay--ovly-prop overlay 'invisible)
                  (emacs-redisplay--ovly-prop overlay 'before-string)
                  (emacs-redisplay--ovly-prop overlay 'after-string)))
          overlays))

(defun emacs-redisplay--token-cache-style-key (window width buffer)
  "Return non-text inputs that can change rendered glyph tokens."
  (list width
        (emacs-redisplay--ml-local 'buffer-invisibility-spec buffer t)
        (emacs-redisplay--ml-local 'selective-display buffer nil)
        emacs-redisplay-default-tab-width
        emacs-redisplay-word-wrap
        emacs-redisplay-truncate-lines
        emacs-redisplay--face-generation
        emacs-redisplay--pixel-cell-width
        emacs-redisplay--pixel-row-capacity
        emacs-redisplay--pixel-truncation-glyph
        emacs-redisplay--pixel-truncation-width
        (emacs-redisplay--pixel-default-face-signature)
        (emacs-redisplay--display-table-style buffer)
        (and emacs-redisplay--xcb-window-p
             (emacs-redisplay--ml-local 'ctl-arrow buffer t))
        (and (emacs-redisplay--ml-local 'mark-active buffer nil)
             (emacs-redisplay--ml-local 'transient-mark-mode buffer nil)
             (with-current-buffer buffer
               (list (ignore-errors (mark t)) (point)
                     (eq window (emacs-window-selected-window)))))))

(defun emacs-redisplay--token-cache-position-delta (entry)
  "Return the deferred source-position shift recorded on cache ENTRY."
  (let* ((key (car-safe entry))
         (marker (and (listp key) (nth 5 key))))
    (if (and (consp marker) (eq (car marker) :position-delta)
             (integerp (cdr marker)))
        (cdr marker)
      0)))

(defun emacs-redisplay--token-cache-hit (key candidate)
  "Return CANDIDATE when its source/style key matches KEY."
  (let* ((cached-key (car-safe candidate))
         (delta (emacs-redisplay--token-cache-position-delta candidate)))
    (and candidate
         (equal-including-properties
          key (if (zerop delta) cached-key (butlast cached-key)))
         candidate)))

(defun emacs-redisplay--token-cache-entry-tokens (entry)
  "Return ENTRY's cached tokens with any deferred position shift applied."
  (let ((delta (emacs-redisplay--token-cache-position-delta entry)))
    (if (zerop delta) (cdr entry)
      (mapcar (lambda (token)
                (emacs-redisplay--shift-cached-token token delta))
              (cdr entry)))))

(defun emacs-redisplay--cached-display-tokens
    (window text start end width buffer overlays)
  "Tokenize a decorated standard buffer by physical line with window reuse."
  (if (or (not (emacs-redisplay--standard-buffer-p buffer))
          (emacs-redisplay--ml-local 'selective-display buffer nil))
      (emacs-redisplay--selective-tokens text start buffer overlays)
    (let* ((old (emacs-window-window-parameter window 'emacs-redisplay-token-cache))
           (old-by-origin (make-hash-table :test #'eql))
           (style-key (emacs-redisplay--token-cache-style-key window width buffer))
           (overlay-sweep (emacs-redisplay--token-cache-overlay-sweep overlays))
           (next-cache nil)
           (token-chunks nil)
           (all-tokens nil)
           (emacs-redisplay--hidden-before-text nil)
           (offset 0)
           (length (length text)))
      (dolist (entry old)
        (let ((key (car entry)))
          (when (and (consp key) (integerp (car key)))
            (puthash (car key) entry old-by-origin))))
      (while (< offset length)
        (let* ((newline (string-match "\n" text offset))
               (limit (if newline (1+ newline) length))
               (source (substring text offset limit))
               (origin (+ start offset))
               (source-end (+ origin (length source)))
               (last-line (= limit length))
               (line-overlays (emacs-redisplay--token-cache-overlay-sweep-line
                               overlay-sweep origin source-end last-line))
               (key (list origin (substring-no-properties source)
                          (emacs-redisplay--source-property-spans
                           buffer origin source-end)
                          (emacs-redisplay--token-cache-overlay-key line-overlays)
                          (if emacs-redisplay--hidden-before-text
                              (cons emacs-redisplay--hidden-before-text style-key)
                            style-key)))
               (candidate (gethash origin old-by-origin))
               (hit (emacs-redisplay--token-cache-hit key candidate))
               (tokens (or (and hit
                                (emacs-redisplay--token-cache-entry-tokens hit))
                           (emacs-redisplay--display-tokens
                            source origin buffer line-overlays (not last-line))))
               (entry (cons key tokens)))
          (push entry next-cache)
          ;; Collect cached token lists first. `append' copies each chunk's
          ;; spine once; repeated `nconc' rescanned the growing prefix on every
          ;; line and dominated one-line redisplays quadratically.
          (push tokens token-chunks)
          ;; Most lines end in plain text; only others need a closer look.
          (setq emacs-redisplay--hidden-before-text
                (and (not last-line)
                     (or line-overlays
                         (plist-get (nth 2 (car (last (nth 2 key)))) 'invisible))
                     (emacs-redisplay--invisible-at-p
                      (1- source-end) buffer line-overlays))
                offset limit)))
      (setq all-tokens (apply #'append (nreverse token-chunks)))
      (when (zerop length)
        (let* ((line-overlays (emacs-redisplay--token-cache-overlay-sweep-line
                               overlay-sweep start end t))
               (key (list start ""
                          (emacs-redisplay--source-property-spans buffer start end)
                          (emacs-redisplay--token-cache-overlay-key line-overlays)
                          style-key))
               (candidate (gethash start old-by-origin))
               (hit (emacs-redisplay--token-cache-hit key candidate))
               (tokens (or (and hit
                                (emacs-redisplay--token-cache-entry-tokens hit))
                           (emacs-redisplay--display-tokens
                            "" start buffer line-overlays))))
          (push (cons key tokens) next-cache)
          (setq all-tokens tokens)))
      (emacs-window-set-window-parameter
       window 'emacs-redisplay-token-cache (nreverse next-cache))
      all-tokens)))

(defun emacs-redisplay--fontification-properties-confined-p
    (buffer start end token-cache)
  "Whether cached rendering properties changed only inside START..END.
TOKEN-CACHE is the previous window cache, keyed by source line and property
spans.  A property tick can be carried into an incremental edit only when
every cached line outside the rebuilt range still has the same spans."
  (and token-cache
       (catch 'changed-outside
         (dolist (entry token-cache)
           (let* ((key (car-safe entry))
                  (line-start (and (consp key) (car key)))
                  (text (and (consp key) (nth 1 key)))
                  (line-end (and (integerp line-start) (stringp text)
                                 (+ line-start (length text)))))
             (unless line-end
               (throw 'changed-outside nil))
             (when (or (<= line-end start) (>= line-start end))
               (unless (equal (nth 2 key)
                              (emacs-redisplay--source-property-spans
                               buffer line-start line-end))
                 (throw 'changed-outside nil)))))
         t)))

(defun emacs-redisplay--edit-properties-confined-p
    (buffer matrix region start end token-cache)
  "Whether rendering properties outside START..END are unchanged since REGION.
REGION is the edit record, START..END the current range the incremental
rebuild re-reads.  A property change made with modification hooks
inhibited, such as an `org-indent-mode' prefix refresh after an
insertion, advances the buffer tick past REGION without recording where.
TOKEN-CACHE holds the spans of each source line at the last build, in
positions before the edit.  Every row of MATRIX outside START..END must
lie on a cached line whose text and spans, read at its shifted position,
are unchanged."
  (let ((old-start (aref region 0))
        (old-end (aref region 1))
        (delta (aref region 4))
        (verified nil))
    (and token-cache (integerp old-start) (integerp old-end) (integerp delta)
         (catch 'changed
           (dolist (entry token-cache)
             (let* ((key (car-safe entry))
                    (line-start (and (consp key) (car key)))
                    (text (and (consp key) (nth 1 key)))
                    (line-end (and (consp key)
                                   (emacs-redisplay--confinement-entry-end key)))
                    (shift (and line-end
                                (cond ((<= line-end old-start) 0)
                                      ((>= line-start old-end) delta)))))
               (unless line-end (throw 'changed nil))
               (when shift
                 (let ((from (+ line-start shift)) (to (+ line-end shift)))
                   (when (or (<= to start) (>= from end))
                     ;; A cache left behind by an earlier edit names stale
                     ;; positions; its text then differs at the shifted place.
                     ;; A folded run draws nothing; the overlay snapshot
                     ;; proves that its overlays only moved with the edit.
                     (unless (or (eq text :hidden)
                                 (and (with-current-buffer buffer
                                        (and (<= (point-min) from)
                                             (<= to (point-max))
                                             (string= text
                                                      (buffer-substring-no-properties
                                                       from to))))
                                      (equal (nth 2 key)
                                             (emacs-redisplay--source-property-spans
                                              buffer from to))))
                       (throw 'changed nil))
                     (push (cons from to) verified))))))
           ;; Cache entries are in buffer order, so VERIFIED is descending.
           ;; Rows ascend too; walk both once instead of rescanning VERIFIED
           ;; for every row.  A row that moves backwards restarts the walk.
           ;; The row starting at END lies outside the rebuilt range, and a
           ;; line ending where a row starts does not cover it: the entry of
           ;; a line edited earlier is dropped, so that row must fail here.
           ;; Only the empty row at the buffer end has no source line.
           (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
                  (count (length rows))
                  (lines (nreverse verified))
                  (tail lines)
                  (previous nil)
                  (buffer-end (with-current-buffer buffer (point-max)))
                  (index 0))
             (while (< index count)
               (let* ((row (aref rows index))
                      (row-start (and row (emacs-redisplay-glyph-row-start-pos row)))
                      (position (and (integerp row-start)
                                     (if (>= row-start old-end)
                                         (+ row-start delta)
                                       row-start))))
                 (when (and position (or (< position start) (>= position end))
                            (< position buffer-end))
                   (when (and previous (< position previous))
                     (setq tail lines))
                   (setq previous position)
                   (while (and tail (<= (cdr (car tail)) position))
                     (setq tail (cdr tail)))
                   (unless (and tail (>= position (car (car tail))))
                     (throw 'changed nil))))
               (setq index (1+ index))))
           t))))

(defun emacs-redisplay--shift-cached-token (token delta)
  "Return a copy of cached TOKEN with source positions shifted by DELTA."
  (cond
   ((emacs-redisplay-glyph-p token)
    (let ((copy (copy-sequence token))
          (position (emacs-redisplay-glyph-buf-pos token)))
      (when (integerp position)
        (setf (emacs-redisplay-glyph-buf-pos copy) (+ position delta)))
      copy))
   ((and (consp token) (eq (car token) 'newline))
    (if (integerp (cdr token))
        (cons 'newline (+ (cdr token) delta))
      (let ((copy (copy-sequence token)))
        (when (integerp (cadr copy))
          (setcar (cdr copy) (+ (cadr copy) delta)))
        copy)))
   (t token)))

(defun emacs-redisplay--shift-token-cache-entry (entry delta)
  "Return cached line ENTRY with its origin and deferred shift updated."
  (let* ((key (copy-sequence (car entry)))
         (position-delta (+ (emacs-redisplay--token-cache-position-delta entry)
                            delta)))
    (setcar key (+ (car key) delta))
    (if (zerop position-delta)
        (setq key (butlast key))
      (if (> (length key) 5)
          (setcar (nthcdr 5 key) (cons :position-delta position-delta))
        (setq key (append key (list (cons :position-delta position-delta))))))
    (cons key (cdr entry))))

(defun emacs-redisplay--token-cache-outside-edit
    (token-cache start end delta)
"Keep cached source lines outside the edited range with safe positions.
Lines before START are unchanged.  Suffix line keys move immediately while
their token position shift is deferred until a later cache hit.  Overlay-backed
entries are dropped because their keys contain absolute overlay bounds."
  (let ((old-end (- end delta)))
    (delq nil
          (mapcar
           (lambda (entry)
             (let* ((key (car-safe entry))
                    (line-start (and (consp key) (car key)))
                    (text (and (consp key) (nth 1 key)))
                    (line-end (and (integerp line-start) (stringp text)
                                   (+ line-start (length text)))))
               (when (and line-end (listp key))
                 (cond
                  ((and (<= line-end start) entry) entry)
                  ((and (>= line-start old-end)
                        (null (nth 3 key)))
                   (if (zerop delta) entry
                     (emacs-redisplay--shift-token-cache-entry entry delta)))))))
           token-cache))))

(defun emacs-redisplay--plain-source-p
    (buffer start end overlays &optional body-only)
  "Whether source newlines are independent layout boundaries in this range.
Face and mouse-face spans are cacheable; replacement and hidden newlines
remain on the general paragraph path.  BODY-ONLY permits a GUI gutter that
will be added after layout, once the body width is known."
  (and (not (and emacs-redisplay--xcb-window-p
                 (emacs-redisplay--display-table-remaps-ascii-p
                  (emacs-redisplay--effective-display-table buffer))))
       (not (cl-some (lambda (overlay)
                       (or (emacs-redisplay--ovly-prop overlay 'before-string)
                           (emacs-redisplay--ovly-prop overlay 'after-string)
                           (emacs-redisplay--ovly-prop overlay 'display)
                           (emacs-redisplay--ovly-prop overlay 'invisible)))
                     overlays))
       (null (emacs-redisplay--ml-local 'selective-display buffer nil))
       (or body-only
           (null (emacs-redisplay--ml-local 'display-line-numbers buffer nil)))
       (not (emacs-redisplay--ml-local 'line-prefix buffer nil))
       (not (emacs-redisplay--ml-local 'wrap-prefix buffer nil))
       (not (emacs-redisplay--layout-properties-in-p buffer start end))))

(defconst emacs-redisplay--layout-text-properties
  '(display invisible line-prefix wrap-prefix)
  "Text properties that keep a source range off the plain newline path.")

(defvar-local emacs-redisplay--layout-properties-answer nil
  "Last direct answer as (TICK START END ANSWER), or nil.")

(defun emacs-redisplay--layout-properties-in-p (buffer start end)
  "Whether [START, END) of BUFFER has a non-nil layout text property.
Without `category', aliases or default properties, one property scan each
answers this exactly; otherwise read the inherited span values."
  (let ((direct
         (and (emacs-redisplay--standard-buffer-p buffer)
              (integerp start) (integerp end)
              (with-current-buffer buffer
                (and (null default-text-properties)
                     (not (cl-some (lambda (property)
                                     (assq property char-property-alias-alist))
                                   emacs-redisplay--layout-text-properties))
                     ;; One paint asks about the same range several times.
                     (let ((last emacs-redisplay--layout-properties-answer)
                           (tick (buffer-modified-tick)))
                       (if (and last (eql (car last) tick) (eql (nth 1 last) start)
                                (eql (nth 2 last) end))
                           (nthcdr 3 last)
                         (and (or (>= start end)
                                  (not (text-property-not-all start end 'category nil)))
                              (let ((answer
                                     (list (and (< start end)
                                                (cl-some (lambda (property)
                                                           (text-property-not-all
                                                            start end property nil))
                                                         emacs-redisplay--layout-text-properties)))))
                                (setq emacs-redisplay--layout-properties-answer
                                      (cons tick (cons start (cons end answer))))
                                answer)))))))))
    (if direct
        (and (car direct) t)
      (cl-some (lambda (span)
                 (let ((props (nth 2 span)))
                   (cl-some (lambda (property) (plist-get props property))
                            emacs-redisplay--layout-text-properties)))
               (emacs-redisplay--source-property-spans buffer start end)))))

(defvar emacs-redisplay--ascii-display-table-cache nil
  "Last [TABLE LISP-EPOCH NATIVE-EPOCH RESULT] of an ASCII remap scan.")

(defun emacs-redisplay--display-table-remaps-ascii-p (table)
  "Whether display TABLE has an entry for a printable ASCII character.
The answer is reused until a char-table mutation advances an epoch."
  (when table
    (let* ((lisp-epoch (and (boundp 'nelisp--chartab-lisp-epoch)
                            (symbol-value 'nelisp--chartab-lisp-epoch)))
           (native-epoch (and (fboundp 'nelisp--char-table-epoch)
                              (nelisp--char-table-epoch)))
           (cache emacs-redisplay--ascii-display-table-cache))
      (if (and cache (or lisp-epoch native-epoch)
               (eq (aref cache 0) table)
               (equal (aref cache 1) lisp-epoch)
               (equal (aref cache 2) native-epoch))
          (aref cache 3)
        (let ((result (and (cl-loop for char from 32 to 126
                                    thereis (emacs-redisplay--display-table-entry
                                             table char))
                           t)))
          (setq emacs-redisplay--ascii-display-table-cache
                (vector table lisp-epoch native-epoch result))
          result)))))

(defun emacs-redisplay--ascii-point-visible-p (text start point width height)
  "Prove a plain ASCII POINT is visible without allocating viewport glyphs."
  (when (not (string-match "[^\n -~]" text))
    (let ((offset 0) (row 0)
          (capacity (max 1 (- width (if emacs-redisplay--xcb-window-p 0 1))))
          (target (- point start)) (found nil))
      (while (and (not found) (< offset (length text)))
        (let* ((nl (string-match "\n" text offset)) (limit (or nl (length text)))
               (length (- limit offset)))
          (if (<= target limit)
              (setq row (+ row (/ (max 0 (- target offset)) capacity)) found t)
            (setq row (+ row (max 1 (ceiling (/ (float length) capacity))))
                  offset (1+ limit)))))
      (and found (< row (max 1 (- height 2)))))))

(defun emacs-redisplay--range-has-char-property-p (buffer property start end)
  "Whether BUFFER has a non-nil effective PROPERTY in [START, END)."
  (and (< start end)
       (with-current-buffer buffer
         ;; A position has it from its text or from an overlay over it.  Ask
         ;; each source once: stepping through every change of a folded
         ;; buffer visits thousands of overlays.
         (or (plist-get default-text-properties property)
             (text-property-not-all start end property nil)
             (let ((overlays (overlays-in start end)) (found nil))
               (while (and overlays (not found))
                 (let ((overlay (car overlays)))
                   (setq found (and (< (overlay-start overlay) (overlay-end overlay))
                                    (overlay-get overlay property))
                         overlays (cdr overlays))))
               found)))))

(defun emacs-redisplay--display-crosses-range-start-p (buffer start)
  "Whether a display replacement in BUFFER began before viewport START."
  (and (emacs-redisplay--standard-buffer-p buffer)
       (with-current-buffer buffer
         (and (> start (point-min))
              (let ((value (get-char-property start 'display buffer)))
                (and value
                     (equal value
                            (get-char-property (1- start) 'display buffer))))))))

(defun emacs-redisplay--viewport-range-row-expansion-p (buffer start end)
  "Whether a bounded BUFFER slice may expand beyond its source lines."
  (or (emacs-redisplay--ml-local 'line-prefix buffer nil)
      (emacs-redisplay--ml-local 'wrap-prefix buffer nil)
      (emacs-redisplay--effective-display-table buffer)
      (emacs-redisplay--range-has-char-property-p buffer 'line-prefix start end)
      (emacs-redisplay--range-has-char-property-p buffer 'wrap-prefix start end)
      (emacs-redisplay--trace-display-property-p buffer start end)
      (cl-some
       (lambda (overlay)
         (or (emacs-redisplay--ovly-prop overlay 'display)
             (emacs-redisplay--ovly-prop overlay 'before-string)
             (emacs-redisplay--ovly-prop overlay 'after-string)))
       (emacs-redisplay--overlays-in start end buffer))))

(defun emacs-redisplay--viewport-range-around-point
    (buffer window-start point width height
            &optional preserve-start existing-window-state-p)
"Return a bounded (START . END) viewport slice, or nil.
Keep one screenful of visible physical lines around POINT, or from the
existing start when preserving an unchanged point.  Display replacements
that cross the leading edge and `selective-display' retain the full fallback
path; replacements contained by the slice stay on the bounded token path.
When PRESERVE-START is non-nil, keep the existing viewport even if POINT is
outside it; this is used when POINT itself has not moved since the last paint.
EXISTING-WINDOW-STATE-P enables the truncated visible-window case after the
first paint, when there is prior row state to rebuild from."
  (when (and (emacs-redisplay--standard-buffer-p buffer)
             (integerp window-start) (integerp point)
             (integerp width) (integerp height))
    (with-current-buffer buffer
      (let* ((minimum (point-min))
             (maximum (point-max))
             (point (max minimum (min point maximum)))
             (line-budget (max 1 height))
             (current-end
              (and (not preserve-start)
                   (<= window-start point)
                   (emacs-redisplay--move-by-visible-lines
                    buffer window-start line-budget)))
             (point-in-window
              (or preserve-start
                  (and current-end (>= current-end point))))
             (offscreen-point
              (> point (+ window-start (* (max 1 width)
                                           (1+ (max 1 height))))))
             (truncated-visible-window
              (and existing-window-state-p point-in-window
                   emacs-redisplay-truncate-lines
                   (not emacs-redisplay-word-wrap)))
             (eligible (or offscreen-point truncated-visible-window))
             (start (if point-in-window
                        window-start
                      (emacs-redisplay--move-by-visible-lines
                       buffer point (- line-budget))))
             ;; CURRENT-END already measures the visible source boundary when
             ;; point is in the current viewport.  Reuse it on the bounded
             ;; existing-window path instead of walking the same lines again.
             (end (or (and point-in-window current-end)
                      (emacs-redisplay--move-by-visible-lines
                       buffer (if point-in-window window-start point)
                       line-budget))))
        ;; GNU's backward iterator starts at the next source line when its
        ;; recenter range begins in a wrapped line's tail at EOB.  Compute the
        ;; boundary directly: visible-line motion can advance past the next
        ;; source line when this start is already inside a wrapped segment.
        (when (and offscreen-point (not preserve-start)
                   (= point maximum)
                   (integerp start) (< start maximum)
                   (not (emacs-redisplay--position-at-line-start-p buffer start)))
          (let ((next (with-current-buffer buffer
                        (save-excursion
                          (goto-char start)
                          (line-beginning-position 2)))))
            (when (and (integerp next) (> next start) (< next maximum)
                       (= (char-before next) ?\n)
                       (not (emacs-redisplay--point-hidden-p buffer next)))
              (setq start next))))
        (when (and eligible (< start end)
                   (or (> start minimum) (< end maximum))
                   (not (emacs-redisplay--ml-local 'selective-display buffer nil))
                   (not (emacs-redisplay--display-crosses-range-start-p
                         buffer start))
                   (or (not truncated-visible-window)
                       (not (emacs-redisplay--viewport-range-row-expansion-p
                             buffer start end)))
                   (fboundp 'next-single-char-property-change)
                   (fboundp 'previous-single-char-property-change))
          (cons start end))))))

(defun emacs-redisplay--viewport-text (handle buffer start width height point &optional defer-full)
  "Read a bounded plain viewport; retain the full semantic path for adornments.
Unadorned wrapping needs at most WIDTH * (HEIGHT + 1) source characters.
If truncation, folding, properties, overlays or an offscreen point need more
source context, fall back to the general shared layout driver.
When DEFER-FULL is non-nil, return nil for a slice that needs that driver."
  (let* ((maximum (cond ((stringp buffer) (1+ (length buffer)))
                        ((emacs-redisplay--standard-buffer-p buffer)
                         (with-current-buffer buffer (point-max)))
                        (buffer (let ((nelisp-ec--current-buffer buffer)) (nelisp-ec-point-max)))
                        (t 1)))
         (end (min maximum (+ start (* width (+ height 1)))))
         (bounded (and (< end maximum) (<= point end)
                       (not emacs-redisplay-truncate-lines)
                       (not emacs-redisplay-word-wrap)
                       (emacs-redisplay--plain-source-p
                        buffer start end (emacs-redisplay--overlays-in start end buffer)))))
    (if bounded
        ;; Combining-only paragraphs can use many source characters without
        ;; filling rows.  Require enough complete visual rows before clipping.
        (let* ((line-end
                ;; Every source line is at least one row, so HEIGHT + 1 lines
                ;; hold the visible rows.  Short lines otherwise pull in
                ;; several screenfuls whose per-line cache keys are discarded.
                ;; The visibility proof needs point within HEIGHT - 2 rows,
                ;; which this prefix always contains.  Half a window more
                ;; keeps the lines a recenter brings in already cached.
                (if (emacs-redisplay--standard-buffer-p buffer)
                    (with-current-buffer buffer
                      (save-excursion
                        (goto-char start)
                        (forward-line (+ height (/ height 2) 2))
                        (min end (point))))
                  end))
               (prefix (emacs-redisplay--buffer-substring buffer start line-end))
               (text nil))
          (cond
           ((emacs-redisplay--ascii-point-visible-p prefix start point width height) prefix)
           ;; The GUI will validate the rows with the final body width and
           ;; current fontification. Avoid laying out the prefix twice.
           (defer-full nil)
           (t
            (setq text (if (< line-end end)
                           (emacs-redisplay--buffer-substring buffer start end)
                         prefix))
            (let* ((entries (emacs-redisplay--token-rows
                             (emacs-redisplay--display-tokens text start buffer nil) start end width buffer))
                   (point-row 0) (index 0))
              (dolist (entry entries)
                (when (<= (nth 1 entry) point) (setq point-row index))
                (setq index (1+ index)))
              (if (and (> (length entries) height) (< point-row (max 1 (- height 2)))) text
                (emacs-redisplay--buffer-substring buffer start maximum))))))
      (if (<= (- maximum start) (* width (+ height 1)))
          (emacs-redisplay--buffer-substring buffer start maximum)
        (unless defer-full
          (let* ((text (emacs-redisplay--cached-buffer-string handle buffer))
		 (minimum (if (emacs-redisplay--standard-buffer-p buffer)
                              (with-current-buffer buffer (point-min))
                            (if buffer (or (nelisp-ec-buffer-narrow-start buffer) 1) 1))))
            (substring text (min (max 0 (- start minimum)) (length text)))))))))

(defun emacs-redisplay--plain-ascii-tokens (text start)
  "Tokens for an already proven property-free ASCII source range."
  (let ((i 0) out)
    (while (< i (length text))
      (let ((ch (aref text i)) (pos (+ start i)))
        (push (if (= ch ?\n) (list 'newline (1+ pos) nil)
                (let ((pixel-font (emacs-redisplay--measure-pixel-font ch 'default)))
                  (emacs-redisplay--mint-glyph
                   :char ch :buf-pos pos :width 1
                   :pixel-advance (car-safe pixel-font)
                   :pixel-family (cdr-safe pixel-font)))) out))
      (setq i (1+ i)))
    (nreverse out)))

(defun emacs-redisplay--pixel-glyph-sequence-width (glyphs cell-width)
  "Return the total pixel width of GLYPHS, using CELL-WIDTH as fallback."
  (let ((items (if (vectorp glyphs) (append glyphs nil) glyphs))
        (total 0))
    (dolist (glyph items total)
      (setq total
            (+ total
               (or (and glyph (emacs-redisplay-glyph-pixel-advance glyph))
                   (* (if glyph (max 1 (emacs-redisplay-glyph-width glyph)) 1)
                      cell-width)))))))

(defun emacs-redisplay--source-value (key origin end old buffer)
  "Build a changed source line, reusing its printable ASCII prefix when safe."
  (let* ((text (car key))
         (ascii (and (not emacs-redisplay--pixel-variable-row-height-p)
                     (null (nth 6 key)) (null (nth 7 key))
                     (not (string-match "[^\n -~]" text))))
         ;; Preserve whole-line reuse for variable-height and non-ASCII
         ;; buffers.  Only the printable ASCII prefix extension below relies
         ;; on fixed-cell metrics.
         (previous (cl-find-if (lambda (cell) (= origin (cadr cell))) old))
         (prior-text (and previous (caar previous)))
         (prior-rows (and previous (cddr previous)))
         (reusable (and previous
                        (equal-including-properties text prior-text)
                        (equal (cdr key) (cdar previous))))
         (capacity (if (nth 2 key) (nth 1 key)
                     (max 1 (- (nth 1 key) (if (nth 8 key) 0 1)))))
         (eligible (and ascii previous (equal (cdr key) (cdar previous))
                        (= (length prior-rows) 1) (< (length prior-text) (length text))
                        (<= (length text) capacity) (string-prefix-p prior-text text)
                        (not (string-match "\n" text))))
         (tail-tokens (and eligible
                           (emacs-redisplay--plain-ascii-tokens
                            (substring text (length prior-text))
                            (+ origin (length prior-text)))))
         (pixel-cell-width (and eligible emacs-redisplay--pixel-cell-width))
         (base-pixel-capacity
          (and pixel-cell-width
               (if (and (nth 8 key)
                        (numberp emacs-redisplay--pixel-row-capacity)
                        (> emacs-redisplay--pixel-row-capacity 0))
                   emacs-redisplay--pixel-row-capacity
                 (* pixel-cell-width
                    (emacs-redisplay--wrap-capacity (nth 1 key))))))
         (pixel-capacity
          (and base-pixel-capacity
               (max 1 (- base-pixel-capacity
                         (or (emacs-redisplay--pixel-row-truncation-reserve
                              (or emacs-redisplay--pixel-paragraph-direction
                                  (emacs-redisplay--base-direction text)))
                             0)))))
         (pixel-width (and pixel-capacity
                           (+ (emacs-redisplay--pixel-glyph-sequence-width
                               (caar prior-rows) pixel-cell-width)
                              (emacs-redisplay--pixel-glyph-sequence-width
                               tail-tokens pixel-cell-width))))
         (append-p (and eligible
                        (or (null pixel-capacity) (<= pixel-width pixel-capacity)))))
    (cond
     (reusable (cons origin prior-rows))
     (append-p
      (cons origin
            (list (list (vconcat (caar prior-rows)
                                 (apply #'vector tail-tokens))
                        origin end nil))))
     (t
      (cons origin
            (emacs-redisplay--trace-source-build-time 5
              (emacs-redisplay--token-rows
               (emacs-redisplay--trace-source-build-time 4
                 (if ascii (emacs-redisplay--plain-ascii-tokens text origin)
                   (emacs-redisplay--display-tokens text origin buffer nil)))
               origin end (nth 1 key) buffer)))))))

(defun emacs-redisplay--plain-hscroll-offset (window source buffer origin metrics)
  "Return WINDOW's horizontal offset for a proven fixed-cell ASCII SOURCE.
Keep the shared character-count behavior off for bidi, decorated, tabbed,
composed, or variable-advance text until those cases have display iterators."
  (let* ((offset (and emacs-redisplay--xcb-window-p
                      emacs-redisplay-truncate-lines
                      (fboundp 'window-hscroll)
                      (emacs-redisplay--window-hscroll window)))
         (line (if (and (> (length source) 0)
                        (= (aref source (1- (length source))) ?\n))
                   (substring source 0 -1)
                 source))
         (direction (emacs-redisplay--explicit-buffer-paragraph-direction buffer)))
    (when (and (integerp offset) (> offset 0)
               (or (null direction) (eq direction 'left-to-right))
               (not (string-match-p "[^ -~]" line))
               (not (emacs-redisplay--source-property-spans
                     buffer origin (+ origin (length source))))
               emacs-redisplay--pixel-cell-width
               metrics
               ;; A line commonly repeats a small alphabet.  Verify each
               ;; distinct glyph once and reuse its measured advance below.
               (cl-loop for char across line
                        for cached = (gethash char metrics :missing)
                        for advance = (if (eq cached :missing)
                                          (let ((value
                                                 (emacs-redisplay--measure-pixel-font
                                                  char 'default)))
                                            (puthash char value metrics)
                                            value)
                                        cached)
                        always (and (numberp (car-safe advance))
                                    (= (car advance) emacs-redisplay--pixel-cell-width))))
      offset)))

(defun emacs-redisplay-mini-required-lines (text width frame-lines
                                                &optional pixel-width)
  "Return the wrapped display-line count for TEXT, clamped for a mini-window.
WIDTH is the window width in columns; FRAME-LINES is its full frame height.
Wide characters and explicit newlines contribute their display widths."
  (let ((width (max 1 width)) (rows 1) (column 0) (pixel-column 0)
        (rd-tab 8)
        (pixel-capacity (and (numberp pixel-width) (> pixel-width 0)
                             emacs-redisplay--pixel-cell-width
                             pixel-width)))
    (dolist (char (string-to-list (or text "")))
      (if (= char ?\n)
          (setq rows (1+ rows) column 0 pixel-column 0)
        (let* ((char-width (if (fboundp 'char-width)
                               (max 0 (or (char-width char) 1)) 1))
               (advance (if (= char ?\t)
                            (- rd-tab (% column rd-tab))
                          char-width))
               (measured (and pixel-capacity (/= char ?\t)
                              (car-safe (emacs-redisplay--measure-pixel-font
                                         char 'default))))
               (pixel-advance
                (if (not pixel-capacity) 0
                  (if (= char ?\t)
                      (* advance emacs-redisplay--pixel-cell-width)
                    (if (= char-width 0) 0
                      (or measured
                          (* char-width emacs-redisplay--pixel-cell-width))))))
               (overflow (or (> (+ column advance) width)
                             (and pixel-capacity
                                  (> (+ pixel-column pixel-advance)
                                     pixel-capacity)))))
          (when overflow
            (setq rows (1+ rows) column 0 pixel-column 0)
            (when (= char ?\t)
              (setq advance rd-tab
                    pixel-advance (if pixel-capacity
                                      (* rd-tab emacs-redisplay--pixel-cell-width)
                                    0))))
          (setq column (+ column advance)
                pixel-column (+ pixel-column pixel-advance)))))
    (let* ((maximum (if (and (boundp 'max-mini-window-height)
                             (integerp max-mini-window-height))
                        max-mini-window-height
                      (if (and (boundp 'max-mini-window-height)
                               (floatp max-mini-window-height))
                          (floor (* max-mini-window-height frame-lines))
                        (floor frame-lines 4))))
           (maximum (max 1 (min (max 1 (1- frame-lines)) maximum))))
      (max 1 (min rows maximum)))))

(defun emacs-redisplay--resize-mini-window-before-display
    (&optional text-width pixel-width)
  "Resize the shared mini-window before laying out any ordinary windows."
  (let ((mini (and (boundp 'emacs-minibuffer--window)
                   emacs-minibuffer--window)))
    (when (and (emacs-window-p mini)
               (emacs-redisplay--mini-window-layout-supported-p mini)
               (fboundp 'emacs-window-resize-mini-window))
      (let* ((active (and (boundp 'emacs-minibuffer--depth)
                          (> emacs-minibuffer--depth 0)))
             (message (and (not active)
                           (boundp 'emacs-special-buffers-echo-message)
                           (stringp emacs-special-buffers-echo-message)
                           (> (length emacs-special-buffers-echo-message) 0)
                           emacs-special-buffers-echo-message))
             (text (cond (active
                          (emacs-redisplay--buffer-string
                           (emacs-window-window-buffer mini)))
                         (message message)
                         (t ""))))
        (if (or active message)
            (if (and (boundp 'resize-mini-windows) resize-mini-windows)
                (let* ((root emacs-window--root)
                     (frame-lines (+ (emacs-window-total-lines root)
                                     (emacs-window-total-lines mini)))
                     (lines (emacs-redisplay-mini-required-lines
                             text (or text-width
                                      (emacs-window-window-width mini))
                             frame-lines pixel-width)))
                  ;; GNU Emacs fits a message exactly when its command ends;
                  ;; `grow-only' is for a minibuffer that is in use.
                  (emacs-window-resize-mini-window lines (not active)))
              (emacs-window-resize-mini-window 1 t))
          (emacs-window-resize-mini-window 1 t))))))

(defun emacs-redisplay--plain-hscroll-ascii-tokens (text start metrics)
  "Build TEXT tokens at START from verified per-character METRICS."
  (let ((i 0) out)
    (while (< i (length text))
      (let ((char (aref text i)) (pos (+ start i)))
        (push (if (= char ?\n)
                  (list 'newline (1+ pos) nil)
                (let ((font (gethash char metrics)))
                  (emacs-redisplay--mint-glyph
                   :char char :buf-pos pos :width 1
                   :pixel-advance (car font)
                   :pixel-family (cdr font))))
                out))
      (setq i (1+ i)))
    (nreverse out)))

(defun emacs-redisplay--hscrolled-ascii-rows
    (source origin end width buffer offset metrics)
  "Build fixed-cell ASCII rows for OFFSET, retaining logical source positions."
  (let* ((line-end (if (and (> (length source) 0)
                            (= (aref source (1- (length source))) ?\n))
                       (1- (length source))
                     (length source)))
         (slice-start (min offset line-end))
         (visible (substring source slice-start))
         (tokens (emacs-redisplay--plain-hscroll-ascii-tokens
                  visible (+ origin slice-start) metrics))
         (rows (let ((emacs-redisplay--hscroll nil)) ; TOKENS are clipped.
                 (emacs-redisplay--token-rows tokens origin end width buffer))))
    (when (and rows (or (< 0 slice-start) (< line-end (length source))))
      ;; This is the logical left edge, independent of physical fringe choice.
      (setf (nth 7 (car rows)) t))
    rows))

(defun emacs-redisplay--visibility-only-overlays-p (buffer overlays)
  "Whether OVERLAYS contain folding but no replacement or overlay strings."
  (and (emacs-redisplay--standard-buffer-p buffer)
       overlays
       (cl-some (lambda (overlay)
                  (emacs-redisplay--ovly-prop overlay 'invisible))
                overlays)
       (not (cl-some (lambda (overlay)
                       (or (emacs-redisplay--ovly-prop overlay 'before-string)
                           (emacs-redisplay--ovly-prop overlay 'after-string)
                           (emacs-redisplay--ovly-prop overlay 'display)))
                     overlays))))

(defconst emacs-redisplay--folded-overlay-sweep-limit 256
  "Largest folded overlay set handled by the single-pass token walker.")

(defun emacs-redisplay--folded-overlay-sweep-p (buffer overlays)
  "Whether a small folded OVERLAYS set can be tokenized in one bounded pass."
  (and (emacs-redisplay--standard-buffer-p buffer)
       overlays
       (<= (length overlays) emacs-redisplay--folded-overlay-sweep-limit)
       (cl-some (lambda (overlay)
                  (emacs-redisplay--ovly-prop overlay 'invisible))
                overlays)
       (not (cl-some (lambda (overlay)
                       (emacs-redisplay--ovly-prop overlay 'display))
                     overlays))))

(defun emacs-redisplay--plain-viewport-p (window old-matrix buffer)
  "Whether WINDOW's viewport has no overlays and only plain source lines.
Row keys then describe whole source lines, so a full rebuild after a
newline edit may reuse unchanged rows instead of starting a fresh matrix."
  (and old-matrix (bufferp buffer)
       (emacs-redisplay--standard-buffer-p buffer)
       (let* ((start (or (emacs-window-start window) 1))
              (old-end (emacs-window-window-parameter
                        window 'emacs-redisplay-window-end))
              (end (and (integerp old-end)
                        (with-current-buffer buffer
                          (max start (min old-end (point-max)))))))
         (and end
              (null (emacs-redisplay--overlays-in start end buffer))
              (emacs-redisplay--plain-source-p buffer start end nil t)))))

(defun emacs-redisplay--drop-source-viewport-snapshot (window)
  "Keep WINDOW's per-line source cache but drop its viewport snapshot.
Line entries are keyed by full line text, property spans and style, and
their positions are rebased lazily, so a full rebuild may reuse them after
any edit.  The snapshot plist records viewport bounds and row lists that
the single-insert and append shortcuts trust, so it must not survive a
fallback."
  (let ((state (emacs-window-window-parameter
                window 'emacs-redisplay-source-cache)))
    (emacs-window-set-window-parameter
     window 'emacs-redisplay-source-cache
     (if (eq (car-safe state) :r26-source-cache)
         (plist-get state :lines)
       state))))

(defun emacs-redisplay--text-property-free-p (buffer start end)
  "Non-nil when BUFFER has no text property and no default in [START, END)."
  (and (emacs-redisplay--standard-buffer-p buffer)
       (with-current-buffer buffer
         (and (null default-text-properties)
              (<= (point-min) start)
              (null (emacs-redisplay--properties-at start (current-buffer)))
              (>= (or (next-property-change start nil end) end) end)))))

(defun emacs-redisplay--source-entries-build (window text start end width buffer overlays)
  "Reuse glyph vectors for unchanged plain source lines, with lazy positions.
Decorated paragraphs use the general token path because hidden/replaced
newlines may merge source lines.  Cache lifetime is one window's viewport."
  (let* ((plain (and (null overlays)
                     (emacs-redisplay--trace-source-build-time 6
                       (emacs-redisplay--plain-source-p
                        buffer start end overlays emacs-redisplay--xcb-window-p)))))
  ;; The folded token walk below leaves a snapshot of its lines behind.  So
  ;; does a plain buffer that is fontified as it is edited: a typed key then
  ;; changes properties, and the snapshot shows that they stayed in its row.
  (emacs-window-set-window-parameter
   window 'emacs-redisplay-fold-line-spans
   (and plain (emacs-redisplay--standard-buffer-p buffer)
        (emacs-redisplay--ml-local 'fontification-functions buffer nil)
        (cons :fold
              (cons (with-current-buffer buffer (buffer-modified-tick))
                    (emacs-redisplay--fold-line-spans buffer start end nil)))))
  (if (not plain)
      (progn
        (emacs-window-set-window-parameter window 'emacs-redisplay-source-cache nil)
        (let* ((explicit-direction
                (emacs-redisplay--trace-source-build-time 10
                  (emacs-redisplay--explicit-buffer-paragraph-direction buffer)))
               (bidi-enabled
                (emacs-redisplay--trace-source-build-time 11
                  (emacs-redisplay--buffer-bidi-reordering-enabled-p buffer)))
               (paragraph-direction
                (emacs-redisplay--trace-source-build-time 12
                  (emacs-redisplay--source-paragraph-direction
                   explicit-direction buffer start text)))
               (emacs-redisplay--pixel-paragraph-direction paragraph-direction)
               ;; Small folded ranges skip hidden source lines in one token
               ;; walk. Once overlay work exceeds the bound, decorated buffers
               ;; use the per-line cache instead of rescanning the full set for
               ;; every visible property run.
               (tokens (emacs-redisplay--trace-source-build-time 4
                         (if (or (emacs-redisplay--visibility-only-overlays-p
                                  buffer overlays)
                                 (emacs-redisplay--folded-overlay-sweep-p
                                  buffer overlays))
                             (progn
                               (emacs-window-set-window-parameter
                                window 'emacs-redisplay-fold-line-spans
                                (cons :fold
                                      (cons (with-current-buffer buffer
                                              (buffer-modified-tick))
                                            (emacs-redisplay--fold-line-spans
                                             buffer start end overlays))))
                               (emacs-redisplay--display-tokens
                                text start buffer overlays))
                           (emacs-redisplay--cached-display-tokens
                            window text start end width buffer overlays))))
               (rows (emacs-redisplay--trace-source-build-time 5
                       (emacs-redisplay--token-rows
                        tokens start end width buffer))))
          (if explicit-direction
              (mapcar (lambda (row)
                        (let* ((vec (car row)) (row-start (nth 1 row))
                               (row-key (list :bidi explicit-direction bidi-enabled
                                              (emacs-redisplay--row-input-key vec row-start))))
                          (list vec (nth 1 row) (nth 2 row) (nth 3 row)
                                row-key nil explicit-direction
                                (nth 7 row) (nth 8 row))))
                      rows)
            rows)))
    (let* ((state (emacs-window-window-parameter window 'emacs-redisplay-source-cache))
          (old (if (eq (car-safe state) :r26-source-cache) (plist-get state :lines) state))
          (next nil) (out nil) (offset 0) (go t)
          (hscroll-offset
           (and emacs-redisplay--xcb-window-p emacs-redisplay-truncate-lines
                (fboundp 'window-hscroll)
                (emacs-redisplay--window-hscroll window)))
          (hscroll-metrics
           (and (integerp hscroll-offset) (> hscroll-offset 0)
                (make-hash-table :test 'eql)))
          (bidi-enabled (emacs-redisplay--buffer-bidi-reordering-enabled-p buffer))
          (explicit-direction
           (emacs-redisplay--explicit-buffer-paragraph-direction buffer))
          ;; Without any text property in the source range every per-line
          ;; property span list is nil; skip reading it line by line.
          (property-free
           (emacs-redisplay--text-property-free-p
            buffer start (+ start (length text))))
          ;; Font attributes are shared by all lines in this build.  Read
          ;; them live so a changed default face invalidates cached glyphs.
          (display-style (and emacs-redisplay--xcb-window-p
                              (emacs-redisplay--display-table-style buffer)))
          (caret (and (emacs-redisplay--escapes-p)
                      (emacs-redisplay--ml-local 'ctl-arrow buffer t)))
          (font-face-signature
           (emacs-redisplay--trace-source-build-time 1
             (list (emacs-redisplay--pixel-default-face-signature)
                   (and buffer (boundp 'face-remapping-alist)
                        (condition-case nil
                            (buffer-local-value 'face-remapping-alist buffer)
                          (error nil))))))
          ;; Key parts that do not depend on the line are read once per build;
          ;; the per-line keys keep the same shape and contents.
          (mark-region
           (and (emacs-redisplay--standard-buffer-p buffer)
                (emacs-redisplay--ml-local 'mark-active buffer nil)
                (emacs-redisplay--ml-local 'transient-mark-mode buffer nil)
                (with-current-buffer buffer
                  (let ((mark (ignore-errors (mark t))))
                    (and mark (list (min mark (point)) (max mark (point))
                                    (eq window (emacs-window-selected-window))))))))
          (style-tail
           (list emacs-redisplay--pixel-cell-width
                 (and (boundp 'emacs-cc-font-1--cache-generation)
                      emacs-cc-font-1--cache-generation)
                 (and (boundp 'nelisp-gui-pango-font)
                      nelisp-gui-pango-font)
                 (and (boundp 'nelisp-gui-pango--realized-font-size)
                      nelisp-gui-pango--realized-font-size)
                 emacs-redisplay--pixel-row-capacity
                 emacs-redisplay--pixel-truncation-glyph
                 emacs-redisplay--pixel-truncation-width
                 emacs-redisplay--pixel-left-fringe-hidden
                 emacs-redisplay--pixel-right-fringe-hidden
                 (emacs-redisplay--ml-local 'line-prefix buffer nil)
                 (emacs-redisplay--ml-local 'wrap-prefix buffer nil))))
      (while go
        (let* ((line-start (and emacs-redisplay--trace-enabled (float-time)))
               (nl (string-match "\n" text offset))
               (limit (if nl (1+ nl) (length text)))
               (source (substring text offset limit))
               (origin (+ start offset))
               (paragraph-direction
                (or explicit-direction
                    (and emacs-redisplay--pixel-truncation-glyph
                         emacs-redisplay-truncate-lines
                         (emacs-redisplay--pixel-buffer-paragraph-direction
                          buffer origin source))))
               ;; The offset helper needs the metrics table, which exists
               ;; only for a positive window hscroll.
               (line-hscroll (if emacs-redisplay--hscroll
                                 (emacs-redisplay--line-hscroll origin)
                               0))
               (hscroll (and hscroll-metrics
                             (or (null emacs-redisplay--hscroll)
                                 (= line-hscroll (aref emacs-redisplay--hscroll 0)))
                             (emacs-redisplay--plain-hscroll-offset
                              window source buffer origin hscroll-metrics)))
               (key (emacs-redisplay--trace-source-build-time 0
                      (list source width emacs-redisplay-truncate-lines
                            emacs-redisplay-word-wrap emacs-redisplay-default-tab-width
                            emacs-redisplay--face-generation
                            (and (not property-free)
                                 (emacs-redisplay--line-property-spans
                                  buffer origin (+ start limit)))
                            (and mark-region
                                 (list (- (car mark-region) origin)
                                       (- (cadr mark-region) origin)
                                       (nth 2 mark-region)))
                            emacs-redisplay--xcb-window-p
                            paragraph-direction
                            bidi-enabled
                            style-tail)))
               ;; Keep the established positional source-key fields stable;
               ;; several cache builders read them by index.
               (key (emacs-redisplay--trace-source-build-time 0
                      (append key (list font-face-signature caret display-style
                                        (or hscroll (and (> line-hscroll 0)
                                                         (- line-hscroll)))))))
               (hit (emacs-redisplay--trace-source-build-time 2 (assoc key old)))
               (value-start (and line-start (float-time)))
               (value (emacs-redisplay--trace-source-build-time 3
                        (or (cdr hit)
                            (let ((emacs-redisplay--pixel-paragraph-direction
                                   paragraph-direction))
                              (cond
                               ((and hscroll (> hscroll 0))
                                (cons origin
                                      (emacs-redisplay--hscrolled-ascii-rows
                                       source origin (+ start limit) width buffer hscroll
                                       hscroll-metrics)))
                               ((> line-hscroll 0)
                                (cons origin
                                      (emacs-redisplay--token-rows
                                       (emacs-redisplay--display-tokens
                                        source origin buffer nil)
                                       origin (+ start limit) width buffer)))
                               (t (emacs-redisplay--source-value
                                   key origin (+ start limit) old buffer)))))))
               (post-value-start (and line-start (float-time)))
               (delta (- origin (car value)))
               (entries (cdr value)) (segment 0))
          (push (cons key value) next)
          (when nl (setq entries (butlast entries)))
          (dolist (entry entries)
            (push (list (car entry) (+ (nth 1 entry) delta) (+ (nth 2 entry) delta)
                        (nth 3 entry) (list :source key segment) delta
                        paragraph-direction (nth 7 entry) (nth 8 entry)) out)
            (setq segment (1+ segment)))
          (setq offset limit go (and nl t))
          (when line-start
            (let ((details emacs-redisplay--trace-source-build-details))
              (aset details 7
                    (+ (aref details 7) (* 1000.0 (- (float-time) line-start))))
              (aset details 8
                    (+ (aref details 8) (* 1000.0 (- value-start line-start))))
              (aset details 9
                    (+ (aref details 9)
                       (* 1000.0 (- (float-time) post-value-start))))))))
      (emacs-window-set-window-parameter window 'emacs-redisplay-source-cache next)
      (nreverse out)))))

(defun emacs-redisplay--source-cache-style-key (window width buffer)
  "Return source layout settings whose change invalidates append reuse."
  (list width emacs-redisplay-truncate-lines emacs-redisplay-word-wrap
        emacs-redisplay-default-tab-width emacs-redisplay--face-generation
        emacs-redisplay--pixel-cell-width emacs-redisplay--pixel-row-capacity
        emacs-redisplay--pixel-truncation-glyph
        emacs-redisplay--pixel-truncation-width
        emacs-redisplay--pixel-left-fringe-hidden
        emacs-redisplay--pixel-right-fringe-hidden
        (emacs-redisplay--pixel-default-face-signature)
        (and buffer (boundp 'face-remapping-alist)
             (condition-case nil
                 (buffer-local-value 'face-remapping-alist buffer)
               (error nil)))
        emacs-redisplay--xcb-window-p
        (emacs-redisplay--display-table-style buffer)
        (and emacs-redisplay--xcb-window-p
             (emacs-redisplay--ml-local 'ctl-arrow buffer t))
        (emacs-redisplay--ml-local 'line-prefix buffer nil)
        (emacs-redisplay--ml-local 'wrap-prefix buffer nil)
        (and emacs-redisplay--xcb-window-p emacs-redisplay-truncate-lines
             (fboundp 'window-hscroll)
             (emacs-redisplay--window-hscroll window))) )

(defun emacs-redisplay--single-char-insert-offset (old-text new-text)
  "Return the insertion offset when NEW-TEXT adds exactly one character."
  (when (and (stringp old-text) (stringp new-text)
             (= (1+ (length old-text)) (length new-text)))
    (let ((offset 0) (old-length (length old-text)))
      (while (and (< offset old-length)
                  (= (aref old-text offset) (aref new-text offset)))
        (setq offset (1+ offset)))
      (and (eq t (compare-strings old-text offset nil new-text (1+ offset) nil))
           offset))))

(defun emacs-redisplay--shift-source-entry (entry amount)
  "Return a copy of source ENTRY with its buffer positions moved by AMOUNT."
  (let ((copy (copy-sequence entry)))
    (setf (nth 1 copy) (+ (nth 1 copy) amount)
          (nth 2 copy) (+ (nth 2 copy) amount)
          (nth 5 copy) (+ (or (nth 5 copy) 0) amount))
    copy))

(defun emacs-redisplay--source-entries-single-insert
    (window text start end width buffer old-rows old-lines offset)
  "Rebuild only the source line changed by a simple ASCII insertion."
  (let* ((length (length text)) (scan 0) (line-start 0) (newline nil))
    (while (and (< scan offset) (setq newline (string-match "\n" text scan)))
      (when (< newline offset) (setq line-start (1+ newline)))
      (setq scan (1+ newline)))
    (setq scan offset)
    (let ((next-newline (string-match "\n" text scan)))
      (let* ((line-end (if next-newline (1+ next-newline) length))
             (changed-start (+ start line-start))
             (changed-end (+ start line-end))
             (old-next-start (1- changed-end))
             (next-line-p next-newline)
             (line-text (substring text line-start line-end))
             (prefix (cl-remove-if-not
                      (lambda (entry) (< (nth 1 entry) changed-start)) old-rows))
             (suffix (and next-line-p
                          (cl-remove-if-not
                           (lambda (entry) (>= (nth 1 entry) old-next-start))
                           old-rows)))
             (kept-lines
              (cl-remove-if-not
               (lambda (entry)
                 (let ((value (cdr entry)))
                   (or (not (consp value)) (/= (car value) changed-start))))
               old-lines))
             changed-rows changed-lines rows lines)
        (ignore end)
        ;; `source-entries-build' owns the ordinary per-line token/cache path.
        ;; Give it only the changed physical line, then merge its cache entry
        ;; back with the untouched viewport lines.
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-source-cache old-lines)
        (setq changed-rows
              (emacs-redisplay--source-entries-build
               window line-text changed-start changed-end width buffer nil)
              changed-lines
              (emacs-window-window-parameter
               window 'emacs-redisplay-source-cache))
        ;; A partial build ends at a newline, so its final empty row belongs
        ;; to the following source line. Keep the viewport's cached suffix row.
        (when next-line-p
          (setq changed-rows (butlast changed-rows)
                changed-lines
                (cl-remove-if
                 (lambda (entry)
                   (and (consp (car entry)) (equal (caar entry) "")))
                 changed-lines)))
        (setq lines (append changed-lines kept-lines)
              rows (append prefix changed-rows
                           (mapcar (lambda (entry)
                                     (emacs-redisplay--shift-source-entry entry 1))
                                   suffix)))
        (emacs-window-set-window-parameter window 'emacs-redisplay-source-cache lines)
        rows))))

(defun emacs-redisplay--source-entries (window text start end width buffer overlays)
  "Reuse complete cached rows when TEXT only appends at its end."
  (let* ((state (emacs-window-window-parameter
                 window 'emacs-redisplay-source-cache))
         (saved (and (listp state) (eq (plist-get state :r26-source-cache) t)
                     state))
         ;; The per-line source cache key covers text properties and face
         ;; generation, but not overlay state.  Layout overlays can change a
         ;; glyph's face without changing either, so they must take the
         ;; general token path.  Paint-only XCB overlays have been split out.
         (plain (and (null overlays)
                     (emacs-redisplay--plain-source-p buffer start end overlays)))
         (style (and plain (emacs-redisplay--source-cache-style-key
                            window width buffer)))
         (properties (and plain
                          (emacs-redisplay--source-property-spans
                           buffer start end)))
         (old-text (and saved (plist-get saved :text)))
         (old-start (and saved (plist-get saved :start)))
         (old-end (and saved (plist-get saved :end)))
         (old-width (and saved (plist-get saved :width)))
         (old-rows (and saved (plist-get saved :rows)))
         (old-lines (and saved (plist-get saved :lines)))
         (old-style (and saved (plist-get saved :style)))
         (old-properties (and saved (plist-get saved :properties)))
         (insert-offset (and old-text
                             (emacs-redisplay--single-char-insert-offset
                              old-text text)))
         (suffix (and (stringp old-text) (string-prefix-p old-text text)
                      (substring text (length old-text))))
         (single-insert
          (and plain (null overlays) saved
               (emacs-redisplay--standard-buffer-p buffer)
               (integerp insert-offset)
               (let ((char (aref text insert-offset)))
                 (and (>= char 32) (<= char 126)))
               (= start old-start) (= width old-width)
               (= end (1+ old-end))
               (equal style old-style)
               (null properties) (null old-properties)
               (not (emacs-redisplay--ml-local 'display-line-numbers buffer nil))
               (not (emacs-redisplay--ml-local 'line-prefix buffer nil))
               (not (emacs-redisplay--ml-local 'wrap-prefix buffer nil))
               (not (emacs-redisplay--ml-local 'mark-active buffer nil))
               (not (emacs-redisplay--explicit-buffer-paragraph-direction buffer))
               (not (string-match-p "[^ -~\n]" text))
               (or (not (fboundp 'window-hscroll))
                   (zerop (emacs-redisplay--window-hscroll window)))
               (not (or (and (boundp 'font-lock-mode)
                             (buffer-local-value 'font-lock-mode buffer))
                        (and (boundp 'jit-lock-mode)
                             (buffer-local-value 'jit-lock-mode buffer))))))
         (append-only
          (and plain (null overlays) saved
               (emacs-redisplay--standard-buffer-p buffer)
               (stringp old-text) (> (length suffix) 0)
               (= start old-start) (= width old-width)
               (equal style old-style) (equal properties old-properties)
               (not (string-match-p "\n" suffix))
               (= end (with-current-buffer buffer (point-max)))
               (= old-end (+ old-start (length old-text))))))
    (cond
     ((not plain)
      (emacs-redisplay--source-entries-build window text start end width buffer overlays))
     (single-insert
      (let* ((rows (emacs-redisplay--source-entries-single-insert
                    window text start end width buffer old-rows old-lines insert-offset))
             (lines (emacs-window-window-parameter
                     window 'emacs-redisplay-source-cache)))
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-source-cache
         (list :r26-source-cache t :text text :start start :end end
               :width width :style style :properties properties
               :rows rows :lines lines))
        rows))
     (append-only
      (let* ((last-newline (cl-position ?\n old-text :from-end t))
             (prefix-length (if (and (> (length old-text) 0)
                                     (= (aref old-text (1- (length old-text))) ?\n))
                                (length old-text)
                              (if last-newline (1+ last-newline) 0)))
             (prefix-origin (+ start prefix-length))
             (prefix-rows
              (cl-remove-if-not (lambda (entry) (< (nth 1 entry) prefix-origin))
                                old-rows))
             (prefix-lines
              (cl-remove-if-not (lambda (entry) (< (cadr entry) prefix-origin))
                                old-lines)))
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-source-cache old-lines)
        (let* ((suffix-rows
                (emacs-redisplay--source-entries-build
                 window suffix prefix-origin end width buffer nil))
               (suffix-lines
                (emacs-window-window-parameter
                 window 'emacs-redisplay-source-cache))
               (rows (append prefix-rows suffix-rows))
               (lines (append suffix-lines prefix-lines)))
          (emacs-window-set-window-parameter
           window 'emacs-redisplay-source-cache
           (list :r26-source-cache t :text text :start start :end end
                 :width width :style style :properties properties
                 :rows rows :lines lines))
          rows)))
     (t
      (when saved
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-source-cache (plist-get saved :lines)))
      (let* ((rows (emacs-redisplay--source-entries-build
                    window text start end width buffer overlays))
             (lines (emacs-window-window-parameter
                     window 'emacs-redisplay-source-cache))
             ;; A recenter builds the old start, the rows above point and
             ;; the new start in turn.  Keep the earlier lines so the later
             ;; builds reuse them instead of tokenizing them again.
             (lines (if plain
                        (emacs-redisplay--source-lines-union
                         lines (and saved (plist-get saved :lines)))
                      lines)))
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-source-cache
         (list :r26-source-cache t :text text :start start :end end
               :width width :style style :properties properties
               :rows rows :lines lines))
        rows)))))

(defconst emacs-redisplay--source-lines-spare-limit 96
  "Most cached source lines kept beyond those of the latest build.")

(defun emacs-redisplay--source-lines-union (lines spare)
  "Return LINES followed by entries of SPARE that LINES did not reuse.
Line entries are keyed by their text and layout inputs and carry lazily
rebased positions, so an entry from another viewport of the same buffer
state stays valid.  At most `emacs-redisplay--source-lines-spare-limit'
spare entries are kept."
  (if (null spare)
      lines
    (let ((seen (make-hash-table :test 'eq))
          (out (reverse lines))
          (room emacs-redisplay--source-lines-spare-limit))
      (dolist (entry lines)
        (puthash (cdr entry) t seen))
      (while (and spare (> room 0))
        (let ((entry (car spare)))
          (when (and (consp entry) (not (gethash (cdr entry) seen)))
            (puthash (cdr entry) t seen)
            (push entry out)
            (setq room (1- room))))
        (setq spare (cdr spare)))
      (nreverse out))))

(defun emacs-redisplay--position-at-line-start-p (buffer position)
  "Whether POSITION begins a physical line in BUFFER."
  (and (emacs-redisplay--standard-buffer-p buffer)
       (integerp position)
       (with-current-buffer buffer
         (save-excursion
           (goto-char position)
           (= position (line-beginning-position))))))

(defun emacs-redisplay--eob-leading-wrapped-row-start (buffer point entries)
  "Return the next source-line start if an EOB viewport begins on a line tail."
  (let* ((first (car entries))
         (next (cadr entries))
         (first-start (and first (nth 1 first)))
         (next-start (and next (nth 1 next))))
    (when (and (emacs-redisplay--standard-buffer-p buffer)
               (integerp point)
               (with-current-buffer buffer (= point (point-max)))
               (integerp first-start) (integerp next-start)
               (> next-start first-start) (< next-start point)
               (not (emacs-redisplay--position-at-line-start-p buffer first-start))
               (emacs-redisplay--position-at-line-start-p buffer next-start)
               (with-current-buffer buffer (= (char-before next-start) ?\n)))
      next-start)))

(defun emacs-redisplay--hidden-eob-tail-rows (buffer point)
  "Return the virtual display rows after hidden POINT at end of BUFFER.
GNU's redisplay locates a hidden end-of-buffer point at the end of its
invisible span.  Trailing hidden newlines and the final EOB row therefore
participate in vertical recentering even though they do not produce source
entries."
  (when (and (emacs-redisplay--standard-buffer-p buffer)
             (integerp point)
             (with-current-buffer buffer (= point (point-max)))
             (emacs-redisplay--point-hidden-p buffer point))
    (with-current-buffer buffer
      (let ((position point) (newlines 0) continue)
        (setq continue t)
        (while (and continue (> position (point-min)))
          (let ((probe (1- position)))
            (if (and (= (char-after probe) ?\n)
                     (emacs-redisplay--invisible-at-p
                      probe buffer (overlays-at probe buffer)))
                (setq newlines (1+ newlines) position probe)
              (setq continue nil))))
        (1+ newlines)))))

(defun emacs-redisplay--recenter-target-row-for-point
    (buffer point text-height target-row)
  "Adjust TARGET-ROW for EOB rows represented in BUFFER.
The source-entry list omits a visible empty EOB row, while invisible EOB
lines are represented virtually.  Match xdisp's middle-row walk in both
representations."
  (let* ((target (if (and (integerp target-row) (>= target-row 0))
                     target-row
                   (emacs-redisplay--recenter-target-row text-height)))
         (hidden-tail (or (emacs-redisplay--hidden-eob-tail-rows buffer point) 0))
         (visible-empty-eob
          (and (= point (with-current-buffer buffer (point-max)))
               (= hidden-tail 0)
               (with-current-buffer buffer
                 (and (> point (point-min)) (= (char-before point) ?\n)))))
         ;; A hidden tail has one virtual point row beyond its recorded tail;
         ;; for visible EOB after a newline, the source list already provides
         ;; the line boundary, so its zero-based target is the preceding row.
         (representation-adjustment
          (cond ((> hidden-tail 0) 1)
                (visible-empty-eob -1)
                (t 0))))
    (+ target hidden-tail representation-adjustment)))

(defun emacs-redisplay--recenter-start-from-rows
    (window buffer point width height &optional target-row)
  "Return the source start that places POINT at the default middle row.
Count rendered rows in a bounded source range so wrapping and folding both
participate in the scroll decision."
  (if (emacs-redisplay--gui-rows-p window)
      (with-current-buffer buffer
        (emacs-redisplay--centered-start window point height))
   (when (and (emacs-redisplay--standard-buffer-p buffer)
             (integerp point) (integerp width) (integerp height)
             (> height 1))
    (with-current-buffer buffer
      (let* ((minimum (point-min))
             (start (or (emacs-redisplay--move-by-visible-lines
                         buffer point (- height))
                        minimum))
             (range-length (- point start))
             (max-range (* (max 1 width) height 4))
             (overlays (and (< start point)
                            (emacs-redisplay--overlays-in start point buffer)))
             (visibility-only
              (and (> range-length max-range)
                   (emacs-redisplay--visibility-only-overlays-p buffer overlays))))
        ;; Folded Org spans may cover far more source bytes than the viewport.
        ;; The visible-token walker skips those spans directly, so retain the
        ;; row-based recenter decision instead of falling back to an off-center
        ;; source slice solely because the hidden text is large.
        (when (and (< start point)
                   (or (<= range-length max-range) visibility-only))
          (let* ((text (emacs-redisplay--buffer-substring buffer start point))
                 (entries
                  (and (<= (length overlays) (* 2 (max 1 width)))
                       (not (cl-some
                             (lambda (overlay)
                               (or (emacs-redisplay--ovly-prop overlay 'before-string)
                                   (emacs-redisplay--ovly-prop overlay 'after-string)
                                   (emacs-redisplay--ovly-prop overlay 'display)))
                             overlays))
                       (emacs-redisplay--source-entries
                        window text start point width buffer overlays)))
                 (row 0) (point-row nil))
            ;; If all rendered rows fit in the viewport, GNU leaves the
            ;; existing top start alone even when the hidden source span is
            ;; large.
            (when (and entries (>= (length entries) height))
              (dolist (entry entries)
                (when (<= (nth 1 entry) point) (setq point-row row))
                (setq row (1+ row)))
              (when point-row
                ;; At a visible EOB after a final newline, point is on the
                ;; following empty display row.  xdisp.c's recenter line walk
                ;; counts that row before placing point at the middle.
                (when (and (= point (with-current-buffer buffer (point-max)))
                           (not (emacs-redisplay--point-hidden-p buffer point))
                           (with-current-buffer buffer
                             (and (> point (point-min))
                                  (= (char-before point) ?\n))))
                  (setq point-row (1+ point-row)))
                (let* ((hidden-tail-rows
                        (or (emacs-redisplay--hidden-eob-tail-rows buffer point) 0))
                       (point-row (+ point-row hidden-tail-rows))
                       ;; Treat invisible trailing EOB newlines as rows on
                       ;; both sides of the recenter equation.  Counting them
                       ;; only in POINT-ROW moves the selected start too close
                       ;; to EOB by exactly the hidden-tail length.
                       (target-row
                        (emacs-redisplay--recenter-target-row-for-point
                         buffer point height target-row))
                       (index (max 0 (- point-row target-row)))
                       (entry (or (nth index entries) (car entries))))
                  ;; GNU starts an EOB viewport at the physical line that
                  ;; contains its target row.  A partial first entry belongs
                  ;; to a range whose beginning is itself inside that line;
                  ;; skip it.  A later wrapped row in an ordinary buffer is a
                  ;; valid target, so anchor it back to that line's beginning.
                  (let ((entry-start (nth 1 entry)))
                    (when (and (= point (with-current-buffer buffer (point-max)))
                               (not (emacs-redisplay--position-at-line-start-p
                                     buffer entry-start))
                               (< (1+ index) (length entries)))
                      (setq entry-start
                            (if (and (null overlays) (> index 0))
                                (with-current-buffer buffer
                                  (save-excursion
                                    (goto-char entry-start)
                                    (line-beginning-position)))
                              (nth 1 (nth (1+ index) entries)))))
                    entry-start)))))))))))

(defvar emacs-redisplay--visible-rtl-strong-p :unknown
  "Whether the current redisplay viewport contains a strong R/AL character.")

(defvar-local emacs-redisplay--bidi-paragraph-direction-cache nil
  "Cached (MODIFICATION-TICK . TABLE) for this buffer's paragraph directions.")

(defconst emacs-redisplay--rtl-utf8-pairs
  (append (list (unibyte-string #xE0 #xA2) (unibyte-string #xE0 #xA3))
          (mapcar (lambda (byte) (unibyte-string #xEF byte))
                  '(#xAC #xAD #xAE #xAF #xB0 #xB1 #xB2 #xB3 #xB4 #xB5 #xB6 #xB7
                    #xB9 #xBA #xBB)))
  "UTF-8 byte pairs that start U+08A0-U+08FF, U+FB00-U+FDFF and U+FE40-U+FEFF.")

(defun emacs-redisplay--contains-rtl-strong-p (text)
  "Whether TEXT may contain a strong R or AL character (UAX #9 ranges).
Search TEXT's UTF-8 bytes natively: lead bytes D6-DF cover U+0580-U+07FF,
and `emacs-redisplay--rtl-utf8-pairs' cover the remaining blocks.
Neighbouring code points in those blocks also answer t; callers then
ask for the exact paragraph direction."
  (and (/= (string-bytes text) (length text))
       (let ((bytes (encode-coding-string text 'utf-8 t))
             (case-fold-search nil))
         (or (and (string-match-p "[\326-\337]" bytes) t)
             (let ((pairs emacs-redisplay--rtl-utf8-pairs) (found nil))
               (while (and pairs (not found))
                 (setq found (and (string-search (pop pairs) bytes) t)))
               found)))))

(defun emacs-redisplay--cached-current-bidi-paragraph-direction
    (buffer position)
  "Return BUFFER's GNU paragraph direction, once per start and buffer tick."
  (with-current-buffer buffer
    (let* ((tick (buffer-modified-tick))
           (cache emacs-redisplay--bidi-paragraph-direction-cache))
      (unless (and (consp cache) (equal (car cache) tick))
        (setq cache (cons tick (make-hash-table :test #'eql)))
        (setq-local emacs-redisplay--bidi-paragraph-direction-cache cache))
      (save-excursion
        (goto-char (max (point-min) (min position (point-max))))
        (forward-paragraph -1)
        (let* ((paragraph-start (point))
               (cached (gethash paragraph-start (cdr cache) :missing)))
          (if (eq cached :missing)
              (let ((direction (and (fboundp 'current-bidi-paragraph-direction)
                                    (current-bidi-paragraph-direction buffer))))
                (puthash paragraph-start (list direction) (cdr cache))
                direction)
            (car cached)))))))

(defun emacs-redisplay--visible-rtl-strong-value ()
  "Return the viewport's RTL flag, scanning a deferred text on first use."
  (let ((value emacs-redisplay--visible-rtl-strong-p))
    (if (eq (car-safe value) :lazy)
        (setq emacs-redisplay--visible-rtl-strong-p
              (emacs-redisplay--contains-rtl-strong-p (cdr value)))
      value)))

(defun emacs-redisplay--pixel-buffer-paragraph-direction (buffer position text)
  "Return the GNU paragraph direction for BUFFER at POSITION, or TEXT's base.
Skip GNU's backward paragraph scan when the redisplayed viewport has no
strong RTL characters.  RTL paragraphs are cached by start and modification
 tick, so repeated visual rows share one direction result."
  (cond
   ((let ((rtl (emacs-redisplay--visible-rtl-strong-value)))
      (and (not (eq rtl :unknown)) (not rtl)))
    'left-to-right)
   ((and (emacs-redisplay--standard-buffer-p buffer)
         (fboundp 'current-bidi-paragraph-direction))
    (emacs-redisplay--cached-current-bidi-paragraph-direction buffer position))
   (t (emacs-redisplay--base-direction text))))

(defvar emacs-redisplay--source-paragraph-direction-hint nil
  "Trusted paragraph direction supplied by an incremental edit's old rows.")

(defun emacs-redisplay--source-paragraph-direction
    (explicit-direction buffer start text)
  "Return a paragraph direction, preferring explicit and trusted cached values."
  (or explicit-direction
      emacs-redisplay--source-paragraph-direction-hint
      (and emacs-redisplay--pixel-truncation-glyph
           emacs-redisplay-truncate-lines
           (emacs-redisplay--pixel-buffer-paragraph-direction
            buffer start text))))

(defun emacs-redisplay--incremental-ascii-ltr-hint
    (character pure-insert-p newline-risk invisible-risk directions)
  "Return LTR when a printable ASCII insertion preserves old LTR row direction."
  (and pure-insert-p (not newline-risk) (not invisible-risk)
       (integerp character) (<= 32 character) (<= character 126)
       (consp directions)
       (cl-every (lambda (direction) (eq direction 'left-to-right)) directions)
       'left-to-right))

(defsubst emacs-redisplay--bidi-reordering-enabled-here-p ()
  "Return whether redisplay should reorder bidi text of the current buffer."
  (and (not (and (boundp 'bidi-display-reordering)
                 (not bidi-display-reordering)))
       (not (and (boundp 'enable-multibyte-characters)
                 (not enable-multibyte-characters)))
       (not (bound-and-true-p redisplay--inhibit-bidi))))

(defun emacs-redisplay--buffer-bidi-reordering-enabled-p (buffer)
  "Return whether BUFFER's redisplay should apply Unicode bidi reordering."
  ;; Every paint asks; the current buffer needs no check and no switch.
  (if (eq buffer (current-buffer))
      (emacs-redisplay--bidi-reordering-enabled-here-p)
    (or (not (emacs-redisplay--standard-buffer-p buffer))
        (with-current-buffer buffer
          (emacs-redisplay--bidi-reordering-enabled-here-p)))))

(defun emacs-redisplay--explicit-buffer-paragraph-direction (buffer)
  "Return BUFFER's explicit bidi direction without scanning its text.
When bidi reordering is disabled, return LTR as GNU redisplay does."
  (cond
   ((eq buffer (current-buffer))
    (if (emacs-redisplay--bidi-reordering-enabled-here-p)
        (and (boundp 'bidi-paragraph-direction)
             (memq bidi-paragraph-direction '(left-to-right right-to-left))
             bidi-paragraph-direction)
      'left-to-right))
   ((emacs-redisplay--standard-buffer-p buffer)
    (with-current-buffer buffer
      (emacs-redisplay--explicit-buffer-paragraph-direction buffer)))))

(defun emacs-redisplay--glyph-row-state (row &optional numbers)
  "Snapshot ROW's content fields for reuse after viewport row-index shifts."
  (let ((base
         (vector (emacs-redisplay-glyph-row-glyphs row)
                 (emacs-redisplay-glyph-row-used row)
                 (emacs-redisplay-glyph-row-hash row)
                 (emacs-redisplay-glyph-row-pos-delta row)
                 (emacs-redisplay-glyph-row-start-pos row)
                 (emacs-redisplay-glyph-row-end-pos row)
                 (emacs-redisplay-glyph-row-continuation-p row)
                 (emacs-redisplay-glyph-row-direction row)
                 (emacs-redisplay-glyph-row-left-truncated-p row)
                 (emacs-redisplay-glyph-row-right-truncated-p row)
                 (emacs-redisplay-glyph-row-resolved-levels row)
                 (emacs-redisplay-glyph-row-pixel-height row))))
    (if numbers
        (vconcat base (vector (emacs-redisplay--line-number-row-state row)))
      base)))

(defun emacs-redisplay--restore-glyph-row-state (state row)
  "Restore STATE into ROW while keeping ROW's matrix identity."
  (setf (emacs-redisplay-glyph-row-glyphs row) (aref state 0)
        (emacs-redisplay-glyph-row-used row) (aref state 1)
        (emacs-redisplay-glyph-row-hash row) (aref state 2)
        (emacs-redisplay-glyph-row-pos-delta row) (aref state 3)
        (emacs-redisplay-glyph-row-start-pos row) (aref state 4)
        (emacs-redisplay-glyph-row-end-pos row) (aref state 5)
        (emacs-redisplay-glyph-row-continuation-p row) (aref state 6)
        (emacs-redisplay-glyph-row-direction row) (aref state 7)
        (emacs-redisplay-glyph-row-left-truncated-p row) (aref state 8)
        (emacs-redisplay-glyph-row-right-truncated-p row) (aref state 9)
        (emacs-redisplay-glyph-row-resolved-levels row) (aref state 10)
        (emacs-redisplay-glyph-row-pixel-height row) (aref state 11))
  (when (> (length state) 12)
    (emacs-redisplay--restore-line-number-row-state row (aref state 12)))
  row)

(defun emacs-redisplay--restore-glyph-row-state-for-entry
    (state row entry numbers)
  "Restore unchanged row body STATE into ROW and update its gutter from ENTRY.
Return `unchanged' when both body and gutter are current, `gutter-changed'
when only the gutter changed, and nil when the gutter width cannot be reused."
  (let* ((saved-number-state
          (and numbers (vectorp state) (> (length state) 12)
               (aref state 12)))
         (columns (if numbers (or (nth 9 entry) 0) 0))
         (saved-columns (if (vectorp saved-number-state)
                            (aref saved-number-state 0) 0)))
    (when (and state
               (or (not numbers)
                   (and (= columns saved-columns)
                        (or (zerop columns) (vectorp saved-number-state)))))
      (emacs-redisplay--restore-glyph-row-state state row)
      (if (not numbers)
          'unchanged
        (let* ((same-prefix (emacs-redisplay--row-number-prefix-equal-p row entry))
               (glyphs (emacs-redisplay-glyph-row-glyphs row))
               (new-glyphs (car entry)))
          (dotimes (column columns)
            (aset glyphs column (aref new-glyphs column)))
          (emacs-redisplay--record-line-number-row-state
           row columns (nth 10 entry) (nth 11 entry) (nth 12 entry))
          (unless same-prefix
            (let ((hash (emacs-redisplay--line-number-row-hash row)))
              (setf (emacs-redisplay-glyph-row-hash row)
                    (logxor hash
                            (if (emacs-redisplay-glyph-row-left-truncated-p row)
                                #x40000000 0)
                            (if (emacs-redisplay-glyph-row-right-truncated-p row)
                                #x80000000 0))))
            (emacs-redisplay--set-line-number-row-dirty row t))
          (if same-prefix 'unchanged 'gutter-changed))))))

(defun emacs-redisplay--glyph-row-state-layout-compatible-p
    (state entry body-glyphs bidi-enabled)
  "Whether STATE has the same row layout and direction as ENTRY."
  (and (vectorp state) (> (length state) 11)
       (equal (aref state 6) (nth 3 entry))
       (equal (aref state 8) (nth 7 entry))
       (equal (aref state 9) (nth 8 entry))
       (or (not bidi-enabled)
           (let ((direction
                  (or (nth 6 entry)
                      (emacs-redisplay--glyphs-base-direction body-glyphs))))
             (eq (aref state 7) direction)))))

;; Row keys hold font metrics as floats.  The runtime's `equal' hash
;; tables hash a float nested in a cons by identity, so an equal key built
;; by a later redisplay misses.  `sxhash-equal' hashes by value; once the
;; native hash agrees, the plain `equal' test can return.
(define-hash-table-test 'emacs-redisplay--row-key-equal #'equal #'sxhash-equal)

(defun emacs-redisplay--glyph-row-state-index
    (rows line-cache &optional numbers spares)
  "Index ROWS' reusable content snapshots by their non-nil LINE-CACHE keys.
A repeated key keeps its last row in the index.  When SPARES is a hash
table, the earlier rows of that key are kept there as a list."
  (let ((table (make-hash-table :test 'emacs-redisplay--row-key-equal)))
    (dotimes (i (min (length rows) (length line-cache)))
      (let ((key (aref line-cache i)))
        (when key
          (let ((state (emacs-redisplay--glyph-row-state (aref rows i) numbers))
                (previous (and spares (gethash key table))))
            (when previous
              (puthash key (cons previous (gethash key spares)) spares))
            (puthash key state table)))))
    table))

(defun emacs-redisplay--incremental-edit-expand-region (buffer region)
  "Return REGION's current text bounds expanded to neighboring line starts."
  (when (and (vectorp region) (= (length region) 14))
    (with-current-buffer buffer
      (save-excursion
        (let* ((inline-insert-p
                (and (= (aref region 4) 1)
                     (= (aref region 1) (aref region 2))
                     (= (aref region 3) (1+ (aref region 2)))
                     (not (aref region 12))
                     (not (aref region 13))))
               (start (max (point-min) (min (aref region 2) (point-max))))
               (end (max (point-min) (min (aref region 3) (point-max)))))
          (goto-char start)
          (beginning-of-line)
          (when (and (not inline-insert-p) (> (point) (point-min)))
            (forward-line -1))
          (setq start (point))
          (goto-char end)
          (end-of-line)
          (when (and (not inline-insert-p) (< (point) (point-max)))
            (forward-line 1))
          (cons start (point)))))))

(defun emacs-redisplay--incremental-window-rebuild
    (window matrix old-matrix buffer width height new-fp reason-box)
  "Rebuild rows touched by a bounded edit, or return nil with a reason.
The source range follows the old display-row boundaries and the existing
change record. Rows outside it keep their glyph vectors; later rows receive
one lazy position shift. The viewport end remains a simple source shift."
  (let* ((old-fp (and old-matrix
                      (emacs-redisplay-glyph-matrix-fingerprint old-matrix)))
         (region (and (emacs-redisplay--standard-buffer-p buffer)
                      (with-current-buffer buffer emacs-redisplay--edit-region)))
         ;; Metrics and widths cannot change while one window is rebuilt.
         (emacs-redisplay--rebuild-pixel-font-cache
          (make-hash-table :test #'equal))
         (emacs-redisplay--rebuild-char-width-cache
          (make-hash-table :test #'eql))
         (result nil))
    (catch 'reject
      ;; A tab line occupies row 0 and is kept as is: its spans are part of
      ;; the compared fingerprint, and the full build recorded its height.
      (unless (and old-matrix (eq matrix old-matrix) old-fp
                   ;; Margin columns are put in by the full build only.
                   (not (emacs-redisplay--window-margin-columns window))
                   (or (not (aref new-fp 48))
                       (let ((tab-height (emacs-window-window-parameter
                                          window 'emacs-redisplay-tab-line-height)))
                         (and (consp tab-height)
                              (eql (car tab-height)
                                   (emacs-frame-frame-char-height))))))
        (aset reason-box 0 1)
        (throw 'reject nil))
      ;; A hook that changes properties with modification hooks inhibited
      ;; moves the buffer tick past the edit record but leaves the character
      ;; tick alone.  Carry the tick when every visible line outside the
      ;; rebuilt range provably kept its rendering properties.
      (when (and (vectorp region) (= (length region) 14)
                 (not (aref region 11))
                 (integerp (aref region 6)) (integerp (aref new-fp 5))
                 (< (aref region 6) (aref new-fp 5))
                 (integerp (aref old-fp 5)) (eql (aref region 5) (aref old-fp 5))
                 (integerp (aref old-fp 39)) (eql (aref region 7) (aref old-fp 39))
                 (integerp (aref new-fp 39)) (eql (aref region 8) (aref new-fp 39)))
        (let ((range (emacs-redisplay--incremental-edit-expand-region
                      buffer region)))
          (when (and range
                     (emacs-redisplay--edit-properties-confined-p
                      buffer matrix region (car range) (cdr range)
                      (emacs-redisplay--confinement-lines
                       window (aref old-fp 5))))
            (aset region 6 (aref new-fp 5)))))
      (unless (and (vectorp region) (= (length region) 14)
                   (not (aref region 11))
                   (integerp (aref old-fp 5))
                   (integerp (aref new-fp 5))
                   (= (aref region 5) (aref old-fp 5))
                   (= (aref region 6) (aref new-fp 5))
                   (integerp (aref old-fp 39))
                   (integerp (aref new-fp 39))
                   (= (aref region 7) (aref old-fp 39))
                   (= (aref region 8) (aref new-fp 39)))
        (aset reason-box 0 2)
        (throw 'reject nil))
      (unless (= (aref old-fp 24) (aref new-fp 24))
        (aset reason-box 0 5)
        (throw 'reject nil))
      (unless (and (= (aref old-fp 6) (aref new-fp 6))
                   (= (aref old-fp 8) width) (= (aref new-fp 8) width)
                   (= (aref old-fp 9) height) (= (aref new-fp 9) height))
        (aset reason-box 0 6)
        (throw 'reject nil))
      (unless (emacs-redisplay--edit-fingerprints-equal-p old-fp new-fp region)
        (aset reason-box 0 3)
        (throw 'reject nil))
      (unless (= (- (aref new-fp 1) (aref old-fp 1)) (aref region 4))
        (aset reason-box 0 2)
        (throw 'reject nil))
      (let* ((raw-start (aref region 9))
             (raw-end (aref region 10))
             (initial-range (emacs-redisplay--incremental-edit-expand-region
                             buffer region))
             (fontify-p
              (and (condition-case nil
                       (buffer-local-value 'font-lock-mode buffer)
                     (error nil))
                   (fboundp 'font-lock-ensure)))
             (fontify-tick-before
              (and fontify-p
                   (with-current-buffer buffer (buffer-modified-tick))))
             (fontify-char-tick-before
              (and fontify-p (fboundp 'buffer-chars-modified-tick)
                   (with-current-buffer buffer (buffer-chars-modified-tick))))
             (prior-token-cache
              (emacs-window-window-parameter
               window 'emacs-redisplay-token-cache)))
        (unless (and initial-range
                     (<= (- (cdr initial-range) (car initial-range))
                         (max 8192 (* width height 16))))
          (aset reason-box 0 7)
          (throw 'reject nil))
        ;; Font-lock is asked to process only the dirty lines.  JIT-locked
        ;; buffers keep their existing lazy behavior; any actual refontified
        ;; ranges arrive through the same after-change recorder.
        (when fontify-p
          (emacs-redisplay--fontify-visible-runs
           buffer (car initial-range) (cdr initial-range)))
        ;; Font-lock may advance the general tick without changing characters.
        ;; Carry that tick only when cached rows outside the rebuilt range have
        ;; unchanged rendering properties; otherwise keep the conservative
        ;; full-rebuild path so it refreshes those rows and their token cache.
        (let ((fontify-tick-after
               (and fontify-p
                    (with-current-buffer buffer (buffer-modified-tick))))
              (fontify-char-tick-after
               (and fontify-p (fboundp 'buffer-chars-modified-tick)
                    (with-current-buffer buffer (buffer-chars-modified-tick)))))
          (when (and fontify-tick-before fontify-tick-after
                     fontify-char-tick-before fontify-char-tick-after
                     (/= fontify-tick-before fontify-tick-after)
                     (= fontify-char-tick-before fontify-char-tick-after)
                     (emacs-redisplay--fontification-properties-confined-p
                      buffer (car initial-range) (cdr initial-range)
                      prior-token-cache))
            (aset region 6 fontify-tick-after)))
        (setq region (with-current-buffer buffer emacs-redisplay--edit-region)
              new-fp (emacs-redisplay--snapshot-fingerprint
                      window buffer width height t))
        (unless (and (vectorp region) (= (length region) 14)
                     (not (aref region 11))
                     (= (aref region 5) (aref old-fp 5))
                     (= (aref region 6) (aref new-fp 5))
                     (= (aref region 7) (aref old-fp 39))
                     (= (aref region 8) (aref new-fp 39))
                     (emacs-redisplay--edit-fingerprints-equal-p
                      old-fp new-fp region))
          (aset reason-box 0 2)
          (throw 'reject nil))
        (let* ((range (emacs-redisplay--incremental-edit-expand-region
                       buffer region))
               (start (car-safe range))
               (end (cdr-safe range))
               (delta (aref region 4))
               (old-start start)
               (old-end (- end delta))
               (window-start (aref old-fp 6))
               (window-end (emacs-window-window-parameter
                            window 'emacs-redisplay-window-end))
               (rows (emacs-redisplay-glyph-matrix-rows matrix))
               (cache (emacs-redisplay-glyph-matrix-line-cache matrix))
               (dirty (emacs-redisplay-glyph-matrix-dirty-set matrix))
               (minibuffer-p (emacs-window-window-parameter window 'minibuffer))
               (mode-p (and (not minibuffer-p) emacs-redisplay-paint-mode-line-p
                            (> height 1)
                            (emacs-redisplay--mode-line-format buffer window)))
               (tab-rows (if (aref new-fp 48) 1 0))
               (tab-delta (let ((tab-height (emacs-window-window-parameter
                                             window 'emacs-redisplay-tab-line-height)))
                            (if (and (> tab-rows 0) (consp tab-height))
                                (- (cdr tab-height) (car tab-height))
                              0)))
               (header-p (and (not minibuffer-p)
                              (> height (+ tab-rows (if mode-p 2 1)))
                              (emacs-redisplay--header-line-enabled-p buffer window)))
               (header-rows (+ tab-rows (if header-p 1 0)))
               (content-height (- height header-rows (if mode-p 1 0)))
               (numbers (emacs-redisplay--ml-local
                         'display-line-numbers buffer nil))
               (margin (if numbers
                           (emacs-redisplay--line-number-columns buffer)
                         0))
               (body-width (max 1 (- width margin)))
               (overlays (and buffer
                              (emacs-redisplay--overlays-in start end buffer)))
               (old-row-indices nil) (new-entries nil) (partial-text nil)
               (prior-fold nil)
               (point (if (and (eq window (emacs-window-selected-window))
                               (eq buffer (emacs-window-window-buffer window)))
                          (aref new-fp 2) (aref new-fp 7)))
               (bidi-enabled nil) (variable nil))
          (unless (and (integerp window-end)
                       (<= start raw-start)
                       (<= raw-end end)
                       (<= raw-start raw-end)
                       (> raw-start window-start)
                       (< raw-end window-end)
                       (>= old-end old-start)
                       (not (emacs-redisplay--right-divider-p window))
                       (let ((offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets
                                       matrix)))
                         ;; Rows of their own height keep it, see reason 11.
                         ;; Below a tab line only the tab line may be taller.
                         (or (null offsets) (= tab-rows 0)
                             (and (> tab-rows 0) (/= tab-delta 0)
                                  (= (length offsets) height)
                                  (eql (aref offsets 0) 0)
                                  (let ((ok t) (last (if mode-p (1- height) height)))
                                    (dotimes (i (1- last))
                                      (unless (eql (aref offsets (1+ i)) tab-delta)
                                        (setq ok nil)))
                                    (and ok (or (not mode-p)
                                                (eql (aref offsets last) 0))))))))
            (aset reason-box 0 7)
            (throw 'reject nil))
          (unless (emacs-redisplay--edit-fingerprints-equal-p old-fp new-fp region)
            (aset reason-box 0 3)
            (throw 'reject nil))
          (when (and (eq window (emacs-window-selected-window))
                     (eq buffer (emacs-window-window-buffer window))
                     (/= point (aref new-fp 7)))
            (emacs-window-set-window-point window point)
            (aset new-fp 7 point))
          ;; A change that crosses an invisibility edge can expose or hide an
          ;; arbitrary amount of source.  Edits strictly inside a folded span
          ;; still have no visible row to rebuild and use the normal shift.
          (dolist (overlay overlays)
            (when (emacs-redisplay--ovly-prop overlay 'invisible)
              (let ((bounds (emacs-redisplay--ovly-bounds overlay)))
                (when (and bounds
                           (or (and (< raw-start (car bounds))
                                    (< (car bounds) raw-end))
                               (and (< raw-start (cdr bounds))
                                    (< (cdr bounds) raw-end))))
                  (aset reason-box 0 8)
                  (throw 'reject nil)))))
          ;; Newline edits and invisibility edges within the changed text can
          ;; make Org expose or hide source beyond the bounded edit.  A plain
          ;; character edit beside a fold remains row-aligned: a fold that only
          ;; moves is safe unless its boundary enters the changed region.
          (when (or (aref region 12)
                    (aref region 13)
                    (with-current-buffer buffer
                      (emacs-redisplay--invisible-property-edge-in-range-p
                       raw-start raw-end)))
            (emacs-redisplay--drop-source-viewport-snapshot window)
            (aset reason-box 0 13)
            (throw 'reject nil))
          ;; Align both splice edges to old display rows.  A row can span many
          ;; logical lines when its tail is invisible, so repeat after each
          ;; expansion until every old row is wholly inside or outside the
          ;; splice.  The new end follows the same source delta as the edit.
          (let ((expanded t))
            (while expanded
              (setq expanded nil)
              (dotimes (r content-height)
                (let* ((index (+ header-rows r))
                       (row (aref rows index))
                       (row-start (emacs-redisplay-glyph-row-start-pos row))
                       (row-end (emacs-redisplay-glyph-row-end-pos row)))
                  (when (and (integerp row-start) (integerp row-end)
                             (< row-start old-start row-end))
                    (setq old-start row-start expanded t))
                  (when (and (integerp row-start) (integerp row-end)
                             (< row-start old-end row-end))
                    (setq old-end row-end expanded t))))))
          (setq start old-start
                end (+ old-end delta)
                overlays (and buffer
                              (emacs-redisplay--overlays-in start end buffer)))
          (setq variable (emacs-redisplay--buffer-variable-row-height-p
                          buffer start end overlays))
          (when (and variable (> tab-rows 0))
            (aset reason-box 0 11)
            (throw 'reject nil))
          ;; The source slice is bounded by whole old rows.  Keep large or
          ;; chained folds on the safe full rebuild path instead of making a
          ;; partial build whose cost approaches a viewport rebuild.
          (dotimes (r content-height)
            (let* ((index (+ header-rows r))
                   (row (aref rows index))
                   (row-start (emacs-redisplay-glyph-row-start-pos row))
                   (row-end (emacs-redisplay-glyph-row-end-pos row)))
              (when (and (integerp row-start) (integerp row-end)
                         (< row-start old-end) (> row-end old-start))
                (push index old-row-indices))))
          (setq old-row-indices (nreverse old-row-indices))
          (when (> (* 2 (length old-row-indices)) content-height)
            (aset reason-box 0 12)
            (throw 'reject nil))
          ;; Extend only the line-entry build over START..END.  The row glyphs
          ;; outside the splice remain in place and are never re-tokenized.
          ;; The full viewport snapshot may use the append cache's plist shape;
          ;; a bounded source builder owns only its normal line-cache list.
          (emacs-window-set-window-parameter
           window 'emacs-redisplay-source-cache nil)
          (setq prior-fold (emacs-window-window-parameter
                            window 'emacs-redisplay-fold-line-spans))
          (setq partial-text (emacs-redisplay--buffer-substring buffer start end)
                bidi-enabled (emacs-redisplay--buffer-bidi-reordering-enabled-p buffer))
          (let* ((emacs-redisplay--source-paragraph-direction-hint
                  (and emacs-redisplay--pixel-truncation-glyph
                       emacs-redisplay-truncate-lines
                       (emacs-redisplay--incremental-ascii-ltr-hint
                        (with-current-buffer buffer (char-after raw-start))
                        (and (= delta 1)
                             (= (aref region 1) (aref region 2))
                             (= (aref region 3) (1+ (aref region 2))))
                        (aref region 12) (aref region 13)
                        (mapcar (lambda (index)
                                  (emacs-redisplay-glyph-row-direction
                                   (aref rows index)))
                                old-row-indices))))
                 (build-start (and emacs-redisplay--trace-enabled (float-time))))
            (setq new-entries
                  (let ((emacs-redisplay--visible-rtl-strong-p :unknown)
                        (emacs-redisplay--pixel-variable-row-height-p variable))
                    (emacs-redisplay--source-entries-build
                     window partial-text start end body-width buffer overlays)))
            (when build-start
              (setq emacs-redisplay--trace-builder-ms
                    (+ emacs-redisplay--trace-builder-ms
                       (* 1000.0 (- (float-time) build-start))))))
          ;; The partial token builder replaces its window cache with only
          ;; START..END.  Keep unaffected earlier lines so a later viewport
          ;; shift can reuse their already-built tokens.
          (let ((partial-cache
                 (emacs-window-window-parameter
                  window 'emacs-redisplay-token-cache))
                (prior-cache
                 (emacs-redisplay--token-cache-outside-edit
                  prior-token-cache start end delta)))
            ;; Folded text is tokenized without this cache, which is then still
            ;; the old list.  Appending it would double the cache at each key.
            (when (eq partial-cache prior-token-cache) (setq partial-cache nil))
            (when (or prior-cache (null partial-cache))
              (emacs-window-set-window-parameter
               window 'emacs-redisplay-token-cache
               (append partial-cache prior-cache))))
          ;; A folded viewport's snapshot is rebuilt for the slice from the
          ;; current source and keeps its shifted entries elsewhere.
          (when (eq (car-safe prior-fold) :fold)
            (emacs-window-set-window-parameter
             window 'emacs-redisplay-fold-line-spans
             (if (eql (cadr prior-fold) (aref old-fp 5))
                 (cons :fold
                       (cons (aref new-fp 5)
                             (sort (append
                                    (emacs-redisplay--fold-line-spans
                                     buffer start end overlays)
                                    (emacs-redisplay--fold-line-spans-outside-edit
                                     (cddr prior-fold) start end delta))
                                   (lambda (a b) (< (caar a) (caar b))))))
               (list :fold nil))))
          ;; A slice ending at a physical line start also emits the next
          ;; line's empty token row.  That boundary row belongs to the suffix.
          (when (and (< end (with-current-buffer buffer (point-max)))
                     (with-current-buffer buffer
                       (and (> end (point-min)) (= (char-before end) ?\n)))
                     (let ((last (car (last new-entries))))
                       ;; A `line-prefix' leaves source-less prefix glyphs
                       ;; in the otherwise empty boundary row.
                       (and last (= (nth 1 last) end) (= (nth 2 last) end)
                            (cl-every (lambda (glyph)
                                        (or (null glyph)
                                            (null (emacs-redisplay-glyph-buf-pos
                                                   glyph))))
                                      (car last)))))
            (setq new-entries (butlast new-entries)))
          (when numbers
            (setq new-entries
                  (emacs-redisplay--numbered-rows
                   new-entries buffer width margin point)))
          (setq new-entries
                (emacs-redisplay--extend-rows new-entries buffer width))
          ;; A changed number of visual rows moves the viewport end by more
          ;; than the edit's source delta.  Let the full path recenter it.
          (unless (= (length old-row-indices) (length new-entries))
            (aset reason-box 0 10)
            (throw 'reject nil))
          ;; With the height of each row unchanged, so are the rows below.
          (let ((indices old-row-indices)
                (default-height (emacs-frame-frame-char-height)))
            (dolist (entry new-entries)
              (unless (eql (emacs-redisplay--glyph-vector-pixel-height
                            (car entry) default-height)
                           (emacs-redisplay-glyph-row-pixel-height
                            (aref rows (pop indices))))
                (aset reason-box 0 11)
                (throw 'reject nil))))
          (unless (or (emacs-redisplay--point-hidden-p buffer point)
                      (and (integerp point) (> point window-start)
                           (< point (+ window-end delta))))
            (aset reason-box 0 7)
            (throw 'reject nil))
          ;; A taller tab line leaves the last text row clipped by the mode
          ;; line.  The full build scrolls when point reaches that row, so
          ;; point must stay above it here.
          (when (and (> tab-rows 0) (> tab-delta 0))
            (let* ((row-height (emacs-frame-frame-char-height))
                   (clip-index (+ header-rows
                                  (/ (- (* content-height row-height) tab-delta)
                                     row-height)))
                   (clip-row (and (< clip-index (length rows))
                                  (aref rows clip-index)))
                   (spliced (cl-position clip-index old-row-indices))
                   (old-clip-start (and clip-row
                                        (emacs-redisplay-glyph-row-start-pos clip-row)))
                   (clip-start
                    (cond
                     (spliced (nth 1 (nth spliced new-entries)))
                     ((not (integerp old-clip-start)) nil)
                     ((>= old-clip-start old-end) (+ old-clip-start delta))
                     (t old-clip-start))))
              (when (and (< clip-index (+ header-rows content-height))
                         (not (emacs-redisplay--point-hidden-p buffer point))
                         (if (integerp clip-start)
                             (>= point clip-start)
                           ;; A clipped row past the buffer text can only
                           ;; show point at the end of the buffer.
                           (= point (with-current-buffer buffer (point-max)))))
                (aset reason-box 0 7)
                (throw 'reject nil))))
          ;; Row heights are unchanged, so the row cut off at the bottom is
          ;; too; GNU leaves point on no such row, and the full build
          ;; scrolls.
          (let ((cut (emacs-redisplay--cut-row-index matrix)))
            (when cut
              (let* ((spliced (cl-position cut old-row-indices))
                     (old-cut-start (emacs-redisplay-glyph-row-start-pos
                                     (aref rows cut)))
                     (cut-start
                      (cond
                       (spliced (nth 1 (nth spliced new-entries)))
                       ((not (integerp old-cut-start)) nil)
                       ((>= old-cut-start old-end) (+ old-cut-start delta))
                       (t old-cut-start))))
                (when (and (integerp cut-start) (>= point cut-start)
                           (not (emacs-redisplay--point-hidden-p buffer point)))
                  (aset reason-box 0 7)
                  (throw 'reject nil)))))
          ;; Build into only the affected row objects.  New glyph vectors are
          ;; the ones returned by the local tokenization; unchanged vectors
          ;; remain owned by their old rows.
          (let ((old-index 0) (entry-tail new-entries))
            (while entry-tail
              (let* ((index (nth old-index old-row-indices))
                     (row (aref rows index))
                     (entry (car entry-tail))
                     (old-hash (emacs-redisplay-glyph-row-hash row))
                     (vec (car entry))
                     (direction
                      (if (not bidi-enabled)
                          'left-to-right
                        (or (nth 6 entry)
                            (emacs-redisplay--glyphs-base-direction vec))))
                     (resolved-levels nil))
                (when bidi-enabled
                  (let* ((ordered
                          (emacs-redisplay--bidi-reorder-glyphs-with-levels
                           vec (if (eq direction 'right-to-left) 1 0)))
                         (levels
                          (emacs-redisplay--bidi-levels-for-glyphs
                           (car ordered)
                           (if (eq direction 'right-to-left)
                               (vconcat (reverse (append (cdr ordered) nil)))
                             (cdr ordered)))))
                    (setq vec (car ordered) resolved-levels levels)))
                (when (eq direction 'right-to-left)
                  (setq vec (emacs-redisplay--right-align-glyphs vec body-width)))
                (emacs-redisplay--fill-row
                 row vec width (nth 1 entry) (nth 2 entry))
                (when (and numbers entry)
                  (emacs-redisplay--record-line-number-row-state
                   row (nth 9 entry) (nth 10 entry) (nth 11 entry) (nth 12 entry)))
                (setf (emacs-redisplay-glyph-row-pos-delta row)
                      (or (nth 5 entry) 0)
                      (emacs-redisplay-glyph-row-continuation-p row)
                      (nth 3 entry)
                      (emacs-redisplay-glyph-row-direction row) direction
                      (emacs-redisplay-glyph-row-resolved-levels row)
                      resolved-levels
                      (emacs-redisplay-glyph-row-left-truncated-p row)
                      (nth 7 entry)
                      (emacs-redisplay-glyph-row-right-truncated-p row)
                      (nth 8 entry)
                      (emacs-redisplay-glyph-row-hash row)
                      (logxor (emacs-redisplay-glyph-row-hash row)
                              (if (nth 7 entry) #x40000000 0)
                              (if (nth 8 entry) #x80000000 0)))
                (aset cache index
                      (or (nth 4 entry)
                          (emacs-redisplay--row-input-key
                           (car entry) (nth 1 entry))))
                (aset dirty index (/= old-hash
                                     (emacs-redisplay-glyph-row-hash row)))
                (setq old-index (1+ old-index)
                      entry-tail (cdr entry-tail)))))
          ;; Reuse later glyph vectors and shift their position bases in O(1).
          (dotimes (r content-height)
            (let* ((index (+ header-rows r))
                   (row (aref rows index))
                   (row-start (emacs-redisplay-glyph-row-start-pos row))
                   (row-end (emacs-redisplay-glyph-row-end-pos row)))
              (when (and (integerp row-start) (integerp row-end)
                         (>= row-start old-end))
                (emacs-redisplay--shift-row-positions
                 row delta (+ row-start delta) (+ row-end delta)))))
          (when (/= delta 0)
            (emacs-window-set-window-parameter
             window 'emacs-redisplay-window-end (+ window-end delta)))
          (let* ((old-spans (aref old-fp 23))
                 (spans (emacs-redisplay--snapshot-line-spans
                         window buffer width old-spans point))
                 (mode-face (if (eq window (emacs-window-selected-window))
                                'mode-line 'mode-line-inactive))
                 (mode-key (list :mode (car spans) mode-face
                                 emacs-redisplay--line-face-generation))
                 (header-key (list :header (cadr spans)
                                   emacs-redisplay--line-face-generation)))
            (aset new-fp 23 spans)
            (when mode-p
              (let* ((index (1- height)) (row (aref rows index))
                     (old-hash (emacs-redisplay-glyph-row-hash row)))
                (when numbers (emacs-redisplay--clear-line-number-row-state row))
                (unless (equal mode-key (aref cache index))
                  (emacs-redisplay--fill-row
                   row (emacs-redisplay--cached-format-line-glyphs
                        (emacs-redisplay--mode-line-format buffer window) buffer
                        width mode-face (car spans)) width nil nil)
                  (aset cache index mode-key)
                  (aset dirty index (/= old-hash
                                       (emacs-redisplay-glyph-row-hash row))))))
            (when header-p
              (let* ((index tab-rows) (row (aref rows index))
                     (old-hash (emacs-redisplay-glyph-row-hash row)))
                (when numbers (emacs-redisplay--clear-line-number-row-state row))
                (unless (equal header-key (aref cache index))
                  (emacs-redisplay--fill-row
                   row (emacs-redisplay--cached-format-line-glyphs
                        (emacs-redisplay--header-line-format buffer window) buffer
                        width 'header-line (cadr spans)) width nil nil)
                  (aset cache index header-key)
                  (aset dirty index (/= old-hash
                                       (emacs-redisplay-glyph-row-hash row)))))))
          (setf (emacs-redisplay-glyph-matrix-cursor matrix)
                (emacs-redisplay--cursor-for-point matrix point)
                (emacs-redisplay-glyph-matrix-fingerprint matrix) new-fp)
          (setq emacs-redisplay--trace-rows-built (length new-entries)
                emacs-redisplay--trace-rows-reused
                (max 0 (- content-height (length new-entries))))
          ;; The old per-window source snapshot covers the entire viewport;
          ;; invalidate it so the next edit cannot read stale splice bounds.
          (emacs-window-set-window-parameter
           window 'emacs-redisplay-source-cache nil)
          (setq result (cons matrix new-fp)))))
    result))

(defun emacs-redisplay--rebuild-source-slice
    (window buffer text start end width height point &optional full-end)
  "Fontify and lay out [START, END), retaining the inputs of its rows.
FULL-END is the endpoint of the legacy slice when trying a bounded one."
  (let* ((emacs-redisplay--visible-rtl-strong-p
          ;; Scanned on first use: only paragraph-direction lookups read
          ;; it, and buffers with an explicit direction never do.
          (cons :lazy text))
         (_font-lock-visible
          (let ((trace-start (and emacs-redisplay--trace-enabled (float-time)))
                (value
                 (cond
                  ;; Native GUI buffers own GNU font-lock and its jit-lock state.
                  ;; Ensure only visible runs, leaving folded bodies untouched.
                  ((emacs-redisplay--standard-buffer-p buffer)
                   (when (and (fboundp 'font-lock-ensure)
                              (condition-case nil
                                  (buffer-local-value 'font-lock-mode buffer)
                                (error nil)))
                     (emacs-redisplay--fontify-visible-runs buffer start end)))
                  ;; Pure redisplay buffers use the local subset when explicitly
                  ;; enabled by the standalone editor substrate.
                  ((and buffer (not (stringp buffer))
                        (fboundp 'nelisp-ec-buffer-p)
                        (nelisp-ec-buffer-p buffer)
                        (boundp 'global-font-lock-mode) global-font-lock-mode
                        (fboundp 'emacs-font-lock-buffer-has-defaults-p)
                        (emacs-font-lock-buffer-has-defaults-p buffer)
                        (fboundp 'emacs-font-lock-mode-enable-lazy)
                        (fboundp 'emacs-font-lock-fontify-visible-region))
                   (emacs-font-lock-mode-enable-lazy buffer)
                   (emacs-font-lock-fontify-visible-region start end buffer)))))
            (when trace-start
              (setq emacs-redisplay--trace-font-lock-ms
                    (* 1000.0 (- (float-time) trace-start))))
            value))
         (overlays (let ((trace-start (and emacs-redisplay--trace-enabled (float-time)))
                         (value (and buffer (not (stringp buffer))
                                     (emacs-redisplay--overlays-in start end buffer))))
                     (when trace-start
                       (setq emacs-redisplay--trace-overlay-ms
                             (* 1000.0 (- (float-time) trace-start))
                             emacs-redisplay--trace-overlay-count (length value)
                             emacs-redisplay--trace-overlay-mask
                             (emacs-redisplay--trace-overlay-mask value)
                             emacs-redisplay--trace-display-property
                             (emacs-redisplay--trace-display-property-p buffer start end)))
                     value))
         (emacs-redisplay--pixel-variable-row-height-p
          (emacs-redisplay--buffer-variable-row-height-p buffer start end overlays))
         (_trace-variable-height
          (when emacs-redisplay--trace-enabled
            (setq emacs-redisplay--trace-variable-height
                  emacs-redisplay--pixel-variable-row-height-p)))
         (plain-start
          (emacs-redisplay--plain-scroll-start text start buffer overlays width height point)))
    ;; The old physical-line shortcut validates the whole source slice. Only
    ;; check its tail if the bounded prefix would actually use the shortcut.
    (when (and plain-start full-end)
      (setq plain-start
            (emacs-redisplay--plain-scroll-start
             (emacs-redisplay--buffer-substring buffer start full-end)
             start buffer (emacs-redisplay--overlays-in start full-end buffer)
             width height point)))
    (when plain-start
      (setq text (substring text (- plain-start start))
            start plain-start))
    (let* ((trace-start (and emacs-redisplay--trace-enabled (float-time)))
           (entries (emacs-redisplay--source-entries
                     window text start end width buffer overlays)))
      (when trace-start
        (setq emacs-redisplay--trace-builder-ms
              (+ emacs-redisplay--trace-builder-ms
                 (* 1000.0 (- (float-time) trace-start)))))
      (list start end overlays emacs-redisplay--pixel-variable-row-height-p
            emacs-redisplay--visible-rtl-strong-p entries))))

(defun emacs-redisplay--slice-covers-point-p (entries point end height)
  "Whether ENTRIES establish POINT's row and HEIGHT complete rows beyond it."
  (let ((before nil) (remaining (1+ height)))
    (while (and entries (> remaining 0))
      (let ((start (nth 1 (pop entries))))
        (when (integerp start)
          (cond ((<= start point) (setq before t remaining (1+ height)))
                ((< start end) (setq remaining (1- remaining)))))))
    (and before (= remaining 0))))

(defun emacs-redisplay--forward-visible-lines (lines limit)
  "Move forward over LINES lines that start visible, stopping at LIMIT.
A line starting inside invisible text (a folded body) does not count;
point skips to the end of that invisible stretch instead."
  (while (and (> lines 0) (< (point) limit))
    (forward-line 1)
    (if (and (< (point) limit) (invisible-p (point)))
        (goto-char (min limit (next-single-char-property-change
                               (point) 'invisible nil limit)))
      (setq lines (1- lines))))
  (min (point) limit))

(defun emacs-redisplay--slice-fills-window-p (entries point end height)
  "Whether ENTRIES fill HEIGHT rows and show POINT clear of the scroll margin.
ENTRIES start at the window start, and END is where their text ends."
  (let ((margin (if (integerp scroll-margin) (max 0 scroll-margin) 0))
        (rows 0) (point-row nil))
    (while (and entries (<= rows height))
      (let ((start (nth 1 (pop entries))))
        (when (and (integerp start) (< start end))
          (when (<= start point) (setq point-row rows))
          (setq rows (1+ rows)))))
    (and point-row (> rows height) (< (+ point-row margin) height))))

(defun emacs-redisplay--bounded-rebuild-slice
    (window buffer start point maximum width height)
  "Lay out a windowful from START, or past POINT when that does not show it.
Text below the window must stay unread: reading fontifies it, and a slice that
moved with POINT would fontify one more line for each line point moves."
  (let* ((lines (+ height 2)) slice
         (first-end (with-current-buffer buffer
                      (save-excursion
                        (goto-char start)
                        (emacs-redisplay--forward-visible-lines lines maximum)))))
    (when (and (<= start point) (< point first-end))
      (let ((trial (emacs-redisplay--rebuild-source-slice
                    window buffer (emacs-redisplay--buffer-substring buffer start first-end)
                    start first-end width height point
                    (and (< first-end maximum) maximum))))
        (when (or (= first-end maximum)
                  ;; Rows of different heights can push point out of a window
                  ;; that has enough rows; scrolling then needs text past point.
                  ;; So count the rows that are shown whole.
                  (emacs-redisplay--slice-fills-window-p
                   (nth 5 trial) point first-end
                   (if (nth 3 trial)
                       (emacs-redisplay--entries-full-count
                        (nth 5 trial) height (emacs-frame-frame-char-height))
                     height)))
          (setq slice trial))))
    (dotimes (_ 4)
      (unless slice
        (let* ((end (with-current-buffer buffer
                      (save-excursion
                        (goto-char (max start point))
                        (emacs-redisplay--forward-visible-lines lines maximum))))
               (trial (emacs-redisplay--rebuild-source-slice
                       window buffer (emacs-redisplay--buffer-substring buffer start end)
                       start end width height point (and (< end maximum) maximum))))
          (when (or (= end maximum)
                    (emacs-redisplay--slice-covers-point-p (nth 5 trial) point end height))
            (setq slice trial))
          (setq lines (* 2 lines)))))
    (or slice (emacs-redisplay--rebuild-source-slice
               window buffer (emacs-redisplay--buffer-substring buffer start maximum)
               start maximum width height point))))

(defun emacs-redisplay--redisplay-window-rebuild
    (handle window matrix _old-matrix fresh-matrix-p buffer width height new-fp)
  "Rebuild WINDOW from displayed tokens, preserving unchanged row glyphs.
Raw source lines cannot determine visual breaks: hidden newlines join lines,
replacement ranges render once, and overlay strings contribute to row width."
  (let* ((emacs-redisplay--face-resolution-cache
          emacs-redisplay--face-resolution-persistent-cache)
         (emacs-redisplay--rebuild-pixel-font-cache
          (make-hash-table :test #'equal))
         (emacs-redisplay--rebuild-char-width-cache
          (make-hash-table :test #'eql))
         (emacs-redisplay--face-resolution-key
          (emacs-redisplay--face-resolution-context-key window))
         (emacs-redisplay--mode-line-window window)
         (emacs-redisplay--mode-line-end nil)
         (_edit-tracking
          (when (emacs-redisplay--standard-buffer-p buffer)
            (emacs-redisplay--ml-install-newline-tracking buffer)))
         (rows (emacs-redisplay-glyph-matrix-rows matrix))
         (old-hashes (and (emacs-redisplay--right-divider-p window)
                          (mapcar #'emacs-redisplay-glyph-row-hash (append rows nil))))
         (old-fingerprint (and _old-matrix
                               (emacs-redisplay-glyph-matrix-fingerprint _old-matrix)))
         (numbers (emacs-redisplay--ml-local 'display-line-numbers buffer nil))
         ;; The row cache normally matches by row index.  A recenter shifts
         ;; stable source rows to other indices, so retain their small state
         ;; snapshots by input key before the target matrix is rewritten.
         ;; Rows with equal keys (blank lines, repeated text) are
         ;; interchangeable; keep each of them for shifted reuse.
         (row-state-spares (and (null numbers) (not fresh-matrix-p) _old-matrix
                                (make-hash-table
                                 :test 'emacs-redisplay--row-key-equal)))
         (row-state-by-key
          (and (or (eq numbers 'relative) (null numbers))
               (not fresh-matrix-p) _old-matrix
               (emacs-redisplay--glyph-row-state-index
                (emacs-redisplay-glyph-matrix-rows _old-matrix)
                (emacs-redisplay-glyph-matrix-line-cache _old-matrix)
                numbers row-state-spares)))
         (initial-start (or (emacs-window-start window) 1))
         (point (or (emacs-window-point window) initial-start))
         (preserve-start (and old-fingerprint
                              (integerp (aref old-fingerprint 7))
                              (= point (aref old-fingerprint 7))))
         (viewport-range
          (emacs-redisplay--viewport-range-around-point
           buffer initial-start point width height preserve-start
           (and old-fingerprint (not fresh-matrix-p))))
         (start (if viewport-range (car viewport-range) initial-start))
         (defer-full (and emacs-redisplay--xcb-window-p
                          (emacs-redisplay--standard-buffer-p buffer)))
         (visible (if viewport-range
                      (emacs-redisplay--buffer-substring buffer start (cdr viewport-range))
                    (emacs-redisplay--viewport-text
                     handle buffer start width height point defer-full)))
         (fallback-end (unless visible (with-current-buffer buffer (point-max))))
         (bidi-enabled (emacs-redisplay--buffer-bidi-reordering-enabled-p buffer))
         (emacs-redisplay--rebuild-pixel-face-cache
          (make-hash-table :test #'equal))
         (divider (emacs-redisplay--right-divider-p window))
         (native-body-reservation
          (let ((value (emacs-window-window-parameter
                        window 'emacs-redisplay-native-body-columns-reserved)))
            (if (and (integerp value) (> value 0)) value 0)))
         (footer-width (max 1 (- (+ width (emacs-window-decoration-cols window))
                                 (if divider 1 0))))
         (margins (emacs-redisplay--window-margin-columns window))
         (body-width (max 1 (- width (if divider 1 0) native-body-reservation
                               (if margins (+ (car margins) (cdr margins)) 0))))
         (minibuffer-p (emacs-window-window-parameter window 'minibuffer))
         (mode-p (and (not minibuffer-p) emacs-redisplay-paint-mode-line-p (> height 1)
                      (emacs-redisplay--mode-line-format buffer window)))
         (tab (aref new-fp 48))
         (header-index (if tab 1 0))
         (header-p (and (not minibuffer-p) (> height (+ header-index (if mode-p 2 1)))
                        (emacs-redisplay--header-line-enabled-p buffer window)))
         (header-rows (+ header-index (if header-p 1 0)))
         (content-height (- height header-rows (if mode-p 1 0)))
         (eob-prefix nil)
         (row-height (emacs-frame-frame-char-height))
         (tab-key (and tab (list :tab (cdr tab) emacs-redisplay--line-face-generation)))
         (tab-glyphs (and tab-key
                          (emacs-redisplay--tab-line-glyphs (cdr tab) buffer footer-width)))
         (tab-height (and tab-glyphs emacs-redisplay--xcb-window-p
                          (or (emacs-redisplay--glyph-vector-pixel-height
                               tab-glyphs row-height)
                              row-height)))
         (body-pixels (max 1 (- (* content-height row-height)
                                (if tab-height (- tab-height row-height) 0))))
         (text-height
          (cond
           (tab-height (max 1 (/ body-pixels row-height)))
           (emacs-redisplay--xcb-window-p content-height)
           (t
            (let ((reported (and (fboundp 'window-text-height)
                                 (condition-case nil
                                     (window-text-height window)
                                   (error nil)))))
              (if (and (integerp reported) (> reported 0))
                  (max 1 (min content-height reported))
                (max 1 content-height))))))
         (margin (if numbers
                     (emacs-redisplay--line-number-columns buffer)
                   0))
         (source-width (max 1 (- body-width margin)))
         (slice (if fallback-end
                    (emacs-redisplay--bounded-rebuild-slice
                     window buffer start point fallback-end source-width content-height)
                  (emacs-redisplay--rebuild-source-slice
                   window buffer visible start (+ start (length visible))
                   source-width content-height point)))
         (slice-start (pop slice))
         (end (pop slice))
         (overlays (pop slice))
         (emacs-redisplay--pixel-variable-row-height-p (pop slice))
         (emacs-redisplay--visible-rtl-strong-p (pop slice))
         (entries (car slice))
         (point-row 0) (index 0)
         ;; Shifted rows reuse old glyph vectors by key.  Track which vectors
         ;; already belong to a processed row so no two rows share one, and
         ;; give a row built anew its own, so a saved state stays whole.
         (owned (and (hash-table-p row-state-by-key)
                     (make-hash-table :test #'eq)))
         (shift-owned (and (null numbers) owned))
         (cache (emacs-redisplay-glyph-matrix-line-cache matrix))
         (dirty (emacs-redisplay-glyph-matrix-dirty-set matrix))
         ;; Cursor lookup accepts the trailing position of the last text
         ;; row. A repaint for moved face overlays must make the same
         ;; visibility decision when the rebuilt boundary is unchanged.
         (cursor-at-visible-end
          (and emacs-redisplay--xcb-window-p old-fingerprint (not fresh-matrix-p)
               (not emacs-redisplay--pixel-variable-row-height-p)
               (= start slice-start)
               (eql point (emacs-window-window-parameter window 'emacs-redisplay-window-end))
               (eql point (nth 2 (nth (1- text-height) entries)))
               (emacs-redisplay--fingerprints-equal-except-indices
                old-fingerprint new-fp '(2 7 23 49))
               (emacs-redisplay--cursor-for-point matrix point))))
    (when tab-height
      (emacs-window-set-window-parameter window 'emacs-redisplay-tab-line-height
                                         (cons row-height tab-height)))
    (unless (= start slice-start)
      (setq start slice-start)
      (emacs-window-set-window-start window start)
      (aset new-fp 6 start))
    (let ((eob-start
           ;; A GUI start was chosen above and may be a continuation row.
           (and (not (emacs-redisplay--gui-rows-p window))
                (emacs-redisplay--eob-leading-wrapped-row-start
                 buffer point entries))))
      (when (and (integerp eob-start) (< eob-start end))
        (setq start eob-start
              visible (emacs-redisplay--buffer-substring buffer start end)
              overlays (and buffer (not (stringp buffer))
                            (emacs-redisplay--overlays-in start end buffer))
              entries (emacs-redisplay--source-entries
                       window visible start end (max 1 (- body-width margin))
                       buffer overlays))
        (emacs-window-set-window-start window start)
        (aset new-fp 6 start)))
    (let* ((full-rows
            ;; GNU leaves point on no row that is cut off at the bottom.
            (if (and emacs-redisplay--pixel-variable-row-height-p
                     emacs-redisplay--xcb-window-p)
                (emacs-redisplay--entries-full-count
                 entries text-height (emacs-frame-frame-char-height))
              text-height))
           (cut (and (< full-rows text-height)
                     ;; Point right after a newline is on the next row.
                     (let ((index 0) (row -1))
                       (dolist (entry entries)
                         (when (and (integerp (nth 1 entry)) (<= (nth 1 entry) point))
                           (setq row index))
                         (setq index (1+ index)))
                       (and (>= row full-rows) (< row text-height)))))
           (point-visible
            (and
             (not cut)
             (or cursor-at-visible-end
                 (and (not emacs-redisplay--xcb-window-p)
                      (condition-case nil
                          (pos-visible-in-window-p nil window)
                        (error nil)))
                 ;; The XCB shared window backend does not own GNU's native
                 ;; pos-visible cache.  The rendered rows are authoritative
                 ;; after edits and prevent needless recentering of a point
                 ;; that remains inside the visible viewport.
                 (emacs-redisplay--source-entries-contain-point-p
                  entries point full-rows))))
           (center-key (list buffer point width text-height))
           (center-eligible
            (and (emacs-redisplay--standard-buffer-p buffer)
                 (not point-visible)
                 (or cut
                     (> (- point (with-current-buffer buffer (point-min)))
                        (* (max 1 body-width) text-height)))
                 (not (equal center-key
                             (emacs-window-window-parameter
                              window 'emacs-redisplay-auto-recenter-key)))
                 (not (cl-some
                       (lambda (overlay)
                         (or (emacs-redisplay--ovly-prop overlay 'before-string)
                             (emacs-redisplay--ovly-prop overlay 'after-string)
                             (emacs-redisplay--ovly-prop overlay 'display)))
                       (if (and fallback-end (< end fallback-end))
                           (emacs-redisplay--overlays-in initial-start fallback-end buffer)
                         overlays)))
                 (= (or (and (boundp 'scroll-conservatively) scroll-conservatively) 0) 0)
                 (= (or (and (boundp 'scroll-margin) scroll-margin) 0) 0)
                 ;; `recenter-position' is for C-l; a row cut off at the
                 ;; bottom is always left by centring point.
                 (or cut (null (and (boundp 'recenter-position) recenter-position))))))
      (when center-eligible
        (let* ((target-row (emacs-redisplay--recenter-target-row text-height))
               (centered-start
                (emacs-redisplay--recenter-start-from-rows
                 window buffer point (max 1 (- body-width margin))
                 text-height target-row)))
          (when (and (integerp centered-start) (/= centered-start start))
            (setq start centered-start
                  visible (emacs-redisplay--buffer-substring buffer start end)
                  end (+ start (length visible)))
            (when (and (fboundp 'font-lock-ensure)
                       (condition-case nil
                           (buffer-local-value 'font-lock-mode buffer)
                         (error nil)))
              (emacs-redisplay--fontify-visible-runs buffer start end))
            (setq overlays (and buffer (not (stringp buffer))
                                (emacs-redisplay--overlays-in start end buffer))
                  entries (emacs-redisplay--source-entries
                           window visible start end (max 1 (- body-width margin))
                           buffer overlays)
                  point-row 0 index 0)
            (emacs-window-set-window-start window start)
            (aset new-fp 6 start))
          (emacs-window-set-window-parameter
           window 'emacs-redisplay-auto-recenter-key center-key))))
    (dotimes (r height) (aset dirty r fresh-matrix-p))
    ;; A point beyond the visible body recenters, using display rows rather
    ;; than a byte-count estimate.  Explicit starts that already show point
    ;; remain untouched.
    (dolist (entry entries)
      (when (<= (nth 1 entry) point) (setq point-row index))
      (setq index (1+ index)))
    (when (and (>= point-row text-height) (not cursor-at-visible-end))
      (setq entries (nthcdr (max 0 (- point-row (/ text-height 2))) entries)
            start (nth 1 (car entries)))
      (emacs-window-set-window-start window start)
      (aset new-fp 6 start))
    (let* ((default-row-height (emacs-frame-frame-char-height))
           (visible-rows
            (cond
             (tab-height
              (emacs-redisplay--entries-visible-pixel-count
               entries text-height default-row-height content-height body-pixels))
             (emacs-redisplay--pixel-variable-row-height-p
              (emacs-redisplay--entries-visible-pixel-count
               entries text-height default-row-height content-height))
             (t content-height))))
      (setq emacs-redisplay--mode-line-end
            (if (> (length entries) visible-rows)
                (nth 1 (nth visible-rows entries)) end)))
    (emacs-window-set-window-parameter window 'emacs-redisplay-window-end emacs-redisplay--mode-line-end)
    (unless (aref new-fp 23)
      (aset new-fp 23 (emacs-redisplay--snapshot-line-spans
                       window buffer width
                       (and _old-matrix old-fingerprint
                            (aref old-fingerprint 23)))))
    (when numbers
      (setq entries (emacs-redisplay--numbered-rows
                     (cl-subseq entries 0 (min (length entries) content-height)) buffer body-width margin point)))
    (setq entries (emacs-redisplay--extend-rows entries buffer body-width))
    (when margins
      (setq entries (emacs-redisplay--margin-rows
                     (cl-subseq entries 0 (min (length entries) content-height))
                     buffer (- width (if divider 1 0)) margins)))
    ;; GNU gives the rows past the end of the text their `line-prefix' too.
    (setq eob-prefix
          (and (emacs-redisplay--ml-local 'line-prefix buffer nil)
               (vconcat (emacs-redisplay--prefix-glyphs
                         (with-current-buffer buffer (point-max))
                         buffer nil body-width))))
    (dotimes (r content-height)
      (let ((entry (pop entries)) (index (+ header-rows r)))
        ;; A row can still hold text when its cache entry is gone.
        (unless (and (not fresh-matrix-p) (null entry) (null (aref cache index))
                     (null eob-prefix)
                     (eql (emacs-redisplay-glyph-row-used (aref rows index)) 0)
                     (null (emacs-redisplay-glyph-row-start-pos (aref rows index))))
	  (let* ((vec (or (car entry) eob-prefix []))
	         (resolved-levels nil)
		 (row (aref rows (+ header-rows r)))
		 (old-hash (emacs-redisplay-glyph-row-hash row))
		 (row-start (nth 1 entry)) (row-end (nth 2 entry))
		 (relative-numbers-p (eq numbers 'relative))
		 (number-columns (if relative-numbers-p (or (nth 9 entry) 0) 0))
		 (body-glyphs (if (> number-columns 0)
                                  (cl-subseq vec number-columns) vec))
		 (key (and entry (or (nth 4 entry)
                                     (emacs-redisplay--row-input-key
                                      body-glyphs row-start))))
                 (current-key (aref cache (+ header-rows r)))
		 (reuse-state (and (or relative-numbers-p shift-owned)
                                   key (not (equal key current-key))
                                   (hash-table-p row-state-by-key)
                                   (gethash key row-state-by-key)))
	         (state-columns
	          (and reuse-state (> (length reuse-state) 12)
	               (aref reuse-state 12)
	               (aref (aref reuse-state 12) 0)))
		 (reuse-layout-ok
		  (and (or relative-numbers-p shift-owned)
		       (or (equal key current-key)
		           (and reuse-state
		                (emacs-redisplay--glyph-row-state-layout-compatible-p
		                 reuse-state entry body-glyphs bidi-enabled)))))
		 (reuse (and entry (not fresh-matrix-p)
	                     (if relative-numbers-p
	                         (and (or (equal key current-key) reuse-state)
	                              reuse-layout-ok
	                              (= number-columns
	                                 (or state-columns
	                                     (emacs-redisplay-glyph-row-number-columns
	                                      row))))
	                       (or (and (equal key current-key)
	                                (or (not numbers)
	                                    (emacs-redisplay--row-number-prefix-equal-p
	                                     row entry)))
	                           (and shift-owned reuse-state reuse-layout-ok)))))
	         (dir (if reuse
                          (if reuse-state (aref reuse-state 7)
                            (emacs-redisplay-glyph-row-direction row))
			(or (and (not bidi-enabled) 'left-to-right)
			    (nth 6 entry)
			    (emacs-redisplay--glyphs-base-direction vec)))))
            (when emacs-redisplay--trace-enabled
              (if reuse
                  (setq emacs-redisplay--trace-rows-reused
                        (1+ emacs-redisplay--trace-rows-reused))
                (setq emacs-redisplay--trace-rows-built
                      (1+ emacs-redisplay--trace-rows-built))))
            (when reuse
              (cond
               ((and reuse-state shift-owned)
                (let ((spare (and row-state-spares
                                  (gethash key row-state-spares))))
                  (if (null spare)
                      (remhash key row-state-by-key)
                    (puthash key (car spare) row-state-by-key)
                    (if (cdr spare)
                        (puthash key (cdr spare) row-state-spares)
                      (remhash key row-state-spares))))
                (emacs-redisplay--restore-glyph-row-state reuse-state row)
                (aset cache index key)
                (aset dirty index
                      (/= old-hash (emacs-redisplay-glyph-row-hash row))))
               (reuse-state
                (when (eq 'gutter-changed
                          (emacs-redisplay--restore-glyph-row-state-for-entry
                           reuse-state row entry numbers))
                  (aset dirty index t)))
	       (relative-numbers-p
                (when (eq 'gutter-changed
                          (emacs-redisplay--restore-glyph-row-state-for-entry
                           (emacs-redisplay--glyph-row-state row t)
                           row entry numbers))
                  (aset dirty index t)))))
            (when owned
              (let ((glyphs (emacs-redisplay-glyph-row-glyphs row)))
                (cond
                 ((not reuse)
                  (setf (emacs-redisplay-glyph-row-glyphs row)
                        (make-vector (length glyphs) nil)))
                 ((gethash glyphs owned)
                  (setf (emacs-redisplay-glyph-row-glyphs row)
                        (copy-sequence glyphs))))))
            (if reuse
		(when row-start
		  (emacs-redisplay--shift-row-positions
		   row (- row-start (or (emacs-redisplay-glyph-row-start-pos row) row-start))
		   row-start row-end))
              ;; A populated row is filled completely below; only a formerly
              ;; populated, now empty row needs a separate clear pass.  Rows
              ;; that count as fresh can still hold text when the window's
              ;; whole matrix is built again.
              (unless (or entry eob-prefix
                          (and fresh-matrix-p
                               (null (emacs-redisplay-glyph-row-start-pos row))
                               (eql (emacs-redisplay-glyph-row-used row) 0)))
		(emacs-redisplay--clear-row row)
                (when numbers (emacs-redisplay--clear-line-number-row-state row)))
              (when (or entry eob-prefix)
		(let ((ordered (if bidi-enabled
				   (emacs-redisplay--bidi-reorder-glyphs-with-levels
				    vec (if (eq dir 'right-to-left) 1 0))
				 (cons vec nil))))
		  (setq vec (car ordered)
			resolved-levels
			(and bidi-enabled
			     (emacs-redisplay--bidi-levels-for-glyphs
			      vec (if (eq dir 'right-to-left)
				      (vconcat (reverse (append (cdr ordered) nil)))
				    (cdr ordered))))))
		(when (eq dir 'right-to-left)
		  (setq vec (emacs-redisplay--right-align-glyphs vec body-width)))
		(emacs-redisplay--fill-row row vec width row-start row-end)
                (when numbers
                  (emacs-redisplay--record-line-number-row-state
                   row (nth 9 entry) (nth 10 entry) (nth 11 entry) (nth 12 entry)))
		(setf (emacs-redisplay-glyph-row-pos-delta row) (or (nth 5 entry) 0)
		      (emacs-redisplay-glyph-row-resolved-levels row) resolved-levels))
              (aset cache (+ header-rows r) key))
            (unless reuse
              (setf (emacs-redisplay-glyph-row-continuation-p row) (nth 3 entry)
                    (emacs-redisplay-glyph-row-direction row) dir
                    (emacs-redisplay-glyph-row-pixel-height row)
                    (and emacs-redisplay--pixel-variable-row-height-p
                         (emacs-redisplay--glyph-vector-pixel-height
                          vec (emacs-frame-frame-char-height)))
                    (emacs-redisplay-glyph-row-left-truncated-p row) (nth 7 entry)
                    (emacs-redisplay-glyph-row-right-truncated-p row) (nth 8 entry)
                    (emacs-redisplay-glyph-row-hash row)
                    (logxor (emacs-redisplay-glyph-row-hash row)
                            (if (nth 7 entry) #x40000000 0)
                            (if (nth 8 entry) #x80000000 0)))
              (aset dirty index (or fresh-matrix-p
                                    (/= old-hash (emacs-redisplay-glyph-row-hash row)))))
            (when owned
              (puthash (emacs-redisplay-glyph-row-glyphs row) t owned))))))
    (when mode-p
      (let* ((r (1- height)) (row (aref rows r)) (old-hash (emacs-redisplay-glyph-row-hash row))
             (spans (car (aref new-fp 23)))
             (face (if (eq window (emacs-window-selected-window)) 'mode-line 'mode-line-inactive))
             (key (list :mode spans face emacs-redisplay--line-face-generation)))
        (when numbers (emacs-redisplay--clear-line-number-row-state row))
        (unless (and (not fresh-matrix-p) (equal key (aref cache r)))
          (emacs-redisplay--fill-row row
                                     (emacs-redisplay--cached-format-line-glyphs
                                      (emacs-redisplay--mode-line-format buffer window) buffer footer-width face spans)
                                     width nil nil)
          (aset cache r key)
          (setf (emacs-redisplay-glyph-row-pixel-height row) nil)
          (aset dirty r (or fresh-matrix-p (/= old-hash (emacs-redisplay-glyph-row-hash row)))))))
    (when tab
      (let ((row (aref rows 0)))
        (when numbers (emacs-redisplay--clear-line-number-row-state row))
        (unless (and (not fresh-matrix-p) (equal tab-key (aref cache 0))
                     (equal tab-height (emacs-redisplay-glyph-row-pixel-height row)))
          (emacs-redisplay--fill-row row tab-glyphs width nil nil)
          (aset cache 0 tab-key)
          (setf (emacs-redisplay-glyph-row-pixel-height row) tab-height)
          (aset dirty 0 t))))
    (when header-p
      (let* ((row (aref rows header-index)) (old-hash (emacs-redisplay-glyph-row-hash row))
             (spans (cadr (aref new-fp 23)))
             (key (list :header spans emacs-redisplay--line-face-generation)))
        (when numbers (emacs-redisplay--clear-line-number-row-state row))
        (unless (and (not fresh-matrix-p) (equal key (aref cache header-index)))
          (emacs-redisplay--fill-row row
                                     (emacs-redisplay--cached-format-line-glyphs
                                      (emacs-redisplay--header-line-format buffer window) buffer footer-width
                                      'header-line spans)
                                     width nil nil)
          (aset cache header-index key)
          (setf (emacs-redisplay-glyph-row-pixel-height row) nil)
          (aset dirty header-index (or fresh-matrix-p (/= old-hash (emacs-redisplay-glyph-row-hash row)))))))
    (when divider
      (dotimes (r height)
	(let ((row (aref rows r)))
          (when divider
            (aset (emacs-redisplay-glyph-row-glyphs row) (1- width)
                  (emacs-redisplay--mint-glyph
                   :char ?| :width 1 :face 'vertical-border
                   :realized-face (emacs-redisplay-realize-face 'vertical-border)))
            (setf (emacs-redisplay-glyph-row-used row) width
                  (emacs-redisplay-glyph-row-hash row)
                  (emacs-redisplay--row-hash (emacs-redisplay-glyph-row-glyphs row))))
          (aset dirty r (or fresh-matrix-p
                            (/= (nth r old-hashes) (emacs-redisplay-glyph-row-hash row)))))))
    (when (or tab emacs-redisplay--pixel-variable-row-height-p
              (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))
      (let ((previous (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))
            (offsets (and (or tab emacs-redisplay--pixel-variable-row-height-p)
                          (emacs-redisplay--matrix-pixel-row-offsets
                           matrix (emacs-frame-frame-char-height)))))
        (setf (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix) offsets)
        ;; A row whose text is unchanged still has to be painted again when
        ;; a line above it changed height, or its old pixels stay on screen.
        (unless (equal previous offsets)
          (dotimes (r (length dirty))
            (unless (= (if (and previous (< r (length previous)))
                           (aref previous r)
                         0)
                       (if offsets (aref offsets r) 0))
              (aset dirty r t))))))
    ;; Building rows can finish font-lock work and realize faces, both of
    ;; which change fingerprint inputs after the initial snapshot.  Keep the
    ;; matrix fingerprint in sync with the completed layout so the next
    ;; point-only redisplay can take the cursor path.
    (let ((final-fingerprint
           (emacs-redisplay--snapshot-fingerprint
            window buffer width height t)))
      (aset final-fingerprint 23 (aref new-fp 23))
      (aset final-fingerprint 48 tab)
      (dotimes (index (length new-fp))
        (aset new-fp index (aref final-fingerprint index)))
      (aset new-fp 23 (aref final-fingerprint 23)))
    (setf (emacs-redisplay-glyph-matrix-cursor matrix)
          (emacs-redisplay--cursor-for-point matrix point)
          (emacs-redisplay-glyph-matrix-fingerprint matrix) new-fp)
    (emacs-redisplay--remember-visible-text-faces window matrix)
    matrix))

(defun emacs-redisplay--row-ends-at-position-p (row position)
  "Whether ROW ends with a drawn glyph anchored at POSITION."
  (let* ((used (emacs-redisplay-glyph-row-used row))
         (glyph (and (> used 0)
                     (aref (emacs-redisplay-glyph-row-glyphs row) (1- used)))))
    (and glyph (eql position (emacs-redisplay--effective-buf-pos row glyph)))))

(defun emacs-redisplay--point-below-row-p (row point buffer)
  "Whether POINT, found in ROW of BUFFER, belongs to the row after it.
That is so when a visible newline ends ROW just before POINT."
  (let ((start (emacs-redisplay-glyph-row-start-pos row)))
    (and (eql point (emacs-redisplay-glyph-row-end-pos row))
         (integerp start) (< start point)
         (bufferp buffer) (buffer-live-p buffer)
         (with-current-buffer buffer
           (and (<= (point-min) start) (<= point (point-max))
                (eq (char-before point) ?\n)
                (not (invisible-p (1- point))))))))

(defun emacs-redisplay--overlay-string-glyph-p (glyph)
  "Whether GLYPH comes from a before-string or an after-string."
  (memq (emacs-redisplay--glyph-slot glyph display-spec)
        '(overlay-string overlay-cursor)))

(defun emacs-redisplay--skip-overlay-strings (row column point)
  "Return the column in ROW that shows POINT when COLUMN starts a string.
Point belongs after the overlay strings at its position.  Where no character
follows them, a `cursor' property in a string takes the cursor instead."
  (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
         (used (emacs-redisplay-glyph-row-used row))
         (glyph (and (< column used) (aref glyphs column))))
    (if (not (and glyph (emacs-redisplay--overlay-string-glyph-p glyph)
                  (eql (emacs-redisplay--effective-buf-pos row glyph) point)))
        column
      (let ((index column) (marked nil))
        (while (and glyph (emacs-redisplay--overlay-string-glyph-p glyph)
                    (eql (emacs-redisplay--effective-buf-pos row glyph) point))
          (when (and (null marked)
                     (eq (emacs-redisplay--glyph-slot glyph display-spec)
                         'overlay-cursor))
            (setq marked index))
          ;; The slot after a wide glyph is its second half.
          (setq index (+ index (if (and (> (emacs-redisplay-glyph-width glyph) 1)
                                        (< (1+ index) used)
                                        (null (aref glyphs (1+ index))))
                                   2 1))
                glyph (and (< index used) (aref glyphs index))))
        (if (and marked (not emacs-redisplay--ignore-cursor-property)
                 (not (and glyph
                           (eql (emacs-redisplay--effective-buf-pos row glyph)
                                point)
                           (/= (emacs-redisplay-glyph-char glyph) ?\n))))
            marked
          index)))))

(defun emacs-redisplay--display-string-cursor (row column point &optional window)
  "Return the column of ROW that shows POINT when COLUMN starts a display string.
A `display' property string that replaces the text at POINT shows the
cursor on its first character, unless one of its characters has a
`cursor' property: as in GNU, that character takes the cursor.  The
property is read from WINDOW's buffer: a row kept because its glyphs look
the same may hold an older string without it."
  (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
         (used (emacs-redisplay-glyph-row-used row))
         (glyph (and (< column used) (aref glyphs column)))
         (spec (and glyph (emacs-redisplay--glyph-slot glyph display-spec))))
    (if (not (and (stringp spec)
                  (not emacs-redisplay--ignore-cursor-property)
                  (eql (emacs-redisplay--effective-buf-pos row glyph) point)))
        column
      (let* ((buffer (and window (emacs-window-p window)
                          (emacs-window-window-buffer window)))
             (live (and (bufferp buffer) (buffer-live-p buffer)
                        (get-char-property point 'display buffer)))
             (source (if (and (stringp live) (string= live spec)) live spec))
             (marked (text-property-not-all 0 (length source) 'cursor nil source))
             (index column))
        (when marked
          (while (and (> marked 0) (< index used))
            (let ((next (+ index (if (and (> (emacs-redisplay-glyph-width
                                              (aref glyphs index))
                                             1)
                                          (< (1+ index) used)
                                          (null (aref glyphs (1+ index))))
                                     2 1))))
              (if (and (< next used) (aref glyphs next)
                       (eq (emacs-redisplay--glyph-slot (aref glyphs next)
                                                        display-spec)
                           spec))
                  (setq index next marked (1- marked))
                (setq marked 0)))))
        index))))

(defun emacs-redisplay--end-strings-cursor (row used point)
  "Return the column of ROW that shows POINT at the row's end, USED.
Overlay strings at POINT that end the row come before the cursor, unless
one of their characters has a `cursor' property: that character takes it."
  (let ((glyphs (emacs-redisplay-glyph-row-glyphs row)) (start used) glyph)
    (while (and (> start 0)
                (setq glyph (aref glyphs (1- start)))
                (emacs-redisplay--overlay-string-glyph-p glyph)
                (eql (emacs-redisplay--effective-buf-pos row glyph) point))
      (setq start (1- start)))
    (if (< start used)
        (emacs-redisplay--skip-overlay-strings row start point)
      used)))

(defun emacs-redisplay--cursor-for-point (matrix point &optional hint)
  "Return (ROW . COL) in MATRIX corresponding to buffer POINT, or nil.
HINT, when non-nil, is a row index near the answer.  Row positions never
decrease, so rows above one that starts before POINT cannot contain it."
  (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
         (h (emacs-redisplay-glyph-matrix-height matrix))
         (inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
         (fingerprint (emacs-redisplay-glyph-matrix-fingerprint matrix))
         (xcb (or emacs-redisplay--xcb-window-p
                  (and (> (length fingerprint) 26) (aref fingerprint 26))))
         (first (if (and (integerp hint) (< -1 hint h)) hint 0))
         (found nil))
    (while (and (> first 0)
                (let ((start (emacs-redisplay-glyph-row-start-pos (aref rows first))))
                  (not (and start (< start point)))))
      (setq first (1- first)))
    (catch 'done
      (dotimes (offset (- h first))
        (let* ((r (+ first offset))
               (row (aref rows r))
               (s (emacs-redisplay-glyph-row-start-pos row))
               (e (emacs-redisplay-glyph-row-end-pos row))
               ;; Several glyphs for one source character can straddle a
               ;; wrap. Point belongs to the first row containing that glyph.
               (split-at-point
                (and xcb (eql e point) (< (1+ r) h)
                     (eql point (emacs-redisplay-glyph-row-start-pos (aref rows (1+ r))))
                     (emacs-redisplay--row-ends-at-position-p row point))))
          (when (and s e (<= s point)
                     (or (< point e)
                         (and (= point e)
                              (or split-at-point
                                  (not (and (< (1+ r) h)
                                            (equal point (emacs-redisplay-glyph-row-start-pos
                                                          (aref rows (1+ r))))))))))
            (let* ((vec (emacs-redisplay-glyph-row-glyphs row))
                   (used (emacs-redisplay-glyph-row-used row))
                   (dir (emacs-redisplay-glyph-row-direction row)))
              ;; Independent source rows have no EOF overlay glyphs. The
              ;; ordinary LTR scan would reach USED when POINT equals END.
              (if (and (not (eq dir 'right-to-left)) (= point e)
                       (and inputs (eq (car (aref inputs r)) :source))
                       (not split-at-point))
                  (setq found (cons r (emacs-redisplay--end-strings-cursor
                                       row used point)))
                (if (eq dir 'right-to-left)
                  ;; RTL: POINT's glyph sits at its visual column; end-of-line
                  ;; sits just left of the visual-leftmost (logical-last) char.
                  (let ((col nil) (leftmost nil) (n (length vec)) (i 0))
                    (while (< i n)
                      (let* ((g (aref vec i))
                             (bp (and g (emacs-redisplay--effective-buf-pos
                                         row g))))
                        (when bp
                          (when (null leftmost) (setq leftmost i))
                          (when (and (null col) (= bp point)) (setq col i))))
                      (setq i (1+ i)))
                    (setq found
                          (cons r (or col
                                      (if leftmost (max 0 (1- leftmost)) 0)))))
                ;; LTR: first glyph at or past POINT (logical order).  A
                ;; plain row usually holds POINT's glyph at POINT - START;
                ;; positions there never decrease, so a lower predecessor
                ;; proves it is the first such glyph.  A typed character
                ;; leaves the row's glyph key in INPUTS instead of :source.
                (let* ((col 0)
                       (input (and inputs (aref inputs r)))
                       (guess (and (consp input)
                                   (or (eq (car input) :source)
                                       (not (keywordp (car input))))
                                   (- point s))))
                  ;; Hidden text makes POINT - START larger than the row has
                  ;; glyphs; only a scan finds the column then.
                  (when (and guess (>= guess used))
                    (setq guess nil))
                  (when guess
                    (let* ((g (aref vec guess))
                           (bp (and g (emacs-redisplay--effective-buf-pos row g)))
                           (before (and (> guess 0) (aref vec (1- guess))))
                           (before-bp (and before
                                           (emacs-redisplay--effective-buf-pos
                                            row before))))
                      (unless (and (eql bp point)
                                   (or (= guess 0)
                                       (and (integerp before-bp) (< before-bp point))))
                        (setq guess nil))))
                  (if guess
                      (setq col guess)
                  (catch 'col-done
                    (dotimes (i used)
                      (let* ((g (aref vec i))
                             (bp (and g (emacs-redisplay--effective-buf-pos
                                         row g))))
                        (when (and bp (>= bp point))
                          (setq col i)
                          (throw 'col-done nil))
                        (setq col (1+ i))))))
                  (setq found
                        (cons r (emacs-redisplay--display-string-cursor
                                 row (emacs-redisplay--skip-overlay-strings
                                      row (emacs-redisplay--before-ellipsis
                                           row col point
                                           (emacs-redisplay-glyph-matrix-window
                                            matrix))
                                      point)
                                 point
                                 (emacs-redisplay-glyph-matrix-window matrix))))))))
            (throw 'done nil)))))
    (and found
         (not (emacs-redisplay--point-below-row-p
               (aref rows (car found)) point
               (and (vectorp fingerprint) (> (length fingerprint) 0)
                    (aref fingerprint 0))))
         found)))

;;;###autoload
(defun emacs-redisplay-redisplay (handle &optional _frame)
  "Run a redisplay pass over every live window.
FRAME is accepted for API compatibility (Phase 1 has a single implicit
frame) and currently ignored.  Returns the count of windows redisplayed."
  (emacs-redisplay--check-handle handle)
  (emacs-redisplay--resize-mini-window-before-display)
  (let ((count 0))
    (dolist (w (emacs-window-window-list))
      (when (and (emacs-window-p w) (emacs-window-leaf-p w))
        (emacs-redisplay-redisplay-window handle w)
        (setq count (1+ count))))
    (emacs-redisplay--log "redisplay handle=%S windows=%d"
                          (emacs-redisplay-handle-id handle) count)
    count))

;;;###autoload
(defun emacs-redisplay-redraw-display (handle &optional frame)
  "Force a full-display redraw under HANDLE.
FRAME is accepted for API compatibility and passed through to
`emacs-redisplay-redisplay'.  Returns the count of windows redisplayed."
  (emacs-redisplay--check-handle handle)
  (emacs-redisplay-mark-frame-dirty handle frame)
  (emacs-redisplay-redisplay handle frame))

;;;###autoload
(defun emacs-redisplay-force-mode-line-update (handle &optional all window)
  "Invalidate mode-line display state under HANDLE.
When ALL is non-nil, invalidate every cached window matrix.  Otherwise
invalidate WINDOW, defaulting to the selected window.  The Phase 3 MVP
stores the mode-line as the final row of the window matrix, so cache
invalidation is enough to force the next redisplay+flush to repaint it."
  (emacs-redisplay--check-handle handle)
  (cond
   (all
    (emacs-redisplay-mark-frame-dirty handle))
   (t
    (emacs-redisplay-mark-window-dirty
     handle (or window (emacs-window-selected-window))))))

;;; C. dirty tracking

;;;###autoload
(defun emacs-redisplay-mark-window-dirty (handle window)
  "Invalidate WINDOW's cached glyph-matrix under HANDLE.
The next call to `emacs-redisplay-redisplay-window' will rebuild from
scratch.  Returns t if a cached entry was dropped, nil otherwise."
  (emacs-redisplay--check-handle handle)
  (let* ((key (emacs-redisplay--cache-key window))
         (cache (emacs-redisplay-handle-window-cache handle))
         (cell (assq key cache))
         (generation (emacs-window-window-parameter
                      window 'emacs-redisplay-mode-line-generation)))
    (emacs-window-set-window-parameter
     window 'emacs-redisplay-mode-line-generation
     (1+ (if (integerp generation) generation 0)))
    (cond
     (cell
      (setf (emacs-redisplay-handle-window-cache handle)
            (assq-delete-all key cache))
      (emacs-redisplay--log "mark-window-dirty handle=%S w=%S"
                            (emacs-redisplay-handle-id handle) key)
      t)
     (t nil))))

;;;###autoload
(defun emacs-redisplay-mark-frame-dirty (handle &optional _frame)
  "Drop every cached glyph-matrix on HANDLE (frame-wide invalidation).
Returns the number of cache entries cleared."
  (emacs-redisplay--check-handle handle)
  (let ((n (length (emacs-redisplay-handle-window-cache handle))))
    (setf (emacs-redisplay-handle-window-cache handle) nil)
    (emacs-redisplay--log "mark-frame-dirty handle=%S cleared=%d"
                          (emacs-redisplay-handle-id handle) n)
    n))

;;; B (cont.).  flush + cursor

(defun emacs-redisplay--glyph-output-string (g)
  "Painting text for glyph G: its char plus any composition (combining) chars.
A nil glyph (an empty / continuation cell) renders as a single space.  The
combining chars carry no extra column — the terminal composes them over the
base char — so the column accounting in `emacs-redisplay--row-text-segments'
stays correct."
  (if (null g)
      " "
    (let ((comp (emacs-redisplay-glyph-composition g)))
      (if comp
          (concat (string (emacs-redisplay-glyph-char g))
                  (apply #'string comp))
        (string (emacs-redisplay-glyph-char g))))))

(defun emacs-redisplay--row-text-segments (row width)
  "Return a list of (COL TEXT FACE) painting segments for ROW.
Adjacent glyphs sharing the same realized face are batched into a
single segment so the backend `canvas-draw-text' call count stays low.
The FACE element of each tuple is the *realized* SGR-ready alist (=
Phase 3.B.1 face-realize MVP output) — not the raw spec — so the
  backend can emit the correct SGR escape directly without a per-segment
  realize call.  When `realized-face' is nil we fall back to the raw
  `face' slot for back-compat with overlays carrying spec the realizer
  does not know how to translate."
  (let* ((vec (emacs-redisplay-glyph-row-glyphs row))
         (used (max 0 (emacs-redisplay-glyph-row-used row)))
         (n (min width (length vec) used))
         (segments nil)
         (col 0))
    (cl-flet ((paint-face (g)
                (and g (or (emacs-redisplay-glyph-realized-face g)
                           (emacs-redisplay-glyph-face g))))
              (cell-stride (g)
                (if g (max 1 (emacs-redisplay-glyph-width g)) 1)))
             (while (< col n)
               (let* ((g (aref vec col))
                      (face (paint-face g))
                      (start col)
                      (text (emacs-redisplay--glyph-output-string g)))
                 (setq col (+ col (cell-stride g)))
                 (while (and (< col n)
                             (equal face (paint-face (aref vec col))))
                   (let ((next (aref vec col)))
                     (setq text (concat text
                                        (emacs-redisplay--glyph-output-string
                                         next)))
                     (setq col (+ col (cell-stride next)))))
                 (push (list start text face) segments))))
    (nreverse segments)))

(defvar emacs-redisplay--flush-hash-cache (make-hash-table :test 'eq)
  "Per-glyph-matrix vector of row hashes last emitted by flush-frame.")

(defun emacs-redisplay--flush-hash-vector (matrix height)
  "Return MATRIX's flush-hash vector, resizing it to HEIGHT as needed."
  (let ((vec (gethash matrix emacs-redisplay--flush-hash-cache)))
    (unless (and (vectorp vec) (= (length vec) height))
      (setq vec (make-vector height nil))
      (puthash matrix vec emacs-redisplay--flush-hash-cache))
    vec))

(defun emacs-redisplay--echo-rows (text width height)
  "Return HEIGHT screen rows of WIDTH columns showing TEXT in the echo area.
A line longer than WIDTH continues on the next row, marked with `\\'."
  (let (rows)
    (dolist (line (split-string text "\n"))
      (while (> (string-width line) width)
        (let ((head (truncate-string-to-width line (1- width))))
          (push (concat (truncate-string-to-width head (1- width) nil ?\s) "\\")
                rows)
          (setq line (substring line (length head)))))
      (push (truncate-string-to-width line width nil ?\s) rows))
    (setq rows (nreverse rows))
    (let (out)
      (dotimes (_ height)
        (push (or (pop rows) (make-string width ?\s)) out))
      (nreverse out))))

;;;###autoload
(defun emacs-redisplay-flush-frame (handle frame)
  "Push every dirty cached row onto FRAME via the bound backend.
HANDLE must have been initialised with a backend; otherwise the call
is a no-op returning 0.  Returns the total segment count emitted."
  (emacs-redisplay--check-handle handle)
  (let ((backend (emacs-redisplay-handle-backend handle))
        (emitted 0))
    (cond
     ((null backend) 0)
     (t
      (let* ((edges-cache (make-hash-table :test 'eq))
             (windows
              (cl-remove-if-not
               (lambda (w) (and (emacs-window-p w)
                                (emacs-window-leaf-p w)))
               (emacs-window-window-list))))
        (dolist (w windows)
          (let ((m (emacs-redisplay--get-matrix handle w)))
            (when m
              (let* ((edges (or (gethash w edges-cache)
                                (puthash w (emacs-window-window-edges w)
                                         edges-cache)))
                     (left (nth 0 edges))
                     (top  (nth 1 edges))
                     (h    (emacs-redisplay-glyph-matrix-height m))
                     (width (emacs-redisplay-glyph-matrix-width  m))
                     (rows  (emacs-redisplay-glyph-matrix-rows   m))
                     (dirty (emacs-redisplay-glyph-matrix-dirty-set m))
                     (flush-hashes
                      (emacs-redisplay--flush-hash-vector m h)))
                (dotimes (r h)
                  ;; A rebuild before this flush resets the dirty bits of the
                  ;; one before it, so the hash of the shown row decides.
                  (let ((row (aref rows r)))
                    (when (or (aref dirty r)
                              (not (equal (aref flush-hashes r)
                                          (emacs-redisplay-glyph-row-hash row))))
                      (unless (equal (aref flush-hashes r)
                                     (emacs-redisplay-glyph-row-hash row))
                        ;; Paint a clearing space band first to ensure
                        ;; trailing area is wiped (= MVP full repaint).
                        (emacs-tui-backend-canvas-draw-text
                         backend frame (+ top r) left
                         (make-string width ?\s) nil)
                        (dolist (seg (emacs-redisplay--row-text-segments
                                      row width))
                          (let ((c (nth 0 seg))
                                (txt (nth 1 seg))
                                (face (nth 2 seg)))
                            (emacs-tui-backend-canvas-draw-text
                             backend frame (+ top r) (+ left c) txt face)
                            (setq emitted (1+ emitted))))
                        (aset flush-hashes r
                              (emacs-redisplay-glyph-row-hash row)))
                      (aset dirty r nil))))))))
        (when (fboundp 'emacs-cc-menu-1--paint-menu-bar)
          (emacs-cc-menu-1--paint-menu-bar))
        ;; The detached echo area belongs to shared redisplay as well.
        (when (and (not noninteractive)
                   (boundp 'emacs-special-buffers-echo-message))
          (let* ((width (emacs-tui-backend-frame-width frame))
                 (mini (and (boundp 'emacs-minibuffer--window)
                            emacs-minibuffer--window))
                 (height (if (emacs-window-p mini)
                             (max 1 (emacs-window-total-lines mini))
                           1))
                 (row (- (emacs-tui-backend-frame-height frame) height)))
            (dolist (text (emacs-redisplay--echo-rows
                           (or emacs-special-buffers-echo-message "")
                           width height))
              (emacs-tui-backend-canvas-draw-text
               backend frame row 0 text nil)
              (setq row (1+ row)))))
        ;; Drive the backend's own batching pass.
        (emacs-tui-backend-canvas-flush backend frame))
      emitted))))

;;;###autoload
(defun emacs-redisplay-set-cursor (handle frame &optional window)
  "Park the backend cursor at WINDOW's window-point.
WINDOW defaults to the selected window.  Resolves the (ROW . COL) via
the cached glyph-matrix; falls back to the window's edges + (0, 0) if
no matrix has been built yet.  Returns the backend cursor cell, or
nil if no backend is bound."
  (emacs-redisplay--check-handle handle)
  (let ((backend (emacs-redisplay-handle-backend handle)))
    (when backend
      (let* ((w (or window (emacs-window-selected-window)))
             (edges (emacs-window-window-edges w))
             (left (nth 0 edges))
             (top  (nth 1 edges))
             (m (emacs-redisplay--get-matrix handle w))
             (cursor (and m (emacs-redisplay-glyph-matrix-cursor m)))
             (r (+ top (or (and cursor (car cursor)) 0)))
             (c (+ left (or (and cursor (cdr cursor)) 0))))
        (emacs-tui-backend-cursor-show backend frame r c)))))

;;; --- diff-redraw cache (Phase 3.B.5) ---------------------------------------

;;;###autoload
(defun emacs-redisplay-flush-hash-clear (&optional matrix)
  "Drop the row-hash cache used by `emacs-redisplay-flush-frame'.

When MATRIX is non-nil, clear only that glyph-matrix entry.  Otherwise
clear the whole flush-hash cache.  Returns nil."
  (if matrix
      (remhash matrix emacs-redisplay--flush-hash-cache)
    (clrhash emacs-redisplay--flush-hash-cache))
  nil)

(defun emacs-redisplay-core-initial-paint (handle frame)
  "Compatibility wrapper for the lightweight core initial-paint API.
The full redisplay engine satisfies the same contract by rendering the
selected window once and emitting one observable row write."
  (let* ((window (emacs-window-selected-window))
         (matrix (and window (emacs-redisplay-redisplay-window handle window)))
         (edges (and window (emacs-window-window-edges window)))
         (height (and window (emacs-window-window-height window)))
         (rows (and matrix (emacs-redisplay-glyph-matrix-rows matrix)))
         (row-idx (and height rows (max 0 (1- (min height (length rows))))))
         (row (and row-idx rows (aref rows row-idx)))
         (text (and row (emacs-redisplay-glyph-row-text row))))
    (when (and text
               edges
               (fboundp 'emacs-tui-backend--emit)
               (fboundp 'emacs-tui-backend--cup))
      (emacs-tui-backend--emit
       (concat (emacs-tui-backend--cup
                (+ (nth 1 edges) row-idx)
                (nth 0 edges))
               text))))
  (emacs-redisplay-flush-frame handle frame)
  t)

;;;; --- current-handle slot -------------------------------------------

(defvar emacs-redisplay--current-handle nil
  "Active redisplay handle for unprefixed trigger functions.
Set via `emacs-redisplay-set-current-handle'; nil means no
trigger fires (= early bootstrap or after shutdown).")

(defun emacs-redisplay-set-current-handle (handle)
  "Bind the substrate's current redisplay handle to HANDLE.

HANDLE must satisfy `emacs-redisplay-handlep' or be nil.  Returns
HANDLE.  After this call, the unprefixed trigger functions
(`force-mode-line-update' etc.) will operate on HANDLE."
  (cond
   ((null handle)
    (setq emacs-redisplay--current-handle nil))
   ((emacs-redisplay-handlep handle)
    (setq emacs-redisplay--current-handle handle))
   (t (signal 'emacs-redisplay-bad-handle (list handle))))
  handle)

(defun emacs-redisplay-current-handle ()
  "Return the currently-bound redisplay handle, or nil."
  emacs-redisplay--current-handle)

(provide 'emacs-redisplay)
(when (fboundp 'nelisp--repr) (require 'emacs-redisplay-builtins))

(defconst emacs-redisplay--hot-path-functions
  '(emacs-cc-window-6--check
    emacs-cc-window-6--window
    emacs-cc-window-3--quit-buffer-p
    emacs-redisplay--try-xcb-cursor-move
    emacs-redisplay--xcb-cursor-line-spans
    emacs-redisplay--cursor-only-inputs-equal-p
    emacs-redisplay--cursor-only-line-spans
    emacs-redisplay--mode-line-point-values-equal-p
    emacs-redisplay--ensure-matrix
    emacs-redisplay--ml-percent
    emacs-redisplay--mode-line-point-codes
    emacs-redisplay--mode-line-point-codes-cached
    emacs-redisplay--mode-line-point-independent-eval-p
    emacs-redisplay--mode-line-point-values
    emacs-redisplay--buffer-substring
    emacs-redisplay--overlays-in
    emacs-redisplay--plain-source-p
    emacs-redisplay--ml-install-newline-tracking
    emacs-redisplay--ml-newline-before-change
    emacs-redisplay--ml-newline-after-change
    emacs-redisplay--ml-update-line-index-after-change
    emacs-redisplay--ml-count-newlines
    emacs-redisplay--ml-newlines-between
    emacs-redisplay--ml-line
    emacs-redisplay--ml-text-before-point
    emacs-redisplay--ml-column
    emacs-redisplay--ml-spans
    emacs-redisplay--ml-spans-walk
    emacs-redisplay--partial-width-window-p
    emacs-redisplay--truncate-partial-width-p
    emacs-redisplay--coding-mnemonic
    emacs-redisplay--ml-narrowed-p
    emacs-redisplay--ml-window-frame-p
    emacs-redisplay--shift-row-positions
    emacs-redisplay--snapshot-line-spans
    emacs-redisplay--mode-line-dynamic-cache-key
    emacs-redisplay--hidden-insert-only-p
    emacs-redisplay--visible-insert-line-spans-stable-p
    emacs-redisplay--visible-insert-empty-tail-p
    emacs-redisplay--row-hash-power-31
    emacs-redisplay--line-number-row-hash
    emacs-redisplay--refresh-cursor-only-numbered-rows
    nelisp-gui-pango--cursor-number-only-fast-path-p
    nelisp-gui-pango--cursor-number-compatible-damage-only-p
    nelisp-gui-pango--clear-cursor-number-damage
    nelisp-gui-pango--paint-cursor-number-only-rows
    nelisp-gui-pango--cursor-number-block-plan
    nelisp-gui-pango--paint-cursor-number-block
    nelisp-gui-pango--number-prefix-field
    nelisp-gui-pango--update-number-only-cache
    nelisp-gui-pango--cursor-cell-for-point
    nelisp-gui-pango--restore-old-cursor-cell
    nelisp-gui-pango-run
    nelisp-gui-pango--layout
    emacs-redisplay-glyph-row-line-number-value
    emacs-redisplay-glyph-row-line-number-position-offset
    emacs-redisplay-glyph-row-line-number-disabled-p
    emacs-redisplay--visible-row-insert-only-p
    emacs-redisplay--point-hidden-p
    emacs-redisplay-glyph-matrix
    emacs-redisplay-glyph-matrix-fingerprint
    emacs-redisplay-glyph-matrix-height
    emacs-redisplay-glyph-matrix-width
    emacs-redisplay-redisplay-window
    mode-line-eol-desc
    mode-line-frame-control
    mode-line-window-control)
  "Functions first reached on redisplay or the first edit after it.")

(defun emacs-redisplay--precompile-hot-path-functions ()
  "Ask the NeLisp FX compiler to compile loaded redisplay hot-path functions.
Compilation at load time avoids charging the first measured repaint or edit."
  (when (fboundp 'nelisp--fx-register)
    (dolist (function emacs-redisplay--hot-path-functions)
      (when (fboundp function)
        (condition-case nil
            (nelisp--fx-register function)
          (error nil)))))
  nil)

(when (fboundp 'nelisp--fx-register)
  (emacs-redisplay--precompile-hot-path-functions))

;;; emacs-redisplay.el ends here
