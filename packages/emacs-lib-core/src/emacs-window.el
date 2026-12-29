;;; emacs-window.el --- Emacs C window.c port on top of nelisp-emacs-compat  -*- lexical-binding: t; -*-

;; Phase 1 module 2/6 per nelisp-emacs Doc 01 (LOCKED v2).
;; Layer: nelisp-emacs (Layer 2 extension on top of NeLisp).
;; Namespace: `emacs-window-' so loading inside a host Emacs does NOT
;; shadow `selected-window', `split-window', `window-list', etc.
;;
;; Foundation contract:
;;   - `nelisp-emacs-compat' (T39 SHIPPED) provides the buffer struct
;;     (`nelisp-ec-buffer'), point/marker primitives.  Window tracks a
;;     `nelisp-ec-buffer' as its currently-displayed buffer.
;;   - `emacs-buffer' (Phase 1 module 1/6) is NOT required by this
;;     module; window-buffer references the underlying `nelisp-ec-buffer'
;;     directly.  This keeps emacs-window orthogonal to buffer-local
;;     extensions.
;;
;; Architecture:
;;   - A *window* is a node in the window tree.  Each node is either:
;;       - a *leaf* window (displays a buffer), or
;;       - a *split* window (an internal node with N child windows
;;         arranged horizontally [side-by-side] or vertically [stacked]).
;;   - The root of the tree is `emacs-window--root'.  Phase 1 has a
;;     single implicit "frame".  Phase 2 (`emacs-frame.el') will
;;     promote root to per-frame.
;;   - `emacs-window--selected' is the currently selected leaf window.
;;
;;   Side-table state lives entirely in the window struct itself; we do
;;   NOT extend `nelisp-ec-buffer' (= consistent with emacs-buffer.el).
;;
;; API surface (~28 public APIs across 5 categories):
;;
;;   A. window query  (10 APIs)
;;      selected-window / get-window / window-buffer / window-frame
;;      window-list / window-list-1 / next-window / previous-window
;;      get-buffer-window / get-buffer-window-list
;;      windowp
;;
;;   B. window split / delete  (8 APIs)
;;      split-window / split-window-vertically / split-window-horizontally
;;      delete-window / delete-other-windows / delete-windows-on
;;      one-window-p / balance-windows
;;
;;   C. window size / position  (6 APIs)
;;      window-width / window-height
;;      window-pixel-width / window-pixel-height
;;      window-start / window-end / window-point
;;      window-edges / window-resizable
;;
;;   D. window-local config  (6 APIs)
;;      set-window-buffer / set-window-point / set-window-start
;;      window-parameter / set-window-parameter
;;      window-configuration-p / current-window-configuration
;;      set-window-configuration
;;
;;   E. window selection  (3 APIs)
;;      select-window / save-selected-window (macro)
;;      with-selected-window (macro)
;;
;;   F. newer window helpers  (8 APIs, Phase 1 §4.3)
;;      split-window-below / split-window-right (Emacs 24+ aliases)
;;      other-window (cycle by N steps)
;;      window-live-p / window-valid-p (predicates)
;;      enlarge-window / shrink-window (resize)
;;      frame-selected-window (Phase 1 = selected-window)
;;
;; Non-goals (deferred per task spec):
;;   - frame integration               (= emacs-frame.el, Phase 1 mod 3/6)
;;   - minibuffer windows               (= emacs-minibuffer.el, mod 4/6)
;;   - redisplay / window-text-pixel-size accuracy (= Phase 11)
;;   - decorations: scroll-bar, fringe, header-line (= Phase 11)
;;   - dedicated windows + display-buffer/pop-to-buffer hooks (Phase 1.5)

;;; Code:

(require 'cl-lib)
(require 'nelisp-emacs-compat)

;;; Errors

(define-error 'emacs-window-error  "emacs-window error")
(define-error 'emacs-window-deleted "Window is deleted" 'emacs-window-error)
(define-error 'emacs-window-only    "Cannot delete sole window of frame"
  'emacs-window-error)
(define-error 'emacs-window-too-small
  "Window would be too small after split/resize" 'emacs-window-error)

;;; Tunables

(defconst emacs-window--default-cols  80
  "Default total-cols for the implicit root window.")
(defconst emacs-window--default-lines 24
  "Default total-lines for the implicit root window.")
(defconst emacs-window--min-cols  2
  "Minimum allowed window total-cols after split/resize.")
(defconst emacs-window--min-lines 1
  "Minimum allowed window total-lines after split/resize.")
(defconst emacs-window--pixel-col-px  8
  "Pseudo pixel-per-col multiplier (`window-pixel-width').")
(defconst emacs-window--pixel-line-px 16
  "Pseudo pixel-per-line multiplier (`window-pixel-height').")

;;; Window struct

(nelisp-ec--defstruct (emacs-window
               (:constructor emacs-window--make)
               (:copier      emacs-window--copy-shallow)
               (:predicate   emacs-window-p))
  "A node in the window tree.

Slots:
- ID            : monotonically increasing integer; useful for debugging.
- LEAF-P        : t = displays a buffer; nil = internal split node.
- BUFFER        : `nelisp-ec-buffer' shown in this leaf, or nil if split.
- POINT         : position cached for this leaf (an integer).
- START         : window-start position cached for this leaf.
- TOTAL-COLS    : total width in columns of this window.
- TOTAL-LINES   : total height in lines of this window.
- PARENT        : parent split node, or nil if root.
- DIRECTION     : for split nodes, the symbol `vertical' (children stacked
                  top-to-bottom) or `horizontal' (children side-by-side).
                  nil for leaves.
- CHILDREN      : for split nodes, an ordered list of child windows.  nil
                  for leaves.
- PARAMETERS    : alist of (KEY . VALUE) for `window-parameter'.
- DELETED-P     : t once window has been removed from its tree.
- DECORATION-COLS : columns of TOTAL-COLS taken by fringes and scroll bar;
                  a graphic layout sets them, elsewhere they are 0.
- PIXEL-BAND    : (TICK . BAND) cache of `window-pixel-left' and
                  `window-pixel-width', current while TICK is
                  `emacs-window--layout-tick'."
  (id           0)
  (leaf-p       t)
  (buffer       nil)
  (point        1)
  (start        1)
  (total-cols   emacs-window--default-cols)
  (total-lines  emacs-window--default-lines)
  (parent       nil)
  (direction    nil)
  (children     nil)
  (parameters   nil)
  (deleted-p    nil)
  (top-line     0)
  (use-time     0)
  (decoration-cols 0)
  (pixel-band      nil))

;;; Module state

;; Not reset: a cached value keeps its tick, and a tick is never reused.
(defvar emacs-redisplay--pixel-cell-width)

(defvar emacs-window--layout-tick 0
  "Count of changes to window or frame layout.
Every split, deletion, resize, configuration restore, frame layout and frame
parameter change adds one, so a value cached with the tick is current while
the tick is unchanged.")

(defsubst emacs-window--layout-changed ()
  "Record a change of window or frame layout."
  (setq emacs-window--layout-tick (1+ emacs-window--layout-tick)))

(defvar emacs-window--id-counter 0
  "Monotonically increasing window-id counter.")

(defvar emacs-window--use-time-counter 0
  "Clock advanced by recorded window selections.")

(defvar emacs-window--root nil
  "Root of the window tree for the implicit Phase 1 frame.")

(defvar emacs-window--selected nil
  "Currently selected window (a leaf).")

(defvar emacs-window--frame 'emacs-window--default-frame
  "Pseudo frame value returned by `window-frame' (Phase 1 placeholder).")

;;; Init / fresh-world helpers

(defun emacs-window--next-id ()
  (cl-incf emacs-window--id-counter))

(defun emacs-window--ensure-root ()
  "Ensure the implicit root window exists and is selected.

Returns the (single) leaf window of a freshly created tree, or the
existing selected window if a tree is already in place."
  (unless (and emacs-window--root
               (emacs-window-p emacs-window--root)
               (not (emacs-window-deleted-p emacs-window--root)))
    (let ((w (emacs-window--make
              :id          (emacs-window--next-id)
              :leaf-p      t
              :buffer      nil
              :total-cols  emacs-window--default-cols
              :total-lines emacs-window--default-lines
              :use-time (cl-incf emacs-window--use-time-counter))))
      (setq emacs-window--root     w
            emacs-window--selected w)))
  emacs-window--selected)

(defun emacs-window-reset ()
  "Tear down the tree so the next API call starts fresh.

Test-only convenience; not part of the public Emacs API surface."
  (setq emacs-window--id-counter 0
        emacs-window--root       nil
        emacs-window--selected   nil)
  nil)

;;; Internal sanity helpers

(defsubst emacs-window--check-live (win)
  (unless (emacs-window-p win)
    (signal 'wrong-type-argument (list 'window-live-p win)))
  (when (emacs-window-deleted-p win)
    (signal 'emacs-window-deleted (list win)))
  win)

(defsubst emacs-window--check-leaf (win)
  (emacs-window--check-live win)
  (unless (emacs-window-leaf-p win)
    (signal 'emacs-window-error
            (list "Operation requires a leaf window" win)))
  win)

(defun emacs-window--leaves-of (win)
  "Return the list of leaf descendants of WIN, in tree order."
  (if (emacs-window-leaf-p win)
      (list win)
    (apply #'append
           (mapcar #'emacs-window--leaves-of
                   (emacs-window-children win)))))

(defun emacs-window--all-leaves ()
  (when emacs-window--root
    (emacs-window--leaves-of emacs-window--root)))

(defun emacs-window--resize-tree (node cols lines)
  "Resize NODE and descendants, allocating changes by stable normal sizes."
  (let* ((vertical (eq (emacs-window-direction node) 'vertical))
         (total (if vertical lines cols))
         (children (emacs-window-children node))
         (sizes (mapcar (lambda (child)
                          (if vertical (emacs-window-total-lines child)
                            (emacs-window-total-cols child))) children))
         (state (cdr (assq 'emacs-window--normal-sizes
                           (emacs-window-parameters node))))
         (normals (and state (nth 1 state))))
    ;; A changed child sequence or externally edited geometry establishes a
    ;; fresh baseline.  EQ identity checks avoid traversing cyclic window structs.
    (unless (and state (= (length (car state)) (length children))
                 (cl-every #'identity (cl-mapcar #'eq (car state) children))
                 (equal (nth 2 state) sizes))
      (let ((sum (max 1 (apply #'+ sizes))))
        (setq normals (mapcar (lambda (size) (/ (float size) sum)) sizes))))
    (setf (emacs-window-total-cols node) cols
          (emacs-window-total-lines node) lines)
    (when children
      (let ((delta (- total (apply #'+ sizes)))
            (new-sizes (copy-sequence sizes))
            blocked)
        ;; Repeatedly assign one unit to the greatest deficit/surplus.
        ;; Scanning in tree order and replacing on ties gives the rightmost
        ;; child the same tie break as GNU's normal-size resize allocator.
        (while (and (/= delta 0) (not blocked))
          (let ((best -1) (best-score nil))
            (dotimes (i (length new-sizes))
              (let* ((size (nth i new-sizes))
                     (score (- (* (nth i normals) total) size)))
                (when (and (or (> delta 0)
                               (> size (if vertical emacs-window--min-lines
                                           emacs-window--min-cols)))
                           (or (null best-score)
                               (if (> delta 0) (>= score best-score) (>= (- score) best-score))))
                  (setq best i best-score (if (> delta 0) score (- score))))))
            (if (< best 0)
                (setq blocked t)
              (setcar (nthcdr best new-sizes)
                      (+ (nth best new-sizes) (if (> delta 0) 1 -1)))
              (setq delta (- delta (if (> delta 0) 1 -1))))))
        ;; If the requested size is below combined window minima, use
        ;; positive one-unit panes to conserve the actual parent geometry.
        (when (< delta 0)
          (while (and (< delta 0)
                      (let ((i (1- (length new-sizes))) found)
                        (while (and (>= i 0) (not found))
                          (if (> (nth i new-sizes) 1)
                              (setq found i)
                            (setq i (1- i))))
                        (when found
                          (setcar (nthcdr found new-sizes)
                                  (1- (nth found new-sizes)))
                          (setq delta (1+ delta))
                          t)))))
        (cl-mapc (lambda (child size)
                   (emacs-window--resize-tree child (if vertical cols size)
                                              (if vertical size lines)))
                 children new-sizes)
        (let ((entry (assq 'emacs-window--normal-sizes
                           (emacs-window-parameters node)))
              (value (list (copy-sequence children) normals new-sizes)))
          (if entry (setcdr entry value)
            (push (cons 'emacs-window--normal-sizes value)
                  (emacs-window-parameters node))))))))

(defun emacs-window--same-child-sequence-p (left right)
  (and (= (length left) (length right))
       (cl-every #'identity (cl-mapcar #'eq left right))))

(defun emacs-window--prepare-realized-widths (node char-width)
  "Prepare NODE's physical-width state before logical frame resizing."
  (let* ((children (emacs-window-children node))
         (state (emacs-window-window-parameter
                 node 'emacs-window--realized-width-state)))
    (when (and children (eq (emacs-window-direction node) 'horizontal))
      (let* ((sizes (mapcar #'emacs-window-total-cols children))
             (same-tree (and state
                             (eq (nth 5 state) 'horizontal)
                             (emacs-window--same-child-sequence-p
                              (car state) children)))
             (changed (or (not same-tree)
                          (not (equal (nth 3 state) sizes))))
             (weights (if (and same-tree (not changed))
                          (nth 1 state) sizes))
             (old-widths (if (and same-tree (not changed)
                                  (= (nth 4 state) char-width))
                             (nth 2 state)
                           (mapcar (lambda (size) (* size char-width)) sizes))))
        (emacs-window-set-window-parameter
         node 'emacs-window--realized-width-state
         (list (copy-sequence children) weights old-widths sizes
               char-width 'horizontal))))
    (dolist (child children)
      (emacs-window--prepare-realized-widths child char-width))))

(defun emacs-window--allocate-realized-widths (weights sizes total char-width)
  "Return SIZES adjusted to TOTAL physical pixels by persistent WEIGHTS."
  (let* ((weights (or weights sizes))
         (denominator (max 1 (apply #'+ weights)))
         (sizes (copy-sequence sizes))
         (delta (- total (apply #'+ sizes)))
         (minimum (* char-width emacs-window--min-cols))
         blocked)
    (while (and (/= delta 0) (not blocked))
      (let ((best -1) (best-score nil))
        (dotimes (i (length sizes))
          (let* ((size (nth i sizes))
                 (score (- (* (nth i weights) total)
                           (* denominator size))))
            (when (and (or (> delta 0) (> size minimum))
                       (or (null best-score)
                           (if (> delta 0) (>= score best-score)
                             (>= (- score) best-score))))
              (setq best i best-score (if (> delta 0) score (- score))))))
        (if (< best 0)
            (setq blocked t)
          (let* ((size (nth best sizes))
                 (step (if (> delta 0)
                           (min delta char-width)
                         (min (- delta) char-width (- size minimum)))))
            (setcar (nthcdr best sizes)
                    (+ size (if (> delta 0) step (- step))))
            (setq delta (- delta (if (> delta 0) step (- step))))))))
    ;; Below the combined minimum, keep all rectangles non-negative and
    ;; conserve the actual parent width, including fractional final pixels.
    (when (< delta 0)
      (let ((minimum (if (>= total (length sizes)) 1 0)))
        (while (< delta 0)
          (let ((i (1- (length sizes))) best)
            (while (and (>= i 0) (not best))
              (when (> (nth i sizes) minimum) (setq best i))
              (setq i (1- i)))
            (if (null best)
                (setq delta 0)
              (let ((step (min (- delta) (- (nth best sizes) minimum))))
                (setcar (nthcdr best sizes) (- (nth best sizes) step))
                (setq delta (+ delta step))))))))
    sizes))

(defun emacs-window--realize-pixel-widths (node width char-width)
  "Store NODE's realized pixel WIDTH and recursively allocate descendants."
  (setq width (max 0 width))
  (emacs-window-set-window-parameter
   node 'emacs-window--realized-pixel-width width)
  (let ((children (emacs-window-children node)))
    (when children
      (if (eq (emacs-window-direction node) 'horizontal)
          (let* ((state (emacs-window-window-parameter
                         node 'emacs-window--realized-width-state))
                 (weights (nth 1 state))
                 (sizes (emacs-window--allocate-realized-widths
                         weights (nth 2 state) width char-width))
                 (logical-sizes (mapcar #'emacs-window-total-cols children)))
            (emacs-window-set-window-parameter
             node 'emacs-window--realized-width-state
             (list (copy-sequence children) weights sizes logical-sizes
                   char-width 'horizontal))
            (cl-mapc (lambda (child child-width)
                       (emacs-window--realize-pixel-widths
                        child child-width char-width))
                     children sizes))
        (dolist (child children)
          (emacs-window--realize-pixel-widths child width char-width))))))

(defun emacs-window--realized-pixel-layout-valid-p (node)
  "Return non-nil if NODE's realized widths still match its logical tree."
  (let ((children (emacs-window-children node)))
    (and (numberp (emacs-window-window-parameter
                   node 'emacs-window--realized-pixel-width))
         (or (not (and children
                       (eq (emacs-window-direction node) 'horizontal)))
             (let ((state (emacs-window-window-parameter
                           node 'emacs-window--realized-width-state)))
               (and state (eq (nth 5 state) 'horizontal)
                    (emacs-window--same-child-sequence-p (car state) children)
                    (equal (nth 3 state)
                           (mapcar #'emacs-window-total-cols children)))))
         (cl-every #'emacs-window--realized-pixel-layout-valid-p children))))

(defun emacs-window-layout-frame
    (cols lines top &optional minibuffer-lines realized-width char-width)
  "Lay out the ordinary tree and detached minibuffer below TOP lines.
MINIBUFFER-LINES reserves its requested height, defaulting to one line.
REALIZED-WIDTH and CHAR-WIDTH optionally record physical split widths."
  (emacs-window--layout-changed)
  (emacs-window--ensure-root)
  (let ((mini-height (max 1 (min (1- lines) (or minibuffer-lines 1)))))
    (when (numberp realized-width)
      (emacs-window--prepare-realized-widths
       emacs-window--root (max 1 (or char-width 1))))
    (setf (emacs-window-top-line emacs-window--root) top)
    (emacs-window--resize-tree emacs-window--root cols (max 1 (- lines mini-height)))
    (if (numberp realized-width)
        (let ((char-width (max 1 (or char-width 1))))
          (emacs-window--realize-pixel-widths
           emacs-window--root realized-width char-width)
          (emacs-window-set-window-parameter
           emacs-window--root 'emacs-window--realized-layout
           (list realized-width char-width)))
      (emacs-window-set-window-parameter
       emacs-window--root 'emacs-window--realized-layout nil))
    (when (and (boundp 'emacs-minibuffer--window)
               (emacs-window-p emacs-minibuffer--window))
      (setf (emacs-window-total-cols emacs-minibuffer--window) cols
            (emacs-window-total-lines emacs-minibuffer--window) mini-height
            (emacs-window-top-line emacs-minibuffer--window) (+ top (- lines mini-height))))))

(defun emacs-window-resize-mini-window (requested-lines &optional exact)
  "Resize the detached minibuffer to REQUESTED-LINES when policy allows.
EXACT sets that height whatever the policy is.  The ordinary window tree
is relaid out only when the minibuffer height actually changes."
  (let ((mini (and (boundp 'emacs-minibuffer--window)
                   emacs-minibuffer--window)))
    (when (and (emacs-window-p mini) (emacs-window-leaf-p mini))
      (let* ((root (or emacs-window--root
                       (emacs-window--ensure-root)))
             (layout (and root (emacs-window-window-parameter
                                root 'emacs-window--realized-layout)))
             (lines (+ (emacs-window-total-lines root)
                       (emacs-window-total-lines mini)))
             (old (emacs-window-total-lines mini))
             (policy (and (boundp 'resize-mini-windows) resize-mini-windows))
             (wanted (cond (exact requested-lines)
                           ((not policy) old)
                           ((eq policy 'grow-only) (max old requested-lines))
                           (t requested-lines)))
             (wanted (max 1 (min (max 1 (1- lines)) wanted))))
        (when (/= wanted old)
          (emacs-window-layout-frame
           (emacs-window-total-cols root) lines
           (emacs-window-top-line root) wanted
           (car-safe layout) (cadr layout))
          t)))))

(defun emacs-window--root-window (window)
  "Return the topmost ancestor of WINDOW."
  (while (emacs-window-parent window)
    (setq window (emacs-window-parent window)))
  window)

(defun emacs-window-windowp (object)
  "Return t if OBJECT is a (live) window, nil otherwise.
Mirrors Emacs `windowp'."
  (and (emacs-window-p object)
       (not (emacs-window-deleted-p object))))

(defun emacs-window-selected-window ()
  "Return the currently selected window."
  (emacs-window--ensure-root)
  emacs-window--selected)

(defun emacs-window-get-window (&optional window)
  "Return WINDOW or the selected window if nil."
  (or window (emacs-window-selected-window)))

(defun emacs-window-window-buffer (&optional window)
  "Return the buffer displayed by WINDOW (selected window if nil).

Real Emacs guarantees every live window displays some buffer, and
callers rely on that invariant (e.g. Magit's `magit-get-mode-buffer'
maps `window-buffer' over `window-list' and passes each result straight
into `with-current-buffer').  This Phase-1 window model creates the
root window with an empty buffer slot and nothing ever assigns one
until `set-window-buffer' is called, so the raw slot can still be nil
here.  Lazily adopt the current buffer in that case (persisting it in
the slot so repeated reads stay stable), which matches what the
just-bootstrapped single-window session semantically shows anyway."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-leaf w)
    (or (emacs-window-buffer w)
        (let* ((current (and (fboundp 'current-buffer) (current-buffer)))
               ;; A reader with native buffers must keep that buffer family.
               ;; An unrelated ec-buffer cannot be selected by its native API.
               ;; Shared consumers can still assign their ec-buffer explicitly.
               (fallback (or (and (fboundp 'nelisp-buffer-p)
                                  (nelisp-buffer-p current) current)
                             (and (fboundp 'nelisp-ec-current-buffer)
                                  (nelisp-ec-current-buffer))
                             current)))
          (when fallback
            (emacs-window-set-window-buffer w fallback))
          fallback))))

(defun emacs-window-window-frame (&optional window)
  "Return the frame containing WINDOW.

Phase 1 returns the single implicit frame value (a constant symbol).
Phase 2 (`emacs-frame.el') will promote this to a real frame object."
  (emacs-window--check-live (emacs-window-get-window window))
  emacs-window--frame)

(defun emacs-window-window-list (&optional frame minibuf window)
  "Return live FRAME windows, starting from WINDOW or the selected window.
FRAME is implicit.  MINIBUF t includes the detached minibuffer, nil includes
it only while active, and other values exclude it.  Redisplay consumers need
this same view to render recursive readers without adding frontend layout."
  (ignore frame)
  (emacs-window--ensure-root)
  (let* ((mini (and (boundp 'emacs-minibuffer--window) emacs-minibuffer--window))
         (leaves (delq mini (emacs-window--all-leaves)))
         (include-mini (or (eq minibuf t)
                           (and (null minibuf)
                                (boundp 'emacs-minibuffer--depth)
                                (> emacs-minibuffer--depth 0))))
         (start (or window emacs-window--selected)))
    (when (and include-mini (emacs-window-window-live-p mini))
      (setq leaves (append leaves (list mini))))
    (if (or (null start) (not (memq start leaves)))
        leaves
      (let ((tail (memq start leaves)))
        (append tail (cl-subseq leaves 0 (- (length leaves) (length tail))))))))

(defun emacs-window-window-list-1 (&optional window _minibuf _all-frames)
  "Like `emacs-window-window-list' but always starts at WINDOW or selected.
MINIBUF and ALL-FRAMES are accepted for signature compatibility and
otherwise ignored in Phase 1."
  (emacs-window-window-list nil nil window))

(defun emacs-window-next-window (&optional window _minibuf _all-frames)
  "Return the next window after WINDOW in tree order.
Wraps around at the end."
  (emacs-window--ensure-root)
  (let* ((leaves (emacs-window--all-leaves))
         (cur    (or window emacs-window--selected))
         (tail   (memq cur leaves)))
    (cond
     ((null leaves) nil)
     ((null tail)   (car leaves))
     ((cdr tail)    (cadr tail))
     (t             (car leaves)))))

(defun emacs-window-previous-window (&optional window _minibuf _all-frames)
  "Return the previous window before WINDOW in tree order.
Wraps around at the beginning."
  (emacs-window--ensure-root)
  (let* ((leaves (emacs-window--all-leaves))
         (cur    (or window emacs-window--selected))
         (idx    (cl-position cur leaves)))
    (cond
     ((null leaves) nil)
     ((null idx)    (car (last leaves)))
     ((zerop idx)   (car (last leaves)))
     (t             (nth (1- idx) leaves)))))

(defun emacs-window-get-buffer-window (buffer-or-name &optional _all-frames)
  "Return the first window currently displaying BUFFER-OR-NAME, or nil."
  (let ((bufs (cond
               ((bufferp buffer-or-name)
                (list buffer-or-name))
               ((stringp buffer-or-name)
                (let ((b (cdr (assoc buffer-or-name nelisp-ec--buffers))))
                  (and b (list b))))
               (t nil))))
    (cl-loop for w in (emacs-window--all-leaves)
             when (memq (emacs-window-buffer w) bufs)
             return w)))

(defun emacs-window-get-buffer-window-list (buffer-or-name
                                            &optional _minibuf _all-frames)
  "Return the list of all windows displaying BUFFER-OR-NAME."
  (let ((bufs (if (nelisp-ec-buffer-p buffer-or-name)
                  (list buffer-or-name)
                (cl-remove-if-not
                 (lambda (b)
                   (and (nelisp-ec-buffer-p b)
                        (equal buffer-or-name
                               (nelisp-ec-buffer-name b))))
                 nelisp-ec--buffers))))
    (cl-loop for w in (emacs-window--all-leaves)
             when (memq (emacs-window-buffer w) bufs)
             collect w)))

;;; B. split / delete

(defun emacs-window--make-leaf (buffer total-cols total-lines)
  (emacs-window--make
   :id          (emacs-window--next-id)
   :leaf-p      t
   :buffer      buffer
   :total-cols  total-cols
   :total-lines total-lines))

(defun emacs-window-create-minibuffer-window ()
  "Create a detached one-line minibuffer below the ordinary window tree.
The ordinary tree already excludes its reserved echo line.  A minibuffer
must not split that tree or reduce editing windows a second time."
  (emacs-window--ensure-root)
  (let ((mini (emacs-window--make-leaf
               nil (emacs-window-total-cols emacs-window--root) 1)))
    (setf (emacs-window-top-line mini)
          (+ (emacs-window-top-line emacs-window--root)
             (emacs-window-total-lines emacs-window--root)))
    (emacs-window-set-window-parameter mini 'minibuffer t)
    mini))

(defun emacs-window--split-sizes (total size new-side)
  "Compute (NEW-SIZE . OLD-SIZE) for splitting a window of TOTAL into two.

If SIZE is non-nil it specifies the size of the new window (positive =
new window above/left of old, when NEW-SIDE is `above'; negative is not
yet supported and treated as |size|).

If SIZE is nil, splits in half (floor for new, ceil for old).

Errors with `emacs-window-too-small' if either side would fall under the
configured minimum."
  (let* ((min (if (eq new-side 'above)
                  emacs-window--min-lines
                emacs-window--min-cols))
         (new-sz (if size (abs size) (/ total 2)))
         (old-sz (- total new-sz)))
    (when (or (< new-sz min) (< old-sz min))
      (signal 'emacs-window-too-small
              (list :total total :new new-sz :old old-sz)))
    (cons new-sz old-sz)))

(defun emacs-window--batch-below-menu-bar ()
  "Move the batch window tree below the menu-bar line, as GNU does.
GNU's initial batch frame shows its windows from row 0 until the first
change of the tree places them under the menu bar."
  (when (and noninteractive
             (boundp 'nelisp--current-buffer)
             (bound-and-true-p menu-bar-mode)
             (emacs-window-p emacs-window--root)
             (eql (emacs-window-top-line emacs-window--root) 0))
    (emacs-window-layout-frame
     (emacs-window-total-cols emacs-window--root)
     (1+ (emacs-window-total-lines emacs-window--root))
     1)))

(defun emacs-window-split-window (&optional window size side new-parent reference)
  "Split WINDOW into two and return the new window.

SIDE is one of `below' (default), `above', `right', `left'.  For the
top/bottom pair the split is *vertical* (stacked); for left/right it is
*horizontal* (side-by-side).  This matches Emacs.

WINDOW defaults to the selected window.  SIZE, if non-nil, specifies the
size of the *new* window.  NEW-PARENT forces a new split node.
REFERENCE supplies the new window's buffer, point and start and allows
splitting an internal window."
  (emacs-window--batch-below-menu-bar)
  (emacs-window--layout-changed)
  (let* ((win  (or window (emacs-window-selected-window)))
         (side (or side 'below))
         (source (or reference win)))
    (if reference
        (progn
          (emacs-window--check-live win)
          (emacs-window--check-leaf reference))
      (emacs-window--check-leaf win))
    (let* ((vertical (memq side '(below above)))
           (total    (if vertical
                         (emacs-window-total-lines win)
                       (emacs-window-total-cols win)))
           (sizes    (emacs-window--split-sizes total size
                                                (if vertical 'above 'left)))
           (new-sz   (car sizes))
           (old-sz   (cdr sizes))
           (new-leaf (emacs-window--make-leaf
                      (if reference (emacs-window-window-buffer source)
                        (emacs-window-buffer source))
                      (if vertical (emacs-window-total-cols win) new-sz)
                      (if vertical new-sz (emacs-window-total-lines win)))))
      ;; Both leaves initially show the same buffer position.  Redisplay can
      ;; then recenter each at its own body height, including inactive leaves.
      ;; The selected window's point is its buffer's point; the stored
      ;; one is only brought up to date when the selection changes.
      (setf (emacs-window-point new-leaf)
            (let ((buffer (emacs-window-buffer source)))
              (if (and (eq source emacs-window--selected)
                       (bufferp buffer) (buffer-live-p buffer))
                  (with-current-buffer buffer (point))
                (emacs-window-point source)))
            (emacs-window-start new-leaf) (emacs-window-start source))
      (setf (emacs-window-decoration-cols new-leaf)
            (emacs-window-decoration-cols source))
      (let ((margins (emacs-window--margins source)))
        (when margins
          (emacs-window--set-margins new-leaf (car margins) (cdr margins))))
      (dolist (key '(emacs-window--fringes emacs-window--scroll-bars))
        (let ((entry (assq key (emacs-window-parameters source))))
          (when entry
            (setf (emacs-window-parameters new-leaf)
                  (cons (cons key (cdr entry))
                        (assq-delete-all
                         key (copy-alist
                              (emacs-window-parameters new-leaf))))))))
      ;; resize the original
      (emacs-window--resize-tree win
                                 (if vertical (emacs-window-total-cols win) old-sz)
                                 (if vertical old-sz (emacs-window-total-lines win)))
      ;; If WIN already lives in a split with the same direction, just
      ;; insert NEW-LEAF as a sibling.  Otherwise wrap WIN inside a new
      ;; split node.
      (let ((parent (emacs-window-parent win))
            (dir    (if vertical 'vertical 'horizontal)))
        (if (and (not new-parent) parent (eq (emacs-window-direction parent) dir))
            (emacs-window--insert-sibling parent win new-leaf side)
          (emacs-window--wrap-in-split win new-leaf dir side)))
      ;; Selected window stays on WIN unless caller selects new-leaf.
      new-leaf)))

(defun emacs-window--insert-sibling (parent win new-leaf side)
  (let* ((children (emacs-window-children parent))
         (idx      (cl-position win children)))
    (unless idx
      (signal 'emacs-window-error (list "win not a child of parent" win)))
    (let ((new-children
           (if (memq side '(above left))
               (append (cl-subseq children 0 idx)
                       (list new-leaf)
                       (cl-subseq children idx))
             (append (cl-subseq children 0 (1+ idx))
                     (list new-leaf)
                     (cl-subseq children (1+ idx))))))
      (setf (emacs-window-children parent) new-children
            (emacs-window-parent new-leaf) parent))))

(defun emacs-window--wrap-in-split (win new-leaf dir side)
  (let* ((old-parent (emacs-window-parent win))
         (split (emacs-window--make
                 :id          (emacs-window--next-id)
                 :leaf-p      nil
                 :buffer      nil
                 :total-cols  (if (eq dir 'horizontal)
                                  (+ (emacs-window-total-cols win)
                                     (emacs-window-total-cols new-leaf))
                                (emacs-window-total-cols win))
                 :total-lines (if (eq dir 'vertical)
                                  (+ (emacs-window-total-lines win)
                                     (emacs-window-total-lines new-leaf))
                                (emacs-window-total-lines win))
                 :parent      old-parent
                 :top-line    (emacs-window-top-line win)
                 :direction   dir
                 :children    (if (memq side '(above left))
                                  (list new-leaf win)
                                (list win new-leaf)))))
    ;; reparent
    (setf (emacs-window-parent win)      split
          (emacs-window-parent new-leaf) split)
    ;; substitute in old-parent or replace root
    (if old-parent
        (setf (emacs-window-children old-parent)
              (mapcar (lambda (c) (if (eq c win) split c))
                      (emacs-window-children old-parent)))
      (setq emacs-window--root split))))

(defun emacs-window-split-window-vertically (&optional size)
  "Split the selected window into two stacked windows."
  (emacs-window-split-window nil size 'below))

(defun emacs-window-split-window-horizontally (&optional size)
  "Split the selected window into two side-by-side windows."
  (emacs-window-split-window nil size 'right))

(defun emacs-window-one-window-p (&optional _no-mini _all-frames)
  "Return t if there is exactly one (live) window in the tree."
  (= 1 (length (emacs-window--all-leaves))))

(defun emacs-window-delete-window (&optional window)
  "Delete WINDOW (default = selected window).

Errors with `emacs-window-only' if WINDOW is the sole window."
  (emacs-window--layout-changed)
  (let ((win (or window (emacs-window-selected-window))))
    (emacs-window--check-leaf win)
    (when (emacs-window-one-window-p)
      (signal 'emacs-window-only (list win)))
    (let* ((parent   (emacs-window-parent win))
           (siblings (cl-remove win (emacs-window-children parent))))
      ;; Give WIN's space back to the first surviving sibling.
      (let ((heir (car siblings)))
        (cond
         ((eq (emacs-window-direction parent) 'vertical)
          (setf (emacs-window-total-lines heir)
                (+ (emacs-window-total-lines heir)
                   (emacs-window-total-lines win))))
         (t
          (setf (emacs-window-total-cols heir)
                (+ (emacs-window-total-cols heir)
                   (emacs-window-total-cols win))))))
      (setf (emacs-window-children parent) siblings)
      (setf (emacs-window-deleted-p win) t)
      ;; If parent now has only one child, splice the parent out.
      (when (= 1 (length siblings))
        (emacs-window--splice-singleton parent))
      ;; If the deleted window was the selected one, pick a new selection.
      (when (eq win emacs-window--selected)
        (emacs-window-select-window (car (emacs-window--all-leaves)) t))
      nil)))

(defun emacs-window--splice-singleton (split)
  "If SPLIT has only one child, replace SPLIT in its parent with that child."
  (let ((only (car (emacs-window-children split)))
        (gp   (emacs-window-parent split)))
    (setf (emacs-window-parent only) gp)
    ;; carry SPLIT's outer dimensions into the child
    (setf (emacs-window-total-cols  only) (emacs-window-total-cols  split)
          (emacs-window-total-lines only) (emacs-window-total-lines split)
          (emacs-window-top-line only) (emacs-window-top-line split))
    (if gp
        (setf (emacs-window-children gp)
              (mapcar (lambda (c) (if (eq c split) only c))
                      (emacs-window-children gp)))
      (setq emacs-window--root only))
    (setf (emacs-window-deleted-p split) t)))

(defun emacs-window-delete-other-windows (&optional window)
  "Delete every window in the tree except WINDOW (default = selected).

The surviving window inherits the full root dimensions."
  (emacs-window--layout-changed)
  (let* ((keep (or window (emacs-window-selected-window))))
    (emacs-window--check-leaf keep)
    (let* ((root-cols (emacs-window-total-cols emacs-window--root))
           (root-lines (emacs-window-total-lines emacs-window--root))
           (offset (- (nth 1 (emacs-window-window-edges keep))
                      (emacs-window-top-line emacs-window--root)))
           (buffer (emacs-window-buffer keep))
           (start (emacs-window-start keep)))
      ;; Keep point at the same screen row when the surviving leaf expands.
      (when (and buffer (> offset 0))
        (setf (emacs-window-start keep)
            (if (nelisp-ec-buffer-p buffer)
                (emacs-window--line-offset buffer start (- offset))
              (with-current-buffer buffer
                (save-excursion
                  (goto-char start) (forward-line (- offset)) (point))))))
      (dolist (w (emacs-window--all-leaves))
        (unless (eq w keep)
          (setf (emacs-window-deleted-p w) t)))
      (setf (emacs-window-parent      keep) nil
            (emacs-window-top-line keep) (emacs-window-top-line emacs-window--root)
            (emacs-window-total-cols  keep) root-cols
            (emacs-window-total-lines keep) root-lines)
      (setq emacs-window--root     keep
            emacs-window--selected keep)
      nil)))

(defun emacs-window-delete-windows-on (buffer-or-name &optional _frame)
  "Delete all windows currently displaying BUFFER-OR-NAME.

If deleting a window would leave only one in the tree, the buffer is
cleared from that window instead (= matches Emacs semantics)."
  (let ((wins (emacs-window-get-buffer-window-list buffer-or-name)))
    (dolist (w wins)
      (cond
       ((emacs-window-deleted-p w))                ; already gone
       ((emacs-window-one-window-p)
        (setf (emacs-window-buffer w) nil))
       (t (emacs-window-delete-window w))))
    nil))

(defun emacs-window-balance-windows (&optional window)
  "Equalize the sizes of sibling windows under each split node.

Walks the tree top-down from the root (or, if WINDOW is non-nil, from
the smallest enclosing split node containing WINDOW), redistributing
each split's total dimension equally among its children."
  (emacs-window--layout-changed)
  (emacs-window--ensure-root)
  (let ((root (cond
               ((null window) emacs-window--root)
               ((emacs-window-leaf-p window)
                (or (emacs-window-parent window) emacs-window--root))
               (t window))))
    (emacs-window--balance-node root)))

(defun emacs-window--balance-node (node)
  (when (and node (not (emacs-window-leaf-p node)))
    (let* ((children (emacs-window-children node))
           (n        (length children))
           (vertical (eq (emacs-window-direction node) 'vertical))
           (total    (if vertical
                         (emacs-window-total-lines node)
                       (emacs-window-total-cols node)))
           (each     (/ total n))
           (rest     (- total (* each n))))
      (cl-loop for c in children
               for i from 0 do
               (let ((sz (+ each (if (= i 0) rest 0))))
                 (if vertical
                     (setf (emacs-window-total-lines c) sz)
                   (setf (emacs-window-total-cols c) sz))
                 (emacs-window--balance-node c))))))

;;; C. size / position

;; Per-window fringe and scroll bar settings (GNU window.c).  An absent
;; parameter means the frame's defaults.
;; `emacs-window--fringes' is (LEFT RIGHT OUTSIDE PERSISTENT);
;; `emacs-window--scroll-bars' is (WIDTH VTYPE HEIGHT HTYPE PERSISTENT).

(defvar emacs-window--decorations-dirty nil
  "Non-nil while a changed fringe or scroll bar setting awaits a full paint.")

(defun emacs-window--fringe-settings (window)
  "Return WINDOW's stored fringe settings."
  (or (cdr (assq 'emacs-window--fringes (emacs-window-parameters window)))
      '(nil nil nil nil)))

(defun emacs-window--scroll-bar-settings (window)
  "Return WINDOW's stored scroll bar settings."
  (or (cdr (assq 'emacs-window--scroll-bars (emacs-window-parameters window)))
      '(nil t nil t nil)))

(defvar emacs-window--any-decoration nil
  "Non-nil once a window had fringes or a scroll bar of its own.
Width queries run for every cursor key and look no further without it.")

(defun emacs-window--set-decoration (window key value default)
  "Store VALUE under KEY in WINDOW; return t if the setting changed.
A VALUE equal to DEFAULT removes the parameter."
  (let* ((parameters (emacs-window-parameters window))
         (entry (assq key parameters)))
    (unless (equal (if entry (cdr entry) default) value)
      ;; Window configurations can share the old parameter list.
      (let ((rest (if entry (remq entry parameters) parameters)))
        (setf (emacs-window-parameters window)
              (if (equal value default) rest (cons (cons key value) rest))))
      (emacs-window--layout-changed)
      (setq emacs-window--any-decoration t
            emacs-window--decorations-dirty t)
      t)))

(defun emacs-window--set-fringes (window left right outside persistent)
  "Set WINDOW's fringe settings; return t if they changed."
  (dolist (width (list left right))
    (unless (or (null width) (and (integerp width) (>= width 0)))
      (signal 'wrong-type-argument (list 'natnump width))))
  (emacs-window--set-decoration
   window 'emacs-window--fringes
   (list left right (and outside t) (and persistent t))
   '(nil nil nil nil)))

(defun emacs-window--set-scroll-bars (window width vtype height htype persistent)
  "Set WINDOW's scroll bar settings; return t if they changed."
  (dolist (size (list width height))
    (unless (or (null size) (and (integerp size) (>= size 0)))
      (signal 'wrong-type-argument (list 'natnump size))))
  (unless (memq vtype '(nil left right t))
    (error "Invalid type of vertical scroll bar"))
  (unless (memq htype '(nil bottom t))
    (error "Invalid type of horizontal scroll bar"))
  (emacs-window--set-decoration
   window 'emacs-window--scroll-bars
   ;; GNU: a zero width means no vertical scroll bar.
   (list width (and (not (eql width 0)) vtype) height htype
         (and persistent t))
   '(nil t nil t nil)))

(defun emacs-window--apply-buffer-decorations (window buffer)
  "Install BUFFER's fringe and scroll bar settings in WINDOW.
Settings marked persistent stay, as in GNU `set-window-buffer'."
  (unless (nth 3 (emacs-window--fringe-settings window))
    (emacs-window--set-fringes
     window
     (emacs-window--buffer-value buffer 'left-fringe-width)
     (emacs-window--buffer-value buffer 'right-fringe-width)
     (emacs-window--buffer-value buffer 'fringes-outside-margins)
     nil))
  (unless (nth 4 (emacs-window--scroll-bar-settings window))
    (emacs-window--set-scroll-bars
     window
     (emacs-window--buffer-value buffer 'scroll-bar-width)
     (emacs-window--buffer-value buffer 'vertical-scroll-bar)
     (emacs-window--buffer-value buffer 'scroll-bar-height)
     (emacs-window--buffer-value buffer 'horizontal-scroll-bar)
     nil)))

(defun emacs-window--graphic-decoration-excess (window)
  "Return WINDOW's decoration excess in pixels if its frame is graphic, or 0.
The GUI package defines the functions called here."
  (if (and (fboundp 'nelisp-gui-pango--window-decorations)
           (fboundp 'emacs-redisplay--window-xcb-p)
           (emacs-redisplay--window-xcb-p window))
      (plist-get (nelisp-gui-pango--window-decorations
                  window (nelisp-gui-pango--current-frame))
                 :excess)
    0))

(defun emacs-window--decoration-excess (window)
  "Return the pixels WINDOW's fringes and scroll bar take beyond the frame's.
It is zero without per-window settings and off a graphic frame."
  (let ((parameters (emacs-window-parameters window)))
    (if (or (assq 'emacs-window--fringes parameters)
            (assq 'emacs-window--scroll-bars parameters))
        (emacs-window--graphic-decoration-excess window)
      0)))

(defun emacs-window--margins (window)
  "Return the stored margin pair of WINDOW, or nil."
  (cdr (assq 'emacs-window--margins (emacs-window-parameters window))))

(defun emacs-window--set-margins (window left right)
  "Set validated margin widths LEFT and RIGHT in WINDOW if they fit."
  (let* ((parameters (emacs-window-parameters window))
         (entry (assq 'emacs-window--margins parameters))
         (old (cdr entry))
         (left (and left (> left 0) left))
         (right (and right (> right 0) right)))
    (when (and (or (not (eql left (car old))) (not (eql right (cdr old))))
               (<= (+ (or left 0) (or right 0))
                   (- (emacs-window-total-cols window) emacs-window--min-cols)))
      ;; Window configurations can share the old parameter list.
      (let ((rest (if entry (remq entry parameters) parameters)))
        (setf (emacs-window-parameters window)
              (if (or left right)
                  (cons (cons 'emacs-window--margins (cons left right)) rest)
                rest)))
      t)))

(defun emacs-window--text-cols (window)
  "Return WINDOW's text width in columns, including the continuation cell."
  (let ((columns (emacs-window-total-cols window))
        (decoration (emacs-window-decoration-cols window))
        (margins (emacs-window--margins window))
        (excess (if emacs-window--any-decoration
                    (emacs-window--decoration-excess window)
                  0)))
    (unless (eql excess 0)
      (let ((cell (emacs-frame-frame-char-width)))
        (setq columns (+ decoration
                         (floor (- (* (- columns decoration) cell) excess)
                                cell)))))
    (if margins
        (max 1 (- columns decoration (or (car margins) 0) (or (cdr margins) 0)))
      (max 1 (- columns decoration)))))

(defun emacs-window-window-width (&optional window pixelwise)
  "Return the text width of WINDOW, in columns or pseudo-pixels.
WINDOW defaults to the selected window.  A `remap' PIXELWISE request is
accepted for compatibility and uses the same column width because this
substrate has no face-remapping metrics; other non-nil values use the
runtime's fixed pseudo-pixel column width."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-live w)
    (let ((cols (emacs-window--text-cols w)))
      (if (and pixelwise (not (eq pixelwise 'remap)))
          (* cols emacs-window--pixel-col-px)
        cols))))

(defun emacs-window-window-height (&optional window)
  "Return the total height in lines of WINDOW (selected if nil)."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-live w)
    (emacs-window-total-lines w)))

(defun emacs-window-window-pixel-width (&optional window)
  "Return WINDOW's total width in pseudo pixels."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-live w)
    (* (emacs-window-total-cols w) emacs-window--pixel-col-px)))

(defun emacs-window-window-pixel-height (&optional window)
  "Return a pseudo pixel height derived from `window-height'."
  (* (emacs-window-window-height window) emacs-window--pixel-line-px))

(defun emacs-window-window-start (&optional window)
  "Return cached window-start for WINDOW (selected if nil)."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-leaf w)
    (emacs-window-start w)))

(defun emacs-window--matrix-text-current-p (fingerprint)
  "Return non-nil when the current buffer's text matches FINGERPRINT."
  (and (= (buffer-size) (aref fingerprint 1))
       (= (point-min) (aref fingerprint 3))
       (= (point-max) (aref fingerprint 4))
       (equal (buffer-modified-tick) (aref fingerprint 5))))

(defun emacs-window--redisplay-matrix-current-p (handle window)
  "Return non-nil when WINDOW's cached matrix reflects its current buffer."
  (let* ((matrix (and (fboundp 'emacs-redisplay-glyph-matrix)
                      (emacs-redisplay-glyph-matrix handle window)))
         (fingerprint (and matrix
                           (emacs-redisplay-glyph-matrix-fingerprint matrix)))
         (buffer (emacs-window-window-buffer window)))
    (and (vectorp fingerprint) (> (length fingerprint) 24)
         (eq buffer (aref fingerprint 0))
         (= (emacs-window-window-start window) (aref fingerprint 6))
         (= (emacs-window-window-width window) (aref fingerprint 8))
         (= (emacs-window-window-height window) (aref fingerprint 9))
         (equal emacs-redisplay--face-generation (aref fingerprint 24))
         (if (and (fboundp 'emacs-redisplay--standard-buffer-p)
                  (emacs-redisplay--standard-buffer-p buffer))
             ;; `window-line-height' asks this twice a cursor key, nearly
             ;; always for the current buffer; switching buffers costs more
             ;; than the comparisons.
             (if (eq buffer (current-buffer))
                 (emacs-window--matrix-text-current-p fingerprint)
               (with-current-buffer buffer
                 (emacs-window--matrix-text-current-p fingerprint)))
           (and (fboundp 'nelisp-ec-buffer-p) (nelisp-ec-buffer-p buffer)
                (= (nelisp-ec-buffer-size buffer) (aref fingerprint 1))
                (equal (list (nelisp-ec-buffer-text-tick buffer)
                             (or (emacs-buffer-buffer-chars-modified-tick buffer) 0))
                       (aref fingerprint 5)))))))

(defun emacs-window-window-end (&optional window update)
  "Return WINDOW's exclusive displayed end, as recorded by redisplay.
Before its first layout, retain the initial bounded capacity estimate.
UPDATE asks the active renderer to refresh the cached end when available."
  (let* ((w (emacs-window-get-window window))
         (handle (and update
                      (or (and (fboundp 'emacs-redisplay-current-handle)
                               (emacs-redisplay-current-handle))
                          ;; The XCB event loop keeps its GUI handle outside
                          ;; the dynamic redisplay call, including timers.
                          (and (boundp 'nelisp-gui-frontend--redisplay)
                               nelisp-gui-frontend--redisplay))))
         (pixel-width (and (boundp 'nelisp-gui-pango-cell-width)
                           nelisp-gui-pango-cell-width)))
    (emacs-window--check-leaf w)
    (when (and handle
               (not (emacs-window--redisplay-matrix-current-p handle w)))
      (let ((refreshed
             (and (fboundp 'emacs-frame-pixels-query)
                  (condition-case nil
                      (emacs-frame-pixels-query :refresh-window-matrix w)
                    (error nil)))))
        (unless refreshed
          (if pixel-width
              (let ((emacs-redisplay--pixel-cell-width pixel-width))
                (emacs-redisplay-redisplay-window handle w))
            (emacs-redisplay-redisplay-window handle w)))))
    (or (emacs-window-window-parameter w 'emacs-redisplay-window-end)
        (let* ((end (+ (emacs-window-window-start w)
                       (* (emacs-window-window-width w) (emacs-window-window-height w))))
               (buf (emacs-window-buffer w)))
          (cond ((and (fboundp 'bufferp) (bufferp buf))
                 (with-current-buffer buf (min end (point-max))))
                ((and buf (nelisp-ec-buffer-p buf))
                 (min end (1+ (nelisp-ec-buffer-size buf))))
                (t end))))))

(defun emacs-window-window-point (&optional window)
  "Return cached window-point for WINDOW (selected if nil)."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-leaf w)
    (emacs-window-point w)))

(defun emacs-window-window-edges (&optional window
                                            _body
                                            _absolute
                                            _pixelwise)
  "Return (LEFT TOP RIGHT BOTTOM) edges of WINDOW in column units.

Edges are computed by walking the tree from the root, accumulating
sibling sizes.  BODY/ABSOLUTE/PIXELWISE are accepted for signature
compatibility and ignored in Phase 1."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-live w)
    (emacs-window--edges-of w)))

(defun emacs-window--edges-of (win)
  (let ((left 0) (top 0)
        (cur win))
    (while (emacs-window-parent cur)
      (let* ((parent   (emacs-window-parent cur))
             (vertical (eq (emacs-window-direction parent) 'vertical))
             (done     nil))
        (dolist (sib (emacs-window-children parent))
          (unless done
            (cond
             ((eq sib cur) (setq done t))
             (vertical (cl-incf top  (emacs-window-total-lines sib)))
             (t        (cl-incf left (emacs-window-total-cols  sib))))))
        (setq cur parent)))
    (setq top (+ top (emacs-window-top-line cur)))
    (list left top
          (+ left (emacs-window-total-cols  win))
          (+ top  (emacs-window-total-lines win)))))

(defun emacs-window-window-resizable (window delta &optional horizontal
                                              _ignore _pixelwise)
  "Return DELTA (clamped) by which WINDOW can be resized along axis.

If HORIZONTAL is non-nil, axis = columns (width); else = lines (height).
Phase 1 implementation: simply checks the requested delta does not push
WINDOW (or its first sibling-donor) below its configured minimum."
  (let* ((w   (emacs-window-get-window window))
         (cur (if horizontal
                  (emacs-window-total-cols  w)
                (emacs-window-total-lines w)))
         (min (if horizontal
                  emacs-window--min-cols
                emacs-window--min-lines)))
    (cond
     ((>= delta 0) delta)
     ((>= (+ cur delta) min) delta)
     (t (- min cur)))))

;;; D. window-local config

(defun emacs-window--dedicated-buffer-quote (name)
  "Return NAME quoted with the active `text-quoting-style'."
  (let* ((requested (and (boundp 'text-quoting-style)
                         (symbol-value 'text-quoting-style)))
         (locale (or (and (fboundp 'getenv)
                          (let ((value (getenv "LC_ALL")))
                            (and value (not (equal value "")) value)))
                     (and (fboundp 'getenv)
                          (let ((value (getenv "LC_CTYPE")))
                            (and value (not (equal value "")) value)))
                     (and (fboundp 'getenv) (getenv "LANG"))))
         (codeset (and (fboundp 'locale-info)
                       (locale-info 'codeset)))
         (style (cond
                 ((memq requested '(grave straight curve)) requested)
                 ((and (null requested) (stringp codeset)
                       (string-match-p
                        "\\`\\(?:ANSI_X3\\.4-1968\\|US-ASCII\\|ASCII\\)\\'"
                        codeset))
                  'grave)
                 ((and (null requested) (stringp locale)
                       (string-match-p
                        "\\`\\(?:C\\|POSIX\\)\\(?:\\'\\|\\.\\(?:ANSI_X3\\.4-1968\\|US-ASCII\\|ASCII\\)\\)"
                        locale))
                  'grave)
                 (t (text-quoting-style))))
         (open (pcase style ('straight "'") ('curve "‘") (_ "`")))
         (close (pcase style ('curve "’") (_ "'"))))
    (concat open name close)))

(defun emacs-window-set-window-buffer (window buffer-or-name &optional
                                              keep-margins)
  "Set WINDOW to display BUFFER-OR-NAME.

WINDOW may be nil = selected window.  BUFFER-OR-NAME may be a live
compatibility buffer, a native buffer, or the name of either.
Non-nil KEEP-MARGINS preserves WINDOW's current margins."
  (let ((w (emacs-window-get-window window))
        (b (cond
            ((nelisp-ec-buffer-p buffer-or-name) buffer-or-name)
            ((bufferp buffer-or-name) buffer-or-name)
            ((stringp buffer-or-name)
             (or (cdr (assoc buffer-or-name nelisp-ec--buffers))
                 (get-buffer buffer-or-name)
                 (signal 'emacs-window-error
                         (list "no such buffer" buffer-or-name))))
            (t (signal 'wrong-type-argument
                       (list 'nelisp-ec-buffer-p buffer-or-name))))))
    (emacs-window--check-leaf w)
    (if (nelisp-ec-buffer-p b) (nelisp-ec-check-live b)
      (unless (buffer-live-p b)
        (signal 'wrong-type-argument (list 'buffer-live-p b))))
    (let ((old (emacs-window-buffer w)))
      (when (and (eq 't (cdr (assq 'ccore-dedicated
                                   (emacs-window-parameters w))))
                 (not (eq old b)))
        (error "Window is dedicated to %s"
               (emacs-window--dedicated-buffer-quote
                (if (nelisp-ec-buffer-p old)
                    (nelisp-ec-buffer-name old)
                  (buffer-name old)))))
      (when (and (cdr (assq 'ccore-dedicated
                            (emacs-window-parameters w)))
                 (not (eq old b)))
        (setf (emacs-window-parameters w)
              (assq-delete-all 'ccore-dedicated
                               (emacs-window-parameters w))))
      (when (and (nelisp-ec-buffer-p old)
                 (not (eq old b)))
        (emacs-window-set-window-prev-buffers
         w
         (cons (cons old
                     (list (emacs-window-start w)
                           ;; The selected window's point is the point of
                           ;; its buffer (GNU `record-window-buffer').
                           (if (and (eq w (emacs-window-selected-window))
                                    (nelisp-ec-buffer-name old))
                               (nelisp-ec-with-current-buffer old
                                                              (nelisp-ec-point))
                             (emacs-window-point w))))
               (assq-delete-all old (emacs-window-window-prev-buffers w))))
        (emacs-window-set-window-next-buffers w nil))
      ;; A different buffer starts unscrolled sideways (window.c
      ;; `set_window_buffer'), and rows cached for the old text are not
      ;; to be extended with its text.
      (unless (eq old b)
        (dolist (parameter '(ccore-hscroll ccore-min-hscroll
                                           emacs-redisplay-source-cache))
          (setf (emacs-window-parameters w)
                (assq-delete-all parameter (emacs-window-parameters w))))))
    (setf (emacs-window-buffer w) b
          (emacs-window-point  w) (if (nelisp-ec-buffer-p b)
                                      (nelisp-ec-buffer-point b)
                                    (with-current-buffer b (point)))
          (emacs-window-start  w) 1)
    (unless keep-margins
      (emacs-window--apply-buffer-margins w b)
      (emacs-window--apply-buffer-decorations w b))
    nil))

(defun emacs-window-set-window-point (window pos)
  "Set the cached point of WINDOW to POS."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-leaf w)
    (setf (emacs-window-point w) pos)))

(defun emacs-window-set-window-start (window pos &optional _noforce)
  "Set the cached window-start of WINDOW to POS."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-leaf w)
    (setf (emacs-window-start w) pos)))

;;; C'. line-based scroll / recenter / visibility (Doc 33 §4 item 9)
;;
;; `window-start'/`window-point' above are dumb caches — this module's
;; header non-goals explicitly deferred "redisplay / window-text-pixel-
;; size accuracy" to Phase 11.  The functions below give `recenter',
;; `scroll-up'/`scroll-down', and `pos-visible-in-window-p' *real*
;; buffer-line-based semantics (one buffer line = one screen row; no
;; line-wrap/hscroll accounting, consistent with the module's documented
;; scope) instead of leaving them as nil no-ops.  This is enough to prove
;; genuine window-follows-point behavior against real vendor buffers
;; (e.g. a Magit status buffer) without pixel-accurate redisplay.

;; These helpers use `nelisp-ec-*' primitives directly (never the
;; ambient unprefixed `with-current-buffer'/`goto-char'/`forward-line'/
;; `point') so this module keeps working the same way whether BUF is
;; addressed from a host-Emacs ERT run (where the unprefixed names are
;; real host primitives that do not understand a `nelisp-ec-buffer'
;; struct) or from the NeLisp standalone reader (where those names are
;; bridged onto the same `nelisp-ec-*' primitives) — matching this
;; module's existing foundation contract.

(defun emacs-window--last-newline-index (text)
  "Return the index of the last newline in TEXT, or nil.
Manual `aref' scan — `cl-position' with `:from-end' is not reliable
on the NeLisp standalone reader, so this avoids it (same char-by-char
scan idiom already used by `line-number-at-pos' in
emacs-line-builtins.el)."
  (let ((i (1- (length text))) (found nil))
    (while (and (>= i 0) (not found))
      (when (eq (aref text i) ?\n)
        (setq found i))
      (setq i (1- i)))
    found))

(defun emacs-window--first-newline-index (text)
  "Return the index of the first newline in TEXT, or nil."
  (let ((n (length text)) (i 0) (found nil))
    (while (and (< i n) (not found))
      (when (eq (aref text i) ?\n)
        (setq found i))
      (setq i (1+ i)))
    found))

(defun emacs-window--bol (buf pos)
  "Return the position of the beginning of the line containing POS in BUF."
  (nelisp-ec-with-current-buffer buf
    (let* ((lo   (nelisp-ec-point-min))
           (text (nelisp-ec-buffer-substring lo pos))
           (nl   (emacs-window--last-newline-index text)))
      (if nl (+ lo nl 1) lo))))

(defun emacs-window--line-offset (buf pos n)
  "Return the position N whole lines from the start of the line
containing POS in BUF (clamped to BUF's accessible range).  N may be
negative (toward `point-min') or positive (toward `point-max')."
  (nelisp-ec-with-current-buffer buf
    (let ((p (emacs-window--bol buf pos))
          (lo (nelisp-ec-point-min))
          (hi (nelisp-ec-point-max)))
      (cond
       ((> n 0)
        (dotimes (_ n)
          (when (< p hi)
            (let* ((text (nelisp-ec-buffer-substring p hi))
                   (nl   (emacs-window--first-newline-index text)))
              (setq p (if nl (+ p nl 1) hi)))))
        p)
       ((< n 0)
        (dotimes (_ (- n))
          (when (> p lo)
            (setq p (emacs-window--bol buf (1- p)))))
        p)
       (t p)))))

(defun emacs-window-recenter (window arg)
  "Real line-based `recenter' over WINDOW (selected window if nil).

ARG follows Emacs semantics: nil recenters point in the middle of the
window; a non-negative N puts point on screen row N (0 = top row); a
negative N counts rows up from the bottom."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-leaf w)
    (let* ((buf (emacs-window-buffer w))
           (pt  (nelisp-ec-with-current-buffer buf (nelisp-ec-point)))
           (h   (max 1 (emacs-window-window-height w)))
           (row (cond ((null arg) (/ h 2))
                      ((>= arg 0) (min arg (1- h)))
                      (t (max 0 (+ h arg))))))
      (setf (emacs-window-point w) pt)
      (setf (emacs-window-start w) (emacs-window--line-offset buf pt (- row)))
      nil)))

(defun emacs-window--scroll-page-lines (height)
  "Return the page step for a scroll area HEIGHT lines tall."
  (let ((context (if (boundp 'next-screen-context-lines) next-screen-context-lines 2)))
    (max 1 (- height (max 0 (min context 1000000))))))

(defun emacs-window--check-scroll-edge (start target amount maximum)
  "Signal when AMOUNT cannot scroll from START to TARGET."
  (cond
   ((and (> amount 0) (>= target maximum))
    (signal 'end-of-buffer nil))
   ((and (< amount 0) (= target start))
    (signal 'beginning-of-buffer nil))))

(defun emacs-window--scroll (window n sign)
  "Shared engine for `emacs-window-scroll-up'/`emacs-window-scroll-down'.
SIGN is 1 to move window-start forward (scroll-up) or -1 to move it
backward (scroll-down).  N nil means almost a full window."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-leaf w)
    (let* ((buf (emacs-window-buffer w))
           (handle (and (fboundp 'emacs-redisplay-current-handle)
                        (emacs-redisplay-current-handle)))
           (matrix (and handle (fboundp 'emacs-redisplay-glyph-matrix)
                        (emacs-redisplay-glyph-matrix handle w)))
           (variable-layout
            (and matrix
                 (fboundp 'emacs-redisplay-glyph-matrix-pixel-row-offsets)
                 (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix)))
           (h (max 1 (emacs-window-window-height w))))
      (if variable-layout
          (let* ((default-height (emacs-frame-frame-char-height))
                 (default-count (max 1 (condition-case nil
                                           (window-text-height w)
                                         (error h))))
                 (visible-count (max 1 (emacs-redisplay--matrix-visible-pixel-row-count
                                        matrix default-count default-height)))
                 (page (emacs-window--scroll-page-lines visible-count))
                 (amount (* sign (cond ((null n) page)
                                       ((eq n '-) (- page))
                                       (t (prefix-numeric-value n)))))
                 (start (emacs-window-start w))
                 (new-start (emacs-redisplay--matrix-scroll-start matrix start amount))
                 (last-row (emacs-redisplay--matrix-scroll-start
                            matrix start (+ amount (1- visible-count))))
                 (pt (if (and (fboundp 'bufferp) (bufferp buf))
                         (with-current-buffer buf (point))
                       (emacs-window-window-point w))))
            (unless (integerp new-start)
              ;; The current matrix ends before the requested scroll target.
              ;; Move by source lines and let the next redisplay calculate the
              ;; new row heights for the newly visible range.
              (setq new-start (emacs-window--line-offset buf start amount)
                    last-row (emacs-window--line-offset buf new-start
                                                        (1- visible-count))))
            (with-current-buffer buf
              (emacs-window--check-scroll-edge start new-start amount (point-max))
              (setf (emacs-window-start w) new-start)
              (cond ((< pt new-start)
                     (goto-char new-start)
                     (setf (emacs-window-point w) new-start))
                    ((and (integerp last-row) (> pt last-row))
                     (goto-char last-row)
                     (setf (emacs-window-point w) last-row))
                    (t (setf (emacs-window-point w) pt)))
              nil))
        (let* ((page (emacs-window--scroll-page-lines (max 1 (1- h))))
               (amount (* sign (cond ((null n) page)
                                     ((eq n '-) (- page))
                                     (t (prefix-numeric-value n)))))
               (start (emacs-window-start w))
               (new-start (emacs-window--line-offset buf start amount))
               (pt (nelisp-ec-with-current-buffer buf (nelisp-ec-point)))
               (last-row (emacs-window--line-offset buf new-start (1- h))))
          (emacs-window--check-scroll-edge start new-start amount
                                           (nelisp-ec-with-current-buffer buf
                                             (nelisp-ec-point-max)))
          (setf (emacs-window-start w) new-start)
          (cond
           ((< pt new-start)
            (nelisp-ec-with-current-buffer buf (nelisp-ec-goto-char new-start))
            (setf (emacs-window-point w) new-start))
           ((> pt last-row)
            (nelisp-ec-with-current-buffer buf (nelisp-ec-goto-char last-row))
            (setf (emacs-window-point w) last-row))
           (t (setf (emacs-window-point w) pt)))
          nil)))))

(defun emacs-window-scroll-up (window n)
  "Real line-based `scroll-up' over WINDOW (selected window if nil)."
  (emacs-window--scroll window n 1))

(defun emacs-window-scroll-down (window n)
  "Real line-based `scroll-down' over WINDOW (selected window if nil)."
  (emacs-window--scroll window n -1))

(defun emacs-window--pixel-position-visible (position window partially)
  "Return a tagged visibility result when WINDOW has variable-height rows."
  (let* ((handle (and (fboundp 'emacs-redisplay-current-handle)
                      (emacs-redisplay-current-handle)))
         (matrix (and handle (fboundp 'emacs-redisplay-glyph-matrix)
                      (emacs-redisplay-glyph-matrix handle window)))
         (offsets (and matrix
                       (fboundp 'emacs-redisplay-glyph-matrix-pixel-row-offsets)
                       (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))))
    (when offsets
      (let* ((buffer (emacs-window-window-buffer window))
             (point (cond ((eq position t)
                           (if (and (fboundp 'bufferp) (bufferp buffer))
                               (with-current-buffer buffer (point-max))
                             (emacs-window-window-start window)))
                          (position position)
                          ((eq window (emacs-window-selected-window)) (point))
                          (t (emacs-window-window-point window))))
             (posn (condition-case nil
                       (emacs-frame-pixels-posn-at-point point window)
                     (error nil))))
        ;; Text scrolled out sideways has no position on the screen, but its
        ;; line may be visible: the caller then counts the rows.
        (unless (and (null posn) (fboundp 'emacs-window-builtins--scrolled-out-p)
                     (emacs-window-builtins--scrolled-out-p point window))
          (cons 'pixel-visible
                (if posn
                    (if partially
                        (let ((xy (nth 2 posn))) (and (consp xy) (list (car xy) (cdr xy))))
                      t)
                  nil)))))))

(declare-function emacs-redisplay--cursor-for-point "emacs-redisplay")
(declare-function emacs-window-builtins--scrolled-out-p "emacs-window-builtins")
(declare-function emacs-redisplay-glyph-matrix-line-cache "emacs-redisplay")
(declare-function emacs-redisplay-glyph-matrix-pixel-row-offsets "emacs-redisplay")
(declare-function emacs-redisplay-glyph-matrix-rows "emacs-redisplay")
(declare-function emacs-redisplay-glyph-row-pixel-height "emacs-redisplay")

(defun emacs-window-line-height (line window)
  "Return (HEIGHT VPOS YPOS OFFBOT) of text LINE in WINDOW's last paint.
LINE nil is the line the cursor was painted on; a negative one counts from
the end.  As in GNU Emacs the answer is nil when the window has changed since.
It is also nil with a header or tab line or a vertical scroll offset; the
caller then measures the text itself."
  (let* ((handle (or (and (fboundp 'emacs-redisplay-current-handle)
                          (emacs-redisplay-current-handle))
                     (bound-and-true-p nelisp-gui-frontend--redisplay)))
         (matrix (and handle (fboundp 'emacs-redisplay-glyph-matrix)
                      (emacs-redisplay-glyph-matrix handle window))))
    (when (and matrix (or (null line) (integerp line))
               (emacs-window--redisplay-matrix-current-p handle window)
               (eql 0 (window-vscroll window t)))
      (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
             (inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
             (offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))
             (default-height (frame-char-height))
             (bottom (window-body-height window t))
             (first (and inputs (> (length inputs) 0) (aref inputs 0)))
             (index 0) (y 0) (height default-height) target)
        (unless (memq (car-safe first) '(:tab :header))
          (setq target
                (or line
                    (car-safe (emacs-redisplay--cursor-for-point
                               matrix
                               (aref (emacs-redisplay-glyph-matrix-fingerprint
                                      matrix)
                                     7)))
                    :unknown))
          (cond
           ((eq target :unknown) nil)
           ((null offsets)
            ;; All rows have the default height.  The last line is the first
            ;; one that reaches the bottom.
            (let ((last (1- (/ (+ bottom default-height -1) default-height))))
              (setq index (cond ((null line) target)
                                ((< line 0) (+ last line 1))
                                (t (min line last)))
                    y (* index default-height))))
           (t
            (let ((tops nil) (size (length rows)) (done nil))
              (while (not done)
                (let ((input (and inputs (< index (length inputs))
                                  (aref inputs index))))
                  (setq height
                        (or (and (< index size) (not (eq (car-safe input) :mode))
                                 (emacs-redisplay-glyph-row-pixel-height
                                  (aref rows index)))
                            default-height)))
                (push (cons y height) tops)
                (if (or (>= (+ y height) bottom)
                        (and (>= target 0) (= index target)))
                    (setq done t)
                  (setq y (+ y height) index (1+ index))))
              (when (and line (< line -1))
                (setq index (+ index line 1))
                (when (>= index 0)
                  (let ((top (nth (- -1 line) tops)))
                    (setq y (car top) height (cdr top))))))))
          (when (and (integerp target) (>= index 0) (< y bottom))
            (let ((hidden (max 0 (- (+ y height) bottom))))
              (list (- height hidden) index y hidden))))))))

;; The editor loads emacs-window-builtins.el after this file.
(declare-function emacs-window-builtins--gui-rows-p "emacs-window-builtins")
(declare-function emacs-redisplay--full-row-count "emacs-redisplay")
(declare-function emacs-window-builtins--gui-screen-row "emacs-window-builtins")

(defun emacs-window--gui-row-visible (position window)
  "Return a tagged visibility result for POSITION from WINDOW's screen rows.
Hidden lines take no row, which a count of the buffer's lines would miss after
a fold that is not painted yet.  Return nil where there are no such rows."
  (when (and (not (eq position t))
             (fboundp 'emacs-window-builtins--gui-rows-p)
             (emacs-window-builtins--gui-rows-p window))
    (with-current-buffer (emacs-window-window-buffer window)
      (let* ((start (max (point-min) (min (point-max) (emacs-window-start window))))
             (position (or position
                           (if (eq window (emacs-window-selected-window)) (point)
                             (emacs-window-point window))))
             (height (emacs-redisplay--full-row-count
                      window start
                      (max 1 (- (emacs-window-total-lines window)
                                (emacs-window--decoration-lines window t))))))
        (cons 'row-visible
              (and (<= start position (point-max))
                   (< (emacs-window-builtins--gui-screen-row
                       start position window height)
                      height)))))))

(defun emacs-window-pos-visible-in-window-p (&optional pos window partially)
  "Return whether POS is visible in live WINDOW's canonical cell viewport.
Support both buffer families. Native buffer rows include wrapping and tabs,
and exclude enabled decorations. PARTIALLY returns realized coordinates."
  (let* ((w (emacs-window-get-window window))
         (pixel-result (or (emacs-window--pixel-position-visible pos w partially)
                           (and (not partially)
                                (emacs-window--gui-row-visible pos w)))))
    (emacs-window--check-leaf w)
    (if pixel-result
        (cdr pixel-result)
      (if (nelisp-ec-buffer-p (emacs-window-window-buffer w))
    (let* ((buf   (emacs-window-window-buffer w))
           (start (emacs-window-start w))
           (p     (if (eq pos t) (emacs-window-start w)
                    (or pos (nelisp-ec-with-current-buffer buf (nelisp-ec-point)))))
           (h     (max 1 (emacs-window-window-height w)))
           (end   (emacs-window--line-offset buf start h))
           ;; When the buffer ends within the window (END clamped to
           ;; `point-max'), the end-of-buffer position is itself a
           ;; valid, visible cursor position (real Emacs shows point
           ;; resting after the last character) — use an inclusive
           ;; bound only in that edge case; otherwise END is the
           ;; (exclusive) start of the first non-visible line.
           (bufmax (nelisp-ec-with-current-buffer buf (nelisp-ec-point-max))))
      (and (>= p start)
           (if (= end bufmax) (<= p end) (< p end))))
      (with-current-buffer (emacs-window-window-buffer w)
        (let* ((low (point-min)) (high (point-max))
               (start (max low (min high (emacs-window-start w))))
               (p (if (eq pos t) high
                    (or pos (if (eq w (emacs-window-selected-window)) (point)
                              (emacs-window-point w)))))
               (width (max 1 (emacs-window--text-cols w)))
               (height (max 1 (- (emacs-window-total-lines w)
                                 (emacs-window--decoration-lines w t))))
               ;; Text after P, or after HEIGHT lines, cannot change the answer.
               (text (buffer-substring-no-properties
                      start (max start
                                 (min p high (save-excursion
                                               (goto-char start)
                                               (forward-line height) (point))))))
               (size (length text))
               (table (if (fboundp 'nelisp--active-display-table)
                          (nelisp--active-display-table)
                        (or buffer-display-table standard-display-table)))
               ;; Printable ASCII takes one column unless a table remaps it.
               (ascii (or (null table)
                          (and (fboundp 'nelisp--display-table-empty-p)
                               (nelisp--display-table-empty-p table))))
               (row 0) (column 0) (index 0)
               (cut (or truncate-lines (> (window-hscroll w) 0)))
               (tabs (max 1 tab-width)))
          (when (and (>= p start) (<= p high))
            (while (and (< index size) (< row height)
                        (not (and (eq pos t) (= row (1- height)))))
              (let ((char (aref text index)) (next (1+ index)))
                (if (= char ?\n) (setq row (1+ row) column 0)
                  (if (and ascii (<= 32 char 126))
                      (progn
                        (setq next (or (string-match-p "[^ -~]" text index) size))
                        ;; The walk for t ends where the last row begins.
                        (when (and (eq pos t) (not cut))
                          (setq next (min next (+ index (- (* width (- height 1 row))
                                                           column)))))
                        (setq column (+ column (- next index))))
                    (setq column (+ column (if (= char ?\t) (- tabs (% column tabs))
                                             (max 0 (char-width char))))))
                  (when (and (not cut) (>= column width))
                    (setq row (+ row (/ column width)) column (% column width))))
                (setq index next)))
            (when (< row height)
              (if partially (list (* (if cut
                                         ;; Text scrolled out is at a negative x.
                                         (- column (window-hscroll w))
                                       column)
                                     (emacs-window--cell-size w t))
                                  (* row (emacs-window--cell-size w nil)))
                t)))))))))

(defun emacs-window-window-parameter (window parameter)
  "Return the value of PARAMETER for WINDOW, or nil."
  (let ((w (emacs-window-get-window window)))
    (emacs-window--check-live w)
    (alist-get parameter (emacs-window-parameters w))))

(defun emacs-window-set-window-parameter (window parameter value)
  "Set PARAMETER to VALUE for WINDOW.  Returns VALUE."
  (let* ((w     (emacs-window-get-window window))
         (alist (emacs-window-parameters w))
         (cell (assq parameter alist)))
    (emacs-window--check-live w)
    (if cell (setcdr cell value)
      (setf (emacs-window-parameters w) (cons (cons parameter value) alist)))
    value))

(defun emacs-window-window-prev-buffers (&optional window)
  "Return WINDOW's previous-buffer history list.

The list format is compatible with Emacs: each entry is
\(BUFFER WINDOW-START WINDOW-POINT)."
  (emacs-window-window-parameter window 'prev-buffers))

(defun emacs-window-set-window-prev-buffers (window value)
  "Set WINDOW's previous-buffer history list to VALUE."
  (emacs-window-set-window-parameter window 'prev-buffers value))

(defun emacs-window-window-next-buffers (&optional window)
  "Return WINDOW's next-buffer history list."
  (emacs-window-window-parameter window 'next-buffers))

(defun emacs-window-set-window-next-buffers (window value)
  "Set WINDOW's next-buffer history list to VALUE."
  (emacs-window-set-window-parameter window 'next-buffers value))

;;; D'. window-configuration

(nelisp-ec--defstruct (emacs-window-configuration
               (:constructor emacs-window-configuration--make)
               (:copier      nil)
               (:predicate   emacs-window-configuration-p))
  "Snapshot of the window tree.

Slots:
- ROOT      : a fully detached deep copy of the window tree at snapshot.
- SELECTED  : the leaf-id within that copy that was selected.
- CURRENT   : the buffer that was current."
  root selected current)

(defun emacs-window--copy-tree (node parent)
  "Deep copy NODE; its parent in the copy will be PARENT."
  (let ((copy (emacs-window--copy-shallow node)))
    (setf (emacs-window-parent copy) parent)
    (when (not (emacs-window-leaf-p copy))
      (setf (emacs-window-children copy)
            (mapcar (lambda (c) (emacs-window--copy-tree c copy))
                    (emacs-window-children node))))
    copy))

(defun emacs-window--reparent (node parent)
  (setf (emacs-window-parent node) parent)
  (unless (emacs-window-leaf-p node)
    (dolist (c (emacs-window-children node))
      (emacs-window--reparent c node))))

(defun emacs-window--find-by-id (root id)
  (cond
   ((null root) nil)
   ((eq (emacs-window-id root) id) root)
   ((emacs-window-leaf-p root) nil)
   (t (cl-some (lambda (c) (emacs-window--find-by-id c id))
               (emacs-window-children root)))))

(defun emacs-window-current-window-configuration (&optional _frame)
  "Return a deep copy snapshot of the current window tree."
  (emacs-window--ensure-root)
  (emacs-window-configuration--make
   :root     (emacs-window--copy-tree emacs-window--root nil)
   :selected (emacs-window-id emacs-window--selected)
   :current  (current-buffer)))

(defun emacs-window-set-window-configuration (config)
  "Restore the window tree from CONFIG.
CONFIG must be a value returned by
`emacs-window-current-window-configuration'."
  (emacs-window--layout-changed)
  (unless (emacs-window-configuration-p config)
    (signal 'wrong-type-argument
            (list 'emacs-window-configuration-p config)))
  (let ((root-copy (emacs-window--copy-tree
                    (emacs-window-configuration-root config) nil)))
    (emacs-window--reparent root-copy nil)
    (setq emacs-window--root root-copy)
    (let ((sel (emacs-window--find-by-id
                root-copy
                (emacs-window-configuration-selected config))))
      (setq emacs-window--selected
            (or sel (car (emacs-window--all-leaves)))))
    nil))

;;; User-facing window commands

(defun emacs-window--normalize-prefix-number (value)
  "Return VALUE as a plain integer or nil when VALUE is nil."
  (when value
    (if (integerp value)
        value
      (prefix-numeric-value value))))

(defun emacs-window--install-function-p (symbol)
  "Return non-nil when SYMBOL should be (re)defined by this file.

This file defines five unprefixed, Emacs-compatible command names
directly (`split-window-below', `split-window-right', `other-window',
`delete-window', `delete-other-windows') rather than through the
`emacs-window-builtins.el' bridge.  Before this guard existed they were
bare top-level `defun's with no host check at all, so the very first
`(require \\='emacs-window)' under host Emacs -- which
`emacs-window-builtins.el' itself does at its own top -- silently
replaced the host's real subr/Lisp definitions of these five names
with this file's Phase-1 single-frame-model versions.

`(not (boundp \\='emacs-version))' alone is not a reliable \"are we
really inside host Emacs\" test: some NeLisp standalone-reader builds
bind `emacs-version' to a non-string sentinel (so `boundp' is true but
the value is not a version string) rather than leaving it unbound.
Check the NeLisp-only markers `nl-write-file' / `nelisp--write-stdout-bytes'
first, matching `emacs-window-builtins--install-function-p' /
the char-table standalone predicate.  Once the builtin bridge is loaded,
keep its split commands: they enforce `window-min-height' and
`window-min-width', whereas the prefixed tree API permits smaller leaves
for minibuffers and internal layout.  Host Emacs -- where SYMBOL
is already bound to a real subr or dumped Lisp function from
`window.el' -- never has that definition replaced."
  (and (not (and (memq symbol '(split-window-below split-window-right))
                 (featurep 'emacs-window-builtins)))
       (or (fboundp 'nl-write-file)
           (fboundp 'nelisp--write-stdout-bytes)
           (not (boundp 'emacs-version))
           (not (stringp emacs-version))
           (not (fboundp symbol)))))

;;;###autoload
(when (emacs-window--install-function-p 'split-window-below)
  (defun split-window-below (&optional size)
    "Split the selected window into two stacked windows and return the new window.

SIZE, when non-nil, is the size of the new window."
    (interactive
     (list (emacs-window--normalize-prefix-number current-prefix-arg)))
    (emacs-window-split-window-vertically size)))

;;;###autoload
(when (emacs-window--install-function-p 'split-window-right)
  (defun split-window-right (&optional size)
    "Split the selected window side-by-side and return the new window.

SIZE, when non-nil, is the size of the new window."
    (interactive
     (list (emacs-window--normalize-prefix-number current-prefix-arg)))
    (emacs-window-split-window-horizontally size)))

(defun emacs-window-other-window-impl (&optional count all-frames)
  "Select the COUNTth next window and return it.

COUNT defaults to 1.  Negative COUNT cycles backward.  ALL-FRAMES is
accepted for API compatibility and ignored in Phase 1."
  (let* ((n (or count 1))
         (target (emacs-window-selected-window)))
    (dotimes (_ (abs n))
      (setq target
            (if (< n 0)
                (emacs-window-previous-window target nil all-frames)
              (emacs-window-next-window target nil all-frames))))
    (when target
      (emacs-window-select-window target))
    target))

;;;###autoload
(when (emacs-window--install-function-p 'other-window)
  (defun other-window (&optional n all-frames)
    "Select the Nth next window.

N defaults to 1.  Negative N cycles backward.  ALL-FRAMES is accepted
for API compatibility and ignored in Phase 1."
    (interactive "p")
    (emacs-window-other-window-impl n all-frames)))

;;;###autoload
(when (emacs-window--install-function-p 'delete-window)
  (defun delete-window (&optional window)
    "Delete WINDOW, or the selected window if WINDOW is nil."
    (interactive)
    (emacs-window-delete-window window)))

;;;###autoload
(when (emacs-window--install-function-p 'delete-other-windows)
  (defun delete-other-windows (&optional window)
    "Delete every window except WINDOW, or the selected window if WINDOW is nil."
    (interactive)
    (emacs-window-delete-other-windows window)))

;;; E. selection

(defun emacs-window-select-window (window &optional norecord)
  "Select WINDOW, returning it.  Errors if WINDOW is not a live leaf."
  (emacs-window--check-leaf window)
  ;; Window selection owns the buffer/point handoff for all consumers,
  ;; including positioned mouse events and recursive minibuffer readers.
  ;; As in GNU, the selected window has no point of its own: it is its
  ;; buffer's, whichever buffer is current at the time of the call.
  (let* ((old emacs-window--selected)
         (old-buffer (and old (emacs-window-buffer old)))
         (buffer (emacs-window-window-buffer window))
         (same (eq old window)))
    (cond
     (same nil)
     ((nelisp-ec-buffer-p old-buffer)
      (when (eq old-buffer (nelisp-ec-current-buffer))
        (setf (emacs-window-point old) (nelisp-ec-point))))
     ((and (bufferp old-buffer) (buffer-live-p old-buffer))
      (setf (emacs-window-point old)
            (if (eq old-buffer (current-buffer))
                (point)
              (with-current-buffer old-buffer (point))))))
    (setq emacs-window--selected window)
    (cond
     ((nelisp-ec-buffer-p buffer)
      (nelisp-ec-set-buffer buffer)
      (unless same (nelisp-ec-goto-char (emacs-window-point window))))
     ((and (bufferp buffer) (buffer-live-p buffer))
      (nelisp-ec-clear-current-buffer)
      (set-buffer buffer)
      (unless same (goto-char (emacs-window-point window))))))
  (unless norecord
    (setf (emacs-window-use-time window)
          (cl-incf emacs-window--use-time-counter))
    (when (fboundp 'nelisp-buffer-record-buffer)
      (nelisp-buffer-record-buffer (emacs-window-window-buffer window)))
    (when (fboundp 'nelisp-buffer--run-list-update-hook)
      (nelisp-buffer--run-list-update-hook
       (emacs-window-window-buffer window))))
  window)

(defmacro emacs-window-save-selected-window (&rest body)
  "Run BODY without permanently changing the selected window."
  (declare (indent 0) (debug (body)))
  (let ((saved (gensym "saved-")))
    `(save-current-buffer
       (nelisp-ec-save-current-buffer
         (let ((,saved (emacs-window-selected-window)))
           (unwind-protect
               (progn ,@body)
             (when (and (emacs-window-p ,saved)
                        (not (emacs-window-deleted-p ,saved)))
               (emacs-window-select-window ,saved t))))))))

(defmacro emacs-window-with-selected-window (window &rest body)
  "Select WINDOW, run BODY, restore previous selection."
  (declare (indent 1) (debug (form body)))
  (let ((win (gensym "win-")))
    `(let ((,win ,window))
       (emacs-window-save-selected-window
         (emacs-window-select-window ,win)
         ,@body))))

;;; F. newer window helpers (Phase 1 §4.3, 8 APIs)
;;
;; Thin layer of widely-used helpers expected by host Emacs 24+ code.
;; The split-window-{below,right} pair matches the Emacs 24 rename of
;; -vertically / -horizontally and keeps the same argument shape.
;; other-window mirrors C-x o semantics: cycle the leaf list by N and
;; select the result.  enlarge/shrink-window are intentionally MVP: they
;; redistribute size with the *immediate* next sibling under a
;; same-direction split parent; cross-tree redistribution lands in
;; Phase 11 once the redisplay engine drives resize.

;;;###autoload
(defun emacs-window-split-window-below (&optional size)
  "Split the selected window into two stacked windows.
Emacs 24+ alias of `emacs-window-split-window-vertically'."
  (emacs-window-split-window nil size 'below))

;;;###autoload
(defun emacs-window-split-window-right (&optional size)
  "Split the selected window into two side-by-side windows.
Emacs 24+ alias of `emacs-window-split-window-horizontally'."
  (emacs-window-split-window nil size 'right))

(defmacro emacs-window--record-slot (window slot)
  "Access WINDOW's SLOT after its exact record type has been checked."
  `(aref ,window ,(cl-struct-slot-offset 'emacs-window slot)))

;;;###autoload
(defun emacs-window-window-live-p (window)
  "Return non-nil iff WINDOW is a live leaf window.
Internal split nodes return nil — only leaf windows that display a
buffer are \"live\" in the Emacs sense."
  (and (recordp window)
       (if (eq (aref window 0) 'emacs-window)
           (and (emacs-window--record-slot window leaf-p)
                (not (emacs-window--record-slot window deleted-p)))
         (and (emacs-window-p window)
              (emacs-window-leaf-p window)
              (not (emacs-window-deleted-p window))))))

;;;###autoload
(defun emacs-window-window-valid-p (window)
  "Return non-nil iff WINDOW is a valid (= non-deleted) window record.
Both leaves and internal split nodes return t until they are deleted."
  (and (emacs-window-p window)
       (not (emacs-window-deleted-p window))))

;;;###autoload
(defun emacs-window-frame-selected-window (&optional _frame)
  "Return the selected window of FRAME.
Phase 1 has a single implicit frame so this delegates to
`emacs-window-selected-window' regardless of FRAME."
  (emacs-window-selected-window))

;;;###autoload
(defun emacs-window-other-window (n &optional _all-frames)
  "Select the window N leaves forward (or backward when N is negative).
Wraps around the live-leaf list.  Returns the newly selected window.
ALL-FRAMES is accepted for ABI compatibility but ignored in Phase 1."
  (emacs-window--ensure-root)
  (let* ((leaves (emacs-window--all-leaves))
         (len    (length leaves)))
    (when (zerop len)
      (signal 'emacs-window-error '("No live windows")))
    (let* ((cur     (or emacs-window--selected (car leaves)))
           (idx     (or (cl-position cur leaves) 0))
           (new-idx (mod (+ idx n) len)))
      (emacs-window-select-window (nth new-idx leaves)))))

(defun emacs-window--resize-sibling-pair (win delta horizontal)
  "Add DELTA to WIN's size on the HORIZONTAL axis, taking from a sibling.
HORIZONTAL non-nil = column adjustment; nil = line adjustment.  WIN's
parent must split in the same direction (= `horizontal' for cols,
`vertical' for lines).  Picks the next sibling if any, else the
previous one."
  (let* ((parent (emacs-window-parent win))
         (want   (if horizontal 'horizontal 'vertical)))
    (unless parent
      (signal 'emacs-window-too-small (list win)))
    (unless (eq (emacs-window-direction parent) want)
      (signal 'emacs-window-too-small (list win)))
    (let* ((sibs (emacs-window-children parent))
           (idx  (cl-position win sibs))
           (next (or (nth (1+ idx) sibs)
                     (and (> idx 0) (nth (1- idx) sibs)))))
      (unless next
        (signal 'emacs-window-too-small (list win)))
      (let* ((win-size  (if horizontal
                            (emacs-window-total-cols win)
                          (emacs-window-total-lines win)))
             (next-size (if horizontal
                            (emacs-window-total-cols next)
                          (emacs-window-total-lines next)))
             (min-size  (if horizontal
                            emacs-window--min-cols
                          emacs-window--min-lines))
             (new-win   (+ win-size delta))
             (new-next  (- next-size delta)))
        (when (or (< new-win min-size) (< new-next min-size))
          (signal 'emacs-window-too-small (list win delta)))
        (if horizontal
            (setf (emacs-window-total-cols win)  new-win
                  (emacs-window-total-cols next) new-next)
          (setf (emacs-window-total-lines win)  new-win
                (emacs-window-total-lines next) new-next))
        delta))))

;;;###autoload
(defun emacs-window-enlarge-window (size &optional horizontal)
  "Enlarge the selected window by SIZE lines (or cols if HORIZONTAL).
Borrows the space from the immediate next sibling in the same-direction
split parent.  Signals `emacs-window-too-small' when the resize would
push either window below the minimum size, or when the parent split
direction doesn't match the requested axis."
  (emacs-window--layout-changed)
  (let ((win (emacs-window-selected-window)))
    (emacs-window--check-leaf win)
    (emacs-window--resize-sibling-pair win size horizontal)
    nil))

;;;###autoload
(defun emacs-window-shrink-window (size &optional horizontal)
  "Shrink the selected window by SIZE lines (or cols if HORIZONTAL).
Inverse of `emacs-window-enlarge-window'.  Same constraints apply."
  (emacs-window-enlarge-window (- size) horizontal))

(defun emacs-window--special-buffer-p (buffer)
  "Return non-nil if BUFFER is a special buffer (name like `*...*').
Special buffers (help, completion, compilation, grep, ...) follow the M3
popup window rule rather than taking over an editing window."
  (let ((name (and (nelisp-ec-buffer-p buffer)
                   (nelisp-ec-buffer-name buffer))))
    (and (stringp name) (string-prefix-p "*" name))))

(defun emacs-window--popup-window (&optional except)
  "Return a window already displaying a special buffer, or nil.
A window showing EXCEPT (a buffer) is skipped so the same buffer is not
counted as its own popup target."
  (cl-loop for w in (emacs-window-window-list)
           for b = (emacs-window-buffer w)
           when (and (not (eq b except))
                     (emacs-window--special-buffer-p b))
           return w))

(defun emacs-window-display-buffer (buffer-or-name &optional _action _frame)
  "Display BUFFER-OR-NAME in a window and return that window.

Minimal `display-buffer' policy for the standalone editor:
- if some live window already shows the buffer, reuse it;
- else if there is more than one live window, reuse a non-selected one;
- else split the selected window below and use the new window.

ACTION and FRAME are accepted for call-compatibility and otherwise ignored.
BUFFER-OR-NAME must resolve to an existing `nelisp-ec' buffer (object, or a
name present in `nelisp-ec--buffers')."
  (ignore _action _frame)
  (emacs-window--ensure-root)
  (let* ((buffer (cond
                  ((nelisp-ec-buffer-p buffer-or-name) buffer-or-name)
                  ((stringp buffer-or-name)
                   (or (cdr (assoc buffer-or-name nelisp-ec--buffers))
                       (signal 'emacs-window-error
                               (list "no such buffer" buffer-or-name))))
                  (t (signal 'wrong-type-argument
                             (list 'nelisp-ec-buffer-p buffer-or-name)))))
         (existing (emacs-window-get-buffer-window buffer)))
    (or existing
        (let* ((selected (emacs-window-selected-window))
               (others (delq selected (emacs-window-window-list)))
               ;; Special buffers reuse an existing popup window so help,
               ;; completion and grep share one window instead of each
               ;; splitting a new one.
               (popup (and (emacs-window--special-buffer-p buffer)
                           (emacs-window--popup-window buffer)))
               (target (or popup (car others)
                           (emacs-window-split-window-below))))
          (emacs-window-set-window-buffer target buffer)
          target))))

(defun emacs-window-pop-to-buffer (buffer-or-name &optional action _norecord)
  "Display BUFFER-OR-NAME via `emacs-window-display-buffer' and select its window.
ACTION is forwarded to `emacs-window-display-buffer'; NORECORD is ignored.
Returns the displayed buffer."
  (let* ((window (emacs-window-display-buffer buffer-or-name action))
         (buffer (emacs-window-buffer window)))
    (emacs-window-select-window window)
    ;; Selecting a window makes its buffer current (as in Emacs).
    (nelisp-ec-set-buffer buffer)
    buffer))

(defun emacs-window-quit-window (&optional kill window)
  "Quit WINDOW (default the selected window): stop displaying its buffer.

If more than one live window exists, delete WINDOW — this closes a popup
such as a `*Help*' window and returns to the editing layout.  Otherwise
switch WINDOW to another live buffer, leaving the quit buffer buried.  With
KILL non-nil, kill the quit buffer afterward.  Returns nil.

This is the `q' complement to `emacs-window-display-buffer' for the
help/completion/popup workflow."
  (emacs-window--ensure-root)
  (let* ((w (or window (emacs-window-selected-window)))
         (buf (emacs-window-buffer w)))
    ;; The minibuffer window is not part of the ordinary tree, so it does
    ;; not count as a second window to fall back on.
    (if (> (length (cl-remove-if
                    (lambda (win) (emacs-window-window-parameter win 'minibuffer))
                    (emacs-window-window-list)))
           1)
        (emacs-window-delete-window w)
      (let ((other (cl-loop for b in (buffer-list)
                            when (and (not (eq b buf))
                                      (not (string-prefix-p " " (buffer-name b))))
                            return b)))
        (when other
          (emacs-window-set-window-buffer w other)
          (when (eq w (emacs-window-selected-window))
            (set-buffer other)))))
    (when (and kill (buffer-live-p buf)
               ;; only kill once it is no longer displayed anywhere
               (not (get-buffer-window buf)))
      (kill-buffer buf))
    nil))

;;; Buffer fitting and tree-preserving resizing.
;; Sizes remain in the shared renderer's canonical cells. Pixel requests are
;; converted with the owning frame's realized metrics, never the old 8x16
;; pseudo-pixel constants. No app/frontend command owns this behavior.
(defvar window-min-height 4)
(defvar window-min-width 10)
(defvar window-safe-min-height 2)
(defvar window-safe-min-width 2)
(defvar window-resize-pixelwise nil)
(defvar window-combination-resize nil)
(defvar fit-window-to-buffer-horizontally nil)
(defvar fit-frame-to-buffer nil)

(defun emacs-window--buffer-value (buffer variable)
  "Read VARIABLE in either supported buffer family."
  (if (nelisp-ec-buffer-p buffer)
      (nelisp-ec-with-current-buffer buffer (symbol-value variable))
    (with-current-buffer buffer (symbol-value variable))))

(defun emacs-window--apply-buffer-margins (window buffer)
  "Install BUFFER's margin widths in WINDOW."
  (let ((left (emacs-window--buffer-value buffer 'left-margin-width))
        (right (emacs-window--buffer-value buffer 'right-margin-width)))
    (when (or (and left (> left 0)) (and right (> right 0))
              (emacs-window--margins window))
      (emacs-window--set-margins window left right))))

(defun emacs-window--tab-line-rows (window)
  "Return the number of tab-line rows in live WINDOW."
  (let ((format (cdr (assq 'tab-line-format (emacs-window-parameters window)))))
    (if (and (> (emacs-window-total-lines window) 2)
             (not (eq format 'none))
             (or format
                 (emacs-window--buffer-value (emacs-window-buffer window)
                                             'tab-line-format))
             (not (eq window (minibuffer-window))))
        1
      0)))

(defun emacs-window--axis-size (window horizontal)
  (if horizontal (emacs-window-total-cols window)
    (emacs-window-total-lines window)))

(defun emacs-window--sizing-frame (window)
  "Resolve the shared frame owner, including the initial window sentinel."
  (let ((frame (emacs-window-window-frame window)))
    (if (fboundp 'emacs-frame-window-frame)
        (emacs-frame-window-frame frame)
      frame)))

(defun emacs-window--cell-size (window horizontal)
  (let ((frame (emacs-window--sizing-frame window)))
    (cond
     ((or (fboundp 'nl-write-file) (fboundp 'nelisp--write-stdout-bytes))
      ;; The public accessors take a public frame, not the shared owner record.
      (setq frame (window-frame window))
      (if horizontal (frame-char-width frame) (frame-char-height frame)))
     ((fboundp 'emacs-frame-frame-char-width)
      (if horizontal (emacs-frame-frame-char-width frame)
        (emacs-frame-frame-char-height frame)))
     (t (if horizontal emacs-window--pixel-col-px emacs-window--pixel-line-px)))))

(defun emacs-window--decoration-lines (window &optional which)
  "Count WINDOW's enabled mode/header/tab lines as requested by WHICH."
  (let ((buffer (emacs-window-window-buffer window)) (count 0))
    (dolist (entry '((mode-line . mode-line-format)
                     (header-line . header-line-format)
                     (tab-line . tab-line-format)))
      (when (and (or (eq which t) (eq which (car entry)))
                 (boundp (cdr entry))
                 (emacs-window--buffer-value buffer (cdr entry)))
        (setq count (1+ count))))
    count))

(defun emacs-window--size-bounds (window horizontal ignore)
  "Return the minimum and maximum cell sizes permitted for WINDOW."
  (let* ((size (emacs-window--axis-size window horizontal))
         (children (emacs-window-children window))
         (safe (if horizontal window-safe-min-width window-safe-min-height))
         (minimum (if horizontal window-min-width window-min-height))
         (unlimited 1000000))
    (if (null children)
        (let* ((buffer (emacs-window-window-buffer window))
               (fixed (and (boundp 'window-size-fixed)
                           (emacs-window--buffer-value buffer 'window-size-fixed)))
               (preserved (emacs-window-window-parameter window 'window-preserved-size))
               (ignored (or (eq ignore window)
                            (and ignore (not (emacs-window-p ignore))
                                 (not (eq ignore 'preserved))))))
          (if (and (not ignored)
                   (or (eq fixed t) (eq fixed (if horizontal 'width 'height))
                       (and (not (eq ignore 'preserved))
                            (eq (car preserved) buffer)
                            (numberp (nth (if horizontal 1 2) preserved))
                            (= (nth (if horizontal 1 2) preserved)
                               (* (emacs-window--cell-size window horizontal)
                                  (if horizontal size
                                    (max 1 (- size (emacs-window--decoration-lines window t)))))))))
              (cons size size)
            (cons (max safe (if ignored 0 minimum)
                       (if horizontal 0 (1+ (emacs-window--decoration-lines window t))))
                  unlimited)))
      (let ((parallel (eq (emacs-window-direction window)
                          (if horizontal 'horizontal 'vertical)))
            (low 0) (high (if (eq (emacs-window-direction window)
                                  (if horizontal 'horizontal 'vertical)) 0 unlimited)))
        (dolist (child children)
          (let ((bounds (emacs-window--size-bounds child horizontal ignore)))
            (setq low (if parallel (+ low (car bounds)) (max low (car bounds)))
                  high (if parallel (+ high (cdr bounds)) (min high (cdr bounds))))))
        (cons low high)))))

(defun emacs-window--resize-branch (window horizontal)
  "Find WINDOW's branch in the nearest combination on HORIZONTAL's axis."
  (let ((branch window) (axis (if horizontal 'horizontal 'vertical)))
    (while (and (emacs-window-parent branch)
                (not (eq (emacs-window-direction (emacs-window-parent branch)) axis)))
      (setq branch (emacs-window-parent branch)))
    branch))

(defun emacs-window--resize-bounds (window horizontal ignore)
  "Return the feasible delta interval without changing any window."
  (let* ((branch (emacs-window--resize-branch window horizontal))
         (parent (emacs-window-parent branch)))
    (if (null parent) (cons 0 0)
      (let* ((bounds (emacs-window--size-bounds branch horizontal ignore))
             (size (emacs-window--axis-size branch horizontal))
             (low (- (car bounds) size)) (high (- (cdr bounds) size))
             (shrink 0) (grow 0))
        (dolist (sibling (emacs-window-children parent))
          (unless (eq sibling branch)
            (let ((b (emacs-window--size-bounds sibling horizontal ignore))
                  (s (emacs-window--axis-size sibling horizontal)))
              (setq shrink (+ shrink (- s (car b)))
                    grow (+ grow (- (cdr b) s))))))
        (cons (max low (- grow)) (min high shrink))))))

(defun emacs-window--distribute-sizes (nodes total horizontal ignore)
  "Allocate TOTAL cells proportionally, respecting every NODE's limits."
  (let ((sizes (mapcar (lambda (node) (emacs-window--axis-size node horizontal)) nodes))
        (remaining (- total (apply #'+ (mapcar (lambda (node) (emacs-window--axis-size node horizontal)) nodes)))))
    (while (/= remaining 0)
      (let ((available nil) (weight 0) (before remaining) (tail nodes) (values sizes))
        (while tail
          (let* ((bounds (emacs-window--size-bounds (car tail) horizontal ignore))
                 (capacity (if (> remaining 0) (- (cdr bounds) (car values))
                             (- (car values) (car bounds)))))
            (when (> capacity 0)
              (push (list values capacity (max 1 (car values))) available)
              (setq weight (+ weight (max 1 (car values))))))
          (setq tail (cdr tail) values (cdr values)))
        (unless available (error "Cannot resize window combination"))
        (dolist (entry (nreverse available))
          (when (/= remaining 0)
            (let* ((amount (min (abs remaining) (nth 1 entry)
                                (max 1 (/ (* (abs before) (nth 2 entry)) weight))))
                   (delta (if (> remaining 0) amount (- amount))))
              (setcar (car entry) (+ (caar entry) delta))
              (setq remaining (- remaining delta)))))
        (when (= remaining before) (error "Cannot resize window combination"))))
    sizes))

(defun emacs-window--size-plan (window size horizontal ignore)
  "Build an atomic resize plan; no geometry is changed while validating."
  (let ((bounds (emacs-window--size-bounds window horizontal ignore))
        (children (emacs-window-children window)) (plan (list (cons window size))))
    (unless (and (>= size (car bounds)) (<= size (cdr bounds)))
      (error "Cannot resize window"))
    (when children
      (let ((sizes (if (eq (emacs-window-direction window)
                          (if horizontal 'horizontal 'vertical))
                       (emacs-window--distribute-sizes children size horizontal ignore)
                     (mapcar (lambda (_) size) children))))
        (while children
          (setq plan (append plan (emacs-window--size-plan (car children) (car sizes) horizontal ignore))
                children (cdr children) sizes (cdr sizes)))))
    plan))

(defun emacs-window-window-resize (window delta &optional horizontal ignore pixelwise)
  "Resize WINDOW by DELTA without deleting windows, as GNU `window-resize'.
Respect minimum/fixed sizes unless IGNORE requests otherwise. Resize the
neighbor when possible, otherwise distribute the change across siblings.
PIXELWISE uses the owning frame's cell metrics; fractional cells are rounded
by the grid renderer. Return t after applying an atomic geometry plan."
  (emacs-window--layout-changed)
  (let* ((window (emacs-window-get-window window))
         (branch (emacs-window--resize-branch window horizontal))
         (parent (emacs-window-parent branch)))
    (emacs-window--check-live window)
    (unless (numberp delta) (signal 'wrong-type-argument (list 'numberp delta)))
    (unless (emacs-window-parent window) (error "Cannot resize the root window of a frame"))
    (unless parent (error "Cannot resize window"))
    (when pixelwise (setq delta (round (/ (float delta) (emacs-window--cell-size window horizontal)))))
    (let* ((bounds (emacs-window--resize-bounds window horizontal ignore))
           (siblings (delq branch (copy-sequence (emacs-window-children parent))))
           (neighbors (cdr (memq branch (emacs-window-children parent))))
           (neighbor (or (car neighbors) (car (last siblings))))
           (nsize (emacs-window--axis-size neighbor horizontal))
           (nbounds (emacs-window--size-bounds neighbor horizontal ignore))
           (plan nil))
      ;; GNU retries without soft preservation constraints before failing;
      ;; fixed buffer dimensions remain hard constraints.
      (when (and (not ignore) (or (< delta (car bounds)) (> delta (cdr bounds))))
        (setq ignore 'preserved bounds (emacs-window--resize-bounds window horizontal ignore)
              nbounds (emacs-window--size-bounds neighbor horizontal ignore)))
      (unless (and (>= delta (car bounds)) (<= delta (cdr bounds))) (error "Cannot resize window"))
      (setq plan (emacs-window--size-plan branch (+ (emacs-window--axis-size branch horizontal) delta) horizontal ignore))
      (if (and (not (eq window-combination-resize t))
               (<= (car nbounds) (- nsize delta)) (<= (- nsize delta) (cdr nbounds)))
          (setq plan (append plan (emacs-window--size-plan neighbor (- nsize delta) horizontal ignore)))
        (let ((sizes (emacs-window--distribute-sizes siblings
                       (- (apply #'+ (mapcar (lambda (node) (emacs-window--axis-size node horizontal)) siblings)) delta)
                       horizontal ignore)))
          (while siblings
            (setq plan (append plan (emacs-window--size-plan (car siblings) (car sizes) horizontal ignore))
                  siblings (cdr siblings) sizes (cdr sizes)))))
      (dolist (entry plan)
        (if horizontal (setf (emacs-window-total-cols (car entry)) (cdr entry))
          (setf (emacs-window-total-lines (car entry)) (cdr entry))))
      t)))

(defun emacs-window-fit-window-to-buffer (&optional window max-height min-height max-width min-width preserve-size)
  "Fit a live WINDOW to its accessible buffer, respecting GNU sizing policy.
Fit height in vertical combinations, and width in horizontal combinations
when `fit-window-to-buffer-horizontally' enables it. Bounds include the
window's decorations. A root window is left alone unless frame fitting was
explicitly requested. Return nil, as the ordinary GNU fitting path does."
  (let* ((window (emacs-window-get-window window))
         (parent (emacs-window-parent window))
         (horizontal (and parent (eq (emacs-window-direction parent) 'horizontal))))
    (emacs-window--check-leaf window)
    (cond
     ((null parent)
      (when fit-frame-to-buffer
        (fit-frame-to-buffer (emacs-window--sizing-frame window)
                             max-height min-height max-width min-width
                             (and (memq fit-frame-to-buffer '(vertically horizontally)) fit-frame-to-buffer))))
     ((and (if horizontal fit-window-to-buffer-horizontally
             (not (eq fit-window-to-buffer-horizontally 'only)))
           (let ((bounds (emacs-window--size-bounds window horizontal 'preserved)))
             (/= (car bounds) (cdr bounds))))
      (let* ((size (emacs-window--axis-size window horizontal))
             (cell (emacs-window--cell-size window horizontal))
             (bounds (emacs-window--resize-bounds window horizontal window))
             (minimum (if horizontal min-width min-height))
             (maximum (if horizontal max-width max-height))
             (measured (emacs-window-text-pixel-size
                        window (and horizontal (emacs-window-start window))
                        (if horizontal nil t)
                        (and horizontal (* (emacs-window-total-cols emacs-window--root) cell))
                        (and horizontal (* (max 1 (- (emacs-window-total-lines window)
                                                    (emacs-window--decoration-lines window t)))
                                           (emacs-window--cell-size window nil)))
                        (not horizontal)))
             (wanted (/ (+ (if horizontal (car measured) (cdr measured)) cell -1) cell))
             (low (max (if horizontal window-safe-min-width window-safe-min-height)
                       (if (numberp minimum) minimum
                         (if horizontal window-min-width window-min-height))))
             (high (min (+ size (cdr bounds)) (if (numberp maximum) maximum 1000000)))
             (new (max low (min high wanted))))
        (unless (= new size)
          (condition-case nil
              (progn
                (let ((previous (emacs-window-window-parameter window 'window-preserved-size)))
                  (emacs-window-set-window-parameter
                   window 'window-preserved-size
                   (list (emacs-window-window-buffer window)
                         (and (not horizontal) (nth 1 previous))
                         (and horizontal (nth 2 previous)))))
                (emacs-window-window-resize window (- new size) horizontal window)
                (when preserve-size
                  (let* ((previous (emacs-window-window-parameter window 'window-preserved-size))
                         (width (if horizontal (* new cell) (nth 1 previous)))
                         (height (if horizontal (nth 2 previous)
                                   (* (max 1 (- new (emacs-window--decoration-lines window t))) cell))))
                    (emacs-window-set-window-parameter window 'window-preserved-size
                     (list (emacs-window-window-buffer window) width height)))))
            (error nil))))))))

(defun emacs-window-shrink-window-if-larger-than-buffer (&optional window)
  "Shrink a vertically combined, unscrolled WINDOW to its buffer's height."
  (let* ((window (emacs-window-get-window window))
         (buffer (emacs-window-window-buffer window))
         (minimum (if (nelisp-ec-buffer-p buffer)
                      (nelisp-ec-with-current-buffer buffer (nelisp-ec-point-min))
                    (with-current-buffer buffer (point-min)))))
    (emacs-window--check-leaf window)
    (when (and (emacs-window-parent window)
               (eq (emacs-window-direction (emacs-window-parent window)) 'vertical)
               (not noninteractive)
               (<= (emacs-window-start window) minimum))
      (emacs-window-fit-window-to-buffer window (emacs-window-total-lines window)))))

(defun emacs-window-text-pixel-size (&optional window from to x-limit y-limit mode-lines ignore-line-at-end measurement-buffer)
  "Measure accessible text in WINDOW using its frame's canonical grid.
FROM/TO accept positions or t, X-LIMIT defaults to the body width, t means
unbounded; Y-LIMIT caps text height. Include requested MODE-LINES only when
present. A terminating newline has no additional text row. This uses the
same fixed cell layout as shared redisplay; variable-height faces and image
replacement glyphs are outside that renderer's current contract."
  (let* ((window (emacs-window-get-window window))
         (buffer (or measurement-buffer (emacs-window-window-buffer window)))
         (frame (emacs-window-window-frame window))
         (cw (emacs-window--cell-size window t))
         (ch (emacs-window--cell-size window nil))
         (pure (nelisp-ec-buffer-p buffer))
         (low (if pure (nelisp-ec-with-current-buffer buffer (nelisp-ec-point-min))
                (with-current-buffer buffer (point-min))))
         (high (if pure (nelisp-ec-with-current-buffer buffer (nelisp-ec-point-max))
                 (with-current-buffer buffer (point-max))))
         (offset (and (consp from) (cdr from)))
         (start (if (consp from) (car from) from))
         (end to)
         (text nil) (width 0) (height 0) (initial-columns 0) (text-rows 0) (first-line t)
         (truncate (and (boundp 'truncate-lines) (emacs-window--buffer-value buffer 'truncate-lines)))
         (tabs (if (boundp 'tab-width) (emacs-window--buffer-value buffer 'tab-width) 8))
         (limit (cond ((eq x-limit t) 1000000000)
                      ((numberp x-limit) (max 1 x-limit))
                      (t (* (max 1 (1- (emacs-window--text-cols window))) cw)))))
    (emacs-window--check-leaf window)
    (setq start (cond ((or (null start) (eq start t)) low)
                      ((markerp start) (marker-position start))
                      ((integerp start) start)
                      (t (signal 'wrong-type-argument (list 'integer-or-marker-p start))))
          end (cond ((or (null end) (eq end t)) high)
                    ((markerp end) (marker-position end))
                    ((integerp end) end)
                    (t (signal 'wrong-type-argument (list 'integer-or-marker-p end)))))
    (setq start (max low (min high start)) end (max low (min high end)))
    (when (and (numberp offset) (> offset 0))
      (let* ((rest (if pure (nelisp-ec-with-current-buffer buffer (nelisp-ec-buffer-substring start high))
                     (with-current-buffer buffer (buffer-substring start high))))
             (rows (/ offset ch)) (index 0) (last-start start))
        (while (and (> rows 0) (< index (length rest)))
          (if (= (aref rest index) ?\n)
              (progn
                (when (< (1+ index) (length rest)) (setq last-start (+ start index 1)))
                (setq rows (1- rows))))
          (setq index (1+ index)))
        (setq start last-start)))
    ;; FROM starts at its display column, not at a fresh line.  GNU reports
    ;; absolute line extents across rows, but subtracts that starting column
    ;; when both endpoints occupy the same display row.
    (let ((prefix (if pure
                      (nelisp-ec-with-current-buffer buffer (nelisp-ec-buffer-substring low start))
                    (with-current-buffer buffer (buffer-substring low start))))
          (index 0))
      (while (< index (length prefix))
        (let ((char (aref prefix index)))
          (setq initial-columns
                (cond ((= char ?\n) 0)
                      ((= char ?\t) (+ initial-columns (- (max 1 tabs) (% initial-columns (max 1 tabs)))))
                      (t (+ initial-columns (max 0 (char-width char)))))))
        (setq index (1+ index))))
    (unless truncate
      (setq initial-columns (% initial-columns (max 1 (/ limit cw)))))
    (setq text (if pure (nelisp-ec-with-current-buffer buffer (nelisp-ec-buffer-substring start (max start end)))
                 (with-current-buffer buffer (buffer-substring start (max start end)))))
    ;; GNU FROM=t excludes the first empty row; TO=t excludes final empty
    ;; rows, whereas nil keeps empty rows before the terminating newline.
    (when (and (eq from t) (> (length text) 0) (= (aref text 0) ?\n))
      (setq text (substring text 1)))
    (when (eq to t)
      (while (and (> (length text) 0) (= (aref text (1- (length text))) ?\n))
        (setq text (substring text 0 -1))))
    (let ((lines (split-string text "\n" nil)))
      (when (or (and (= (length text) 0) (= low high))
                (and (> (length text) 0) (= (aref text (1- (length text))) ?\n)))
        (setq lines (butlast lines)))
      (dolist (line lines)
        (let ((columns (if first-line initial-columns 0)) (index 0))
          (while (< index (length line))
            (let ((char (aref line index)))
              (setq columns (+ columns (if (= char ?\t)
                                           (- (max 1 tabs) (% columns (max 1 tabs)))
                                         (max 0 (char-width char))))))
            (setq index (1+ index)))
          (let* ((measured
                  (and (= initial-columns 0)
                       (not (string-match-p "\t" line))
                       (fboundp 'emacs-frame-pixels--measure-line)
                       (emacs-frame-pixels--measure-line line)))
                 (pixels (if measured (car measured) (* columns cw)))
                 (rows (if truncate 1 (max 1 (ceiling (/ (float pixels) limit)))))
                 (shown (if (numberp y-limit) (max 0 (min rows (ceiling (/ (float (- y-limit height)) ch)))) rows)))
            (setq text-rows (+ text-rows rows))
            (when (> shown 0)
              (setq width (max width (min limit pixels))
                    height (+ height (* shown ch)))))
          ;; Later lines begin at column zero.
          (setq first-line nil))))
    (when (and (= text-rows 1) (not (string-match-p "\n" text))
               ;; TO exactly at a continuation boundary belongs to the next
               ;; display row; retain the completed row's absolute extent.
               (or truncate (< width limit)))
      ;; At an empty interval on a newline GNU's iterator resets the end
      ;; coordinate before subtracting the starting column (even if negative).
      (when (and (= start end)
                 (eq (if pure
                         (when (< start high)
                           (aref (nelisp-ec-with-current-buffer buffer
                                   (nelisp-ec-buffer-substring start (1+ start))) 0))
                       (with-current-buffer buffer (char-after start))) ?\n))
        (setq width 0))
      (setq width (- width (* initial-columns cw)))
      (when (and (= start end) (= initial-columns 0)) (setq height 0)))
    (when ignore-line-at-end (setq height (max 0 (- height ch))))
    (setq height (+ (if (numberp y-limit) (min y-limit height) height)
                    (* ch (emacs-window--decoration-lines window mode-lines))))
    (if (and (consp from) offset (/= offset 0))
        (list width height start) (cons width height))))

(provide 'emacs-window)

;;; emacs-window.el ends here
