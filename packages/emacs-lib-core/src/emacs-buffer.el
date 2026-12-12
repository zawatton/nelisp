;;; emacs-buffer.el --- Emacs C buffer.c port on top of nelisp-emacs-compat  -*- lexical-binding: t; -*-

;; Phase 1 module 1/6 per nelisp-emacs Doc 01 (DRAFT v0).
;; Layer: nelisp-emacs (Layer 2 extension on top of NeLisp).
;; Namespace: `emacs-buffer-' so loading inside a host Emacs does NOT
;; shadow `make-local-variable', `buffer-local-variables', etc.
;;
;; Foundation contract:
;;   - `nelisp-emacs-compat' (T39 SHIPPED, 31 API) provides the buffer
;;     struct (`nelisp-ec-buffer'), point/narrow/marker/search/edit
;;     primitives.  We never `setf' its struct slots from this module
;;     except to *read* them (= treat as opaque).  All buffer mutation
;;     goes through `nelisp-ec-*' API.
;;   - This module does NOT extend the `nelisp-ec-buffer' cl-defstruct
;;     (we cannot, without forking T39).  Instead we maintain a parallel
;;     side-table (`emacs-buffer--state', a hash keyed by buffer object)
;;     that holds the extended per-buffer state (buffer-local bindings,
;;     undo list, modified tick, text-property intervals, indirect
;;     base-buffer reference, etc.).
;;
;; API surface (~30 public APIs across 5 categories):
;;
;;   A. buffer-local variables  (10 APIs)
;;      make-local-variable / make-variable-buffer-local
;;      buffer-local-variables / buffer-local-value
;;      local-variable-p / local-variable-if-set-p
;;      default-value / default-boundp / setq-default (macro)
;;      kill-local-variable / kill-all-local-variables
;;
;;   B. text-property MVP  (5 APIs — Doc 41 Phase 9c will extend
;;      with face/display/overlay/keymap)
;;      put-text-property / get-text-property
;;      add-text-properties / remove-text-properties
;;      text-property-at
;;
;;   C. undo system  (5 APIs)
;;      buffer-undo-list (var)
;;      undo / undo-boundary
;;      buffer-disable-undo / buffer-enable-undo
;;
;;   D. modification tracking  (5 APIs)
;;      buffer-modified-p / set-buffer-modified-p
;;      restore-buffer-modified-p
;;      modify-without-undo (macro)
;;      buffer-chars-modified-tick
;;
;;   E. additional buffer ops  (5 APIs)
;;      clone-indirect-buffer / buffer-base-buffer
;;      buffer-list / buffers-by-mode (helper)
;;      generate-new-buffer-name
;;
;; Non-goals (deferred per task spec):
;;   - text-property face/display/overlay/keymap (Doc 41 Phase 9c)
;;   - syntax table (separate module)
;;   - multibyte buffer encoding (already nelisp-coding)
;;   - file integration (already nelisp-emacs-compat-fileio)

;;; Code:

(require 'cl-lib)
(require 'nelisp-emacs-compat)

(defun emacs-buffer--core-locals-p ()
  "Return non-nil when the runtime itself implements buffer-local variables.
The NeLisp core then binds, unwinds and reads buffer-local values the GNU
way, and this file's swap engine must stay out of the way.  The engine
keeps one global cell per variable and swaps it on every buffer switch,
so it cannot tell a `let' of the default value from one of a local
value: a `let' around code that makes the variable local in another
buffer was unwound into that buffer's local value."
  (and (fboundp 'nelisp--repr)
       (fboundp 'nelisp-buffer-local-make)))

;;; Errors

(define-error 'emacs-buffer-error "emacs-buffer error")
(define-error 'emacs-buffer-not-local
  "Variable is not buffer-local in this buffer" 'emacs-buffer-error)
(define-error 'emacs-buffer-undo-disabled
  "Undo is disabled for this buffer" 'emacs-buffer-error)
(define-error 'text-read-only
  "Attempt to modify read-only text" 'emacs-buffer-error)

;;; Side-table: per-buffer extended state

(cl-defstruct (emacs-buffer--ext
               (:constructor emacs-buffer--ext-make)
               (:constructor emacs-buffer--string-ext (text-props))
               (:copier nil)
               (:predicate emacs-buffer--ext-p))
  "Extended per-buffer state held outside the `nelisp-ec-buffer' struct.

Slots:
- LOCALS         : alist (SYMBOL . VALUE) of buffer-local bindings.
                   Membership = bound buffer-locally in this buffer.
- AUTO-LOCAL-P   : t if `kill-all-local-variables' should preserve
                   permanent-local marks (currently nil placeholder).
- UNDO-LIST      : Emacs-style list, or t = undo-disabled.  Each
                   non-nil entry is a record like (TEXT . POSITION),
                   (BEG . END) for deletion, or nil = boundary.
- TEXT-PROPS     : sorted list of intervals (START END . PLIST) where
                   START / END are 1-based, half-open [START, END).
                   MVP only; Doc 41 will add full interval-tree.
- MODIFIED-TICK  : monotonically increasing counter incremented on
                   every text-property mutation (= read by
                   `buffer-chars-modified-tick').  Phase 3.C.1 includes
                   `face' / `display' / `invisible' propagation.
- TEXT-TICK      : Phase 3.B.7 monotonically increasing counter
                   incremented on every TEXT CONTENT mutation
                   (= insert / delete via `nelisp-ec-insert' /
                   `nelisp-ec-delete-region').  Used as a buffer-string
                   cache key — text-property changes do NOT bump it.
- BASE-BUFFER    : non-nil = this buffer is an indirect clone of the
                   given `nelisp-ec-buffer'.
- OVERLAYS       : Phase 1 §4.2 — per-buffer overlay list sorted by
                   ascending START (`emacs-buffer--overlay' records).
                   See F. overlay section below."
  (locals        nil)
  (auto-local-p  nil)
  (undo-list     nil)
  (text-props    nil)
  (modified-tick 0)
  (text-tick     0)
  (base-buffer   nil)
  (overlays      nil)
  (property-delta 0)
  (interval-root-present nil))

(defun emacs-buffer--set-ext-locals (ext value)
  "Set EXT's locals without expanding a generalized place on each switch."
  (if (fboundp 'nelisp--record-set)
      (nelisp--record-set ext 0 value)
    (setf (emacs-buffer--ext-locals ext) value)))

(defun emacs-buffer--set-ext-undo-list (ext value)
  "Set EXT's undo list without expanding a generalized place on each edit."
  (if (fboundp 'nelisp--record-set)
      (nelisp--record-set ext 2 value)
    (setf (emacs-buffer--ext-undo-list ext) value)))

(defun emacs-buffer--set-ext-text-props (ext value)
  "Set EXT's property intervals through the current record substrate."
  (if (fboundp 'nelisp--record-set)
      (nelisp--record-set ext 3 value)
    (setf (emacs-buffer--ext-text-props ext) value)))

(defun emacs-buffer--increment-ext-modified-tick (ext)
  "Increment EXT's property modification tick without generalized-place work."
  (let ((value (1+ (emacs-buffer--ext-modified-tick ext))))
    (if (fboundp 'nelisp--record-set)
        (nelisp--record-set ext 4 value)
      (setf (emacs-buffer--ext-modified-tick ext) value))))

(defvar emacs-buffer--char-props-seen nil
  "Non-nil once any text-property interval or overlay was ever created.
Monotone and global (never reset): the native `forward-word' (syntax.c
scan_words, constrain_to_field) declines to the Lisp scan once this is set,
because it cannot see the property sidecar.  A superset of `a buffer has a
field property'; set in `emacs-buffer--tp-cell' (every interval is built by
it) and `emacs-buffer--overlay-insert-sorted'.")

(defvar emacs-buffer--state (make-hash-table :test 'eq :weakness nil)
  "Hash table buffer-object -> `emacs-buffer--ext'.
Populated lazily by `emacs-buffer--ensure-ext'.  We keep strong refs
(non-weak) so a buffer's extended state outlives transient lookups —
explicit `kill-buffer' callers should remove the entry via
`emacs-buffer--forget'.")

(defvar emacs-buffer--event-states nil
  "Lazy buffer-to-event-state table, independent of the stable sidecar layout.")

(defun emacs-buffer--event-state (buffer &optional create)
  "Return BUFFER's label and notification state, allocating only on CREATE."
  (when (and create (null emacs-buffer--event-states))
    (setq emacs-buffer--event-states (make-hash-table :test 'eq :weakness 'key)))
  (and emacs-buffer--event-states
       (or (gethash buffer emacs-buffer--event-states)
           (and create (puthash buffer (vector nil nil) emacs-buffer--event-states)))))

(defun emacs-buffer--labeled-restrictions (buffer)
  "Return BUFFER's persistent labeled restriction stack."
  (let ((state (emacs-buffer--event-state buffer)))
    (and state (aref state 0))))

(defun emacs-buffer--set-labeled-restrictions (buffer value)
  "Store VALUE as BUFFER's labeled restriction stack."
  (aset (emacs-buffer--event-state buffer t) 0 value))

(defun emacs-buffer--pending-after-change (buffer)
  "Return BUFFER's deferred change aggregate."
  (let ((state (emacs-buffer--event-state buffer)))
    (and state (aref state 1))))

(defun emacs-buffer--set-pending-after-change (buffer value)
  "Store VALUE as BUFFER's deferred change aggregate."
  (aset (emacs-buffer--event-state buffer t) 1 value))

(defvar emacs-buffer--string-state
  (make-hash-table :test 'eq :weakness 'key)
  "Weak identity table from strings to `emacs-buffer--ext' property state.
The interval representation is shared with buffers; string intervals use
zero-based half-open ranges.")

(defvar emacs-buffer--string-run-indices
  (make-hash-table :test 'eq :weakness 'key)
  "Map string property states to counts and vectors of ordered run cursors.")

(defun emacs-buffer--set-string-runs (ext intervals)
  "Replace EXT's string intervals and discard cursors into the old list."
  (remhash ext emacs-buffer--string-run-indices)
  (emacs-buffer--set-ext-text-props ext intervals))

(defun emacs-buffer--string-index-push (index cursor)
  "Append CURSOR to the growable cursor vector in INDEX."
  (let ((count (car index)) (cursors (cdr index)))
    (when (= count (length cursors))
      (setq cursors (vconcat cursors (make-vector count nil)))
      (setcdr index cursors))
    (aset cursors count cursor)
    (setcar index (1+ count))))

(defun emacs-buffer--string-run-index (ext intervals)
  "Return EXT's index over the sorted INTERVALS, rebuilding it if needed."
  (or (gethash ext emacs-buffer--string-run-indices)
      (let ((index (cons 0 (make-vector 8 nil))))
        (while intervals
          (emacs-buffer--string-index-push index intervals)
          (setq intervals (cdr intervals)))
        (puthash ext index emacs-buffer--string-run-indices))))

(defun emacs-buffer--string-runs-from (ext intervals start)
  "Seek the first interval of EXT whose end is greater than START."
  (if (< start (cadar intervals))
      intervals
    (let* ((index (emacs-buffer--string-run-index ext intervals))
           (cursors (cdr index))
           (last (aref cursors (1- (car index)))))
      (cond
       ((>= start (cadar last)) nil)
       ((>= start (caar last)) last)
       (t
        (let ((lo 0) (hi (1- (car index))))
          (while (< lo hi)
            (let ((middle (/ (+ lo hi) 2)))
              (if (< start (cadar (aref cursors middle)))
                  (setq hi middle)
                (setq lo (1+ middle)))))
          (aref cursors lo)))))))

(defun emacs-buffer--string-run-at (ext intervals pos)
  "Find the compatibility run containing POS."
  (when intervals
    (let ((cell (car (emacs-buffer--string-runs-from ext intervals pos))))
      (and cell (<= (car cell) pos) cell))))

(defun emacs-buffer--add-string-run (ext intervals start end plist)
  "Update EXT, appending directly when the new run follows INTERVALS."
  (if (null intervals)
      (emacs-buffer--set-ext-text-props ext (list (emacs-buffer--tp-cell start end plist)))
    (let* ((index (emacs-buffer--string-run-index ext intervals))
           (last (aref (cdr index) (1- (car index)))))
      (if (>= start (cadar last))
          (let ((cursor (list (emacs-buffer--tp-cell start end plist))))
            (emacs-buffer--string-index-push index cursor)
            (setcdr last cursor))
        (emacs-buffer--set-string-runs
         ext (emacs-buffer--tp-add intervals start end plist))))))

(defvar emacs-buffer--indirect-base-by-name (make-hash-table :test 'equal)
  "Hash indirect buffer name -> base buffer.
This complements `emacs-buffer--state' for runtimes where the current buffer
object returned later is not `eq' to the object originally used as the state
key.")

(defvar emacs-buffer--variable-buffer-local nil
  "List of symbols globally declared `make-variable-buffer-local'.

When SYM is on this list, every buffer auto-creates a local binding
the first time it is `setq'-ed (Emacs semantics).  Our MVP defers the
auto-create-on-setq trick (= we do not have generalized `setq'
intercept), but `local-variable-if-set-p' consults this list so the
predicate returns the correct answer.")

(defvar emacs-buffer--default-values (make-hash-table :test 'eq)
  "Hash SYM -> default-value cell (a cons (BOUNDP . VALUE)).
We cannot touch the host Emacs `default-value' machinery, so we shadow
it for symbols that pass through this module's API.")

(defvar emacs-buffer--local-indexes (make-hash-table :test 'eq :weakness 'key)
  "Hash extended state -> (LOCALS . INDEX), where INDEX maps symbols to cells.
The alist remains authoritative, including when a consumer replaces it.
Value changes share the original cons cells and need no invalidation.")

(defvar emacs-buffer--active-cache nil
  "Most recent two ordered local-symbol unions, keyed by symbol sequences.
Keys contain symbols, never buffer-local cells or their values.  Fresh
buffers with the same local names can reuse the union without retaining
killed buffers' state.")

(defun emacs-buffer--local-index (ext)
  "Return EXT's symbol-to-cell index, rebuilding after alist replacement."
  (let* ((locals (emacs-buffer--ext-locals ext))
         (entry (gethash ext emacs-buffer--local-indexes)))
    (unless (and entry (eq (car entry) locals))
      (let ((index (make-hash-table :test 'eq)))
        (dolist (cell locals)
          ;; Preserve assq's first-cell semantics for externally supplied lists.
          (unless (gethash (car cell) index)
            (puthash (car cell) cell index)))
        (setq entry (cons locals index))
        (puthash ext entry emacs-buffer--local-indexes)))
    (cdr entry)))

(defvar inhibit-read-only nil
  "Non-nil means buffer and text read-only checks are ignored.")

(defun emacs-buffer--ensure-ext (buf)
  "Return the `emacs-buffer--ext' record for BUF, creating it lazily."
  (unless (or (nelisp-ec-buffer-p buf)
              (and (fboundp 'nelisp--repr)
                   (fboundp 'buffer-live-p) (buffer-live-p buf)))
    (signal 'wrong-type-argument (list 'nelisp-ec-buffer-p buf)))
  (or (gethash buf emacs-buffer--state)
      (puthash buf (emacs-buffer--ext-make) emacs-buffer--state)))

(defun emacs-buffer--ensure-text-property-ext (buf)
  "Return BUF's property sidecar, including for standalone-native buffers."
  (or (gethash buf emacs-buffer--state)
      (if (nelisp-ec-buffer-p buf)
          (emacs-buffer--ensure-ext buf)
        (if (and (fboundp 'buffer-live-p) (buffer-live-p buf))
            (puthash buf (emacs-buffer--ext-make) emacs-buffer--state)
          (signal 'wrong-type-argument (list 'buffer-live-p buf))))))

(defun emacs-buffer--native-property-mapping-changed-p
    (plist request remove-p)
  "Return non-nil if REQUEST changes PLIST under native property rules."
  (let ((rest request)
        changed)
    (while (and rest (not changed))
      (let* ((key (car rest))
             (entry (plist-member plist key)))
        (if remove-p
            (when entry
              (setq changed t))
          (unless (and entry (eq (cadr entry) (cadr rest)))
            (setq changed t))))
      (setq rest (if remove-p (cdr rest) (cddr rest))))
    changed))

(defun emacs-buffer--native-property-range-mapping-changed-p
    (intervals start end request remove-p)
  "Return whether REQUEST changes mappings across [START, END)."
  (when (< start end)
    (let ((cursor start)
          changed)
      (while (and intervals (< cursor end) (not changed))
        (let* ((cell (car intervals))
               (cell-start (emacs-buffer--tp-start cell))
               (cell-end (emacs-buffer--tp-end cell)))
          (cond
           ((<= cell-end cursor) nil)
           ((>= cell-start end) (setq intervals nil))
           (t
            (when (< cursor cell-start)
              (setq changed
                    (emacs-buffer--native-property-mapping-changed-p
                     nil request remove-p)))
            (unless changed
              (setq changed
                    (emacs-buffer--native-property-mapping-changed-p
                     (emacs-buffer--tp-plist cell) request remove-p)))
            (setq cursor (min end cell-end)))))
        (setq intervals (cdr intervals)))
      (when (and (not changed) (< cursor end))
        (setq changed
              (emacs-buffer--native-property-mapping-changed-p
               nil request remove-p)))
      changed)))

(defun emacs-buffer--native-property-range-changed-p
    (operation intervals start end payload interval-root-present)
  "Return whether OPERATION changes native properties in [START, END)."
  (when (< start end)
    (pcase operation
      ('set (and (or (car payload) interval-root-present) t))
      ('put
       (emacs-buffer--native-property-range-mapping-changed-p
        intervals start end (list (car payload) (cadr payload)) nil))
      ('add
       (emacs-buffer--native-property-range-mapping-changed-p
        intervals start end (car payload) nil))
      ('remove
       (emacs-buffer--native-property-range-mapping-changed-p
        intervals start end
        (emacs-buffer--keys-from-arg (car payload)) t))
      (_ nil))))

(defun emacs-buffer--native-property-owner (buf)
  "Return BUF's native text-property owner without creating sidecar state."
  (let* ((ext (gethash buf emacs-buffer--state))
         (base (or (and ext (emacs-buffer--ext-base-buffer ext)) buf)))
    base))

(defun emacs-buffer--native-property-state (buf &optional create)
  "Return BUF's native property state, creating it only when CREATE is non-nil."
  (let ((owner (emacs-buffer--native-property-owner buf)))
    (if create
        (emacs-buffer--ensure-text-property-ext owner)
      (gethash owner emacs-buffer--state))))

(defun emacs-buffer--native-buffer-p (buffer)
  "Return non-nil when BUFFER uses NeLisp's native buffer representation."
  (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p buffer)))

(defun emacs-buffer--native-property-change
    (position buffer limit backward single property)
  "Return a native property boundary for BUFFER.
BACKWARD and SINGLE select the corresponding `next/previous-property-change'
variant.  Prefer the interval walker directly to avoid routing back through
this bridge when a public wrapper is installed."
  (if (fboundp 'nelisp--w202-property-change)
      (nelisp--w202-property-change position buffer limit backward single property)
    (cond
     (single
      (funcall (if backward #'previous-single-property-change
                 #'next-single-property-change)
               position property buffer limit))
     (backward (previous-property-change position buffer limit))
     (t (next-property-change position buffer limit)))))

(defvar emacs-buffer--native-char-tick-snapshots
  (make-hash-table :test 'eq :weakness 'key)
  "Native buffer owner to (TEXT-TICK . PROPERTY-DELTA) before a property edit.")

(defun emacs-buffer--native-property-mutation-committed (buffer changed)
  "Record a successful native property mutation on BUFFER.
CHANGED says whether the property mapping changed, as GNU's modified tick
does.  Native intervals are authoritative, so this does not mirror them."
  (let* ((ext (emacs-buffer--ensure-text-property-ext buffer))
         (base (emacs-buffer--ext-base-buffer ext))
         (owner-ext (if base (emacs-buffer--ensure-text-property-ext base) ext)))
    (when (emacs-buffer--ext-text-props ext)
      (emacs-buffer--set-ext-text-props ext nil))
    (when (and (not (eq owner-ext ext))
               (emacs-buffer--ext-text-props owner-ext))
      (emacs-buffer--set-ext-text-props owner-ext nil))
    (emacs-buffer--increment-ext-modified-tick ext)
    (when changed
      (let* ((owner (or base buffer))
             (tick (nelisp-buffer-tick owner))
             (snapshot (gethash owner emacs-buffer--native-char-tick-snapshots))
             (delta (emacs-buffer--ext-property-delta owner-ext)))
        (unless (and snapshot (= (car snapshot) tick))
          (puthash owner (cons tick delta) emacs-buffer--native-char-tick-snapshots))
        (setf (emacs-buffer--ext-property-delta owner-ext) (1+ delta)))
      (setq emacs-buffer--char-props-seen t))
    nil))

(defun emacs-buffer--native-property-text-commit (buf full-size mapping)
  "Publish MAPPING after a successful text operation on native BUF."
  (if (emacs-buffer--native-buffer-p buf)
      (let* ((ext (emacs-buffer--ensure-text-property-ext buf))
             (owner-ext (emacs-buffer--native-property-state buf t)))
        ;; Native intervals are authoritative; retain only compatibility tick
        ;; state and never mirror the native root into the flat sidecar.
        (when (emacs-buffer--ext-text-props ext)
          (emacs-buffer--set-ext-text-props ext nil))
        (when (and (not (eq owner-ext ext))
                   (emacs-buffer--ext-text-props owner-ext))
          (emacs-buffer--set-ext-text-props owner-ext nil))
        (emacs-buffer--increment-ext-modified-tick ext)
        (cl-incf (emacs-buffer--ext-text-tick ext))
        (when (nelisp-buffer-text-properties buf)
          (setq emacs-buffer--char-props-seen t)))
  ;; gnu562: a non-empty buffer whose own sidecar (it has no base buffer,
  ;; so it is also the owner's) holds no intervals and gets none: the
  ;; general path below would store nil over nil in that one sidecar and
  ;; leave the root flag alone.  Skip it (about 20 us per insert).
  (unless (and (null mapping)
               (not (zerop full-size))
               (let ((ext (gethash buf emacs-buffer--state)))
                 (and ext
                      (null (emacs-buffer--ext-text-props ext))
                      (null (emacs-buffer--ext-base-buffer ext)))))
  (when (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p buf)
             (fboundp 'buffer-live-p) (buffer-live-p buf))
    (let* ((target-ext (emacs-buffer--ensure-text-property-ext buf))
           (owner-ext (emacs-buffer--native-property-state buf t))
           (mapping (if (zerop full-size) nil mapping)))
      (emacs-buffer--set-ext-text-props target-ext mapping)
      (emacs-buffer--set-ext-text-props owner-ext mapping)
      (cond
       ((zerop full-size)
        (setf (emacs-buffer--ext-interval-root-present owner-ext) nil))
       (mapping
        (setf (emacs-buffer--ext-interval-root-present owner-ext) t))))))
  nil))

(defun emacs-buffer--native-buffer-text-property-mutation
    (operation buf start end &rest payload)
  "Mirror native-buffer text-property OPERATION into BUF's sidecar."
  (setq start (emacs-buffer--pos-number start)
        end (emacs-buffer--pos-number end))
  (unless (and (integerp start) (integerp end) (<= start end))
    (signal 'wrong-type-argument (list 'integerp start end)))
  (let* ((ext (emacs-buffer--ensure-text-property-ext buf))
         (owner-ext (emacs-buffer--native-property-state buf t))
         (intervals (emacs-buffer--ext-text-props owner-ext))
         (prior-root
          (and (or (emacs-buffer--ext-interval-root-present owner-ext)
                   intervals)
               t))
         (changed
          (emacs-buffer--native-property-range-changed-p
           operation intervals start end payload prior-root))
         (updated
          (pcase operation
            ('put (emacs-buffer--tp-add intervals start end
                                         (list (car payload) (cadr payload))))
            ('add (emacs-buffer--tp-add intervals start end (car payload)))
            ('remove (emacs-buffer--tp-remove
                      intervals start end
                      (emacs-buffer--keys-from-arg (car payload))))
            ('set (if (null (car payload))
                      (emacs-buffer--tp-clip intervals start end)
                    (emacs-buffer--tp-merge intervals start end (car payload))))
            (_ intervals))))
    (emacs-buffer--set-ext-text-props owner-ext updated)
    (emacs-buffer--set-ext-text-props ext updated)
    (cl-incf (emacs-buffer--ext-modified-tick ext))
    (when changed
      (cl-incf (emacs-buffer--ext-property-delta owner-ext)))
    (setf (emacs-buffer--ext-interval-root-present owner-ext)
          (and (or prior-root (and (< start end) updated)) t))
    nil))

;; Global-cell access: use the NeLisp primitives when present and fall back to
;; the default value on a host Emacs, where they do not exist.
(defun emacs-buffer--global-bound-p (symbol)
  "Return non-nil when SYMBOL has a global value."
  (if (fboundp 'nelisp--env-globals-is-bound)
      (nelisp--env-globals-is-bound symbol)
    (default-boundp symbol)))

(defun emacs-buffer--global-value (symbol)
  "Return SYMBOL's global value."
  (if (fboundp 'nelisp--env-globals-get-value)
      (nelisp--env-globals-get-value symbol)
    (default-value symbol)))

(defun emacs-buffer--global-set (symbol value)
  "Set SYMBOL's global value to VALUE.
A no-op on a host Emacs, which has its own native per-buffer variables."
  (when (fboundp 'nelisp--env-globals-set-value)
    (nelisp--env-globals-set-value symbol value)))

(defun emacs-buffer--current ()
  "Return the current buffer or signal `nelisp-ec-no-current-buffer'."
  (or (if (and (fboundp 'nelisp--repr) (fboundp 'current-buffer))
          (current-buffer)
        (nelisp-ec-current-buffer))
      (signal 'nelisp-ec-no-current-buffer nil)))

;;;###autoload
(defun emacs-buffer-current ()
  "Return the current buffer or signal `nelisp-ec-no-current-buffer'."
  (emacs-buffer--current))

(defun emacs-buffer--forget (buf)
  "Drop the extended state for BUF.  Idempotent.
Call from a kill-buffer hook (host integration job)."
  (let ((ext (gethash buf emacs-buffer--state)))
    (when ext
      (remhash ext emacs-buffer--local-indexes)))
  (when emacs-buffer--event-states (remhash buf emacs-buffer--event-states))
  (remhash buf emacs-buffer--state))

;;; A. buffer-local variables  (10 APIs)

;;;###autoload
(defun emacs-buffer-make-local-variable (sym &optional buf)
  "Give SYM a buffer-local binding in BUF (default = current buffer).
The initial value of the buffer-local cell is the current default
value of SYM.  Returns SYM.

If SYM already has a local binding in BUF the call is a no-op
(matches Emacs semantics).

Doc 33 §8 item 242 (swap engine): the FIRST time any buffer localizes
SYM, its then-current value is also frozen into the default-values
hash (via `emacs-buffer-set-default', when not already recorded) —
mirroring real Emacs, where a per-buffer variable's default lives in
its own persistent storage slot from the moment the variable exists,
completely unaffected by which buffer is current.  Without this, a
SECOND, never-touched buffer that gets pulled into the same swap
(because BUF now has an explicit cell for SYM) would fall through to
`emacs-buffer-default-value''s ordinary `boundp' fallback, which reads
the global cell *live* — and that cell can be BUF's own
just-`setq'-mutated value at the exact moment the swap looks for a
default, leaking it into a buffer that never called `make-local-variable'
at all."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (if (assq sym emacs-buffer--intrinsic-initial-values)
      sym
    (progn
      (unless (gethash sym emacs-buffer--default-values)
        (when (boundp sym)
          (let ((emacs-parity-misc--inhibit-watchers t))
            (emacs-buffer-set-default sym (symbol-value sym)))))
      (let* ((b (or buf (emacs-buffer--current)))
             (ext (emacs-buffer--ensure-ext b)))
        (unless (assq sym (emacs-buffer--ext-locals ext))
          (emacs-buffer--set-ext-locals
           ext (cons (cons sym (if (emacs-buffer-default-boundp sym)
                                   (emacs-buffer-default-value sym)
                                 nil))
                     (emacs-buffer--ext-locals ext))))
        sym))))

;;;###autoload
(defun emacs-buffer-make-variable-buffer-local (sym)
  "Mark SYM so that any buffer that `setq's it gets a local binding.
Since the swap engine cannot intercept `setq' at the primitive level,
SYM is additionally registered via `emacs-buffer-declare-per-buffer' so
every buffer switch treats it as if it always had a local cell: before
any `setq' in a given buffer, the swap engine's default-value fallback
returns the same value ordinary Emacs would (the default), and the
first `setq' in that buffer is captured verbatim on the next swap-out
(`emacs-buffer--swap-out''s dirty check) — exactly the Emacs contract
for a `make-variable-buffer-local'd symbol.

When SYM is already bound, its CURRENT value is frozen as the
registered default right now (mirroring real Emacs, which snapshots
the pre-existing global value into a buffer-independent default slot
the moment a variable becomes buffer-local) — this is deliberately NOT
left to `emacs-buffer-default-value''s ordinary `boundp' fallback,
which reads the global cell *live*: once this symbol participates in
the swap engine, the global cell for it may be an OUTGOING buffer's
just-persisted value at the exact moment some OTHER buffer's swap-in
looks for a default, which would leak that outgoing value forward into
every subsequently-created buffer.  Returns SYM."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (cl-pushnew sym emacs-buffer--variable-buffer-local)
  (if (boundp sym)
      (emacs-buffer-declare-per-buffer sym (symbol-value sym))
    (emacs-buffer-declare-per-buffer sym))
  sym)

;;;###autoload
(defun emacs-buffer-buffer-local-variables (&optional buf)
  "Return alist (SYM . VALUE) of all buffer-local bindings in BUF."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (gethash b emacs-buffer--state))
         (locals (if ext
                     (mapcar (lambda (cell) (cons (car cell) (cdr cell)))
                             (emacs-buffer--ext-locals ext))
                   nil)))
    (let ((cell (assq 'buffer-file-name locals))
          (value (emacs-buffer-buffer-local-value 'buffer-file-name b)))
      ;; Like GNU, the intrinsic binding is always listed, even when nil.
      (if cell (setcdr cell value)
        (push (cons 'buffer-file-name value) locals)))
    locals))

;;;###autoload
(defun emacs-buffer-buffer-local-value (sym buf)
  "Return the value of SYM in BUF (= local if bound, else default).
Signals `void-variable' if neither a local binding nor a default
value exists.  Ignores narrowing / current-buffer state.

When BUF is the current buffer, the swap-engine invariant guarantees
SYM's global cell already holds BUF's live value — and that live value
can be *newer* than any cached `ext.locals' cell when ordinary code
wrote SYM with a plain `setq' since the last buffer switch (nothing
observes that write until the next swap-out).  Prefer the live global
value over a possibly-stale cache in that case; this is required for
e.g. probing `major-mode' right after `(setq major-mode \='SOME-MODE)'
inside a `with-current-buffer' body, before any subsequent switch has
run a swap-out."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (if (and (eq buf (if (fboundp 'nelisp--repr)
                      (current-buffer)
                    (nelisp-ec-current-buffer))) (boundp sym))
      (symbol-value sym)
    (let* ((ext (gethash buf emacs-buffer--state))
           (cell (and ext (assq sym (emacs-buffer--ext-locals ext)))))
      (cond
       (cell (cdr cell))
       ((assq sym emacs-buffer--intrinsic-initial-values)
        (cdr (assq sym emacs-buffer--intrinsic-initial-values)))
       ((emacs-buffer-default-boundp sym)
        (emacs-buffer-default-value sym))
       ;; Standalone `setq-local' still degrades to an ordinary `setq' in the
       ;; stub layer.  Treat that visible global binding as the buffer value
       ;; until full local setq interception is available.
       ((boundp sym) (symbol-value sym))
       (t (signal 'void-variable (list sym)))))))


(declare-function nelisp--env-globals-set-value "nelisp-stdlib-env-shim" (sym val))

(defun emacs-buffer--globals-set-value (sym value)
  "Mirror VALUE into SYM's substrate global cell when that primitive exists.
Without the substrate there is no separate global-cell world to keep in
sync, and writing the host global would leak state across buffers, so the
fallback is a no-op."
  (when (fboundp 'nelisp--env-globals-set-value)
    (nelisp--env-globals-set-value sym value)))

(defun emacs-buffer--native-local-cell (symbol buffer)
  "Return SYMBOL's native private local cell in BUFFER, or nil.
The evaluator keeps buffer-local values in private cell symbols.  Resolve
that cell in Lisp after selecting BUFFER; the native top-level operations
accept only the resolved cell and never select a buffer themselves."
  (when (and (fboundp 'nelisp--env-globals-op)
             (fboundp 'nelisp-buffer-local--redirect-vector))
    (let* ((redirect (nelisp-buffer-local--redirect-vector symbol))
           (pair (and redirect (assq buffer (aref redirect 1)))))
      (cdr pair))))

(defun emacs-buffer-buffer-local-toplevel-value (symbol buffer)
  "Return SYMBOL's native top-level value in BUFFER, or nil if unavailable.
When a native local cell exists, return (t . VALUE).  A nil VALUE is
therefore distinct from the absence of a native local cell.  Signal
`void-variable' when that local cell is unbound."
  (let ((native-cell (emacs-buffer--native-local-cell symbol buffer)))
    (when native-cell
      (let ((boxed (with-current-buffer buffer
                     (nelisp--env-globals-op
                      'variable-toplevel-value native-cell))))
        (if boxed
            (cons t (car boxed))
          (signal 'void-variable (list symbol)))))))

;;;###autoload
(defun emacs-buffer-set-buffer-local-value (sym buf value)
  "Set the buffer-local binding of SYM in BUF to VALUE.
If SYM is not yet local in BUF a binding is created on the fly.
Returns VALUE.

This is an explicit setter; our MVP does not intercept the host
`setq', so callers wanting buffer-local writes must funnel through
this helper (or `make-local-variable' + global `setq')."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (when (fboundp 'emacs-parity-misc--notify)
    (emacs-parity-misc--notify sym value 'set buf))
  (let* ((ext (emacs-buffer--ensure-ext buf))
         (index (emacs-buffer--local-index ext))
         (cell (gethash sym index)))
    (if cell
        (setcdr cell value)
      (setq cell (cons sym value))
      (emacs-buffer--set-ext-locals
       ext (cons cell (emacs-buffer--ext-locals ext)))
      (puthash sym cell index)
      (setcar (gethash ext emacs-buffer--local-indexes)
              (emacs-buffer--ext-locals ext)))
    ;; Keep the evaluator's private cell in step without writing through an
    ;; active dynamic binding.  The native operation updates the oldest saved
    ;; cell (or its mirror base cell); selecting BUF remains a Lisp concern.
    (let ((native-cell (emacs-buffer--native-local-cell sym buf)))
      (when native-cell
        (with-current-buffer buf
          (nelisp--env-globals-op 'variable-set-toplevel native-cell value)))
      ;; Without a native private cell, preserve the legacy current-buffer
      ;; synchronization path.
      (when (and (not native-cell) (boundp sym)
                 (eq buf (if (fboundp 'nelisp--repr)
                             (current-buffer)
                           (nelisp-ec-current-buffer))))
        (set sym value))
      (when (and (boundp sym)
                 (eq buf (if (fboundp 'nelisp--repr)
                             (current-buffer)
                           (nelisp-ec-current-buffer))))
        (puthash sym (symbol-value sym) emacs-buffer--swapped-in)))
    value))

(defun emacs-buffer-set-buffer-local-toplevel-value (symbol value &optional buffer)
  "Set SYMBOL's local value outside dynamic bindings in BUFFER."
  (unless (symbolp symbol)
    (signal 'wrong-type-argument (list 'symbolp symbol)))
  (when (or (null symbol) (eq symbol t) (keywordp symbol)
            (eq symbol 'enable-multibyte-characters))
    (signal 'setting-constant (list symbol)))
  (let ((requested buffer))
    (setq buffer (if buffer (get-buffer buffer) (current-buffer)))
    (unless buffer
      (signal 'error (list (format "No buffer named %s" requested)))))
  (unless (buffer-live-p buffer)
    (signal 'error '("Selecting deleted buffer")))
  (unless (gethash symbol emacs-buffer--default-values)
    (puthash symbol (if (emacs-buffer--global-bound-p symbol)
                        (cons t (emacs-buffer--global-value symbol))
                      (cons nil nil))
             emacs-buffer--default-values))
  ;; Materialize the binding in both the native runtime and the sidecar.
  (with-current-buffer buffer
    (make-local-variable symbol))
  (emacs-buffer-set-buffer-local-value symbol buffer value)
  nil)

;;;###autoload
(defun emacs-buffer-local-variable-p (sym &optional buf)
  "Return non-nil if SYM has a buffer-local binding in BUF."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (if (assq sym emacs-buffer--intrinsic-initial-values)
      t
    (let* ((b (or buf (emacs-buffer--current)))
           (ext (gethash b emacs-buffer--state)))
      (and ext (assq sym (emacs-buffer--ext-locals ext)) t))))

;;;###autoload
(defun emacs-buffer-local-variable-if-set-p (sym &optional buf)
  "Return non-nil if SYM is *or would become* buffer-local in BUF on setq.
True when (a) SYM already has a local binding in BUF, or (b) SYM has
been globally marked via `make-variable-buffer-local'."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (or (emacs-buffer-local-variable-p sym buf)
      (and (memq sym emacs-buffer--variable-buffer-local) t)))

;;;###autoload
(defun emacs-buffer-default-value (sym)
  "Return the default value of SYM.
Signals `void-variable' if SYM has no default value.

When no explicit default has been recorded via `set-default' /
`setq-default', fall back to the ordinary global binding: for a variable
that was never made buffer-local, `default-value' is just its global
value (faithful Emacs semantics).  Without this, a plain `defvar' /
`defcustom' variable (e.g. `org-todo-keywords') signalled `void-variable'
from `default-value', breaking `org-set-regexps-and-options'."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (let ((cell (gethash sym emacs-buffer--default-values)))
    (cond
     (cell (if (car cell) (cdr cell)
             (signal 'void-variable (list sym))))
     ((boundp sym) (symbol-value sym))
     (t (signal 'void-variable (list sym))))))

;;;###autoload
(defun emacs-buffer-default-boundp (sym)
  "Return t if SYM has a default value bound.
A variable that was never made buffer-local but has an ordinary global
binding counts as having a default (faithful Emacs semantics)."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (let ((cell (gethash sym emacs-buffer--default-values)))
    (if cell (and (car cell) t) (boundp sym))))

;;;###autoload
(defun emacs-buffer-set-default (sym value)
  "Set the default value of SYM to VALUE and return VALUE.
The default value seeds new buffer-local bindings created by
`make-local-variable'."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (when (fboundp 'emacs-parity-misc--notify)
    (emacs-parity-misc--notify sym value 'set 'default))
  (puthash sym (cons t value) emacs-buffer--default-values)
  value)

;;;###autoload
(defmacro emacs-buffer-setq-default (sym value)
  "Set the default value of SYM to VALUE.  Macro form for symmetry with Emacs.
SYM is *not* evaluated; VALUE is.  Also updates the current buffer's
live global cell immediately when it has no explicit local override
for SYM, matching Emacs `setq-default' semantics (a buffer without its
own local binding sees a new default right away) — see
`emacs-buffer-setq-default-1'."
  (declare (debug (symbolp form)))
  `(emacs-buffer-setq-default-1 ',sym ,value))

;;;###autoload
(defun emacs-buffer-kill-local-variable (sym &optional buf)
  "Remove the buffer-local binding of SYM in BUF, if any.  Return SYM."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (if (assq sym emacs-buffer--intrinsic-initial-values)
      sym
    (let* ((b (or buf (emacs-buffer--current)))
           (ext (gethash b emacs-buffer--state)))
      (when (and ext (assq sym (emacs-buffer--ext-locals ext)))
        (when (fboundp 'emacs-parity-misc--notify)
          (emacs-parity-misc--notify sym nil 'makunbound b))
        ;; assq-delete-all can splice the list without changing its head.
        (remhash ext emacs-buffer--local-indexes)
        (setq emacs-buffer--active-cache nil)
        (setf (emacs-buffer--ext-locals ext)
              (assq-delete-all sym (emacs-buffer--ext-locals ext)))
        (when (eq b (emacs-buffer--current))
          (let ((emacs-parity-misc--inhibit-watchers t))
            (if (emacs-buffer-default-boundp sym)
                (emacs-buffer--global-set sym (emacs-buffer-default-value sym))
              (makunbound sym)))))
      sym)))

;;;###autoload
(defun emacs-buffer-kill-all-local-variables (&optional buf)
  "Drop every buffer-local binding in BUF.  Return nil.
The MVP does not yet honor `permanent-local' markers — all locals are
removed unconditionally."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (gethash b emacs-buffer--state)))
    (when ext
      (setf (emacs-buffer--ext-locals ext) nil))
    nil))

;;; A2. buffer-switch swap engine (Doc 33 §8 item 242, Phase 1 M2)
;;
;; `set'/`symbol-value'/`setq' are Rust primitives in the NeLisp
;; runtime — this module cannot intercept them to redirect a symbol's
;; storage to a per-buffer cell.  The only lever left is the buffer
;; *switch* itself: whenever the current buffer changes, swap the
;; contents of each active symbol's single shared global cell so it
;; always reflects the NEW current buffer's value, and stash the OLD
;; current buffer's value (as observed in the global cell right before
;; the switch) back into its `emacs-buffer--ext' locals alist.
;;
;; Invariant: for every symbol in the active set, the global cell
;; always holds the value belonging to the current buffer.  Reads that
;; go straight to the global cell (e.g. `barf-if-read-only' reading
;; `buffer-read-only') are therefore correct without any further
;; change, and this is exactly the minimal repro this section fixes:
;; `(with-current-buffer B1 (setq buffer-read-only t))' followed by
;; `(buffer-local-value 'buffer-read-only B2)' on a brand-new B2 must
;; read nil, not t.
;;
;; Active set = `emacs-buffer--per-buffer-symbols' (declared
;; always-per-buffer, Emacs `DEFVAR_PER_BUFFER' analog) UNION the
;; symbols with an explicit local cell in OLD's or NEW's `ext.locals'.
;; We never walk the *entire* variable-buffer-local registry — this
;; keeps a swap O(active-set-size), independent of how many symbols
;; have ever been made buffer-local process-wide (frequent short-lived
;; `with-temp-buffer' churn must stay cheap).

(defvar emacs-buffer--per-buffer-symbols nil
  "Symbols always considered per-buffer (Emacs `DEFVAR_PER_BUFFER' analog).
Every buffer switch swaps these symbols' global cells regardless of
whether the buffer has an explicit local cell yet — the first observed
value seeds one lazily.  Populated by `emacs-buffer-declare-per-buffer'.")

(defvar emacs-buffer--per-buffer-index-source nil
  "Declaration list used to build `emacs-buffer--per-buffer-index-table'.")

(defvar emacs-buffer--per-buffer-index-table (make-hash-table :test 'eq)
  "Identity set of the current always-per-buffer declarations.")

(defun emacs-buffer--per-buffer-index ()
  "Return the declaration membership index, honoring dynamically bound lists."
  (unless (eq emacs-buffer--per-buffer-index-source emacs-buffer--per-buffer-symbols)
    (setq emacs-buffer--per-buffer-index-source emacs-buffer--per-buffer-symbols
          emacs-buffer--per-buffer-index-table (make-hash-table :test 'eq))
    (dolist (sym emacs-buffer--per-buffer-symbols)
      (puthash sym t emacs-buffer--per-buffer-index-table)))
  emacs-buffer--per-buffer-index-table)

(defconst emacs-buffer--intrinsic-initial-values
  '((buffer-file-name . nil))
  "Initial values for variables intrinsically local in every buffer.")

(defvar emacs-buffer--swapped-in (make-hash-table :test 'eq)
  "Hash SYM -> the value last written into SYM's global cell by the swap
engine.  Used by `emacs-buffer--swap-out' to detect whether ordinary
Elisp code mutated the global cell directly (a plain `setq') since the
last swap-in — such a mutation must still be captured into the
outgoing buffer's local value, even though it never went through
`emacs-buffer-set-buffer-local-value'.")

;;;###autoload
(defun emacs-buffer-declare-per-buffer (sym &rest default-args)
  "Mark SYM as always-per-buffer (Emacs `DEFVAR_PER_BUFFER' analog).
Every buffer switch from now on swaps SYM's global cell in/out via the
buffer-local machinery, whether or not the buffer already has an
explicit local binding.

DEFAULT-ARGS is an internal `&rest' slot used only to distinguish \"no
default given\" from \"the default is nil\": call as
`(emacs-buffer-declare-per-buffer SYM)' for no default, or
`(emacs-buffer-declare-per-buffer SYM DEFAULT)' to supply one (only the
first extra argument is used; a plain `&optional' argument cannot make
this distinction via truthiness alone, which would silently break
exactly the `buffer-read-only' nil default this whole swap engine
exists to install — and `cl-defun''s `&optional (default nil
default-supplied-p)' supplied-p form, while correct in isolation,
byte-compiles to broken bytecode in this file (`void-variable:
default-supplied-p' at runtime), so this uses a plain `&rest' instead
of that cl-lib construct).

If a default WAS given and SYM has no default EXPLICITLY recorded yet
(a raw hash lookup, deliberately NOT `emacs-buffer-default-boundp' —
that predicate also falls back to plain `boundp', so it already reads
true for any ordinary pre-existing global variable such as
`major-mode' or an ordinary `defvar'd test symbol; if this guard used
it, the explicit default here would be silently skipped for every such
symbol, leaving `emacs-buffer-default-value' to read the *live* global
cell instead of a frozen default — which, once this symbol
participates in the swap engine, may be some OTHER buffer's
just-persisted value at the exact moment a fresh buffer's swap-in
looks for a default, leaking it forward), seed one via
`emacs-buffer-set-default'.  Returns SYM."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (cl-pushnew sym emacs-buffer--per-buffer-symbols)
  (when (and default-args (not (gethash sym emacs-buffer--default-values)))
    (emacs-buffer-set-default sym (car default-args)))
  sym)

(defun emacs-buffer--local-symbols-match-p (locals symbols)
  "Whether LOCALS has exactly the ordered names in SYMBOLS."
  ;; Native mapping avoids an interpreted scan frame for each local cell.
  ;; Compare the ordered names rather than retaining the cells or values.
  (let ((names (mapcar (symbol-function 'car) locals)))
    (if (fboundp 'nelisp--native-equal)
        (nelisp--native-equal names symbols)
      (equal names symbols))))

(defun emacs-buffer--swap-active-symbols (old new)
  "Return the de-duplicated list of symbols a switch from OLD to NEW must swap.
Union of `emacs-buffer--per-buffer-symbols' with the symbols that have
an explicit local cell in OLD or NEW (either may be nil)."
  (let* ((old-ext (and old (gethash old emacs-buffer--state)))
         (new-ext (and new (gethash new emacs-buffer--state)))
         (old-locals (and old-ext (emacs-buffer--ext-locals old-ext)))
         (new-locals (and new-ext (emacs-buffer--ext-locals new-ext)))
         (entries emacs-buffer--active-cache)
         (hit nil))
    (while (and entries (not hit))
      (let ((entry (car entries)))
        (when (and (eq emacs-buffer--per-buffer-symbols (aref entry 2))
                   (emacs-buffer--local-symbols-match-p old-locals (aref entry 0))
                   (emacs-buffer--local-symbols-match-p new-locals (aref entry 1)))
          (setq hit entry)))
      (setq entries (cdr entries)))
    (if hit
        (aref hit 3)
      (let* ((old-symbols (mapcar #'car old-locals))
             (new-symbols (mapcar #'car new-locals))
             (inputs (append (reverse new-symbols) (reverse old-symbols)
                             emacs-buffer--per-buffer-symbols))
             ;; Native memq avoids a temporary table and interpreted puthash
             ;; calls for the usual small union.  Keep indexing large unions.
             (seen (and (> (length inputs) 256) (make-hash-table :test 'eq)))
             (syms nil)
             sym)
        ;; Keep the original order: reversed NEW, reversed OLD, declarations.
        (while inputs
          (setq sym (car inputs))
          (unless (if seen (gethash sym seen) (memq sym syms))
            (when seen (puthash sym t seen))
            (setq syms (cons sym syms)))
          (setq inputs (cdr inputs)))
        (setq syms (nreverse syms)
              emacs-buffer--active-cache
              (cons (vector old-symbols new-symbols
                            emacs-buffer--per-buffer-symbols syms)
                    (when emacs-buffer--active-cache
                      (list (car emacs-buffer--active-cache)))))
        syms))))

(defun emacs-buffer--swap-between (old new syms)
  "Write back OLD and install NEW using their cell indexes for SYMS.
Read each live symbol once.  Defer all global-cell changes until write-back
has finished, and queue only values that need installing or recording."
  (let* ((ext (and old (gethash old emacs-buffer--state)))
         (new-ext (and new (gethash new emacs-buffer--state)))
         (locals (and ext (emacs-buffer--ext-locals ext)))
         (index (and ext (emacs-buffer--local-index ext)))
         (new-index (and new-ext (emacs-buffer--local-index new-ext)))
         (added nil)
         (per-buffer (emacs-buffer--per-buffer-index))
         (pending nil)
         (unbound (list nil))
         (values (and (fboundp 'emacs-variable-alias-values)
                      (emacs-variable-alias-values syms unbound)))
         (position 0)
         sym out-cell in-cell bound live last default value)
    (while syms
      ;; Reuse one lexical frame for the scan instead of allocating a frame
      ;; for every symbol.  The live cells still have to be read on every
      ;; switch: ordinary `setq' can change them without touching the sidecar.
      (setq sym (car syms)
            out-cell (or (and index (gethash sym index))
                         (and added (assq sym locals)))
            in-cell (and new-index (gethash sym new-index))
            live (if values (aref values position)
                   (condition-case nil (symbol-value sym)
                     (void-variable unbound)))
            bound (not (eq live unbound))
            live (if bound live 'emacs-buffer--swap-unset)
            last (gethash sym emacs-buffer--swapped-in
                          'emacs-buffer--swap-unset))
      (when (and old bound)
        (if out-cell
            (unless (eq live (cdr out-cell)) (setcdr out-cell live))
          (when (or (not (eq live last))
                    (gethash sym per-buffer))
            (unless ext
              (setq ext (emacs-buffer--ensure-ext old)))
            (unless index (setq index (emacs-buffer--local-index ext)))
            (setq out-cell (cons sym live)
                  locals (cons out-cell locals)
                  added t))))
      (when new
        (setq default (and (not in-cell)
                           (gethash sym emacs-buffer--default-values)))
        (unless in-cell
          (setq in-cell
                (or (assq sym emacs-buffer--intrinsic-initial-values)
                    (and default (car default) default))))
        (if (and (not in-cell) default (not (car default)))
            (unless (and (not bound) (eq last 'emacs-buffer--swap-unset))
              (setq pending (cons (vector sym nil bound t) pending)))
          (when (or in-cell bound)
            (setq value (if in-cell (cdr in-cell) live))
            (unless (and bound (eq value live) (eq value last))
              (setq pending
                    (cons (vector sym value
                                  (or (not bound) (not (eq value live))) nil)
                          pending))))))
      (setq syms (cdr syms) position (1+ position)))
    (when added
      ;; The source head changes, so the next index request rebuilds it.
      ;; Do not populate an index for locals on a buffer about to be killed.
      (emacs-buffer--set-ext-locals ext locals))
    (setq pending (nreverse pending))
    (while pending
      (let ((row (car pending)))
        (when (aref row 2)
          (let ((emacs-parity-misc--inhibit-watchers t))
            (if (aref row 3) (makunbound (aref row 0))
              (set (aref row 0) (aref row 1)))))
        (puthash (aref row 0)
                 (if (aref row 3) 'emacs-buffer--swap-unset (aref row 1))
                 emacs-buffer--swapped-in))
      (setq pending (cdr pending)))))

(defun emacs-buffer--swap-out (old syms)
  "Persist the current global-cell values of SYMS into OLD's locals.
No-op when OLD is nil.  Persist explicit locals, always-per-buffer symbols,
and ordinary `setq' writes that differ from the last installed value.
Unbound symbols are left alone."
  (when old
    (let* ((ext (gethash old emacs-buffer--state))
           (index (and ext (emacs-buffer--local-index ext)))
           (locals (and ext (emacs-buffer--ext-locals ext)))
           (added nil)
           (per-buffer (emacs-buffer--per-buffer-index))
           (unbound (list nil))
           (values (and (fboundp 'emacs-variable-alias-values)
                        (emacs-variable-alias-values syms unbound)))
           (position 0)
           sym value cell bound)
      (unwind-protect
          (while syms
            (setq sym (car syms)
                  value (if values (aref values position)
                          (condition-case nil (symbol-value sym)
                            (void-variable unbound)))
                  bound (not (eq value unbound)))
            (when bound
              (setq cell (or (and index (gethash sym index))
                             (and added (assq sym locals))))
              (if cell
                  (unless (eq value (cdr cell)) (setcdr cell value))
                (when (or (not (eq value (gethash sym emacs-buffer--swapped-in
                                                'emacs-buffer--swap-unset)))
                          (gethash sym per-buffer))
                  (unless ext
                    (setq ext (emacs-buffer--ensure-ext old)
                          index (emacs-buffer--local-index ext)))
                  (setq cell (cons sym value)
                        locals (cons cell locals)
                        added t))))
            (setq syms (cdr syms) position (1+ position)))
        (when added
          (emacs-buffer--set-ext-locals ext locals))))))

(defun emacs-buffer--swap-in (new syms)
  "Install NEW's per-symbol values from SYMS into the global cells.
No-op when NEW is nil.  Prefer explicit locals, then intrinsic initial
values and recorded defaults; otherwise keep a bound global value."
  (when new
    (let* ((ext (gethash new emacs-buffer--state))
           (index (and ext (emacs-buffer--local-index ext)))
           sym local default cell bound live value)
      (while syms
        (setq sym (car syms)
              local (or (and index (gethash sym index))
                        (assq sym emacs-buffer--intrinsic-initial-values))
              default (and (not local) (gethash sym emacs-buffer--default-values))
              cell (or local (and default (car default) default))
              bound t
              live (condition-case nil (symbol-value sym)
                     (void-variable (setq bound nil) nil)))
        (if (and (not cell) default (not (car default)))
            (progn
              (when bound (makunbound sym))
              (puthash sym 'emacs-buffer--swap-unset emacs-buffer--swapped-in))
          (when (or cell bound)
            (setq value (if cell (cdr cell) live))
            (unless (and bound (eq value live))
              (set sym value))
            (unless (eq value (gethash sym emacs-buffer--swapped-in
                                      'emacs-buffer--swap-unset))
              (puthash sym value emacs-buffer--swapped-in))))
        (setq syms (cdr syms))))))

;;;###autoload
(defun emacs-buffer-switch-current-buffer (old new)
  "Swap per-buffer variable global cells from OLD to NEW.  Return NEW.
The single choke point every buffer-selection path (`set-buffer',
`with-current-buffer' entry/exit, `save-current-buffer' exit,
`kill-buffer') must route through so the invariant \"the global cell
always reflects the current buffer's value\" holds.  No-op when OLD
and NEW are `eq' (including both nil)."
  (unless (eq old new)
    (let* ((public (and (fboundp 'nelisp--repr)
                        (fboundp 'current-buffer)
                        (current-buffer)))
           (ec-only (and (or (null old) (nelisp-ec-buffer-p old))
                         (or (null new) (nelisp-ec-buffer-p new))))
           (public-owns-live-cells
            (and ec-only
                 (bufferp public)
                 (not (nelisp-ec-buffer-p public))
                 (not (eq public old))
                 (not (eq public new)))))
      (unless public-owns-live-cells
        (let ((syms (emacs-buffer--swap-active-symbols old new)))
          (if (and old new (gethash old emacs-buffer--state)
                   (eq (gethash old emacs-buffer--state)
                       (gethash new emacs-buffer--state)))
              ;; Consumers can explicitly share a sidecar.  In that case newly
              ;; written cells must be visible to the incoming lookup too.
              (progn (emacs-buffer--swap-out old syms)
                     (emacs-buffer--swap-in new syms))
            (emacs-buffer--swap-between old new syms))))))
  new)

;;;###autoload
(defun emacs-buffer-setq-default-1 (sym value)
  "Set SYM's per-buffer default to VALUE and return VALUE.
Also updates the current buffer's live global cell immediately when it
has no explicit local override for SYM (Emacs `setq-default' semantics:
a buffer without its own binding sees a new default right away).  This
is the function-call counterpart the unprefixed `setq-default' polyfill
in `emacs-buffer-builtins.el' calls once per SYM/VALUE pair (macro
expansion needs a plain function, not another macro, to call per pair)."
  (emacs-buffer-set-default sym value)
  (let ((buf (if (fboundp 'nelisp--repr)
                 (current-buffer)
               (nelisp-ec-current-buffer))))
    (when (and buf (not (emacs-buffer-local-variable-p sym buf)))
      (set sym value)
      (puthash sym value emacs-buffer--swapped-in)))
  value)

;;;###autoload
(defun emacs-buffer--inherit-new-buffer (buf)
  "Snapshot the creating buffer's `default-directory' into fresh BUF.
Called once from `nelisp-ec-generate-new-buffer' right after BUF is
constructed (BUF is not yet current, so nothing has swapped its global
cells in yet).  Mirrors real Emacs's `Fget_buffer_create', which copies
the CURRENT buffer's `directory' slot into every freshly created
buffer — a hardcoded special case for `default-directory' specifically,
needed because Magit's git-calling `with-temp-buffer's
(`magit--with-temp-process-buffer') depend on inheriting the caller's
directory to invoke git in the right place.  This is NOT a general
\"inherit every per-buffer variable\" rule: `buffer-read-only' /
`major-mode' must NOT inherit this way — a new buffer created while the
current buffer is read-only must still default to writable, matching
Emacs and avoiding exactly the cross-buffer leak this swap engine
exists to fix.  Skips silently when there is no current
`default-directory' value yet to snapshot."
  (when (and (boundp 'default-directory) default-directory)
    (emacs-buffer-set-buffer-local-value 'default-directory buf
                                         default-directory)))

;;; B. text-property  (11 APIs)
;;
;; Storage: a sorted list of intervals `(START END . PLIST)' kept in the
;; ext record.  Adjacent intervals with `equal' plists are coalesced on
;; insert so the list stays compact.  Doc 41 Phase 9c will swap this for
;; a balanced interval-tree once we need O(log n) lookups, but the API
;; shape is preserved.
;;
;; `category' inheritance: when a text-property `category' is set on the
;; range and points to a symbol with its own property list, lookups for
;; properties *not* explicitly set on the range fall back to the
;; symbol's plist via `(get CATEGORY-SYMBOL PROP)'.  This matches host
;; Emacs semantics — see `get-text-property' / `get-char-property'
;; below.  Inheritance is resolved lazily on lookup; the raw plist
;; returned by `text-property-at' / `text-properties-at' still carries
;; the `category' key unexpanded.

(defun emacs-buffer--tp-cell (start end plist)
  "Construct a text-prop interval cell."
  (setq emacs-buffer--char-props-seen t)
  (cons start (cons end plist)))

(defun emacs-buffer--tp-start (cell) (car cell))
(defun emacs-buffer--tp-end   (cell) (cadr cell))
(defun emacs-buffer--tp-plist (cell) (cddr cell))

(defun emacs-buffer--tp-clip (intervals start end)
  "Remove the half-open range [START, END) from INTERVALS.
Returns a fresh list with overlapping intervals split as needed."
  (let (out)
    (dolist (cell intervals)
      (let ((s (emacs-buffer--tp-start cell))
            (e (emacs-buffer--tp-end cell))
            (p (emacs-buffer--tp-plist cell)))
        (cond
         ;; cell entirely before or after the clip → keep
         ((or (<= e start) (>= s end))
          (push cell out))
         ;; cell entirely inside clip → drop
         ((and (>= s start) (<= e end)) nil)
         ;; clip cuts off the cell's tail
         ((and (< s start) (<= e end))
          (push (emacs-buffer--tp-cell s start p) out))
         ;; clip cuts off the cell's head
         ((and (>= s start) (> e end))
          (push (emacs-buffer--tp-cell end e p) out))
         ;; clip splits the cell into two
         (t
          (push (emacs-buffer--tp-cell s start p) out)
          (push (emacs-buffer--tp-cell end e p) out)))))
    (sort (nreverse out) (lambda (a b)
                           (< (emacs-buffer--tp-start a)
                              (emacs-buffer--tp-start b))))))

(defun emacs-buffer--tp-merge (intervals start end plist)
  "Insert (START END PLIST) into INTERVALS, splitting overlapping cells.
Existing properties on the affected range are *replaced* (= classic
`put-text-property' semantics).  Returns a freshly-sorted list."
  (let* ((without (emacs-buffer--tp-clip intervals start end))
         (with    (cons (emacs-buffer--tp-cell start end plist) without)))
    (sort with (lambda (a b)
                 (< (emacs-buffer--tp-start a)
                    (emacs-buffer--tp-start b))))))

(defun emacs-buffer--tp-add (intervals start end plist)
  "Add the props in PLIST to existing props on [START, END) of INTERVALS.
Properties not mentioned in PLIST are left intact.  Returns a sorted
list."
  ;; 1. Snapshot existing plists across [start, end) as a list of
  ;;    (s e . p) tuples.
  (let (covered out (cur start))
    (dolist (cell intervals)
      (let ((s (emacs-buffer--tp-start cell))
            (e (emacs-buffer--tp-end cell))
            (p (emacs-buffer--tp-plist cell)))
        (cond
         ;; no overlap with [start, end)
         ((or (<= e start) (>= s end))
          (push cell out))
         (t
          ;; portion of cell before the affected range
          (when (< s start)
            (push (emacs-buffer--tp-cell s start p) out))
          ;; the overlapping piece — merge plist
          (let* ((os (max s start))
                 (oe (min e end))
                 (merged (emacs-buffer--plist-merge p plist)))
            (push (cons (cons os oe) merged) covered))
          ;; portion of cell after the affected range
          (when (> e end)
            (push (emacs-buffer--tp-cell end e p) out))))))
    ;; gaps inside [start, end) where no prior interval existed get
    ;; just PLIST.
    (let ((cells (sort (mapcar (lambda (c)
                                 (let ((rng (car c)) (pl (cdr c)))
                                   (emacs-buffer--tp-cell (car rng) (cdr rng) pl)))
                               covered)
                       (lambda (a b)
                         (< (emacs-buffer--tp-start a)
                            (emacs-buffer--tp-start b))))))
      (setq cur start)
      (dolist (c cells)
        (let ((s (emacs-buffer--tp-start c))
              (e (emacs-buffer--tp-end c)))
          (when (< cur s)
            (push (emacs-buffer--tp-cell cur s plist) out))
          (push c out)
          (setq cur e)))
      (when (< cur end)
        (push (emacs-buffer--tp-cell cur end plist) out)))
    (sort out (lambda (a b)
                (< (emacs-buffer--tp-start a)
                   (emacs-buffer--tp-start b))))))

(defun emacs-buffer--plist-merge (base extra)
  "Return a fresh plist where keys in EXTRA override BASE.
New keys precede the existing plist, matching Emacs text properties."
  (let ((out (copy-sequence base))
        (rest extra))
    (while rest
      (let ((entry (plist-member out (car rest))))
        (if entry
            (setcar (cdr entry) (cadr rest))
          (setq out (cons (car rest) (cons (cadr rest) out)))))
      (setq rest (cddr rest)))
    out))

(defun emacs-buffer--tp-remove (intervals start end keys)
  "Drop KEYS from the props on [START, END) of INTERVALS.
KEYS is a flat list of symbol property names.  Returns a sorted list."
  (let (out)
    (dolist (cell intervals)
      (let ((s (emacs-buffer--tp-start cell))
            (e (emacs-buffer--tp-end cell))
            (p (emacs-buffer--tp-plist cell)))
        (cond
         ;; no overlap → keep
         ((or (<= e start) (>= s end))
          (push cell out))
         (t
          ;; before
          (when (< s start)
            (push (emacs-buffer--tp-cell s start p) out))
          ;; overlap with keys removed
          (let* ((os (max s start))
                 (oe (min e end))
                 (filtered (emacs-buffer--plist-drop p keys)))
            (when filtered
              (push (emacs-buffer--tp-cell os oe filtered) out)))
          ;; after
          (when (> e end)
            (push (emacs-buffer--tp-cell end e p) out))))))
    (sort out (lambda (a b)
                (< (emacs-buffer--tp-start a)
                   (emacs-buffer--tp-start b))))))

(defun emacs-buffer--plist-drop (plist keys)
  "Return a fresh plist with KEYS removed from PLIST."
  (let ((rest plist) out)
    (while rest
      (let ((k (car rest)) (v (cadr rest)))
        (unless (memq k keys)
          (setq out (plist-put out k v))))
      (setq rest (cddr rest)))
    out))

(defun emacs-buffer--tp-resolve-prop (plist prop)
  "Look up PROP in PLIST honouring `category' inheritance.
PROP set directly on PLIST wins; otherwise the value of the `category'
key (if it is a symbol) is consulted via its symbol-plist.  Returns nil
when neither carries PROP."
  (cond
   ((plist-member plist prop)
    (plist-get plist prop))
   (t
    (let ((cat (plist-get plist 'category)))
      (and (symbolp cat) cat (get cat prop))))))

(defun emacs-buffer--tp-cell-at (intervals pos)
  "Return the interval cell covering POS in INTERVALS, or nil."
  (catch 'found
    (dolist (cell intervals)
      (let ((s (emacs-buffer--tp-start cell))
            (e (emacs-buffer--tp-end cell)))
        (when (and (<= s pos) (< pos e))
          (throw 'found cell))))))

(defun emacs-buffer--tp-after-insert (intervals pos length)
  "Return INTERVALS adjusted after inserting LENGTH chars at POS."
  (if (null intervals)
      nil
  (let (out)
    (dolist (cell intervals)
      (let ((s (emacs-buffer--tp-start cell))
            (e (emacs-buffer--tp-end cell))
            (p (emacs-buffer--tp-plist cell)))
        (cond
         ((< pos s)
          (push (emacs-buffer--tp-cell (+ s length) (+ e length) p) out))
         ((and (<= s pos) (< pos e))
          (push (emacs-buffer--tp-cell s (+ e length) p) out))
         (t
          (push cell out)))))
    (sort (nreverse out) (lambda (a b)
                           (< (emacs-buffer--tp-start a)
                              (emacs-buffer--tp-start b)))))))

(defun emacs-buffer--tp-after-plain-insert (intervals pos length)
  "Return INTERVALS adjusted after a plain insertion of LENGTH chars at POS.
insdel.c graft_intervals_into_buffer: text inserted without inheritance
gets no properties of the surrounding interval, which is split around it;
`emacs-buffer--insert-string-properties' adds the string's own."
  (if (null intervals)
      nil
    (emacs-buffer--tp-clip (emacs-buffer--tp-after-insert intervals pos length)
                           pos (+ pos length))))

(defun emacs-buffer--tp-after-delete (intervals start end)
  "Return INTERVALS adjusted after deleting [START, END)."
  (let ((length (- end start))
        out)
    (dolist (cell intervals)
      (let ((s (emacs-buffer--tp-start cell))
            (e (emacs-buffer--tp-end cell))
            (p (emacs-buffer--tp-plist cell)))
        (cond
         ((<= e start)
          (push cell out))
         ((>= s end)
          (push (emacs-buffer--tp-cell (- s length) (- e length) p) out))
         ((and (< s start) (> e end))
          (push (emacs-buffer--tp-cell s (- e length) p) out))
         ((< s start)
          (push (emacs-buffer--tp-cell s start p) out))
         ((> e end)
          (push (emacs-buffer--tp-cell start (- e length) p) out)))))
    (sort (nreverse out) (lambda (a b)
                           (< (emacs-buffer--tp-start a)
                              (emacs-buffer--tp-start b))))))

(defun emacs-buffer--tp-clamp-limit (pos limit)
  "If LIMIT is non-nil and POS > LIMIT, return LIMIT; else POS."
  (if (and limit (> pos limit)) limit pos))

(defun emacs-buffer--read-only-ignored-p ()
  "Return non-nil when read-only checks should be bypassed."
  (and (boundp 'inhibit-read-only) inhibit-read-only))

(defun emacs-buffer--buffer-read-only-p ()
  "Return non-nil when the current buffer is read-only."
  (and (boundp 'buffer-read-only) buffer-read-only))

(defun emacs-buffer--text-read-only-at-p (pos &optional buf)
  "Return non-nil when POS has a non-nil `read-only' text property."
  (and (integerp pos)
       (emacs-buffer-get-text-property pos 'read-only buf)))

(defun emacs-buffer--text-read-only-in-range-p (start end &optional buf)
  "Return non-nil when [START, END) intersects read-only text.
Text that also has a non-nil `inhibit-read-only' property is writable,
as textprop.c INTERVAL_EXPRESSLY_WRITABLE_P says."
  (and (< start end)
       (let ((found nil))
         (dolist (span (emacs-buffer-text-property-view
                        start end '(read-only inhibit-read-only) buf))
           (let ((plist (nth 2 span)))
             (when (and (plist-get plist 'read-only)
                        (not (plist-get plist 'inhibit-read-only)))
               (setq found t))))
         found)))

(defun emacs-buffer--barf-if-read-only (start end &optional buf)
  "Signal when mutating [START, END) would touch read-only text."
  (unless (emacs-buffer--read-only-ignored-p)
    ;; GNU: a read-only buffer signals `buffer-read-only' with the buffer
    ;; (Fbarf_if_buffer_read_only); `read-only' text signals text-read-only.
    (when (and (emacs-buffer--buffer-read-only-p)
               (not (and (integerp start)
                         (emacs-buffer-get-text-property start 'inhibit-read-only buf))))
      (signal 'buffer-read-only (list (or buf (current-buffer)))))
    (when (if (= start end)
              (emacs-buffer--text-read-only-at-p start buf)
            (emacs-buffer--text-read-only-in-range-p start end buf))
      (signal 'text-read-only nil))))

(defun emacs-buffer--pos-number (pos)
  "Coerce POS to an integer position, resolving markers.
Real Emacs's text-property builtins accept markers anywhere a position
is expected (Doc 33 item 244: `magit-section--set-section-properties'
passes the section `start'/`end' slots, which are markers, straight
into `add-text-properties'/`put-text-property').  Non-marker,
non-integer values are returned unchanged so each caller's own
`integerp' check still signals the faithful `wrong-type-argument'."
  (cond
   ((integerp pos) pos)
   ((and (fboundp 'nelisp-ec-marker-p)
         (nelisp-ec-marker-p pos)
         (fboundp 'nelisp-ec-marker-position))
    (nelisp-ec-marker-position pos))
   ((markerp pos) (marker-position pos))
   (t pos)))

;;;###autoload
(defun emacs-buffer-put-text-property (start end prop value &optional buf)
  "Set the text property PROP to VALUE on [START, END) in BUF.
START and END are 1-based (markers accepted).  Existing properties in
PROP are overwritten on this range; other properties are preserved."
  (setq start (emacs-buffer--pos-number start)
        end (emacs-buffer--pos-number end))
  (unless (and (integerp start) (integerp end))
    (signal 'wrong-type-argument (list 'integerp start end)))
  ;; Doc 33 item 244: real Emacs treats an empty [START, END) range as
  ;; a no-op for text-property mutation (Magit's washers routinely make
  ;; START == END calls); only a reversed range signals.
  (when (> start end)
    (signal 'nelisp-ec-args-out-of-range (list start end)))
  (unless (= start end)
    (let* ((b (or buf (emacs-buffer--current)))
           (native (emacs-buffer--native-buffer-p b)))
      (if native
          (put-text-property start end prop value b)
        (let ((ext (emacs-buffer--ensure-ext b)))
          (setf (emacs-buffer--ext-text-props ext)
                (emacs-buffer--tp-add (emacs-buffer--ext-text-props ext)
                                      start end (list prop value)))
          (cl-incf (emacs-buffer--ext-modified-tick ext))))
      nil)))

;;;###autoload
(defun emacs-buffer-get-text-property (pos prop &optional buf)
  "Return the value of property PROP at POS in BUF, or nil if unset.
POS is 1-based (markers accepted).  Honours `category' inheritance —
when PROP is not explicitly set on the range, the `category' value (if
a symbol) is consulted via `(get CATEGORY PROP)'."
  (setq pos (emacs-buffer--pos-number pos))
  (unless (integerp pos)
    (signal 'wrong-type-argument (list 'integerp pos)))
  (let ((b (or buf (emacs-buffer--current))))
    (if (emacs-buffer--native-buffer-p b)
        (get-text-property pos prop b)
      (let ((ext (gethash b emacs-buffer--state)))
        (when ext
          (let ((cell (emacs-buffer--tp-cell-at
                       (emacs-buffer--ext-text-props ext) pos)))
            (and cell (emacs-buffer--tp-resolve-prop
                       (emacs-buffer--tp-plist cell) prop))))))))

;;;###autoload
(defun emacs-buffer-add-text-properties (start end plist &optional buf)
  "Add PLIST properties to the half-open range [START, END) in BUF.
START/END may be markers.  Properties not in PLIST are preserved on
the affected range."
  (setq start (emacs-buffer--pos-number start)
        end (emacs-buffer--pos-number end))
  (unless (and (integerp start) (integerp end))
    (signal 'wrong-type-argument (list 'integerp start end)))
  ;; Empty range = no-op, matching real Emacs (see the put-text-property
  ;; note above).
  (when (> start end)
    (signal 'nelisp-ec-args-out-of-range (list start end)))
  (unless (and (listp plist) (zerop (mod (length plist) 2)))
    (signal 'wrong-type-argument (list 'plist plist)))
  (unless (= start end)
    (let* ((b (or buf (emacs-buffer--current)))
           (native (emacs-buffer--native-buffer-p b)))
      (if native
          (add-text-properties start end plist b)
        (let ((ext (emacs-buffer--ensure-ext b)))
          (setf (emacs-buffer--ext-text-props ext)
                (emacs-buffer--tp-add (emacs-buffer--ext-text-props ext)
                                      start end plist))
          (cl-incf (emacs-buffer--ext-modified-tick ext))))
      nil)))

;;;###autoload
(defun emacs-buffer-remove-text-properties (start end keys &optional buf)
  "Remove KEYS from the property plist on [START, END) in BUF.
KEYS is either a flat list of symbol names, or a plist whose keys we
look at (matching Emacs semantics where `remove-text-properties' takes
a (PROP nil ...) list).  START/END may be markers."
  (setq start (emacs-buffer--pos-number start)
        end (emacs-buffer--pos-number end))
  (unless (and (integerp start) (integerp end))
    (signal 'wrong-type-argument (list 'integerp start end)))
  ;; Empty range = no-op, matching real Emacs (see the put-text-property
  ;; note above).
  (when (> start end)
    (signal 'nelisp-ec-args-out-of-range (list start end)))
  (unless (= start end)
    (let* ((b (or buf (emacs-buffer--current)))
           (native (emacs-buffer--native-buffer-p b)))
      (if native
          (remove-text-properties start end keys b)
        (let ((ext (gethash b emacs-buffer--state)))
          (when ext
            (let ((kk (emacs-buffer--keys-from-arg keys)))
              (setf (emacs-buffer--ext-text-props ext)
                    (emacs-buffer--tp-remove (emacs-buffer--ext-text-props ext)
                                             start end kk)))
            (cl-incf (emacs-buffer--ext-modified-tick ext)))))
      nil)))

(defun emacs-buffer--keys-from-arg (arg)
  "Return a flat list of property names from ARG.
ARG may be a list of symbols or an Emacs-style plist."
  (cond
   ((null arg) nil)
   ((cl-every #'symbolp arg) arg)
   (t
    (let (out (rest arg))
      (while rest
        (push (car rest) out)
        (setq rest (cddr rest)))
      (nreverse out)))))

;;;###autoload
(defun emacs-buffer-set-text-properties (start end plist &optional buf)
  "Replace the property plist on [START, END) in BUF with PLIST.
Existing properties on the range are discarded — only PLIST keys
remain.  When PLIST is nil the range is stripped of all properties.
START/END may be markers."
  (setq start (emacs-buffer--pos-number start)
        end (emacs-buffer--pos-number end))
  (unless (and (integerp start) (integerp end))
    (signal 'wrong-type-argument (list 'integerp start end)))
  ;; Empty range = no-op, matching real Emacs (see the put-text-property
  ;; note above).
  (when (> start end)
    (signal 'nelisp-ec-args-out-of-range (list start end)))
  (unless (and (listp plist) (zerop (mod (length plist) 2)))
    (signal 'wrong-type-argument (list 'plist plist)))
  (unless (= start end)
    (let* ((b (or buf (emacs-buffer--current)))
           (native (emacs-buffer--native-buffer-p b)))
      (if native
          (set-text-properties start end plist b)
        (let ((ext (emacs-buffer--ensure-ext b)))
          (setf (emacs-buffer--ext-text-props ext)
                (if (null plist)
                    (emacs-buffer--tp-clip (emacs-buffer--ext-text-props ext)
                                           start end)
                  (emacs-buffer--tp-merge (emacs-buffer--ext-text-props ext)
                                          start end plist)))
          (cl-incf (emacs-buffer--ext-modified-tick ext))))
      nil)))

(defun emacs-buffer-string-text-property (operation string &rest args)
  "Apply text-property OPERATION to STRING using zero-based positions.
Supported operations are `get', `at', `runs', `copy', `put', `add',
`remove', `set', `any', and `not-all'.  This reuses the buffer interval representation while
keeping string property state weakly keyed by string identity."
  (unless (stringp string)
    (signal 'wrong-type-argument (list 'stringp string)))
  (let* ((length (length string))
         (ext (gethash string emacs-buffer--string-state))
         (intervals (and ext (emacs-buffer--ext-text-props ext))))
    (pcase operation
      ('get
       (let ((pos (car args)) (prop (cadr args)))
         (unless (integerp pos)
           (signal 'wrong-type-argument (list 'integerp pos)))
         (unless (and (<= 0 pos) (<= pos length))
           (signal 'args-out-of-range string pos))
         (let ((cell (emacs-buffer--string-run-at ext intervals pos)))
           (and cell (emacs-buffer--tp-resolve-prop
                      (emacs-buffer--tp-plist cell) prop)))))
      ('at
       (let ((pos (car args)))
         (unless (integerp pos)
           (signal 'wrong-type-argument (list 'integerp pos)))
         (unless (and (<= 0 pos) (<= pos length))
           (signal 'args-out-of-range string pos))
         (let ((cell (emacs-buffer--string-run-at ext intervals pos)))
           (and cell (copy-sequence (emacs-buffer--tp-plist cell))))))
      ('runs
       (mapcar (lambda (cell)
                 (list (emacs-buffer--tp-start cell)
                       (emacs-buffer--tp-end cell)
                       (copy-sequence (emacs-buffer--tp-plist cell))))
               intervals))
      ((or 'any 'not-all)
       (let ((start (nth 0 args)) (end (nth 1 args))
             (prop (nth 2 args)) (value (nth 3 args)) (pos nil))
         (unless (and (integerp start) (integerp end))
           (signal 'wrong-type-argument (list 'integerp start end)))
         (unless (and (<= 0 start) (<= start end) (<= end length))
           (signal 'args-out-of-range string start end))
         (while (and (< start end) (null pos))
           (let* ((cell (emacs-buffer--tp-cell-at intervals start))
                  (actual (and cell (emacs-buffer--tp-resolve-prop
                                     (emacs-buffer--tp-plist cell) prop)))
                  (matches (eq actual value)))
             (when (if (eq operation 'any) matches (not matches))
               (setq pos start)))
           (setq start (1+ start)))
         pos))
      ('copy
       (let ((destination (car args)))
         (unless (stringp destination)
           (signal 'wrong-type-argument (list 'stringp destination)))
         (when intervals
           (let ((copy-ext (or (gethash destination emacs-buffer--string-state)
                               (puthash destination (emacs-buffer--ext-make)
                                        emacs-buffer--string-state))))
             (emacs-buffer--set-string-runs
              copy-ext
              (mapcar (lambda (cell)
                        (emacs-buffer--tp-cell
                         (emacs-buffer--tp-start cell)
                         (emacs-buffer--tp-end cell)
                         (copy-sequence (emacs-buffer--tp-plist cell))))
                      intervals))
             (when (fboundp 'nelisp--string-mark-intervals)
               (nelisp--string-mark-intervals destination 'sidecar))))
         destination))
      ((or 'put 'add 'remove 'set)
       (let ((start (nth 0 args)) (end (nth 1 args))
             (payload (nth 2 args)))
         (unless (and (integerp start) (integerp end))
           (signal 'wrong-type-argument (list 'integerp start end)))
         (unless (and (<= 0 start) (<= start end) (<= end length))
           (signal 'args-out-of-range string start end))
         (when (eq operation 'put)
           (setq payload (list payload (nth 3 args))))
         (when (memq operation '(add set))
           (unless (and (listp payload) (zerop (mod (length payload) 2)))
             (signal 'wrong-type-argument (list 'plist payload))))
         (unless (= start end)
           (unless ext
             (setq ext (emacs-buffer--ext-make))
             (puthash string ext emacs-buffer--string-state))
           (pcase operation
             ((or 'put 'add)
              (emacs-buffer--add-string-run ext intervals start end payload))
             ('remove
              (emacs-buffer--set-string-runs
               ext (emacs-buffer--tp-remove intervals start end
                                            (emacs-buffer--keys-from-arg payload))))
             ('set
              (emacs-buffer--set-string-runs
               ext (if (null payload)
                       (emacs-buffer--tp-clip intervals start end)
                     (emacs-buffer--tp-merge intervals start end payload)))))
           (when (fboundp 'nelisp--string-mark-intervals)
             (nelisp--string-mark-intervals string 'sidecar)))
         nil))
      (_ (signal 'wrong-type-argument (list 'text-property-operation operation))))))

;;;###autoload
(defun emacs-buffer-next-property-change (pos &optional buf limit)
  "Return the next position after POS at which any property changes.
Returns LIMIT (when given and reached) or nil when no further change.
POS may be a marker."
  (setq pos (emacs-buffer--pos-number pos))
  (unless (integerp pos)
    (signal 'wrong-type-argument (list 'integerp pos)))
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (gethash b emacs-buffer--state))
         (intervals (and ext (emacs-buffer--ext-text-props ext))))
    (if (emacs-buffer--native-buffer-p b)
        (emacs-buffer--native-property-change pos b limit nil nil nil)
      (catch 'done
        (dolist (cell intervals)
          (let ((s (emacs-buffer--tp-start cell))
                (e (emacs-buffer--tp-end cell)))
            (cond
             ((and (<= s pos) (< pos e))
              (throw 'done (emacs-buffer--tp-clamp-limit e limit)))
             ((> s pos)
              (throw 'done (emacs-buffer--tp-clamp-limit s limit))))))
        limit))))

;;;###autoload
(defun emacs-buffer-previous-property-change (pos &optional buf limit)
  "Return the largest position less than POS at which any property changes.
Returns LIMIT (when given and reached) or nil when no earlier change.
POS may be a marker."
  (setq pos (emacs-buffer--pos-number pos))
  (unless (integerp pos)
    (signal 'wrong-type-argument (list 'integerp pos)))
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (gethash b emacs-buffer--state))
         (intervals (and ext (emacs-buffer--ext-text-props ext)))
         (best nil))
    (if (emacs-buffer--native-buffer-p b)
        (emacs-buffer--native-property-change pos b limit t nil nil)
      (dolist (cell intervals)
        (let ((s (emacs-buffer--tp-start cell))
              (e (emacs-buffer--tp-end cell)))
          (cond
           ;; Interval entirely before POS — its END is a change point.
           ((<= e pos) (setq best e))
           ;; Interval straddles POS — its START is a change point if it
           ;; is strictly before POS.
           ((and (<= s pos) (< pos e) (< s pos))
            (setq best s)))))
      (cond
       ((null best) limit)
       ((and limit (< best limit)) limit)
       (t best)))))

(defun emacs-buffer--tp-prop-eq (a b)
  "Property-equality predicate matching Emacs `eq' on text-prop values."
  (eq a b))

;;;###autoload
(defun emacs-buffer-next-single-property-change (pos prop &optional buf limit)
  "Return the next position > POS where the value of PROP differs.
Honours `category' inheritance for the comparison.  Returns LIMIT
(when given and reached) or nil when no further change is found.
POS may be a marker."
  (setq pos (emacs-buffer--pos-number pos))
  (unless (integerp pos)
    (signal 'wrong-type-argument (list 'integerp pos)))
  (let* ((b (or buf (emacs-buffer--current)))
         (cur (emacs-buffer-get-text-property pos prop b))
         (scan pos)
         (next nil))
    (if (emacs-buffer--native-buffer-p b)
        (emacs-buffer--native-property-change pos b limit nil t prop)
      (catch 'done
        (while t
          (setq next (emacs-buffer-next-property-change scan b limit))
          (cond
           ((null next) (throw 'done limit))
           ((and limit (>= next limit)) (throw 'done limit))
           (t
            (let ((val (emacs-buffer-get-text-property next prop b)))
              (unless (emacs-buffer--tp-prop-eq val cur)
                (throw 'done next))
              (setq scan next)))))))))

;;;###autoload
(defun emacs-buffer-previous-single-property-change (pos prop &optional buf limit)
  "Return the largest position < POS where the value of PROP differs.
Honours `category' inheritance for the comparison.  Returns LIMIT
(when given and reached) or nil when no earlier change is found.
POS may be a marker."
  (setq pos (emacs-buffer--pos-number pos))
  (unless (integerp pos)
    (signal 'wrong-type-argument (list 'integerp pos)))
  (let* ((b (or buf (emacs-buffer--current)))
         (cur (emacs-buffer-get-text-property pos prop b))
         (scan pos)
         (prev nil))
    (if (emacs-buffer--native-buffer-p b)
        (emacs-buffer--native-property-change pos b limit t t prop)
      (catch 'done
        (while t
          (setq prev (emacs-buffer-previous-property-change scan b limit))
          (cond
           ((null prev) (throw 'done limit))
           ((and limit (<= prev limit)) (throw 'done limit))
           (t
            (let ((val (emacs-buffer-get-text-property (1- prev) prop b)))
              (unless (emacs-buffer--tp-prop-eq val cur)
                (throw 'done prev))
              (setq scan prev)))))))))

;; Doc 33 item 244 (M2 completion blocker): `text-property-not-all' is a
;; read-only scanning primitive, missing from this file alongside its
;; siblings above.  `magit-section-heading' (`vendor/magit/lisp/magit-
;; section.el') calls it on a STRING object (a heading built via
;; `concat', not a buffer) to decide whether the heading already carries
;; a face before applying the default one.  Built directly on top of
;; `emacs-buffer-get-text-property'/`emacs-buffer-next-single-property-
;; change' rather than a new storage layer: those already treat a
;; non-buffer OBJECT as carrying no properties (the established
;; standalone string text-property MVP -- see `propertize' in
;; `src/emacs-string.el'), so scanning a string this way correctly
;; reports "PROP is VALUE everywhere" without needing real string
;; property storage.
;;;###autoload
(defun emacs-buffer-text-property-not-all (start end prop value &optional buf)
  "Return the first position in [START, END) of BUF where PROP is not
`eq' to VALUE, or nil when every position in the half-open range
already has PROP `eq' to VALUE (real `text-property-not-all' semantics).
BUF may be a live `nelisp-ec' buffer, nil for the current buffer, or a
plain string -- see the note above for how a string OBJECT is handled.
START/END may be markers."
  (setq start (emacs-buffer--pos-number start)
        end (emacs-buffer--pos-number end))
  (unless (and (integerp start) (integerp end))
    (signal 'wrong-type-argument (list 'integerp start end)))
  (let ((b (or buf (emacs-buffer--current))))
    (if (emacs-buffer--native-buffer-p b)
        (nelisp--w202-property-find start end prop value b t)
      (if (>= start end)
          nil
        (let ((scan start))
          (catch 'done
            (while (< scan end)
              (unless (emacs-buffer--tp-prop-eq
                       (emacs-buffer-get-text-property scan prop b) value)
                (throw 'done scan))
              (setq scan (emacs-buffer-next-single-property-change
                          scan prop b end)))
            nil))))))

;;;###autoload
(defun emacs-buffer-text-property-any (start end prop value &optional buf)
  "Return the first position in [START, END) of BUF where PROP is VALUE.
Comparison uses `eq', matching real `text-property-any' semantics and
the rest of the standalone text-property scan helpers.  Return nil when
no position in the half-open range has PROP `eq' to VALUE.  BUF may be a
live `nelisp-ec' buffer, nil for the current buffer, or a plain string.
START/END may be markers."
  (setq start (emacs-buffer--pos-number start)
        end (emacs-buffer--pos-number end))
  (unless (and (integerp start) (integerp end))
    (signal 'wrong-type-argument (list 'integerp start end)))
  (let ((b (or buf (emacs-buffer--current))))
    (if (emacs-buffer--native-buffer-p b)
        (nelisp--w202-property-find start end prop value b nil)
      (if (>= start end)
          nil
        (let ((scan start))
          (catch 'done
            (while (< scan end)
              (when (emacs-buffer--tp-prop-eq
                     (emacs-buffer-get-text-property scan prop b) value)
                (throw 'done scan))
              (setq scan (emacs-buffer-next-single-property-change
                          scan prop b end)))
            nil))))))

(defun emacs-buffer--overlay-property-priority (ov)
  "Return OV's numeric overlay priority for property precedence."
  (let ((priority (plist-get (emacs-buffer--overlay-rec-properties ov)
                             'priority)))
    (if (integerp priority) priority 0)))

(defun emacs-buffer--sort-overlays-for-property (overlays)
  "Return OVERLAYS sorted by property precedence.
Higher numeric `priority' wins.  Ties are resolved by later insertion."
  (sort (copy-sequence overlays)
        (lambda (a b)
          (let ((pa (emacs-buffer--overlay-property-priority a))
                (pb (emacs-buffer--overlay-property-priority b)))
            (if (= pa pb)
                (> (emacs-buffer--overlay-rec-id a)
                   (emacs-buffer--overlay-rec-id b))
              (> pa pb))))))

;;;###autoload
(defun emacs-buffer-get-char-property (pos prop &optional buf)
  "Return the value of PROP at POS, checking overlays first, then text-props.
Overlay properties use numeric `priority' first; later insertion wins ties.
Falls back to
`emacs-buffer-get-text-property' (which honours `category' inheritance)
when no overlay carries PROP."
  (unless (integerp pos)
    (signal 'wrong-type-argument (list 'integerp pos)))
  (let ((b (or buf (emacs-buffer--current))))
    (if (emacs-buffer--native-buffer-p b)
        (get-char-property pos prop b)
      (let ((overlays (emacs-buffer--sort-overlays-for-property
                       (emacs-buffer-overlays-at pos b))))
        (or (catch 'hit
              (dolist (ov overlays)
                (let ((plist (emacs-buffer--overlay-rec-properties ov)))
                  (when (plist-member plist prop)
                    (throw 'hit (plist-get plist prop))))))
            (emacs-buffer-get-text-property pos prop b))))))

;;;###autoload
(defun emacs-buffer-text-property-at (pos &optional buf)
  "Return the full property plist that holds at POS in BUF, or nil."
  (unless (integerp pos)
    (signal 'wrong-type-argument (list 'integerp pos)))
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (gethash b emacs-buffer--state)))
    (if (emacs-buffer--native-buffer-p b)
        (text-properties-at pos b)
      (when ext
        (catch 'found
          (dolist (cell (emacs-buffer--ext-text-props ext))
            (let ((s (emacs-buffer--tp-start cell))
                  (e (emacs-buffer--tp-end cell)))
              (when (and (<= s pos) (< pos e))
                ;; A plist is a list: `append' copies it as `copy-sequence'
                ;; would, without the string-property advice on that.
                (throw 'found (append (emacs-buffer--tp-plist cell) nil))))))))))

;;;###autoload
(defun emacs-buffer-text-property-view (start end &optional properties buf)
  "Return text-property intervals intersecting [START, END) in BUF.
Each result is (SPAN-START SPAN-END PLIST), with SPAN-START and
SPAN-END clipped to the requested range.  When PROPERTIES is non-nil,
PLIST contains only those properties whose resolved value is non-nil,
honouring `category' inheritance in the same way as
`emacs-buffer-get-text-property'.  When PROPERTIES is nil, PLIST is a
copy of the raw interval plist.  The result is a snapshot; callers may
freely mutate returned plists."
  (unless (and (integerp start) (integerp end))
    (signal 'wrong-type-argument (list 'integerp start end)))
  (when (> start end)
    (signal 'nelisp-ec-args-out-of-range (list start end)))
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (gethash b emacs-buffer--state))
         (props (and properties
                     (if (listp properties)
                         properties
                       (list properties))))
         out)
    (if (emacs-buffer--native-buffer-p b)
        (with-current-buffer b
          (save-restriction
            (widen)
            (let ((scan (max start (point-min)))
                  (limit (min end (point-max))))
              (while (< scan limit)
                (let* ((raw (text-properties-at scan b))
                       (next (emacs-buffer--native-property-change
                              scan b limit nil nil nil))
                       (stop (if (and next (> next scan)) next (1+ scan)))
                       (view nil))
                  (if props
                      (dolist (prop props)
                        (let ((value (emacs-buffer-get-text-property scan prop b)))
                          (when value (setq view (plist-put view prop value)))))
                    (setq view (and raw (copy-sequence raw))))
                  (when view (push (list scan (min stop limit) view) out))
                  (setq scan (min stop limit)))))))
      (when ext
        (dolist (cell (emacs-buffer--ext-text-props ext))
          (let ((s (emacs-buffer--tp-start cell))
                (e (emacs-buffer--tp-end cell))
                (p (emacs-buffer--tp-plist cell)))
            (when (and (< s end) (> e start))
              (let ((view nil))
                (if props
                    (dolist (prop props)
                      (let ((value (emacs-buffer--tp-resolve-prop p prop)))
                        (when value
                          (setq view (plist-put view prop value)))))
                  (setq view (copy-sequence p)))
                (when view
                  (push (list (max s start) (min e end) view) out)))))))
    (nreverse out))))

;;; C. undo system  (5 APIs)
;;
;; Records pushed onto the undo list in chronological order:
;;   (TEXT . POS)         after a deletion of TEXT from POS
;;   (BEG . END)           after an insertion that covered [BEG, END)
;;   nil                   boundary marker
;; Undo-disabled buffers store t in the list slot (matches Emacs).

;;;###autoload
(defun emacs-buffer-buffer-undo-list (&optional buf)
  "Return the current undo list of BUF (or t if undo is disabled)."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (gethash b emacs-buffer--state)))
    (if ext (emacs-buffer--ext-undo-list ext) nil)))

;;;###autoload
(defun emacs-buffer-buffer-disable-undo (&optional buf)
  "Disable undo recording for BUF.  Returns t."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (emacs-buffer--ensure-ext b)))
    (setf (emacs-buffer--ext-undo-list ext) t)
    t))

;;;###autoload
(defun emacs-buffer-buffer-enable-undo (&optional buf)
  "Enable undo recording for BUF (clears any previous list).  Returns t."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (emacs-buffer--ensure-ext b)))
    (setf (emacs-buffer--ext-undo-list ext) nil)
    t))

;;;###autoload
(defun emacs-buffer-undo-boundary (&optional buf)
  "Push a boundary (nil) onto BUF's undo list.  Returns nil."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (emacs-buffer--ensure-ext b)))
    (unless (eq (emacs-buffer--ext-undo-list ext) t)
      (emacs-buffer--set-ext-undo-list
       ext (cons nil (emacs-buffer--ext-undo-list ext))))
    nil))

;;;###autoload
(defun emacs-buffer-record-insertion (beg end &optional buf)
  "Record an insertion [BEG, END) into BUF's undo list.
Public helper because our MVP does not auto-instrument
`nelisp-ec-insert' (= would require modifying nelisp-emacs-compat).
Callers wanting full undo support call this immediately after each
insertion."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (emacs-buffer--ensure-ext b)))
    (unless (eq (emacs-buffer--ext-undo-list ext) t)
      (emacs-buffer--set-ext-undo-list
       ext (cons (cons beg end) (emacs-buffer--ext-undo-list ext))))
    nil))

;;;###autoload
(defun emacs-buffer-record-deletion (text pos &optional buf)
  "Record a deletion of TEXT (string) starting at POS into BUF's undo list."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (emacs-buffer--ensure-ext b)))
    (unless (eq (emacs-buffer--ext-undo-list ext) t)
      (emacs-buffer--set-ext-undo-list
       ext (cons (cons text pos) (emacs-buffer--ext-undo-list ext))))
    nil))

;;;###autoload
(defun emacs-buffer-undo (&optional buf)
  "Apply the most recent undo record to BUF and return what was applied.
Records are popped in chronological reverse order, skipping `nil'
boundaries.  Insertion records `(BEG . END)' delete that range.
Deletion records `(TEXT . POS)' re-insert TEXT at POS.  Signals
`emacs-buffer-undo-disabled' if undo is off.  Signals
`emacs-buffer-error' if the list is empty."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (emacs-buffer--ensure-ext b)))
    (when (eq (emacs-buffer--ext-undo-list ext) t)
      (signal 'emacs-buffer-undo-disabled (list b)))
    (let ((list (emacs-buffer--ext-undo-list ext)))
      ;; skip leading nil boundaries
      (while (and list (null (car list)))
        (setq list (cdr list)))
      (unless list
        (signal 'emacs-buffer-error '("Nothing to undo")))
      (let ((rec (car list)))
        (setf (emacs-buffer--ext-undo-list ext) (cdr list))
        (nelisp-ec-with-current-buffer b
          (cond
           ;; insertion record (BEG . END) where end > beg, both ints
           ((and (consp rec)
                 (integerp (car rec))
                 (integerp (cdr rec)))
            (nelisp-ec-delete-region (car rec) (cdr rec)))
           ;; deletion record (TEXT . POS)
           ((and (consp rec)
                 (stringp (car rec))
                 (integerp (cdr rec)))
            (let ((saved (nelisp-ec-point)))
              (nelisp-ec-goto-char (cdr rec))
              (nelisp-ec-insert (car rec))
              (nelisp-ec-goto-char (min saved (nelisp-ec-point-max)))))))
        rec))))

;;; D. modification tracking  (5 APIs)

;;;###autoload
(defun emacs-buffer-buffer-modified-p (&optional buf)
  "Return non-nil if BUF has been modified since the last save."
  (let ((b (or buf (emacs-buffer--current))))
    (nelisp-ec-buffer-modified-p b)))

;;;###autoload
(defun emacs-buffer-set-buffer-modified-p (flag &optional buf)
  "Set BUF's modified flag to FLAG (nil = unmodified, t = modified).
Returns FLAG."
  (let ((b (or buf (emacs-buffer--current))))
    (setf (nelisp-ec-buffer-modified-p b) flag)
    flag))

;;;###autoload
(defun emacs-buffer-restore-buffer-modified-p (flag &optional buf)
  "Restore BUF's modified flag to FLAG without bumping the chars tick.
Equivalent to `set-buffer-modified-p' in our MVP since we do not
automatically bump the tick on flag changes."
  (emacs-buffer-set-buffer-modified-p flag buf))

;;;###autoload
(defun emacs-buffer-toggle-read-only-direct (&optional buf)
  "Toggle BUF's `buffer-read-only' flag and return a result plist.
BUF defaults to the current buffer.  The result contains `:read-only' and
`:message', suitable for frontend echo/status display."
  (let ((buffer (or buf (emacs-buffer--current))))
    (if (and (fboundp 'nelisp-ec-buffer-p)
             (nelisp-ec-buffer-p buffer))
        (nelisp-ec-with-current-buffer buffer
          (setq buffer-read-only (not buffer-read-only))
          (list :read-only buffer-read-only
                :message
                (format "buffer-read-only: %s"
                        (if buffer-read-only "on" "off"))))
      (with-current-buffer buffer
        (setq buffer-read-only (not buffer-read-only))
        (list :read-only buffer-read-only
              :message
              (format "buffer-read-only: %s"
                      (if buffer-read-only "on" "off")))))))

;;;###autoload
(defun emacs-buffer-buffer-chars-modified-tick (&optional buf)
  "Return the chars-modification tick of BUF (monotonic counter).
Bumped via `emacs-buffer-bump-modified-tick' which callers invoke
after each text mutation (MVP cannot auto-instrument nelisp-ec-*)."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (emacs-buffer--ensure-ext b)))
    (emacs-buffer--ext-modified-tick ext)))

;;;###autoload
(defun emacs-buffer-buffer-text-tick (&optional buf)
  "Return BUF's TEXT-CONTENT modification tick (Phase 3.B.7).
Distinct from the chars-modified-tick: this counter is bumped only
when the buffer's text bytes change (= insert / delete via
`nelisp-ec-insert' / `nelisp-ec-delete-region'), not when text-
properties or overlays change.  Useful as a cache key for consumers
that cache textual buffer snapshots."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (and b (gethash b emacs-buffer--state))))
    (if ext (emacs-buffer--ext-text-tick ext) 0)))

(defun emacs-buffer--bump-text-tick-advice (&rest _args)
  "After-advice for nelisp-ec-insert / -delete-region: bump text-tick
on the current buffer's ext (= so `emacs-buffer-buffer-text-tick'
reflects every text-content mutation)."
  (let* ((b (and (boundp 'nelisp-ec--current-buffer)
                 nelisp-ec--current-buffer))
         (ext (and b (emacs-buffer--ensure-ext b))))
    (when ext
      (cl-incf (emacs-buffer--ext-text-tick ext)))))

(defun emacs-buffer--insert-text-length (strings)
  "Return total text length that `nelisp-ec-insert' will insert."
  (let ((n 0))
    (dolist (s strings)
      (cond
       ((stringp s) (setq n (+ n (length s))))
       ((characterp s) (setq n (1+ n)))
       ;; GNU's insdel.c names the predicate char-or-string-p.
       (t (signal 'wrong-type-argument (list 'char-or-string-p s)))))
    n))

(defun emacs-buffer--insert-read-only-end (pos length)
  "Return the exclusive read-only check end for insertion at POS."
  (if (> length 0)
      (min (1+ pos) (nelisp-ec-point-max))
    pos))

(defun emacs-buffer--insert-string-properties (ext start strings)
  "Copy text-property runs from inserted STRINGS into EXT at START."
  (let ((offset start))
    (dolist (string strings)
      (when string
        (let ((text (if (integerp string) (string string) string)))
          (when (and (stringp string)
                     ;; The standalone keeps a string's own properties in
                     ;; `nelisp--tp-string-properties' and managed ones in
                     ;; `emacs-buffer--string-state'; a string in neither
                     ;; has no runs to copy.
                     (not (and (boundp 'nelisp--tp-string-properties)
                               (null (gethash string emacs-buffer--string-state))
                               (null (gethash string
                                              nelisp--tp-string-properties)))))
            (let ((runs (and (fboundp 'emacs-buffer-string-text-property)
                             (emacs-buffer-string-text-property
                              'runs string))))
              (unless runs
                (when (fboundp 'text-properties-at)
                  (let ((pos 0) (limit (length string))
                        (run-start nil) (run-props nil))
                    (while (< pos limit)
                      (let ((props (text-properties-at pos string)))
                        (cond
                         ((equal props run-props)
                          (unless run-start (setq run-start pos)))
                         (t
                          (when (and run-start run-props)
                            (push (list run-start pos run-props) runs))
                          (setq run-start pos run-props props)))
                        ;; Native/property-aware readers can jump across a
                        ;; uniform string run.  Keep the character scan for
                        ;; the compatibility bridge without string scans.
                        (setq pos
                              (if (and (fboundp 'next-property-change)
                                       (not (get 'next-property-change 'emacs-stub-bulk))
                                       (not (eq (indirect-function 'next-property-change)
                                                (and (fboundp 'emacs-buffer-builtins-next-property-change)
                                                     (indirect-function
                                                      'emacs-buffer-builtins-next-property-change)))))
                                  (or (next-property-change pos string limit) limit)
                                (1+ pos)))))
                    (when (and run-start run-props)
                      (push (list run-start limit run-props) runs))
                    (setq runs (nreverse runs)))))
              (dolist (run runs)
                (emacs-buffer--set-ext-text-props
                 ext (emacs-buffer--tp-add
                       (emacs-buffer--ext-text-props ext)
                       (+ offset (nth 0 run)) (+ offset (nth 1 run))
                       (nth 2 run))))))
          (setq offset (+ offset (length text))))))))

(defun emacs-buffer--insert-around-advice (orig &rest strings)
  "Around-advice for `nelisp-ec-insert'.
Checks read-only text and shifts/expands text-property intervals."
  (let* ((b (emacs-buffer--current))
         (pos (nelisp-ec-point))
         (length (emacs-buffer--insert-text-length strings))
         (check-end (emacs-buffer--insert-read-only-end pos length))
         (ext (emacs-buffer--ensure-ext b)))
    (emacs-buffer--barf-if-read-only pos check-end b)
    (prog1 (apply orig strings)
      (when (> length 0)
        (emacs-buffer--set-ext-text-props
         ext (emacs-buffer--tp-after-plain-insert
               (emacs-buffer--ext-text-props ext) pos length))
        (emacs-buffer--insert-string-properties ext pos strings)
        (emacs-buffer--increment-ext-modified-tick ext)))))

(defvar emacs-buffer-builtins--modification-hooks-seen)

(defun emacs-buffer--native-insert-around-advice (orig &rest strings)
  "Track sidecar properties for compatibility buffers after INSERT."
  (let ((buffer (current-buffer)))
    (if (emacs-buffer--native-buffer-p buffer)
        (prog1 (apply orig strings)
          ;; A graft can import hooks without a buffer property mutation.
          ;; Include categories whose symbol plist may supply a hook later.
          (when (and (boundp 'emacs-buffer-builtins--modification-hooks-seen)
                     (not emacs-buffer-builtins--modification-hooks-seen))
            (let ((tail strings))
              (while (and tail (not emacs-buffer-builtins--modification-hooks-seen))
                (let ((str (car tail)))
                  (when (and (stringp str) (nelisp--tp-get-intervals str)
                             (or (text-property-not-all 0 (length str) 'modification-hooks nil str)
                                 (text-property-not-all 0 (length str) 'category nil str)))
                    (setq emacs-buffer-builtins--modification-hooks-seen t)))
                (setq tail (cdr tail))))))
      (let* ((start (point))
             (length (emacs-buffer--insert-text-length strings))
             (plain (and (emacs-buffer--plain-insert-strings-p strings)
                         (emacs-buffer--plain-sidecar buffer))))
        (prog1 (apply orig strings)
          (if (and plain (null (emacs-buffer--ext-text-props plain)))
              ;; Plain text into a buffer without intervals: only the tick
              ;; moves, as in the general path below.
              (progn
                (when (> length 0)
                  (emacs-buffer--increment-ext-modified-tick plain))
                (when (and (buffer-live-p buffer) (zerop (buffer-size buffer)))
                  (setf (emacs-buffer--ext-interval-root-present plain) nil)))
            (when (> length 0)
              (let ((ext (emacs-buffer--ensure-text-property-ext buffer)))
                (emacs-buffer--set-ext-text-props ext
                      (emacs-buffer--tp-after-plain-insert
                       (emacs-buffer--ext-text-props ext) start length))
                (emacs-buffer--insert-string-properties ext start strings)
                (emacs-buffer--increment-ext-modified-tick ext)))
            (when (and (fboundp 'buffer-live-p) (buffer-live-p buffer))
              (let ((ext (gethash buffer emacs-buffer--state)))
                (emacs-buffer--native-property-text-commit
                 buffer (buffer-size buffer)
                 (and ext (emacs-buffer--ext-text-props ext)))))))))))

(defun emacs-buffer--property-current-buffer ()
  "Return the active native buffer owner, falling back to the compat owner."
  (let ((native (and (fboundp 'current-buffer)
                     (ignore-errors (current-buffer)))))
    (if (and native (fboundp 'buffer-live-p) (buffer-live-p native))
        native
      (emacs-buffer--current))))

(defun emacs-buffer--copy-buffer-properties-to-string (buffer start end string)
  "Copy BUF's sidecar properties over [START, END) into STRING."
  ;; gnu562: walk the intervals directly, in order, adding each one that
  ;; overlaps [START, END),
  ;; without first rebuilding every interval as a run list (a substring
  ;; with no property in range paid ~30 us for that).
  (if (emacs-buffer--native-buffer-p buffer)
      (let ((intervals
             (and (fboundp 'nelisp--tp-list)
                  (nelisp--tp-list (nelisp-buffer-text-properties buffer) 1 nil))))
        (dolist (run intervals)
          (let ((lo (max start (nth 0 run)))
                (hi (min end (nth 1 run)))
                (properties (nth 2 run)))
            (when (and (< lo hi) properties
                       (not (equal properties
                                   (text-properties-at (- lo start) string))))
              (emacs-buffer-string-text-property
               'add string (- lo start) (- hi start) properties))))
        string)
    (let* ((ext (gethash buffer emacs-buffer--state))
           (intervals (and ext (emacs-buffer--ext-text-props ext))))
    (dolist (cell intervals)
      (let ((lo (max start (emacs-buffer--tp-start cell)))
            (hi (min end (emacs-buffer--tp-end cell))))
        (when (< lo hi)
          (emacs-buffer-string-text-property
           'add string (- lo start) (- hi start) (emacs-buffer--tp-plist cell)))))
      string)))

(defun emacs-buffer--native-buffer-string-around (orig &rest args)
  "Preserve sidecar text properties returned by native `buffer-string'."
  (let* ((buffer (emacs-buffer--property-current-buffer))
         (start (point-min))
         (end (point-max))
         (result (apply orig args)))
    (when (stringp result)
      (emacs-buffer--copy-buffer-properties-to-string buffer start end result))
    result))

(defun emacs-buffer--buffer-substring (start end &rest more)
  "Native `buffer-substring' that copies sidecar properties to the result.
Installed in place of the native function, not as advice (see
`emacs-buffer--propertize')."
  (if more
      (signal 'wrong-number-of-arguments
              (list 'buffer-substring (+ 2 (length more))))
    (emacs-buffer--native-buffer-substring-around
     #'emacs-buffer--native-buffer-substring start end)))

(defun emacs-buffer--native-buffer-substring-around (orig start end &rest args)
  "Preserve sidecar text properties returned by native `buffer-substring'."
  ;; Fast path: integer bounds in a buffer whose sidecar holds no properties
  ;; have nothing to copy, and the native subr validates the range itself.
  (if (and (integerp start) (integerp end) (null args)
           (let ((ext (gethash (current-buffer) emacs-buffer--state)))
             (or (null ext) (null (emacs-buffer--ext-text-props ext)))))
      (funcall orig start end)
    (emacs-buffer--native-buffer-substring-slow orig start end args)))

(defun emacs-buffer--native-buffer-substring-slow (orig start end args)
  "Copy sidecar properties onto native `buffer-substring' output."
  ;; Validate each endpoint before examining the next one.
  ;; Detached markers signal even when the other endpoint has a bad type.
  (dolist (position (list start end))
    (unless (or (integerp position) (markerp position))
      (signal 'wrong-type-argument (list 'integer-or-marker-p position)))
    (when (and (markerp position) (null (marker-position position)))
      (error "Marker does not point anywhere")))
  (let* ((buffer (emacs-buffer--property-current-buffer))
         (s (emacs-buffer--pos-number start))
         (e (emacs-buffer--pos-number end))
         (lo (min s e))
         (hi (max s e))
         (result (apply orig s e args)))
    (when (stringp result)
      (emacs-buffer--copy-buffer-properties-to-string buffer lo hi result))
    result))

(defun emacs-buffer--copy-char-table (table)
  "Copy TABLE's sparse storage, sharing its values and parent.
Preserve the stored extra-slot count independently of subtype properties."
  (if (and (fboundp 'emacs-char-table--owned-p)
           (emacs-char-table--owned-p table)
           (fboundp 'emacs-char-table--copy-storage))
      (emacs-char-table--copy-storage table)
    (let ((copy (make-vector 7 nil))
          (i 0))
      ;; Ordinary array access to a tagged table addresses characters, not slots.
      (while (< i 7)
        (emacs-char-table--raw-set copy i (emacs-char-table--raw-ref table i))
        (setq i (1+ i)))
      (dolist (slot (list emacs-char-table--i-ascii emacs-char-table--i-extra))
        (emacs-char-table--raw-set
         copy slot (copy-sequence (emacs-char-table--raw-ref table slot))))
      (emacs-char-table--raw-set
       copy emacs-char-table--i-ranges
       (mapcar (lambda (entry) (cons (car entry) (cdr entry)))
               (emacs-char-table--raw-ref table emacs-char-table--i-ranges)))
      copy)))

;; `copy-sequence' and `substring' are wrapped by named functions installed
;; in place of the native ones, not by :around advice: both are called from
;; everywhere, and the generic advice dispatch cost about 6 us a call where
;; the wrapper costs about 1 us.  `emacs-buffer--native-copy-sequence' and
;; `emacs-buffer--native-substring' hold the functions found at install time.
;; Arguments past the native arity signal the error GNU gives a direct call.

(defun emacs-buffer--copy-sequence (sequence &rest more)
  "Native `copy-sequence' that copies sparse char-tables and sidecar runs.
A sparse char-table is copied by `emacs-buffer--copy-char-table'; a string
with sidecar text properties gets them copied to the result."
  (if more
      (signal 'wrong-number-of-arguments
              (list 'copy-sequence (1+ (length more))))
    (let ((result (if (and (not (stringp sequence))
                           (fboundp 'emacs-char-table-p)
                           (emacs-char-table-p sequence)
                           (not (emacs-char-table--native-p sequence)))
                      (emacs-buffer--copy-char-table sequence)
                    (emacs-buffer--native-copy-sequence sequence))))
      (when (and (stringp sequence) (stringp result)
                 (gethash sequence emacs-buffer--string-state))
        (emacs-buffer-string-text-property 'copy sequence result))
      result)))

(defun emacs-buffer--substring-copy-sidecar (result string from to)
  (let* ((source (and (stringp string) (stringp result)
                      (gethash string emacs-buffer--string-state)))
         (intervals (and source (emacs-buffer--ext-text-props source))))
    (when intervals
      (let* ((start (or from 0))
             (lo (if (< start 0) (+ (length string) start) start))
             (hi (cond ((null to) (length string))
                       ((< to 0) (+ (length string) to))
                       (t to)))
             (clipped nil))
        (when (< lo hi)
          (setq intervals (emacs-buffer--string-runs-from source intervals lo))
          (while (and intervals (< (caar intervals) hi))
            (let ((cell (car intervals)))
              (push (emacs-buffer--tp-cell (- (max lo (car cell)) lo)
                                           (- (min hi (cadr cell)) lo)
                                           (copy-sequence (cddr cell)))
                    clipped))
            (setq intervals (cdr intervals)))
          (when clipped
            (puthash result (emacs-buffer--string-ext (nreverse clipped))
                     emacs-buffer--string-state)
            (when (fboundp 'nelisp--string-mark-intervals)
              (nelisp--string-mark-intervals result 'sidecar))))))))

(defun emacs-buffer--substring (string &optional from to &rest more)
  "Native `substring' that keeps STRING's clipped sidecar runs."
  (if more
      (signal 'wrong-number-of-arguments
              (list 'substring (+ 3 (length more))))
    (let ((result (emacs-buffer--native-substring string from to)))
      (emacs-buffer--substring-copy-sidecar result string from to)
      result)))

(defun emacs-buffer--delete-region (start end)
  "Native `delete-region' that checks read-only text and moves intervals."
  (emacs-buffer--delete-region-around-advice
   #'emacs-buffer--native-delete-region start end))

(defun emacs-buffer--erase-buffer ()
  "Native `erase-buffer' that clears the buffer's property sidecar."
  (emacs-buffer--native-erase-around-advice
   #'emacs-buffer--native-erase-buffer))

(defun emacs-buffer--insert (&rest strings)
  "Native `insert' that tracks sidecar properties of STRINGS."
  (apply #'emacs-buffer--native-insert-around-advice
         #'emacs-buffer--native-insert strings))

(defun emacs-buffer--delete-position (position)
  "Resolve a deletion marker or signal its public argument error."
  (unless (markerp position)
    (signal 'wrong-type-argument (list 'integer-or-marker-p position)))
  (or (emacs-buffer--pos-number position)
      (error "Marker does not point anywhere")))

(defun emacs-buffer--delete-region-around-advice (orig start end)
  "Around-advice for compatibility and native region deletion.
Checks read-only text and shifts/shrinks text-property intervals."
  (unless (integerp start)
    (setq start (emacs-buffer--delete-position start)))
  (unless (integerp end)
    (setq end (emacs-buffer--delete-position end)))
  (let* ((target (current-buffer))
         (s (min start end))
         (e (max start end)))
    (if (emacs-buffer--native-buffer-p target)
        (progn
          (emacs-buffer--barf-if-read-only s e target)
          ;; The plain gap-buffer primitive can count a bulk edit as one
          ;; tick.  Keep its existing indirect-buffer edit path and supply
          ;; the logarithmic increment only when the primitive used one.
          (if (and (> (- e s) 1)
                   (null (nelisp-buffer-text-properties target))
                   (null (nelisp-buffer-overlays target)))
              (let ((tick (nelisp-buffer-tick target)))
                (prog1 (funcall orig start end)
                  (when (= (nelisp-buffer-tick target) (1+ tick))
                    (dotimes (_ (1- (nelisp--case-modiff-ticks (- e s))))
                      (nelisp-buffer--bump-tick target)))))
            (funcall orig start end)))

      (let* ((b (emacs-buffer--current))
             (ext (emacs-buffer--ensure-ext b)))
        (emacs-buffer--barf-if-read-only s e b)
        (prog1 (funcall orig start end)
          (when (< s e)
            (emacs-buffer--set-ext-text-props
             ext (emacs-buffer--tp-after-delete
                   (emacs-buffer--ext-text-props ext) s e))
            (emacs-buffer--increment-ext-modified-tick ext))
          (when (and (fboundp 'buffer-live-p) (buffer-live-p target))
            (with-current-buffer target
              (let ((target-ext (gethash target emacs-buffer--state)))
                (emacs-buffer--native-property-text-commit
                 target (buffer-size)
                 (and target-ext
                      (emacs-buffer--ext-text-props target-ext)))))))))))

(advice-add 'nelisp-ec-insert        :after #'emacs-buffer--bump-text-tick-advice)
(advice-add 'nelisp-ec-delete-region :after #'emacs-buffer--bump-text-tick-advice)
(advice-add 'nelisp-ec-erase-buffer  :after #'emacs-buffer--bump-text-tick-advice)
(advice-add 'nelisp-ec-insert        :around #'emacs-buffer--insert-around-advice)
(advice-add 'nelisp-ec-delete-region :around #'emacs-buffer--delete-region-around-advice)

;; Native deletion needs the same interval adjustment as compatibility
;; deletion. Avoid wrapping an alias twice, which would shift ranges twice.
(when (and (fboundp 'nelisp--buffer-multibyte-p)
           (fboundp 'delete-region)
           (fboundp 'nelisp-ec-delete-region)
           (not (eq (indirect-function 'delete-region)
                    (indirect-function 'nelisp-ec-delete-region))))
  ;; A named wrapper in place of the native rather than :around advice, whose
  ;; dispatch cost about 5 us per edit; the native is captured once.
  (unless (fboundp 'emacs-buffer--native-delete-region)
    (defalias 'emacs-buffer--native-delete-region
      (symbol-function 'delete-region)))
  (defalias 'delete-region (symbol-function 'emacs-buffer--delete-region)))

(defun emacs-buffer--plain-sidecar (buffer)
  "BUFFER's sidecar when it holds no intervals and BUFFER is no indirect child.
For such a sidecar `emacs-buffer--native-property-text-commit' with no
mapping only clears the interval-root flag of an empty buffer, so the edit
advice below can skip it.  Nil otherwise, or when BUFFER has no sidecar."
  (let ((ext (gethash buffer emacs-buffer--state)))
    (and ext
         (null (emacs-buffer--ext-text-props ext))
         (null (emacs-buffer--ext-base-buffer ext))
         (fboundp 'nelisp-buffer-p)
         (nelisp-buffer-p buffer)
         ext)))

(defun emacs-buffer--plain-insert-strings-p (strings)
  "Non-nil when no string in STRINGS carries text properties on the standalone."
  (and (boundp 'nelisp--tp-string-properties)
       (let ((plain t))
         (while (and plain strings)
           (let ((s (car strings)))
             (when (and (stringp s)
                        (or (gethash s emacs-buffer--string-state)
                            (gethash s nelisp--tp-string-properties)))
               (setq plain nil)))
           (setq strings (cdr strings)))
         plain)))

(defun emacs-buffer--native-erase-around-advice (orig &rest args)
  "Clear compatibility-sidecar property state after successful erasure."
  (let ((buffer (current-buffer)))
    (if (emacs-buffer--native-buffer-p buffer)
        (apply orig args)
      (let ((plain (emacs-buffer--plain-sidecar buffer)))
        (prog1 (apply orig args)
          (if (and plain (null (emacs-buffer--ext-text-props plain))
                   (buffer-live-p buffer))
          ;; What the general path below does for a sidecar without intervals.
          (progn
            (emacs-buffer--increment-ext-modified-tick plain)
            (cl-incf (emacs-buffer--ext-text-tick plain))
            (when (zerop (buffer-size buffer))
              (setf (emacs-buffer--ext-interval-root-present plain) nil)))
      (when (and (fboundp 'buffer-live-p) (buffer-live-p buffer))
        (let* ((ext (gethash buffer emacs-buffer--state))
               (full-size (buffer-size buffer))
               (mapping (and ext (emacs-buffer--ext-text-props ext))))
          (when ext
            (when (zerop full-size)
              (emacs-buffer--set-ext-text-props ext nil))
            (emacs-buffer--increment-ext-modified-tick ext)
            (cl-incf (emacs-buffer--ext-text-tick ext)))
          (emacs-buffer--native-property-text-commit
           buffer full-size (if (zerop full-size) nil mapping))))))))))

(when (and (fboundp 'nelisp--buffer-multibyte-p)
           (fboundp 'erase-buffer))
  (unless (fboundp 'emacs-buffer--native-erase-buffer)
    (defalias 'emacs-buffer--native-erase-buffer
      (symbol-function 'erase-buffer)))
  (defalias 'erase-buffer (symbol-function 'emacs-buffer--erase-buffer)))

;; The standalone runtime may retain its native `insert' primitive while the
;; compatibility implementation lives under `nelisp-ec-insert'.  In that
;; configuration, advising only the compatibility function misses normal Lisp
;; calls to `insert'.  Keep the native function cell intact and route its
;; successful insertions through the same buffer-property bookkeeping.  When
;; `insert' already resolves to the compatibility implementation, its advice
;; above is sufficient and a second wrapper would apply the ranges twice.
(when (and (fboundp 'nelisp--buffer-multibyte-p)
           (fboundp 'insert)
           (fboundp 'nelisp-ec-insert)
           (not (eq (indirect-function 'insert)
                    (indirect-function 'nelisp-ec-insert))))
  (unless (fboundp 'emacs-buffer--native-insert)
    (defalias 'emacs-buffer--native-insert (symbol-function 'insert)))
  (defalias 'insert (symbol-function 'emacs-buffer--insert)))

;; The prelude copies and updates ordinary string intervals. A string with
;; compatibility runs also needs those runs copied and updated.
(defun emacs-buffer--propertize (string &rest properties)
  "Copy STRING with PROPERTIES and maintain the compatibility string runs."
  ;; One or two distinct properties on a plain string can go straight
  ;; into a single interval.  Copy the pairs since the caller can retain
  ;; the list passed to apply.  Leave duplicate keys to the general merger.
  (let ((size (and (stringp string) (length string)))
        (tail (cddr properties)))
    (if (and size (> size 0) (cdr properties)
             (or (null tail)
                 (and (cdr tail) (null (cddr tail))
                      (not (eq (car properties) (car tail)))))
             (boundp 'nelisp--tp-string-properties)
             (not (gethash string nelisp--tp-string-properties))
             (not (gethash string emacs-buffer--string-state)))
        (let ((result (concat string))
              (plist (if tail
                         (list (car properties) (cadr properties)
                               (car tail) (cadr tail))
                       (list (car properties) (cadr properties)))))
          (nelisp--tp-set-intervals result (nelisp--tp-node size plist))
          result)
      (let ((result (apply #'emacs-buffer--native-propertize string properties)))
        (when (gethash string emacs-buffer--string-state)
          (emacs-buffer-string-text-property 'copy string result)
          (when properties
            (emacs-buffer-string-text-property
             'add result 0 (length result) properties)))
        result))))

(when (and (fboundp 'nelisp--buffer-multibyte-p)
           (fboundp 'propertize))
  (unless (fboundp 'emacs-buffer--native-propertize)
    (defalias 'emacs-buffer--native-propertize (symbol-function 'propertize)))
  (defalias 'propertize (symbol-function 'emacs-buffer--propertize)))

(when (fboundp 'nelisp--buffer-multibyte-p)
  (when (fboundp 'buffer-string)
    (advice-add 'buffer-string :around
                #'emacs-buffer--native-buffer-string-around))
  (when (and (fboundp 'buffer-substring)
             (not (eq (indirect-function 'buffer-substring)
                      (indirect-function 'nelisp-ec-buffer-substring))))
    (unless (fboundp 'emacs-buffer--native-buffer-substring)
      (defalias 'emacs-buffer--native-buffer-substring
        (symbol-function 'buffer-substring)))
    (defalias 'buffer-substring
      (symbol-function 'emacs-buffer--buffer-substring)))
  ;; Capture each native function once, so loading this file again does
  ;; not wrap the wrapper.
  (when (fboundp 'copy-sequence)
    (if (and (fboundp 'nelisp--copy-sequence-reference)
             (subrp (symbol-function 'copy-sequence)))
        (defalias 'emacs-buffer--native-copy-sequence #'nelisp--copy-sequence-reference)
      (unless (fboundp 'emacs-buffer--native-copy-sequence)
        (defalias 'emacs-buffer--native-copy-sequence
          (symbol-function 'copy-sequence)))
      (defalias 'copy-sequence (symbol-function 'emacs-buffer--copy-sequence))))
  (when (and (fboundp 'substring) (boundp 'nelisp--tp-sub-props-hook))
    (unless (fboundp 'emacs-buffer--native-substring)
      (defalias 'emacs-buffer--native-substring (symbol-function 'substring)))
    (add-hook 'nelisp--tp-sub-props-hook #'emacs-buffer--substring-copy-sidecar)))

;;;###autoload
(defun emacs-buffer-bump-modified-tick (&optional buf)
  "Increment BUF's chars-modification tick.  Returns the new value."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (emacs-buffer--ensure-ext b)))
    (cl-incf (emacs-buffer--ext-modified-tick ext))))

;;;###autoload
(defun emacs-buffer-set-modified-tick (tick &optional buf)
  "Set BUF's chars-modification TICK and return TICK."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (emacs-buffer--ensure-ext b)))
    (setf (emacs-buffer--ext-modified-tick ext) tick)))

;;;###autoload
(defmacro emacs-buffer-modify-without-undo (&rest body)
  "Run BODY with undo recording temporarily disabled in the current buffer.
Restores the prior undo-list (or t) on normal *and* non-local exit."
  (declare (indent 0) (debug (body)))
  (let ((ext (make-symbol "ext"))
        (saved (make-symbol "saved")))
    `(let* ((,ext (emacs-buffer--ensure-ext (emacs-buffer--current)))
            (,saved (emacs-buffer--ext-undo-list ,ext)))
       (unwind-protect
           (progn
             (setf (emacs-buffer--ext-undo-list ,ext) t)
             ,@body)
         (setf (emacs-buffer--ext-undo-list ,ext) ,saved)))))

;;; E. additional buffer ops  (5 APIs)

;;;###autoload
(defun emacs-buffer-clone-indirect-buffer (newname &optional buf)
  "Return a fresh `nelisp-ec-buffer' that shares text storage with BUF.
The clone has its own POINT / narrowing / locals / undo list, but the
underlying `nelisp-text-buffer' (= text storage) is shared by direct
struct-slot reference so edits in either propagate.

NEWNAME is uniquified the same way `nelisp-ec-generate-new-buffer'
does it.  Returns the clone."
  (let* ((base (or buf (emacs-buffer--current)))
         (clone (nelisp-ec-generate-new-buffer
                 (or newname (nelisp-ec-buffer-name base))))
         (ext (emacs-buffer--ensure-ext clone)))
    ;; Share the underlying text storage (= same nelisp-text-buffer).
    (setf (nelisp-ec-buffer-text clone) (nelisp-ec-buffer-text base))
    (setf (emacs-buffer--ext-base-buffer ext) base)
    (puthash (nelisp-ec-buffer-name clone)
             base
             emacs-buffer--indirect-base-by-name)
    clone))

;;;###autoload
(defun emacs-buffer-buffer-base-buffer (&optional buf)
  "Return the base buffer of BUF if it is an indirect clone, else nil."
  (let* ((b (or buf (emacs-buffer--current)))
         (ext (or (gethash b emacs-buffer--state)
                  (let ((name (nelisp-ec-buffer-name b))
                        (found nil))
                    (maphash
                     (lambda (candidate candidate-ext)
                       (when (and (not found)
                                  (equal name
                                         (nelisp-ec-buffer-name candidate)))
                         (setq found candidate-ext)))
                     emacs-buffer--state)
                    found))))
    (or (and ext (emacs-buffer--ext-base-buffer ext))
        (gethash (nelisp-ec-buffer-name b)
                 emacs-buffer--indirect-base-by-name))))

;;;###autoload
(defun emacs-buffer-buffer-list ()
  "Return the list of all live buffers in the NeLisp world.
Order is most-recent-first by registration (= reverse of internal
alist so callers see a stable enumeration)."
  (mapcar #'cdr nelisp-ec--buffers))

;;;###autoload
(defun emacs-buffer-buffers-by-mode (predicate)
  "Return the list of live buffers whose ext state satisfies PREDICATE.
PREDICATE is called with one argument (the `nelisp-ec-buffer') and
should return non-nil to include the buffer.

This is a lightweight helper that lets callers keep their own concept
of `major-mode' as a buffer-local variable and filter cheaply without
maintaining a parallel index."
  (cl-remove-if-not predicate (emacs-buffer-buffer-list)))

;;;###autoload
(defun emacs-buffer-generate-new-buffer-name (base)
  "Return a buffer name based on BASE that is not currently in use.
Like `generate-new-buffer-name' but pure (= does NOT create a buffer)."
  (unless (stringp base)
    (signal 'wrong-type-argument (list 'stringp base)))
  (if (null (assoc base nelisp-ec--buffers))
      base
    (let ((n 2))
      (while (assoc (format "%s<%d>" base n) nelisp-ec--buffers)
        (setq n (1+ n)))
      (format "%s<%d>" base n))))

;;; F. overlay  (15 APIs)
;;
;; Self-contained overlay primitives keyed by `nelisp-ec-buffer'.
;; Phase 1 §4.2 — vendor/emacs-lisp/ does not provide overlay.el
;; (upstream Emacs implements it in buffer.c) and the Layer 1
;; `nelisp-overlay' package assumes host Emacs `bufferp', so there is
;; no impedance-free delegate path.  This section implements the
;; minimum viable subset directly on top of the existing
;; `emacs-buffer--ext' side-table.  Doc 41 §3.4 (Phase 9c.4) provider
;; semantics — priority / insertion-order tie-break, front/rear advance
;; endpoint behaviour — are honoured.

(defvar emacs-buffer--overlay-counter 0
  "Monotonic counter for overlay insertion stamps.
Used as the priority tie-break key (Doc 41 §2.5 LOCKED v1: ties broken
by insertion order so the LATER overlay wins).")

(cl-defstruct (emacs-buffer--overlay
               (:constructor emacs-buffer--overlay-make)
               (:copier nil)
               (:predicate emacs-buffer--overlay-record-p)
               (:conc-name emacs-buffer--overlay-rec-))
  "Overlay record stored on an `emacs-buffer--ext' OVERLAYS list.

Slots:
- ID            : monotonic insertion stamp (priority tie-break).
- START / END   : 1-based positions in BUFFER, half-open [START, END).
- BUFFER        : back-reference to the owning `nelisp-ec-buffer', or
                  nil after `delete-overlay'.
- FRONT-ADVANCE : t = START moves on insertion at START.
- REAR-ADVANCE  : t = END moves on insertion at END.
- PROPERTIES    : property plist."
  (id            0   :type integer)
  (start         0   :type integer)
  (end           0   :type integer)
  (buffer        nil)
  (front-advance nil)
  (rear-advance  nil)
  (properties    nil))

;;;###autoload
(defun emacs-buffer-overlayp (object)
  "Return non-nil if OBJECT is an `emacs-buffer' overlay record."
  (and (emacs-buffer--overlay-record-p object) t))

(defun emacs-buffer--overlay-alive-p (ov)
  "Return non-nil if OV is still attached to a buffer."
  (and (emacs-buffer--overlay-record-p ov)
       (emacs-buffer--overlay-rec-buffer ov)
       t))

(defun emacs-buffer--overlay-check-alive (ov)
  "Signal `emacs-buffer-error' unless OV is still attached."
  (unless (emacs-buffer--overlay-alive-p ov)
    (signal 'emacs-buffer-error (list "Dead overlay" ov))))

(defun emacs-buffer--overlay-insert-sorted (buf rec)
  "Insert REC into BUF's overlay list, keeping ascending START order.
Ties on START preserve insertion order (= REC goes after any existing
record with equal START)."
  (setq emacs-buffer--char-props-seen t)
  (let* ((ext (emacs-buffer--ensure-text-property-ext buf))
         (lst (emacs-buffer--ext-overlays ext))
         (start (emacs-buffer--overlay-rec-start rec)))
    (cond
     ((null lst)
      (setf (emacs-buffer--ext-overlays ext) (list rec)))
     ((< start (emacs-buffer--overlay-rec-start (car lst)))
      (setf (emacs-buffer--ext-overlays ext) (cons rec lst)))
     (t
      (let ((tail lst))
        (while (and (cdr tail)
                    (<= (emacs-buffer--overlay-rec-start (cadr tail)) start))
          (setq tail (cdr tail)))
        (setcdr tail (cons rec (cdr tail))))))))

(defun emacs-buffer--overlay-remove-rec (buf rec)
  "Remove REC from BUF's overlay list (one-shot delq)."
  (let ((ext (gethash buf emacs-buffer--state)))
    (when ext
      (setf (emacs-buffer--ext-overlays ext)
            (delq rec (emacs-buffer--ext-overlays ext))))))

(defun emacs-buffer--overlay-re-sort (buf)
  "Re-sort BUF's overlay list by ascending START (stable on insertion id)."
  (let ((ext (gethash buf emacs-buffer--state)))
    (when (and ext (emacs-buffer--ext-overlays ext))
      (setf (emacs-buffer--ext-overlays ext)
            (sort (copy-sequence (emacs-buffer--ext-overlays ext))
                  (lambda (a b)
                    (let ((sa (emacs-buffer--overlay-rec-start a))
                          (sb (emacs-buffer--overlay-rec-start b)))
                      (if (= sa sb)
                          (< (emacs-buffer--overlay-rec-id a)
                             (emacs-buffer--overlay-rec-id b))
                        (< sa sb)))))))))

;;;###autoload
(defun emacs-buffer-make-overlay (beg end &optional buf front-adv rear-adv)
  "Create an overlay covering [BEG, END) in BUF (default = current).
BEG/END may be markers.  FRONT-ADV and REAR-ADV control endpoint
behaviour under insertion at the respective endpoint, mirroring Emacs
`make-overlay' semantics."
  (setq beg (emacs-buffer--pos-number beg)
        end (emacs-buffer--pos-number end))
  (unless (and (integerp beg) (integerp end))
    (signal 'wrong-type-argument (list 'integerp beg end)))
  (let* ((buffer (or buf (emacs-buffer--current)))
         (s (min beg end))
         (e (max beg end))
         (id (cl-incf emacs-buffer--overlay-counter))
         (rec (emacs-buffer--overlay-make
               :id id :start s :end e :buffer buffer
               :front-advance (and front-adv t)
               :rear-advance  (and rear-adv  t)
               :properties nil)))
    (emacs-buffer--overlay-insert-sorted buffer rec)
    rec))

;;;###autoload
(defun emacs-buffer-overlay-start (ov)
  "Return the START position of OV, or nil if OV has been deleted."
  (and (emacs-buffer--overlay-alive-p ov)
       (emacs-buffer--overlay-rec-start ov)))

;;;###autoload
(defun emacs-buffer-overlay-end (ov)
  "Return the END position of OV, or nil if OV has been deleted."
  (and (emacs-buffer--overlay-alive-p ov)
       (emacs-buffer--overlay-rec-end ov)))

;;;###autoload
(defun emacs-buffer-overlay-buffer (ov)
  "Return the buffer that OV is attached to, or nil if OV has been deleted."
  (and (emacs-buffer--overlay-alive-p ov)
       (emacs-buffer--overlay-rec-buffer ov)))

;;;###autoload
(defun emacs-buffer-overlay-properties (ov)
  "Return a fresh copy of OV's property list.
Signals `emacs-buffer-error' if OV has been deleted."
  (emacs-buffer--overlay-check-alive ov)
  (copy-sequence (emacs-buffer--overlay-rec-properties ov)))

;;;###autoload
(defun emacs-buffer-overlay-put (ov prop value)
  "Set property PROP of OV to VALUE.  Returns VALUE.
Signals `emacs-buffer-error' if OV has been deleted."
  (emacs-buffer--overlay-check-alive ov)
  (setf (emacs-buffer--overlay-rec-properties ov)
        (plist-put (emacs-buffer--overlay-rec-properties ov) prop value))
  value)

;;;###autoload
(defun emacs-buffer-overlay-get (ov prop)
  "Return PROP of OV, or nil if it is not set.
Signals `emacs-buffer-error' if OV has been deleted."
  (emacs-buffer--overlay-check-alive ov)
  (plist-get (emacs-buffer--overlay-rec-properties ov) prop))

;;;###autoload
(defun emacs-buffer-move-overlay (ov beg end &optional buf)
  "Move OV to cover [BEG, END) in BUF (default = OV's current buffer).
BEG/END may be markers.  Returns OV.  Signals `emacs-buffer-error' if
OV has been deleted."
  (setq beg (emacs-buffer--pos-number beg)
        end (emacs-buffer--pos-number end))
  (emacs-buffer--overlay-check-alive ov)
  (let* ((old-buf (emacs-buffer--overlay-rec-buffer ov))
         (new-buf (or buf old-buf))
         (s (min beg end))
         (e (max beg end)))
    (unless (eq old-buf new-buf)
      (emacs-buffer--overlay-remove-rec old-buf ov))
    (setf (emacs-buffer--overlay-rec-start ov) s
          (emacs-buffer--overlay-rec-end ov) e
          (emacs-buffer--overlay-rec-buffer ov) new-buf)
    (if (eq old-buf new-buf)
        (emacs-buffer--overlay-re-sort new-buf)
      (emacs-buffer--overlay-insert-sorted new-buf ov))
    ov))

;;;###autoload
(defun emacs-buffer-delete-overlay (ov)
  "Detach OV from its buffer.  Idempotent.  Returns nil."
  (when (emacs-buffer--overlay-alive-p ov)
    (let ((buf (emacs-buffer--overlay-rec-buffer ov)))
      (emacs-buffer--overlay-remove-rec buf ov)
      (setf (emacs-buffer--overlay-rec-buffer ov) nil)))
  nil)

;;;###autoload
(defun emacs-buffer-delete-all-overlays (&optional buf)
  "Remove every overlay in BUF (default = current).  Returns nil."
  (let* ((buffer (or buf (emacs-buffer--current)))
         (ext (gethash buffer emacs-buffer--state)))
    (when ext
      (dolist (ov (emacs-buffer--ext-overlays ext))
        (setf (emacs-buffer--overlay-rec-buffer ov) nil))
      (setf (emacs-buffer--ext-overlays ext) nil)))
  nil)

;;;###autoload
(defun emacs-buffer-remove-overlays (&optional beg end name value buf)
  "Remove overlays between BEG and END in BUF matching NAME and VALUE.
BEG/END may be markers.  When NAME is nil, remove every overlay
overlapping the region."
  (let* ((buffer (or buf (emacs-buffer--current)))
         (start (or (emacs-buffer--pos-number beg) (nelisp-ec-point-min)))
         (limit (or (emacs-buffer--pos-number end) (nelisp-ec-point-max))))
    (when (< start limit)
      (dolist (ov (copy-sequence (emacs-buffer-overlays-in start limit buffer)))
        (when (or (null name)
                  (equal (emacs-buffer-overlay-get ov name) value))
          (emacs-buffer-delete-overlay ov)))))
  nil)

;;;###autoload
(defun emacs-buffer-overlays-at (pos &optional buf)
  "Return overlays at POS in BUF (default = current).
Order: by ascending START, ties broken by insertion order."
  (let* ((buffer (or buf (emacs-buffer--current)))
         (ext (gethash buffer emacs-buffer--state)))
    (when ext
      (cl-remove-if-not
       (lambda (ov)
         (and (<= (emacs-buffer--overlay-rec-start ov) pos)
              (< pos (emacs-buffer--overlay-rec-end ov))))
       (emacs-buffer--ext-overlays ext)))))

;;;###autoload
(defun emacs-buffer-overlays-in (beg end &optional buf)
  "Return overlays in BUF (default = current) that overlap [BEG, END)."
  (let* ((buffer (or buf (emacs-buffer--current)))
         (ext (gethash buffer emacs-buffer--state)))
    (when ext
      (cl-remove-if-not
       (lambda (ov)
         (and (< (emacs-buffer--overlay-rec-start ov) end)
              (> (emacs-buffer--overlay-rec-end ov) beg)))
       (emacs-buffer--ext-overlays ext)))))

;;;###autoload
(defun emacs-buffer-next-overlay-change (pos &optional buf)
  "Return the next overlay boundary after POS in BUF."
  (let* ((buffer (or buf (emacs-buffer--current)))
         (ext (gethash buffer emacs-buffer--state))
         (limit (if (nelisp-ec-buffer-p buffer)
                    (1+ (nelisp-ec-buffer-size buffer))
                  (with-current-buffer buffer (point-max))))
         (next limit))
    (when ext
      (dolist (ov (emacs-buffer--ext-overlays ext))
        (let ((start (emacs-buffer--overlay-rec-start ov))
              (end (emacs-buffer--overlay-rec-end ov)))
          (when (and (> start pos) (< start next))
            (setq next start))
          (when (and (> end pos) (< end next))
            (setq next end)))))
    next))

;;;###autoload
(defun emacs-buffer-previous-overlay-change (pos &optional buf)
  "Return the previous overlay boundary before POS in BUF."
  (let* ((buffer (or buf (emacs-buffer--current)))
         (ext (gethash buffer emacs-buffer--state))
         (previous 1))
    (when ext
      (dolist (ov (emacs-buffer--ext-overlays ext))
        (let ((start (emacs-buffer--overlay-rec-start ov))
              (end (emacs-buffer--overlay-rec-end ov)))
          (when (and (< start pos) (> start previous))
            (setq previous start))
          (when (and (< end pos) (> end previous))
            (setq previous end)))))
    previous))

;;;###autoload
(defun emacs-buffer-overlay-lists (&optional buf)
  "Return (BEFORE . AFTER) overlays in BUF (default = current).
Phase 1 — partition by START relative to BUF's current point.
BEFORE holds overlays starting at or before POINT, AFTER the rest."
  (let* ((buffer (or buf (emacs-buffer--current)))
         (ext (gethash buffer emacs-buffer--state)))
    (when ext
      (let ((point (if (nelisp-ec-buffer-p buffer)
                       (nelisp-ec-buffer-point buffer)
                     (with-current-buffer buffer (point))))
            before after)
        (dolist (ov (emacs-buffer--ext-overlays ext))
          (if (<= (emacs-buffer--overlay-rec-start ov) point)
              (push ov before)
            (push ov after)))
        (cons (nreverse before) (nreverse after))))))

;;;###autoload
(defun emacs-buffer-copy-overlay (ov)
  "Return a fresh copy of OV in the same buffer with the same range / props.
The copy receives a fresh insertion stamp."
  (emacs-buffer--overlay-check-alive ov)
  (let* ((buf (emacs-buffer--overlay-rec-buffer ov))
         (id (cl-incf emacs-buffer--overlay-counter))
         (rec (emacs-buffer--overlay-make
               :id id
               :start (emacs-buffer--overlay-rec-start ov)
               :end (emacs-buffer--overlay-rec-end ov)
               :buffer buf
               :front-advance (emacs-buffer--overlay-rec-front-advance ov)
               :rear-advance  (emacs-buffer--overlay-rec-rear-advance ov)
               :properties (copy-sequence
                            (emacs-buffer--overlay-rec-properties ov)))))
    (emacs-buffer--overlay-insert-sorted buf rec)
    rec))

;; With core buffer-locals the public entry points other files call
;; directly read the core's bindings, and buffer switches swap nothing.
(when (emacs-buffer--core-locals-p)
  (fset 'emacs-buffer-buffer-local-value (symbol-function 'buffer-local-value))
  (fset 'emacs-buffer-default-value (symbol-function 'default-value))
  (fset 'emacs-buffer-local-variable-p (symbol-function 'local-variable-p))
  (fset 'emacs-buffer-setq-default-1 (symbol-function 'set-default))
  (fset 'emacs-buffer-switch-current-buffer (lambda (_old new) new)))

(provide 'emacs-buffer)
;;; emacs-buffer.el ends here
