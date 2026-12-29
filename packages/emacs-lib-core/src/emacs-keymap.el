;;; emacs-keymap.el --- Emacs C keymap.c port on top of nelisp-emacs-compat  -*- lexical-binding: t; -*-

;; Phase 1 module 4/6 per nelisp-emacs Doc 01 (LOCKED-2026-04-25-v2).
;; Layer: nelisp-emacs (Layer 2 extension on top of NeLisp).
;; Namespace: `emacs-keymap-' so loading inside a host Emacs does NOT
;; shadow `define-key', `lookup-key', `global-map', etc.
;;
;; Foundation contracts:
;;   - Doc 34 §2.3 keymap chain (LOCKED v1, 7 段 precedence, =KEYMAP_CONTRACT_VERSION = 1=)
;;   - Doc 34 §4.3 17 件 contract (make-keymap / make-sparse-keymap /
;;     define-key / lookup-key / global-map / current-local-map /
;;     use-local-map / set-keymap-parent / keymap-parent / copy-keymap /
;;     keymap-prompt / map-keymap / overriding-terminal-local-map /
;;     overriding-local-map / minor-mode-overriding-map-alist /
;;     minor-mode-map-alist / emulation-mode-map-alists)
;;   - Doc 41 §2.5 KEYMAP_CHAIN_INJECT_CONTRACT_VERSION = 1 opt-in flag
;;     for the 9 段 chain (overlay / text-property keymap inject), gated
;;     behind `emacs-keymap-chain-with-textprop' (default nil).  The
;;     actual textprop / overlay slot providers are wired by Phase 9c
;;     code via `emacs-keymap-chain-textprop-provider' /
;;     `emacs-keymap-chain-overlay-provider' (both nil here = no-op).
;;
;; API surface (~25 public APIs across 5 categories):
;;
;;   A. constructors / predicates  (4 APIs)
;;      make-keymap / make-sparse-keymap / keymapp / copy-keymap
;;
;;   B. mutators / accessors  (5 APIs)
;;      define-key / define-key-after / lookup-key / keymap-parent /
;;      set-keymap-parent / keymap-prompt
;;
;;   C. global / local / overriding maps  (8 APIs + 5 special vars)
;;      global-map (var) / current-global-map / use-global-map
;;      current-local-map / use-local-map
;;      overriding-local-map (var) / overriding-terminal-local-map (var)
;;      minor-mode-overriding-map-alist (var) /
;;      minor-mode-map-alist (var) / emulation-mode-map-alists (var)
;;      Doc 41 chain provider helper: emacs-keymap-chain-at /
;;      emacs-keymap-chain-with-textprop (defcustom, default nil)
;;
;;   D. lookup helpers  (5 APIs)
;;      key-binding / map-keymap / where-is-internal /
;;      substitute-key-definition / key-description
;;
;;   E. minimal command-loop scaffolding  (3 APIs)
;;      this-command-keys / this-command-keys-vector / read-key-sequence
;;      (read-key-sequence is intentionally a thin synchronous reader
;;      that routes through `emacs-keymap--read-event-fn' so that
;;      Phase 1 emacs-minibuffer / Phase 9b event-loop can plug their
;;      own event source.  Default is a buffered FIFO suitable for
;;      ERT.)
;;
;;   G. newer kbd-style API  (9 APIs, Phase 1 §4.4)
;;      keymap-set / keymap-lookup / keymap-unset
;;      keymap-global-set / keymap-local-set
;;      keymap-global-unset / keymap-local-unset
;;      key-parse (= delegate) / key-valid-p (= delegate)
;;      Vendor-first: kbd-syntax parsing is delegated to upstream
;;      `vendor/emacs-lisp/keymap.el' (= `key-parse' / `key-valid-p').
;;      The actual binding state lives in our own `emacs-keymap-*'
;;      structures via `emacs-keymap-define-key' / -lookup-key.
;;      `kbd' and the older `read-kbd-macro' both route through the
;;      same standalone fallback parser (Doc 49 T49): a vendor/host
;;      keymap.el reachable via `key-parse'/`kbd' does NOT imply
;;      `read-kbd-macro' is also reachable there -- `emacs-stub-bulk.el'
;;      installs a permanently-nil `read-kbd-macro' stub whenever the
;;      symbol is not already fboundp at bulk-stub load time, and
;;      nothing previously reclaimed it here.  Any vendor code that
;;      calls `(read-kbd-macro STRING)' directly (evil-maps.el's
;;      `evil-toggle-key' bindings, for one) got a silent nil key and
;;      `(define-key MAP nil DEF)' signalled `emacs-keymap-bad-key'
;;      with no clue that the culprit was `read-kbd-macro', not `kbd'.
;;
;; Non-goals (deferred per task spec):
;;   - keyboard input event 解釈 (= emacs-minibuffer.el / event handler)
;;   - keymap menu integration (= 別 phase, menu items in the (KEY . BINDING)
;;     pair are stored opaquely, not resolved)
;;   - text-property / overlay keymap actual lookup (= Phase 9c, we only
;;     provide the slot for opt-in injection; default flag = nil keeps
;;     Doc 34 7 段 chain byte-identical)
;;   - mouse / function-key remap (= deferred to event-handler module)

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- keymap constructors use the nemacs keymap representation.
;;; Code:

(defun emacs-keymap-event-modifiers (event)
  "Return GNU modifier symbols for canonical EVENT, including bit events."
  (when (consp event) (setq event (car event)))
  (cond
   ((integerp event)
    (let ((base (logand event #x3fffff)) (mods nil))
      (dolist (cell '((alt . #x400000) (super . #x800000)
                      (hyper . #x1000000) (shift . #x2000000)
                      (control . #x4000000) (meta . #x8000000)))
        (when (/= 0 (logand event (cdr cell))) (push (car cell) mods)))
      (when (and (<= 0 base) (< base 32))
        (unless (memq 'control mods) (push 'control mods)))
      (when (and (<= ?A base) (<= base ?Z))
        (unless (memq 'shift mods) (push 'shift mods)))
      (let ((ordered nil))
        (dolist (mod '(alt super hyper shift control meta))
          (when (memq mod mods) (push mod ordered)))
        (nreverse ordered))))
   ((symbolp event)
    (emacs-subr-extras-event-modifiers event))))

(defun emacs-keymap-event-basic-type (event)
  "Return EVENT's base type, removing modifier bits and prefixes."
  (when (consp event) (setq event (car event)))
  (cond
   ((integerp event)
    (let ((base (logand event #x3fffff)))
      (cond ((= base 0) ?@)
            ((<= base 26) (+ base 96))
            ((< base 32) (+ base 64))
            ((and (<= ?A base) (<= base ?Z)) (+ base 32))
            (t base))))
   ((symbolp event)
    (emacs-subr-extras-event-basic-type event))
   (t event)))


(require 'cl-lib)
(require 'emacs-char-table)
(require 'emacs-subr-extras)

(defvar emacs-keymap-mutation-epoch 0
  "Monotonic signal for changes made through the keymap mutation APIs.")

(defun emacs-keymap--note-mutation ()
  "Advance `emacs-keymap-mutation-epoch' after a supported map write."
  (setq emacs-keymap-mutation-epoch (1+ emacs-keymap-mutation-epoch)))

;;; Errors

(define-error 'emacs-keymap-error "emacs-keymap error")
(define-error 'emacs-keymap-not-keymap
  "Expected a keymap" 'emacs-keymap-error)
(define-error 'emacs-keymap-bad-key
  "Bad key sequence form" 'emacs-keymap-error)

;;; Contract version constants (per Doc 34 §4.3 / Doc 41 §2.5)

(defconst emacs-keymap-contract-version 1
  "KEYMAP_CONTRACT_VERSION per Doc 34 §4.3.
Bumped on incompatible binary semantic change to the 7 段 chain.")

(defconst emacs-keymap-chain-inject-contract-version 1
  "KEYMAP_CHAIN_INJECT_CONTRACT_VERSION per Doc 41 §2.5.
Bumped on incompatible change to the 9 段 chain (= 7 段 + overlay
+ text-property slot).  This module exposes the slot only; actual
provider wiring is done by Phase 9c code.")

;;; Customization

(defcustom emacs-keymap-chain-with-textprop nil
  "Non-nil = use the Doc 41 §2.5 9 段 chain provider.
When nil (default) the chain is the Doc 34 §2.3 7 段, byte-identical
to the SHIPPED v=1 contract.  When t and a non-nil provider is set
in `emacs-keymap-chain-overlay-provider' /
`emacs-keymap-chain-textprop-provider', their results are spliced
into precedence slots 6 and 7 respectively.

This is an opt-in flag — Doc 41 calls it
`nelisp-keymap-chain-with-textprop'.  The two names are kept distinct
so this module can be tested in isolation without pulling Phase 9c."
  :type 'boolean
  :group 'emacs-keymap)

(defvar emacs-keymap-chain-overlay-provider nil
  "Function returning a list of overlay keymaps active at POINT.
Phase 9c wires this; when nil the overlay slot is empty.
Signature: (FN POINT) -> (KEYMAP ...).  Provider must obey the
sub-precedence rules in Doc 41 §2.5 (overlay priority desc,
insertion order tiebreak, keymap > local-map within an overlay).")

(defvar emacs-keymap-chain-textprop-provider nil
  "Function returning a list of text-property keymaps at POINT.
Phase 9c wires this; when nil the text-property slot is empty.
Signature: (FN POINT) -> (KEYMAP ...).  Provider must obey the
sub-precedence rules in Doc 41 §2.5 (shortest range first, larger
start position wins on tie).")

;;; A. constructors / predicates

;;;###autoload
(defun emacs-keymap-make-sparse-keymap (&optional prompt)
  "Construct and return a new sparse keymap.
PROMPT, if non-nil, is a string used by `read-key-sequence' menu prompt.
The returned object satisfies `emacs-keymap-keymapp'.

Format: =(keymap [PROMPT])= initially.  Later `define-key' calls
prepend =(KEY . BINDING)= entries between the head symbol and the
optional prompt string.  Compatible with Emacs `make-sparse-keymap'."
  (if prompt
      (list 'keymap prompt)
    (list 'keymap)))

;;;###autoload
(defun emacs-keymap-make-keymap (&optional prompt)
  "Construct and return a new full keymap (= 256 ASCII slot table).
PROMPT, if non-nil, is a string used as menu prompt.

Internally this matches the real Emacs full-keymap shape
=(keymap CHAR-TABLE . SPARSE-ALIST)=: the second element is a real
char-table (so vendor code such as isearch.el's
=(char-table-p (nth 1 map))= assertion passes), and character bindings
for chars below 256 are stored in its ASCII slots.  Lookup helpers also
accept the legacy =(t . SLOT-VECTOR)= cons for backward compatibility.
Full traversal via `emacs-keymap-map-keymap' yields each non-nil slot as
a (CHAR . BINDING) pair followed by any sparse entries added later."
  (let ((ct (emacs-char-table-make 'keymap)))
    (if prompt
        (list 'keymap ct prompt)
      (list 'keymap ct))))

;;;###autoload
(defun emacs-keymap-keymapp (object)
  "Return non-nil if OBJECT is a keymap (i.e. starts with the symbol `keymap')."
  (and (consp object) (eq (car object) 'keymap)))

;;;###autoload
(defun emacs-keymap-copy-keymap (keymap)
  "Return a deep copy of KEYMAP.
Sub-keymaps are copied recursively.  Bindings (functions, symbols,
strings, integers) are returned as-is (= shared)."
  (unless (emacs-keymap-keymapp keymap)
    (signal 'emacs-keymap-not-keymap (list keymap)))
  (cons 'keymap
        (mapcar
         (lambda (e)
           (cond
            ((emacs-char-table-p e)
             ;; The general emacs-lib native copy only keeps ASCII slots.
             ;; Keymaps need the full topology, including non-ASCII runs.
             (let ((copy (cond
                          ((and (emacs-char-table--native-p e)
                                (fboundp 'nelisp--copy-char-table))
                           (nelisp--copy-char-table e))
                          ((and (fboundp 'emacs-char-table--owned-p)
                                (emacs-char-table--owned-p e)
                                (fboundp 'emacs-char-table--copy-storage))
                           (emacs-char-table--copy-storage e)))))
               (if copy
                   (progn
                     (emacs-char-table-map
                      (lambda (key binding)
                        (when (emacs-keymap-keymapp binding)
                          (emacs-char-table-set-range
                           copy key (emacs-keymap-copy-keymap binding))))
                      copy)
                     copy)
                 (emacs-char-table-copy
                  e (lambda (binding)
                      (if (emacs-keymap-keymapp binding)
                          (emacs-keymap-copy-keymap binding)
                        binding))))))
            ((vectorp e)
             (vconcat (mapcar (lambda (binding)
                                (if (emacs-keymap-keymapp binding)
                                    (emacs-keymap-copy-keymap binding)
                                  binding))
                              e)))
            ((and (consp e) (eq (car e) t) (vectorp (cdr e)))
             ;; Legacy full-keymap slot vector — copy element-wise,
             ;; recurse on nested keymap bindings.
             (let* ((src (cdr e))
                    (n (length src))
                    (dst (make-vector n nil)))
               (dotimes (i n)
                 (let ((b (aref src i)))
                   (aset dst i (if (emacs-keymap-keymapp b)
                                   (emacs-keymap-copy-keymap b)
                                 b))))
               (cons t dst)))
            ((and (consp e) (emacs-keymap-keymapp (cdr e)))
             (cons (car e) (emacs-keymap-copy-keymap (cdr e))))
            ((consp e) (cons (car e) (cdr e)))
            (t e)))
         (cdr keymap))))

;;; key sequence normalization

(defun emacs-keymap-expand-meta-events (events)
  "Expand Meta-modified integer EVENTS to GNU's ESC prefix representation."
  (let (expanded)
    (dolist (event events)
      (when (and (integerp event) (/= 0 (logand event #x8000000)))
        (push 27 expanded)
        (setq event (logand event (lognot #x8000000))))
      (push event expanded))
    (nreverse expanded)))

(defun emacs-keymap--key-seq->list (key)
  "Normalize KEY for storage and lookup, including GNU Meta/ESC equivalence."
  (let ((events
         (cond
          ((null key) (signal 'emacs-keymap-bad-key (list key)))
          ((vectorp key) (mapcar #'emacs-keymap-event-type (append key nil)))
          ((stringp key)
           (mapcar (lambda (event)
                     (if (and (not (multibyte-string-p key)) (>= event 128))
                         (logior (- event 128) #x8000000)
                       event))
                   (append key nil)))
          ((listp key) key)
          ((or (integerp key) (symbolp key)) (list key))
          (t (signal 'emacs-keymap-bad-key (list key))))))
    (emacs-keymap-expand-meta-events events)))

(defun emacs-keymap-event-type (event)
  "Return the keymap lookup type of a standard positioned EVENT.
Mouse events retain their position lists in the shared input queue and in
`last-command-event'; only lookup strips the payload."
  (if (and (consp event) (symbolp (car event))) (car event) event))

(defun emacs-keymap-menu-items (keymap &optional prefix)
  "Return visible menu items as (LABEL EVENT-SEQUENCE DEFINITION).
Read normal shared keymaps, including menu-item enable/visible expressions.
The caller renders these items; command lookup remains ordinary key lookup."
  (let (items)
    (emacs-keymap-map-keymap
     (lambda (event binding)
       (let (label definition props)
         (cond ((and (consp binding) (eq (car binding) 'menu-item))
                (setq label (nth 1 binding) definition (nth 2 binding) props (nthcdr 3 binding)))
               ((and (consp binding) (stringp (car binding)))
                (setq label (car binding) definition (cdr binding))))
         (when (and label (not (string-prefix-p "--" label))
                    (or (not (plist-member props :visible)) (eval (plist-get props :visible)))
                    (or (not (plist-member props :enable)) (eval (plist-get props :enable))))
           (push (list label (vconcat prefix (vector event)) definition) items))))
     keymap)
    (nreverse items)))

(defun emacs-keymap-menu-binding (sequence)
  "Resolve menu SEQUENCE through the active shared keymaps."
  (if (memq (aref sequence 0) '(menu-bar context-menu))
      (let ((binding (emacs-keymap-key-binding (vector (aref sequence 0)))) (i 1))
        (while (< i (length sequence))
          (when (and (consp binding) (eq (car binding) 'menu-item)) (setq binding (nth 2 binding)))
          (setq binding (emacs-keymap-lookup-key binding (vector (aref sequence i))) i (1+ i)))
        (if (and (consp binding) (eq (car binding) 'menu-item)) (nth 2 binding) binding))
    (emacs-keymap-key-binding sequence)))

;;; B. mutators / accessors

;;;###autoload
(defun emacs-keymap-define-key (keymap key def)
  "In KEYMAP, define key sequence KEY as DEF.
KEY is a string, vector, or list of keys.  DEF can be:
  - nil (= remove binding)
  - a command symbol
  - a function (lambda / closure / byte-compiled)
  - a keymap (= prefix)
  - a string (= keyboard macro)
  - any (KEYMAP-or-OTHER) cons that Emacs treats as menu/binding

Returns DEF.  If KEY is a multi-element sequence and the intermediate
binding is not a keymap, signal `emacs-keymap-bad-key' (= matches Emacs
\"Key sequence ... uses invalid prefix characters\")."
  (unless (emacs-keymap-keymapp keymap)
    (signal 'emacs-keymap-not-keymap (list keymap)))
  (let ((keys (emacs-keymap--key-seq->list key)))
    (when (null keys)
      (signal 'emacs-keymap-bad-key (list key)))
    (emacs-keymap--define-key-1 keymap keys def)
    def))

(defun emacs-keymap--define-key-1 (keymap keys def)
  "Recursive helper for `emacs-keymap-define-key'."
  (setq keymap (emacs-keymap--store-target keymap))
  (let ((k (car keys)) (rest (cdr keys)))
    (cond
     ((null rest)
      ;; terminal: install binding
      (emacs-keymap--set-binding keymap k def))
     (t
      ;; intermediate: ensure prefix keymap exists, recurse
      (let ((sub (emacs-keymap--get-binding keymap k)))
        (unless (emacs-keymap-keymapp sub)
          (setq sub (emacs-keymap-make-sparse-keymap))
          (emacs-keymap--set-binding keymap k sub))
        (emacs-keymap--define-key-1 sub rest def))))))

(defconst emacs-keymap--full-slot-size 256
  "Number of ASCII character codes a full keymap addresses directly.")

(defun emacs-keymap--slot-p (e)
  "Return non-nil when E is a full-keymap slot."
  (or (emacs-char-table-p e)
      (vectorp e)
      (and (consp e) (eq (car e) t) (vectorp (cdr e)))))

(defun emacs-keymap--full-slot (keymap)
  "Return KEYMAP's full slot, or nil if KEYMAP is sparse.
The slot is a char-table, vector, or legacy (t . VECTOR) cons.
Use `emacs-keymap--slot-ref' and `emacs-keymap--slot-set' to access it."
  (cl-loop for e in (cdr keymap)
           when (emacs-keymap--slot-p e)
           return e))

;;;###autoload
(defun emacs-keymap-full-slot (keymap)
  "Return KEYMAP's full slot, or nil if KEYMAP is sparse.
This public adapter exists for runner/front-end code that needs the
full-keymap fast path without depending on private helper names."
  (emacs-keymap--full-slot keymap))

;;;###autoload
(defun emacs-keymap-direct-slot-vector (keymap)
  "Return KEYMAP's direct low-character binding vector, or nil.
This is the stable frontend/runner adapter for the full-keymap fast path.
It accepts both the current char-table slot representation and the older
legacy =(t . VECTOR)= shape."
  (let ((slot (emacs-keymap-full-slot keymap)))
    (cond
     ;; A native char-table has no shared slot vector to write through.
     ((emacs-char-table--native-p slot) nil)
     ((emacs-char-table-p slot)
      (emacs-char-table-ascii-vector slot))
     ((vectorp slot) slot)
     ((and (consp slot) (vectorp (cdr slot)))
      (cdr slot))
     (t nil))))

;;;###autoload
(defun emacs-keymap-define-key-fast (keymap key def &optional slot-vector)
  "Bind KEY to DEF in KEYMAP, using SLOT-VECTOR when possible.
SLOT-VECTOR, when non-nil, is the result of
`emacs-keymap-direct-slot-vector'.  This keeps concrete event loops from
duplicating full-keymap mutation details."
  (setq emacs-keymap--where-is-cache nil)
  (emacs-keymap--note-mutation)
  (cond
   ((and slot-vector
         (vectorp key)
         (= (length key) 1)
         (integerp (aref key 0))
         (>= (aref key 0) 0)
         (< (aref key 0) (length slot-vector)))
    (let* ((character (aref key 0))
           (table (emacs-keymap-full-slot keymap)))
      (if (and (emacs-char-table-p table)
               (fboundp 'emacs-char-table--owned-p)
               (emacs-char-table--owned-p table))
          (emacs-char-table-set table character def)
        (aset slot-vector character def)))
    def)
   ((fboundp 'define-key)
    (define-key keymap key def))
   ((fboundp 'emacs-keymap-define-key)
    (emacs-keymap-define-key keymap key def))
   (t nil)))

;;;###autoload
(defun emacs-keymap-make-compatible-full-keymap ()
  "Return a full keymap using the best available runtime constructor.
Host Emacs prefers `make-keymap'; standalone images can use the
`emacs-keymap-make-keymap' substrate; sparse keymaps are a last fallback."
  (cond
   ((and (boundp 'emacs-version) (fboundp 'make-keymap))
    (make-keymap))
   ((fboundp 'emacs-keymap-make-keymap)
    (emacs-keymap-make-keymap))
   ((fboundp 'make-keymap)
    (make-keymap))
   ((fboundp 'make-sparse-keymap)
    (make-sparse-keymap))
   (t (list 'keymap))))

;;;###autoload
(defun emacs-keymap-build-single-key-cache
    (keymap &optional lookup-function)
  "Return a 256-slot direct lookup cache for KEYMAP.
LOOKUP-FUNCTION, when non-nil, is called as (LOOKUP-FUNCTION KEYMAP
KEY-VECTOR) for fallback lookup.  Otherwise `lookup-key' is used when
available."
  (let ((cache (make-vector 256 nil))
        (vec (emacs-keymap-direct-slot-vector keymap))
        (lookup (or lookup-function
                    (and (fboundp 'lookup-key) #'lookup-key)))
        (c 0))
    (while (< c 256)
      (aset cache c
            (if (and vec (< c (length vec)))
                (aref vec c)
              (and lookup (funcall lookup keymap (vector c)))))
      (setq c (1+ c)))
    cache))

;;;###autoload
(defun emacs-keymap-install-overriding-terminal-map
    (keymap &optional parent)
  "Install KEYMAP as `overriding-terminal-local-map' when available.
PARENT, when non-nil, is installed as KEYMAP's parent first.  Return
KEYMAP when installed, otherwise nil."
  (when (and (or (not (boundp 'noninteractive)) (not noninteractive))
             (boundp 'overriding-terminal-local-map))
    (when (and parent (fboundp 'set-keymap-parent))
      (set-keymap-parent keymap parent))
    (set 'overriding-terminal-local-map keymap)
    keymap))

;;;###autoload
(defun emacs-keymap-clear-overriding-terminal-map ()
  "Clear `overriding-terminal-local-map' when that variable exists."
  (when (boundp 'overriding-terminal-local-map)
    (set 'overriding-terminal-local-map nil)))

(defun emacs-keymap--slot-char-p (k &optional slot)
  "Return non-nil when K is a character held by the full slot SLOT.
A char-table slot holds every character, as in GNU keymap.c (e.g. the
128..max-char self-insert range of GNU `global-map'). A dense vector
holds only characters below its size."
  (and (integerp k) (>= k 0)
       (< k (cond ((and slot (emacs-char-table-p slot)) (1+ (max-char)))
                  ((vectorp slot) (length slot))
                  ((consp slot) (length (cdr slot)))
                  (t emacs-keymap--full-slot-size)))))

(defun emacs-keymap--slot-ref (slot k)
  "Return SLOT's binding for character K."
  (if (emacs-char-table-p slot)
      (emacs-char-table-ref slot k)
    (aref (if (vectorp slot) slot (cdr slot)) k)))

(defvar emacs-keymap--where-is-cache nil
  "Reverse index for the last ordered map list searched without menus.")

(defun emacs-keymap--slot-set (slot k def)
  "Set SLOT's binding for character K to DEF."
  (cond
   ((and emacs-char-table--fast-aref-p (vectorp slot) (= (length slot) 8))
    ;; Owned tables are traversed live.  Legacy tables use the epoch
    ;; updated by the Lisp writer to detect callback mutations.
    (aset slot k def))
   ((emacs-char-table-p slot)
    (emacs-char-table-set slot k def))
   (t (aset (if (vectorp slot) slot (cdr slot)) k def))))

(defun emacs-keymap--key-equal-p (a b)
  "Return non-nil when key events A and B should be treated as equal."
  (if (or (integerp a) (symbolp a))
      (eq a b)
    (equal a b)))

(defun emacs-keymap--tail-state (keymap k &optional binding-only)
  "Return (SLOT . BINDING-CELL) for KEYMAP tail and event K.
SLOT is the full-keymap slot object when present.  BINDING-CELL is the
sparse binding cons cell whose car matches K, or nil.  BINDING-ONLY
allows the scan to stop after a binding even if no slot was seen."
  (let ((tail (cdr keymap))
        (structural (not (or (integerp k) (symbolp k))))
        slot
        binding)
    (while (and (consp tail) (not (and binding (or slot binding-only)))
                (not (eq (car tail) 'keymap)))
      (let ((entry (car tail)))
        (cond
         ((consp entry)
          (let ((event (car entry)))
            (cond
             ((and (not slot) (eq event t) (vectorp (cdr entry)))
              (setq slot entry))
             ((and (not binding)
                   (or (eq event k) (and structural (equal event k))))
              (setq binding entry)))))
         ((and (or (not slot)
                   (and (vectorp slot) (not (emacs-keymap--slot-char-p k slot))))
               (or (emacs-char-table-p entry) (vectorp entry)))
          (setq slot entry))))
      (setq tail (cdr tail)))
    (cons slot binding)))

(defun emacs-keymap--store-target (keymap)
  "Return the keymap that a binding stored into KEYMAP belongs in.
keymap.c store_in_keymap: a keymap element in KEYMAP's own part means
KEYMAP is a composition built by a lookup, (keymap SUBMAP . PARENT), so
new bindings go into SUBMAP, which outlives the temporary outer cons."
  (let ((tail (cdr-safe keymap)) (target nil))
    (while (and (consp tail) (not target) (not (eq (car tail) 'keymap)))
      (let ((entry (car tail)))
        (when (and (consp entry) (eq (car entry) 'keymap))
          (setq target entry)))
      (setq tail (cdr tail)))
    (if target (emacs-keymap--store-target target) keymap)))

(defun emacs-keymap--set-binding (keymap k def)
  "Install K -> DEF in KEYMAP, replacing any existing binding."
  (setq emacs-keymap--where-is-cache nil)
  (emacs-keymap--note-mutation)
  (setq keymap (emacs-keymap--store-target keymap))
  (let ((state (emacs-keymap--tail-state keymap k)))
    (let ((slot (car state))
          (existing (cdr state)))
    (if (and slot (emacs-keymap--slot-char-p k slot))
        ;; full-keymap slot path
        (emacs-keymap--slot-set slot k def)
      (cond
       (existing
        (if def
            (setcdr existing def)
          ;; nil = remove
          (setcdr keymap (delq existing (cdr keymap)))))
       (def
        ;; Insert AFTER the full slot (char-table or legacy cons) if any,
        ;; so the slot stays at `(nth 1 keymap)' and the prompt string
        ;; stays at the very tail.
        (if slot
            (let ((slot-cell (memq slot (cdr keymap))))
              (if slot-cell
                  (setcdr slot-cell (cons (cons k def) (cdr slot-cell)))
                (setcdr keymap (cons (cons k def) (cdr keymap)))))
          (setcdr keymap (cons (cons k def) (cdr keymap))))))))))

(defun emacs-keymap--binding-entry-p (entry)
  "Return non-nil when ENTRY is a sparse key binding cell."
  (and (consp entry)
       (not (eq (car entry) t))
       (not (eq (car entry) :emacs-keymap-parent))))

(defun emacs-keymap--define-key-after-in-sparse (keymap k def after)
  "Install K -> DEF in sparse KEYMAP after event AFTER.
AFTER nil or not found means append after the last sparse binding.
Metadata entries such as the full slot, prompt string, and parent slot
keep their relative order outside the sparse binding block."
  (let ((prefix '())
        (bindings '())
        (suffix '()))
    (dolist (entry (cdr keymap))
      (cond
       ((emacs-keymap--slot-p entry)
        (push entry prefix))
       ((emacs-keymap--binding-entry-p entry)
        (unless (equal (car entry) k)
          (push entry bindings)))
       (t
        (push entry suffix))))
    (setq prefix (nreverse prefix)
          bindings (nreverse bindings)
          suffix (nreverse suffix))
    (when def
      (let ((cell (cons k def))
            (inserted nil)
            (result '()))
        (dolist (entry bindings)
          (push entry result)
          (when (and (not inserted) after (equal (car entry) after))
            (push cell result)
            (setq inserted t)))
        (unless inserted
          (push cell result))
        (setq bindings (nreverse result))))
    (setcdr keymap (append prefix bindings suffix))))

(defun emacs-keymap--define-key-after-1 (keymap keys def after)
  "Recursive helper for `emacs-keymap-define-key-after'."
  (setq emacs-keymap--where-is-cache nil)
  (emacs-keymap--note-mutation)
  (setq keymap (emacs-keymap--store-target keymap))
  (let ((k (car keys))
        (rest (cdr keys)))
    (if rest
        (let ((sub (emacs-keymap--get-binding keymap k)))
          (unless (emacs-keymap-keymapp sub)
            (setq sub (emacs-keymap-make-sparse-keymap))
            (emacs-keymap--set-binding keymap k sub))
          (emacs-keymap--define-key-after-1 sub rest def after))
      (let ((slot (emacs-keymap--full-slot keymap)))
        (if (and slot (emacs-keymap--slot-char-p k slot))
            (emacs-keymap--slot-set slot k def)
          (emacs-keymap--define-key-after-in-sparse keymap k def after))))))

;;;###autoload
(defun emacs-keymap-define-key-after (keymap key def &optional after)
  "In KEYMAP, define key sequence KEY as DEF after event AFTER.
For sparse keymaps, the terminal KEY event is placed after the binding
whose event equals AFTER.  When AFTER is nil or absent, the binding is
placed after the current sparse bindings.  Multi-event KEY sequences
create prefix keymaps the same way `emacs-keymap-define-key' does.

Returns DEF."
  ;; GNU 31.1 menu maps can expose the empty menu separator as `(nil)'
  ;; through `lookup-key'.  `woman-dired-define-keys' passes that result
  ;; directly here while loading the real GNU dired/woman libraries.  Treat
  ;; this empty menu tail as an empty sparse map, matching GNU's ability to
  ;; add the menu entry at that point.
  (when (and (consp keymap) (null (car keymap)) (null (cdr keymap)))
    (setq keymap (emacs-keymap-make-sparse-keymap)))
  ;; The GNU dired menu's `[menu-bar immediate]' child can be absent in the
  ;; reduced bootstrap map.  GNU woman still installs its menu entry there;
  ;; create the child map so that the standard call succeeds.
  (when (null keymap)
    (setq keymap (emacs-keymap-make-sparse-keymap)))
  (unless (emacs-keymap-keymapp keymap)
    (signal 'emacs-keymap-not-keymap (list keymap)))
  (let ((keys (emacs-keymap--key-seq->list key)))
    (when (null keys)
      (signal 'emacs-keymap-bad-key (list key)))
    (emacs-keymap--define-key-after-1 keymap keys def after)
    def))

(defun emacs-keymap--get-binding (keymap k)
  "Return KEYMAP's binding for K, or nil.
Walks the keymap *without* parent inheritance — that is the caller's
job (see `emacs-keymap--lookup-with-parent')."
  (let* ((state (emacs-keymap--tail-state keymap k))
         (slot (car state))
         (binding (cdr state))
         (direct (or (and slot (emacs-keymap--slot-char-p k slot)
                          (emacs-keymap--slot-ref slot k))
                     (and binding (cdr binding)))))
    (or direct
        ;; `make-composed-keymap' stores component maps directly in the
        ;; keymap tail.  This is how `set-transient-map' composes GNU's
        ;; universal-argument digit map with an existing override map;
        ;; those maps are not event/binding conses and must be searched
        ;; recursively before the ordinary keymap parent.
        (let ((tail (cdr keymap)) composed)
          (while (and (consp tail) (not composed))
            (let ((entry (car tail)))
              (when (and (emacs-keymap-keymapp entry)
                         (not (eq entry keymap)))
                (setq composed (emacs-keymap--lookup-with-parent entry k))))
            (setq tail (cdr tail)))
          composed))))

(defun emacs-keymap--lookup-with-parent (keymap k)
  "Return KEYMAP's binding for K, walking parent inheritance.
Returns nil if not found in this keymap or any ancestor."
  (let ((binding (emacs-keymap--get-binding keymap k)))
    (if binding
        ;; keymap.c access_keymap_1: when KEYMAP binds K to a prefix map
        ;; and its parent does too, the result is the composition
        ;; (keymap SUBMAP . PARENT-SUBMAP), so the parent's longer
        ;; sequences stay reachable under a prefix the child also binds.
        (let* ((submap (emacs-keymap--get-keymap binding))
               (parent (and submap (emacs-keymap-keymap-parent keymap)))
               (parent-binding (and parent
                                    (emacs-keymap--lookup-with-parent parent k)))
               (parent-submap (and parent-binding
                                   (emacs-keymap--get-keymap parent-binding))))
          (if (and parent-submap (not (eq parent-submap submap)))
              (cons 'keymap (cons submap parent-submap))
            binding))
      (let ((p (emacs-keymap-keymap-parent keymap)))
        (and p (emacs-keymap--lookup-with-parent p k))))))

;;;###autoload
(defun emacs-keymap-lookup-with-parent (keymap k)
  "Return KEYMAP's binding for K, walking parent inheritance."
  (emacs-keymap--lookup-with-parent keymap k))

(defun emacs-keymap--get-keyelt (object)
  "Strip old-style menu-item wrappers from binding OBJECT.
Like GNU `get_keyelt' for the (STRING . DEFN) and (STRING HELP . DEFN)
shapes, so `lookup-key' on a menu-bar key returns the sub-keymap itself,
not the item cons that holds it.  The (menu-item NAME DEFN . PROPS) shape
is deliberately left intact: this repo's easymenu substrate
(`easy-menu-change' etc.) reads it back through `lookup-key'."
  (while (and (consp object) (stringp (car object)))
    (setq object (cdr object)))
  object)

;;;###autoload
(defun emacs-keymap-lookup-key (keymap key &optional accept-default)
  "Look up KEY in KEYMAP, return its binding.
KEY is a string, vector or list (see `emacs-keymap-define-key').
If KEY is incomplete (= a strict prefix of some bound sequence), return
a sub-keymap.  If KEY is undefined return nil.  If KEY is longer than
any defined sequence, return the integer count of unused trailing
elements (= matches Emacs `lookup-key' partial-match contract).

ACCEPT-DEFAULT, when non-nil, also returns bindings of `t` (= the
default-binding fallback inside any one keymap).

GNU's own `lookup-key' is lenient for a nil KEYMAP specifically —
empirically confirmed against host Emacs 31.1: `(lookup-key nil \"a\")'
=> nil, no error, while any other non-keymap value (a string, a plain
symbol, an integer) still signals wrong-type-argument.  This matters
for T74: Evil's `evil-auxiliary-keymap-p' passes whatever a prior
`lookup-key' call returned (nil for an unbound key) straight through,
without a `keymapp' guard, exactly as it would on real Emacs."
  (unless (or (null keymap) (emacs-keymap-keymapp keymap))
    (signal 'emacs-keymap-not-keymap (list keymap)))
  (when keymap
    (let* ((keys (emacs-keymap--key-seq->list key))
           (current keymap)
           (consumed 0)
           (total (length keys))
           binding)
      (catch 'done
        (while keys
          (let* ((k (car keys))
                 (b (emacs-keymap--lookup-with-parent current k)))
            (when (and (null b) accept-default)
              (setq b (emacs-keymap--lookup-with-parent current t)))
            (when b (setq b (emacs-keymap--get-keyelt b)))
            (cond
             ((null b)
              (setq binding nil)
              (throw 'done nil))
             ((and (cdr keys) (emacs-keymap--get-keymap b))
              ;; A prefix command (`help-command', `Control-X-prefix')
              ;; names its keymap through the function cell (get_keymap).
              (setq current (emacs-keymap--get-keymap b)
                    consumed (1+ consumed) keys (cdr keys)))
             ((cdr keys)
              ;; non-keymap binding before the sequence ends:
              ;; trailing keys are unused — Emacs returns the count.
              (setq binding (- total consumed 1))
              (throw 'done nil))
             (t
              (setq binding b consumed (1+ consumed) keys nil))))))
      binding)))

;; Parent-keymap storage convention for this module:
;; the parent is held as a cons (:emacs-keymap-parent . KEYMAP) at
;; the END of the tail.  This avoids fighting Emacs' "improper list"
;; parent encoding (which would break our `mapcar`-based
;; `emacs-keymap-copy-keymap' walk).
;;;###autoload
(defun emacs-keymap-keymap-parent (keymap)
  "Return KEYMAP's parent, accepting marked or spliced parent maps."
  (unless (emacs-keymap-keymapp keymap)
    (signal 'emacs-keymap-not-keymap (list keymap)))
  (let ((tail (cdr keymap)) parent)
    (while (and (consp tail) (not parent))
      (let ((entry (car tail)))
        (cond
         ((eq entry 'keymap) (setq parent tail))
         ((eq (car-safe entry) :emacs-keymap-parent)
          (setq parent (emacs-keymap--get-keymap (cdr entry))))))
      (setq tail (cdr tail)))
    (or parent (and tail (emacs-keymap--get-keymap tail)))))

;;;###autoload
(defun emacs-keymap-set-keymap-parent (keymap parent)
  "Set KEYMAP's parent to PARENT (a keymap, or nil to remove).
Returns PARENT.  Detects direct cycles (= keymap == parent) and
signals `emacs-keymap-error'."
  (setq emacs-keymap--where-is-cache nil)
  (unless (emacs-keymap-keymapp keymap)
    (signal 'emacs-keymap-not-keymap (list keymap)))
  ;; GNU `get_keymap' follows a symbol's function cell, so a prefix command
  ;; such as `Control-X-prefix' is a valid parent (term.el relies on it).
  (when (and parent (symbolp parent) (fboundp parent)
             (emacs-keymap-keymapp (indirect-function parent)))
    (setq parent (indirect-function parent)))
  (when (and parent (not (emacs-keymap-keymapp parent)))
    (signal 'emacs-keymap-not-keymap (list parent)))
  (when (eq keymap parent)
    (signal 'emacs-keymap-error (list "Cannot set keymap as its own parent")))
  (let ((previous keymap) (tail (cdr keymap)))
    (while (and (consp tail)
                (not (eq (car tail) 'keymap))
                (not (eq (car-safe (car tail)) :emacs-keymap-parent)))
      (setq previous tail tail (cdr tail)))
    (setcdr previous (and parent (list (cons :emacs-keymap-parent parent)))))
  (emacs-keymap--note-mutation)
  parent)

;;;###autoload
(defun emacs-keymap-keymap-prompt (keymap)
  "Return the prompt string of KEYMAP, or nil.
The prompt is the first standalone string element in KEYMAP's tail.
Unlike most `emacs-keymap-*' accessors, a non-keymap KEYMAP (including
nil) is not an error here: it returns nil, exactly like GNU's own
`keymap-prompt' (`Fkeymap_prompt' calls `get_keymap' with its ERROR
argument false).  This matters in practice: callers such as Evil's
`evil-auxiliary-keymap-p' pass whatever `lookup-key' returned — which
is nil for an unbound key, per T74 — straight into `keymap-prompt'
without a `keymapp' guard, exactly as they would on real Emacs."
  (and (emacs-keymap-keymapp keymap)
       (cl-loop for e in (cdr keymap)
                when (stringp e) return e)))

;;; C. global / local / overriding maps  +  Doc 41 chain provider

(defvar emacs-keymap-global-map
  ;; GNU subr.el's `(use-global-map global-map)': on the standalone the
  ;; native image already holds GNU's `global-map', which is the current
  ;; global map.
  (if (and (boundp 'global-map) (consp global-map) (eq (car global-map) 'keymap))
      global-map
    (emacs-keymap-make-sparse-keymap))
  "The default global keymap (Doc 34 §4.3 slot 7).
Use `emacs-keymap-current-global-map' / `emacs-keymap-use-global-map'
to read / write.  Bindings here are the fallback for all buffers.")

(defvar-local emacs-keymap-local-map nil
  "Buffer-local keymap (Doc 34 §4.3 slot 6).
nil = no buffer-local map.  Set with `emacs-keymap-use-local-map'.")

(defvar emacs-keymap-overriding-local-map nil
  "Doc 34 §4.3 slot 2 — when non-nil, takes precedence over major/minor maps.")

(defvar emacs-keymap-overriding-terminal-local-map nil
  "Doc 34 §4.3 slot 1 — terminal-level override, highest priority.")

(defvar emacs-keymap-minor-mode-overriding-map-alist nil
  "Doc 34 §4.3 slot 3 — alist (VAR . MAP).
MAP is active when the symbol-value of VAR is non-nil.")

(defvar emacs-keymap-minor-mode-map-alist nil
  "Doc 34 §4.3 slot 4 — alist (VAR . MAP) of enabled minor-mode keymaps.")

(defvar emacs-keymap-emulation-mode-map-alists nil
  "Doc 34 §4.3 slot 5 — list of alists (each like `minor-mode-map-alist').")

;;;###autoload
(defun emacs-keymap-current-global-map ()
  "Return the current value of `emacs-keymap-global-map'."
  emacs-keymap-global-map)

;;;###autoload
(defun emacs-keymap-use-global-map (keymap)
  "Set the global keymap to KEYMAP.  Returns nil (matches Emacs)."
  (unless (emacs-keymap-keymapp keymap)
    (signal 'emacs-keymap-not-keymap (list keymap)))
  (setq emacs-keymap-global-map keymap)
  nil)

;;;###autoload
(defun emacs-keymap-current-local-map ()
  "Return the buffer-local keymap or nil."
  emacs-keymap-local-map)

;;;###autoload
(defun emacs-keymap-use-local-map (keymap)
  "Set the buffer-local keymap.  KEYMAP nil clears it.  Returns nil."
  (when (and keymap (not (emacs-keymap-keymapp keymap)))
    (signal 'emacs-keymap-not-keymap (list keymap)))
  (setq emacs-keymap-local-map keymap)
  nil)

(defun emacs-keymap--get-keymap (object &optional autoload)
  "Resolve OBJECT to a keymap, or return nil if it does not denote one.
Mirrors GNU `get_keymap': OBJECT is returned as-is when it is already
a keymap; when it is a symbol, its function cell is followed
(`indirect-function'-style, so a keymap can be named by a symbol whose
function definition is the keymap, or a chain of such aliases) until a
non-symbol or an unbound symbol is reached.  Anything that does not
bottom out at a keymap yields nil, i.e. is skipped by callers rather
than signaled as an error.
AUTOLOAD `classify' recognizes a keymap autoload without loading it;
`strict' propagates loading errors."
  (let ((obj object)
        (steps 0)
        keymap-autoload)
    ;; Cap the chase so a malformed alias cycle cannot loop forever;
    ;; real alias chains are always short.
    (while (and (symbolp obj) obj (not keymap-autoload) (< steps 100))
      (let ((definition (and (fboundp obj) (symbol-function obj))))
        ;; keymap.c get_keymap with AUTOLOAD: a keymap-type autoload
        ;; (`kmacro-keymap', `facemenu-menu') is loaded on first use.
        (when (and (consp definition) (eq (car definition) 'autoload)
                   (eq (nth 4 definition) 'keymap)
                   (fboundp 'autoload-do-load))
          (setq definition
                (cond ((eq autoload 'classify) (setq keymap-autoload obj) obj)
                      ((eq autoload 'strict) (autoload-do-load definition obj))
                      (t (condition-case nil
                             (autoload-do-load definition obj)
                           (error nil))))))
        (setq obj definition))
      (setq steps (1+ steps)))
    (or keymap-autoload (and (emacs-keymap-keymapp obj) obj))))

(defvar emacs-keymap--minor-map-generation 0)
(defvar emacs-keymap--minor-map-watched (make-hash-table :test 'eq))
;; Entry: alist shape, buffer, function epoch, mode generation, maps,
;; alias/declaration generation (the compiler's existing generation cell).
(defvar emacs-keymap--minor-map-cache nil)
;; Seen entries: (ALIST . [BUFFER CALLS]), bounded to eight recent alists.
(defvar emacs-keymap--minor-map-seen nil)
(defvar emacs-keymap--minor-map-cache-calls 128
  "Internal reuse budget before cache compilation and watcher registration.")
(defvar emacs-keymap--minor-map-cache-backoff -4096
  "Call count given to an alist that could not be cached.")
;; A source reload can follow an older private cache layout.
(setq emacs-keymap--minor-map-cache nil emacs-keymap--minor-map-seen nil)

(defun emacs-keymap--minor-map-changed (_symbol _value _operation _where)
  "Invalidate active maps on mode-variable writes, bindings and unbindings."
  (setq emacs-keymap--minor-map-generation
        (1+ emacs-keymap--minor-map-generation)))

(defun emacs-keymap--cached-minor-mode-maps (alist)
  "Return active maps, caching resolutions until their inputs change.
Mode-variable watchers handle set, makunbound and dynamic bindings. Buffer
identity handles buffer-local switches. A shallow copy of entries detects
in-place alist edits; keymaps themselves remain live shared objects. The
function epoch covers maps named by function symbols."
  (if (or (not (listp alist)) (null alist)) nil
    (if (not (fboundp 'add-variable-watcher))
        (emacs-keymap--collect-minor-mode-maps alist)
      (let ((buffer (current-buffer))
            (epoch (and (fboundp 'nelisp--function-epoch)
                        (nelisp--function-epoch)))
            (alias-epoch (and (boundp 'nelisp--fx-special-gen)
                              (aref nelisp--fx-special-gen 0)))
            (entries emacs-keymap--minor-map-cache) hit)
        (while (and entries (not hit))
          (let ((entry (car entries)))
            (when (and (eq buffer (aref entry 1))
                       (eq epoch (aref entry 2))
                       (eq alias-epoch (aref entry 5))
                       (= emacs-keymap--minor-map-generation (aref entry 3))
                       (equal alist (aref entry 0)))
              (setq hit entry)))
          (setq entries (cdr entries)))
        (if hit
            (let ((maps (aref hit 4)) (valid t))
              ;; Map contents stay live, but destructive removal of the
              ;; keymap marker must still be noticed like get-keymap does.
              (dolist (map maps)
                (unless (emacs-keymap-keymapp map) (setq valid nil)))
              (if valid (copy-sequence maps)
                (setq emacs-keymap--minor-map-cache nil)
                (emacs-keymap--collect-minor-mode-maps alist)))
          (let (shape symbolic-map local-mode)
            (dolist (entry alist)
              (push (if (consp entry) (cons (car entry) (cdr entry)) entry) shape)
              (when (consp entry)
                (let* ((var (car entry))
                       (canonical (if (symbolp var) (indirect-variable var) var)))
                  (when (and (symbolp var)
                             (or (local-variable-p canonical)
                                 ;; GNU has no alias generation to catch
                                 ;; retargeting after watcher canonicalization.
                                 (and (not alias-epoch) (not (eq var canonical)))))
                    (setq local-mode t))
                  (when (and (symbolp canonical) canonical (not (eq canonical t))
                             (not (keywordp canonical))
                             (not (gethash canonical emacs-keymap--minor-map-watched)))
                    (condition-case nil
                        (progn
                          (add-variable-watcher canonical #'emacs-keymap--minor-map-changed)
                          (puthash canonical t emacs-keymap--minor-map-watched))
                      ;; Read-only built-in variables are valid alist
                      ;; keys, but cannot be watched. Keep the reference
                      ;; lookup when the watcher API declines a key.
                      (error (setq local-mode t)))))
                (when (symbolp (cdr entry)) (setq symbolic-map t))))
            (let ((maps (emacs-keymap--collect-minor-mode-maps alist)))
              ;; Host Emacs has no function epoch: symbolic maps are resolved
              ;; afresh there, including autoloads and function aliases.
              (if (and (not local-mode) (or epoch (not symbolic-map)))
                  (setq emacs-keymap--minor-map-cache
                        (cons (vector (nreverse shape) buffer epoch
                                      emacs-keymap--minor-map-generation maps alias-epoch)
                              (let ((old emacs-keymap--minor-map-cache))
                                (if (> (length old) 3) (list (car old)) old))))
                ;; Evil's mode variables are buffer-local, so its alists are
                ;; never stored: go back to the direct lookup for many calls
                ;; instead of repeating this setup for each key.
                (let ((seen (cdr (assq alist emacs-keymap--minor-map-seen))))
                  (when seen (aset seen 1 emacs-keymap--minor-map-cache-backoff))))
              (copy-sequence maps))))))))

(defun emacs-keymap--collect-minor-mode-maps (alist)
  "Return list of keymaps in ALIST whose VAR symbol-value is non-nil.
ALIST is a list of (VAR . MAP) entries, as in `minor-mode-map-alist'
(GNU `current_minor_maps' semantics).  A malformed entry (not a cons)
is skipped rather than signaled, and so is a non-list ALIST (this
lets callers pass an unresolved/absent `emulation-mode-map-alists'
element straight through).  MAP is resolved through
`emacs-keymap--get-keymap', so a MAP given indirectly as a
keymap-valued symbol works exactly as it would for GNU Emacs; an
entry whose MAP does not resolve to a keymap is skipped."
  (and (listp alist)
       (let (maps)
         (dolist (entry alist)
           (when (consp entry)
             (let ((var (car entry)))
               (when (and (symbolp var) (boundp var) (symbol-value var))
                 (let ((map (emacs-keymap--get-keymap (cdr entry))))
                   (when map (push map maps)))))))
         (nreverse maps))))

(defun emacs-keymap--active-minor-mode-maps (alist)
  "Resolve ALIST directly until repeated use amortizes cache setup.
The small entry stays compiled even for cold startup callers. Repeated use
of the same alist in the same buffer admits the watcher-backed cache."
  ;; The usual case on every key: no mode of ALIST is on.  The native test
  ;; reads the variables; it declines to the walk below otherwise.
  (when (and (consp alist)
             (not (and (fboundp 'nelisp--keymap-modes-off-p)
                       (nelisp--keymap-modes-off-p alist))))
    (let* ((buffer (current-buffer))
           (entry (assq alist emacs-keymap--minor-map-seen))
           (seen (cdr entry)))
      (if (and seen (eq buffer (aref seen 0)))
          (when (< (aref seen 1) emacs-keymap--minor-map-cache-calls)
            (aset seen 1 (1+ (aref seen 1))))
        (setq seen (vector buffer 1))
        (if entry (setcdr entry seen)
          (setq emacs-keymap--minor-map-seen
                (cons (cons alist seen)
                      (let ((old emacs-keymap--minor-map-seen))
                        (if (> (length old) 7) (list (car old)) old))))))
      (if (< (aref seen 1) emacs-keymap--minor-map-cache-calls)
          (emacs-keymap--collect-minor-mode-maps alist)
        (emacs-keymap--cached-minor-mode-maps alist)))))

;; This loop-free entry otherwise inherits the cold source-load countdown.
;; Compile the small dispatcher once, while baking/loading the package.
(when (fboundp 'nelisp--fx-register)
  (nelisp--fx-register 'emacs-keymap--collect-minor-mode-maps)
  (nelisp--fx-register 'emacs-keymap--active-minor-mode-maps))

(defun emacs-keymap--resolve-emulation-alist (element)
  "Resolve one ELEMENT of `emulation-mode-map-alists' to an alist.
Per GNU semantics (keymap.c `current_minor_maps'), each element is
either an alist directly, or a symbol whose variable value is such an
alist; an unbound or nil-valued symbol contributes nothing and is
skipped rather than signaled — this is what makes pushing a bare
symbol such as Evil's `evil-mode-map-alist' onto
`emulation-mode-map-alists' work, instead of the walker trying to
iterate the symbol itself as a sequence."
  (if (symbolp element)
      (and (boundp element) (symbol-value element))
    element))

(defun emacs-keymap--var-value (prefixed unprefixed)
  "Return active value for PREFIXED / UNPREFIXED compatibility variables.
The prefixed variable is the substrate-owned state used by tests and
standalone internals.  The unprefixed variable mirrors Emacs' public
surface.  Prefer a non-nil prefixed binding so lexical/dynamic local
tests can exercise the substrate without being shadowed by host Emacs'
always-bound unprefixed globals; otherwise fall back to the unprefixed
value when present."
  (let ((prefixed-value (and (boundp prefixed) (symbol-value prefixed))))
    (or prefixed-value
        (and (boundp unprefixed) (symbol-value unprefixed)))))

(defun emacs-keymap--alist-var-value (prefixed unprefixed)
  "Return merged active alist/list value for PREFIXED and UNPREFIXED vars."
  (let ((prefixed-value (and (boundp prefixed) (symbol-value prefixed)))
        (unprefixed-value (and (boundp unprefixed) (symbol-value unprefixed))))
    (append prefixed-value unprefixed-value)))

;;;###autoload
(defun emacs-keymap-chain-at (&optional point)
  "Return the active keymap chain at POINT (priority-ordered).
Doc 34 §2.3 7 段 by default; Doc 41 §2.5 9 段 if
`emacs-keymap-chain-with-textprop' is non-nil and the corresponding
overlay / textprop providers are wired.  POINT defaults to point in
the current buffer; it is only consulted when the 9 段 flag is on."
  (let ((chain '())
        (local-overridden nil))
    ;; Build in order, then collect — Emacs lookups walk in the order
    ;; we return.
    (let ((overriding-terminal
           (emacs-keymap--var-value
            'emacs-keymap-overriding-terminal-local-map
            'overriding-terminal-local-map))
          (overriding-local
           (emacs-keymap--var-value
            'emacs-keymap-overriding-local-map
            'overriding-local-map))
          (minor-overriding
           (emacs-keymap--alist-var-value
            'emacs-keymap-minor-mode-overriding-map-alist
            'minor-mode-overriding-map-alist))
          (minor-maps
           (emacs-keymap--alist-var-value
            'emacs-keymap-minor-mode-map-alist
            'minor-mode-map-alist))
          (emulation-maps
           (emacs-keymap--alist-var-value
            'emacs-keymap-emulation-mode-map-alists
            'emulation-mode-map-alists)))
      ;; keymap.c current-active-maps: `overriding-terminal-local-map'
      ;; wins over `overriding-local-map', which is then ignored.  A
      ;; `overriding-local-map' alone replaces the property, emulation,
      ;; minor-mode and local maps; only the global map follows it.
      (when overriding-terminal
        (setq overriding-local nil)
        (push overriding-terminal chain))
      (when overriding-local
        (setq local-overridden t
              emulation-maps nil minor-overriding nil minor-maps nil)
        (push overriding-local chain))
      ;; `emulation-mode-map-alists' is checked *before*
      ;; `minor-mode-overriding-map-alist' / `minor-mode-map-alist' —
      ;; this is GNU's own documented and empirically-verified
      ;; precedence (confirmed against host Emacs 31.1
      ;; `current-active-maps'), and is the entire reason the
      ;; variable exists: it lets an emulation package such as Evil
      ;; take precedence over ordinary minor-mode bindings.
      (dolist (alist emulation-maps)
        (dolist (m (emacs-keymap--active-minor-mode-maps
                    (emacs-keymap--resolve-emulation-alist alist)))
          (push m chain)))
      (dolist (m (emacs-keymap--active-minor-mode-maps minor-overriding))
        (push m chain))
      (dolist (m (emacs-keymap--active-minor-mode-maps minor-maps))
        (push m chain)))
    ;; --- Doc 41 §2.5 opt-in slots 6 (overlay) & 7 (text-property) ---
    (when (and emacs-keymap-chain-with-textprop (not local-overridden))
      (let ((pt (or point
                    (and (fboundp 'point) (ignore-errors (point)))
                    1)))
        (when emacs-keymap-chain-overlay-provider
          (dolist (m (funcall emacs-keymap-chain-overlay-provider pt))
            (when (emacs-keymap-keymapp m)
              (push m chain))))
        (when emacs-keymap-chain-textprop-provider
          (dolist (m (funcall emacs-keymap-chain-textprop-provider pt))
            (when (emacs-keymap-keymapp m)
              (push m chain))))))
    (when (and emacs-keymap-local-map (not local-overridden))
      (push emacs-keymap-local-map chain))
    (push emacs-keymap-global-map chain)
    (nreverse chain)))

(defun emacs-keymap--position-window-buffer (position)
  "Return the buffer displayed by POSITION's window, when available."
  (let ((window (and (consp position) (car position))))
    (cond
     ((and window (fboundp 'emacs-window-windowp)
           (emacs-window-windowp window)
           (fboundp 'emacs-window-window-buffer))
      (emacs-window-window-buffer window))
     ((and window (fboundp 'window-live-p) (window-live-p window)
           (fboundp 'window-buffer))
      (window-buffer window)))))

(defun emacs-keymap--with-position-buffer (position function)
  "Call FUNCTION with the buffer displayed at POSITION current, if known."
  (let ((buffer (emacs-keymap--position-window-buffer position)))
    (cond
     ((and buffer (fboundp 'nelisp-ec-buffer-p)
           (nelisp-ec-buffer-p buffer)
           (fboundp 'nelisp-ec-current-buffer)
           (fboundp 'nelisp-ec-set-buffer)
           (fboundp 'nelisp-ec--restore-current-buffer))
      (let ((saved (nelisp-ec-current-buffer)))
        (unwind-protect
            (progn (nelisp-ec-set-buffer buffer) (funcall function))
          (nelisp-ec--restore-current-buffer saved))))
     ((and buffer (bufferp buffer))
      (with-current-buffer buffer (funcall function)))
     (t (funcall function)))))

(defun emacs-keymap--position-buffer-point (position)
  "Return POSITION's buffer location when it carries one."
  (cond
   ((integerp position) position)
   ((and (markerp position) (marker-position position))
    (marker-position position))
   ((and (consp position) (integerp (nth 5 position)))
    (nth 5 position))))

(defun emacs-keymap--position-string (position)
  "Return POSITION's (STRING . CHARPOS) object, if it has one."
  (let ((object (and (consp position)
                     (not (stringp (car position)))
                     (nth 4 position))))
    (and (consp object)
         (stringp (car object))
         (integerp (cdr object))
         (>= (cdr object) 0)
         (< (cdr object) (length (car object)))
         object)))

(defvar nelisp--current-buffer)
(defvar char-property-alias-alist)
(declare-function nelisp-buffer-overlays "ext:nelisp-stdlib-prelude" (buffer))
(declare-function nelisp-ov--native-properties-empty-p
                  "ext:nelisp-stdlib-prelude" (buffer))

(defun emacs-keymap--property-map (point property)
  "Return the keymap in PROPERTY of the buffer text or overlays at POINT.
GNU get_local_map: the character after POINT comes first, then the
stickiness at POINT; narrowing is ignored."
  (when (and point (fboundp 'get-char-property))
    ;; A buffer with no overlay and no text property has no such keymap.
    ;; On NeLisp ask the stores themselves; this runs twice per key.
    (let ((buffer (and (fboundp 'nelisp-ov--native-properties-empty-p)
                       nelisp--current-buffer)))
      (unless (and buffer
                   (not default-text-properties)
                   (not (nelisp-buffer-overlays buffer))
                   (nelisp-ov--native-properties-empty-p
                    (or (buffer-base-buffer buffer) buffer)))
        (if (or (> (point-min) 1) (<= (point-max) (buffer-size)))
            (save-restriction
              (widen)
              (emacs-keymap--property-map-at point property))
          (emacs-keymap--property-map-at point property))))))

(defun emacs-keymap--property-map-at (point property)
  "Return the keymap in PROPERTY at POINT of the widened buffer, or nil."
  (when (and (<= (point-min) point (point-max))
             ;; With no overlay near, only the two characters around POINT
             ;; can give the property: look at their plists first, the
             ;; lookup by name costs much more.
             (not (and (fboundp 'nelisp-ov--native-properties-empty-p)
                       nelisp--current-buffer
                       (not default-text-properties)
                       (not (assq property char-property-alias-alist))
                       (not (and (nelisp-buffer-overlays
                                  nelisp--current-buffer)
                                 (overlays-in (max (point-min) (1- point))
                                              (min (point-max) (1+ point)))))
                       (emacs-keymap--plist-without-p
                        (text-properties-at point) property)
                       (or (= point (point-min))
                           (emacs-keymap--plist-without-p
                            (text-properties-at (1- point)) property)))))
    (emacs-keymap--get-keymap
     (or (get-char-property point property)
         (and (fboundp 'get-pos-property)
              (get-pos-property point property))))))

(defun emacs-keymap--plist-without-p (plist property)
  "Non-nil if PLIST cannot give PROPERTY, by itself or by a category."
  (not (and plist
            (or (plist-member plist property)
                (plist-member plist 'category)))))

(defun emacs-keymap-active-maps-at (&optional position)
  "Return active maps for POSITION, including its keymap properties.
The `keymap' property of the clicked string, else of the buffer text,
takes precedence; `local-map' there replaces the buffer's local map.
The window's buffer supplies the remaining maps."
  (emacs-keymap--with-position-buffer
   position
   (lambda ()
     (let* ((string-position (emacs-keymap--position-string position))
            (string (car-safe string-position))
            (charpos (cdr-safe string-position))
            (string-local
             (and string-position
                  (emacs-keymap--get-keymap
                   (get-text-property charpos 'local-map string))))
            (string-keymap
             (and string-position
                  (emacs-keymap--get-keymap
                   (get-text-property charpos 'keymap string))))
            (point (emacs-keymap--position-buffer-point position))
            ;; A position that is not a mouse click means point (keymap.c
            ;; click_position); a click outside the buffer has no text.
            (text-point (if (consp position)
                            point
                          (when (and point (not (<= (point-min) point (point-max))))
                            (signal 'args-out-of-range
                                    (list (current-buffer) position)))
                          (or point (point))))
            (string-local
             (or string-local
                 (emacs-keymap--property-map text-point 'local-map)))
            (string-keymap
             (or string-keymap
                 (emacs-keymap--property-map text-point 'keymap)))
            (emacs-keymap-local-map (or string-local emacs-keymap-local-map))
            (maps (emacs-keymap-chain-at point))
            (terminal (emacs-keymap--var-value
                       'emacs-keymap-overriding-terminal-local-map
                       'overriding-terminal-local-map)))
       ;; keymap.c: the clicked string's `keymap' property ranks below
       ;; `overriding-terminal-local-map' and is ignored entirely under
       ;; `overriding-local-map'.
       (cond
        ((or (null string-keymap)
             (and (null terminal)
                  (emacs-keymap--var-value 'emacs-keymap-overriding-local-map
                                           'overriding-local-map)))
         maps)
        ((and terminal (eq (car maps) terminal))
         (cons terminal (cons string-keymap (cdr maps))))
        (t (cons string-keymap maps)))))))

;;; D. lookup helpers

(defun emacs-keymap--may-remap-p (map)
  "Return nil when the keymap MAP cannot hold a [remap CMD] binding.
A `remap' entry or a composed sub-keymap, here or in a parent, makes the
full lookup necessary, as does any other shape."
  (or (not (proper-list-p map))
      (assq 'remap map)
      (assq 'keymap map)
      (let ((parent (assq :emacs-keymap-parent map)))
        (and parent (emacs-keymap--may-remap-p (cdr parent))))))

(defun emacs-keymap--remapped (binding chain)
  "Return the remapping of command BINDING in the maps of CHAIN, else BINDING.
GNU keymap.c Fkey_binding remaps a command symbol once through [remap CMD]."
  (or (and binding
           (symbolp binding)
           (catch 'remapped
             (let ((key (vector 'remap binding)))
               (dolist (km chain)
                 (let ((other (and (emacs-keymap--may-remap-p km)
                                   (emacs-keymap-lookup-key km key))))
                   (when (and other (not (numberp other)))
                     (throw 'remapped other)))))
             nil))
      binding))

;;;###autoload
(defun emacs-keymap-key-binding (key &optional accept-default no-remap position)
  "Return the binding for KEY in the active keymap chain.
ACCEPT-DEFAULT — see `emacs-keymap-lookup-key'.
NO-REMAP non-nil returns the command without its [remap CMD] replacement.
POSITION — the buffer position used for
text-property / overlay slot resolution when
`emacs-keymap-chain-with-textprop' is non-nil."
  (let ((chain (emacs-keymap-active-maps-at position))
        (result nil))
    (catch 'found
      (dolist (km chain)
        (let ((b (emacs-keymap-lookup-key km key accept-default)))
          (when (and b (not (numberp b)))
            (setq result b)
            (throw 'found t)))))
    (when (and (consp result) (eq (car result) 'menu-item))
      (setq result (nth 2 result)))
    (if no-remap result (emacs-keymap--remapped result chain))))

;;;###autoload
(defun emacs-keymap-map-keymap (function keymap)
  "Call FUNCTION for every binding in KEYMAP.
FUNCTION is called with two args: KEY (= integer or symbol) and
BINDING.  Walks the parent chain too (= matches Emacs full-recursion
behaviour).  Returns nil."
  (unless (emacs-keymap-keymapp keymap)
    (signal 'emacs-keymap-not-keymap (list keymap)))
  (dolist (e (cdr keymap))
    (cond
     ((emacs-char-table-p e)
      ;; full-keymap char-table slot — visit the ASCII range only, to
      ;; mirror the legacy traversal (supra-ASCII range defaults such as
      ;; isearch's catch-all are not surfaced as bindings).
      (let ((vec (emacs-char-table-ascii-vector e)))
        (dotimes (i (length vec))
          (let ((b (aref vec i)))
            (when b (funcall function i b))))))
     ((and (consp e) (eq (car e) t) (vectorp (cdr e)))
      ;; legacy full-keymap slot
      (let ((vec (cdr e)))
        (dotimes (i (length vec))
          (let ((b (aref vec i)))
            (when b (funcall function i b))))))
     ((and (consp e) (eq (car e) :emacs-keymap-parent))
      ;; parent — descend
      (emacs-keymap-map-keymap function (cdr e)))
     ((and (consp e) (eq (car e) 'keymap))
      ;; embedded keymap of a composition (keymap.c map_keymap)
      (emacs-keymap-map-keymap function e))
     ((and (consp e) (not (stringp e)))
      (funcall function (car e) (cdr e)))))
  nil)

(defvar emacs-keymap--where-is-results nil
  "Dynamic accumulator for `emacs-keymap-where-is-internal'.")

;;;###autoload
(defun emacs-keymap-where-is-internal (definition &optional keymap firstonly noindirect no-remap)
  "Return list of key sequences that invoke DEFINITION in KEYMAP.
KEYMAP defaults to the current chain (`emacs-keymap-chain-at').
FIRSTONLY non-nil = return only the first match (as a vector list of one).
NOINDIRECT, NO-REMAP — accepted for arity compatibility (= no-op,
indirect / remap features deferred per non-goal)."
  (ignore noindirect no-remap)
  (let ((maps (cond
               ((null keymap) (emacs-keymap-chain-at))
               ((listp keymap)
                ;; A keymap is itself a list, so distinguish.
                (if (eq (car-safe keymap) 'keymap)
                    (list keymap)
                  keymap))
               (t (list keymap))))
        (emacs-keymap--where-is-results '()))
    (catch 'first-found
      (dolist (km maps)
        (when (emacs-keymap-keymapp km)
          (emacs-keymap--walk-collect km definition '() firstonly))))
    (nreverse emacs-keymap--where-is-results)))

(defun emacs-keymap--walk-collect (km target prefix firstonly)
  "Walk KM accumulating into dynamic var `emacs-keymap--where-is-results'."
  (emacs-keymap-map-keymap
   (lambda (k binding)
     (let ((seq (append prefix (list k))))
       (cond
        ((eq binding target)
         (push (vconcat seq) emacs-keymap--where-is-results)
         (when firstonly
           (throw 'first-found (vconcat seq))))
        ((and (emacs-keymap-keymapp binding)
              ;; avoid infinite recursion on parent self-reference
              (not (member binding prefix)))
         (emacs-keymap--walk-collect binding target seq firstonly)))))
   km))

;;;###autoload
(defun emacs-keymap-substitute-key-definition (olddef newdef keymap &optional oldmap prefix)
  "Replace OLDDEF with NEWDEF for any keys in KEYMAP currently defined as OLDDEF.
OLDMAP and PREFIX accepted for arity compatibility.  When OLDMAP is
non-nil, scan OLDMAP instead of KEYMAP for the search but install in
KEYMAP — matches Emacs precedent."
  (ignore prefix)
  (let ((source (or oldmap keymap)))
    (unless (emacs-keymap-keymapp keymap)
      (signal 'emacs-keymap-not-keymap (list keymap)))
    (unless (emacs-keymap-keymapp source)
      (signal 'emacs-keymap-not-keymap (list source)))
    (emacs-keymap--substitute-walk source keymap olddef newdef '())))

(defun emacs-keymap--substitute-walk (source dest olddef newdef prefix)
  "Walk SOURCE, installing NEWDEF in DEST for every binding matching OLDDEF."
  (emacs-keymap-map-keymap
   (lambda (k binding)
     (let ((seq (append prefix (list k))))
       (cond
        ((eq binding olddef)
         (emacs-keymap-define-key dest (vconcat seq) newdef))
        ((and (emacs-keymap-keymapp binding)
              (not (member binding prefix)))
         (emacs-keymap--substitute-walk binding dest olddef newdef seq)))))
   source))

(defun emacs-keymap--describe-modifier (mods)
  "Return prefix string for MODS list.
Each MOD is one of: control, meta, shift, super, hyper, alt."
  (mapconcat
   (lambda (m)
     (pcase m
       ('control "C-")
       ('meta    "M-")
       ('shift   "S-")
       ('super   "s-")
       ('hyper   "H-")
       ('alt     "A-")
       (_ "")))
   mods ""))

(defun emacs-keymap--describe-element (e)
  "Return human-readable string for one key element E (char or symbol)."
  (cond
   ((integerp e)
    (let* ((mods '())
           (base e))
      (when (/= 0 (logand base ?\C-\^@))
        (push 'control mods)
        (setq base (logxor base ?\C-\^@)))
      (when (and (>= base ?A) (<= base ?Z) (memq 'control mods))
        ;; canonicalize C-A -> C-a
        (setq base (+ base 32)))
      (concat (emacs-keymap--describe-modifier (nreverse mods))
              (cond
               ((= base ?\s) "SPC")
               ((= base ?\t) "TAB")
               ((= base ?\n) "LFD")
               ((= base ?\r) "RET")
               ((= base ?\e) "ESC")
               ((= base 127) "DEL")
               ((and (>= base 0) (<= base 31))
                (format "C-%c" (+ base 96)))
               (t (string base))))))
   ((symbolp e) (symbol-name e))
   (t (format "%S" e))))

;;;###autoload
(defun emacs-keymap-key-description (keys &optional prefix)
  "Return a pretty string describing KEYS (string, vector, or list).
PREFIX, if non-nil, is prepended (also normalized)."
  (let* ((all (append (and prefix (emacs-keymap--key-seq->list prefix))
                      (emacs-keymap--key-seq->list keys)))
         (parts (mapcar #'emacs-keymap--describe-element all)))
    (mapconcat #'identity parts " ")))

;;; E. minimal command-loop scaffolding

(defvar emacs-keymap--this-command-keys (vector)
  "Vector of keys consumed in the current command invocation.")

(defvar emacs-keymap--read-event-fn nil
  "Function with no args returning the next key event (= integer/symbol).
nil = pull from `emacs-keymap--input-queue' (FIFO).
emacs-minibuffer / Phase 9b event-loop will install their own fn.")

(defvar emacs-keymap--input-queue nil
  "FIFO of pending key events used by the default reader.")

(defun emacs-keymap--default-read-event ()
  "Pop one event from `emacs-keymap--input-queue', or signal an error."
  (if emacs-keymap--input-queue
      (pop emacs-keymap--input-queue)
    (signal 'emacs-keymap-error (list "no event available"))))

;;;###autoload
(defun emacs-keymap-this-command-keys ()
  "Return the keys consumed by the most recent read-key-sequence call.
Returns a string when every element is a character, else a vector."
  (let ((v emacs-keymap--this-command-keys))
    (if (cl-every #'characterp (append v nil))
        (concat v)
      v)))

;;;###autoload
(defun emacs-keymap-this-command-keys-vector ()
  "Return the keys consumed by the most recent read-key-sequence call.
Always returns a vector."
  emacs-keymap--this-command-keys)

;;;###autoload
(defun emacs-keymap-read-key-sequence (prompt &optional _continue _dont-downcase _can-return-switch _cmd-loop)
  "Read a key sequence using the active keymap chain.
PROMPT is shown as the menu prompt (printed via `message' so ERT can
ignore it).  Subsequent args are arity-compat no-ops.

Returns the key sequence (vector) once a non-prefix binding is reached
or no further keys can be consumed.  This is the Phase 1 / ERT-friendly
reader; Phase 9b event-loop will replace `emacs-keymap--read-event-fn'
to plug into a real event source."
  (when prompt (message "%s" prompt))
  (let ((reader (or emacs-keymap--read-event-fn
                    #'emacs-keymap--default-read-event))
        (consumed (vector))
        (done nil))
    (while (not done)
      (let* ((ev (funcall reader))
             (next (vconcat consumed (vector ev)))
             (b (emacs-keymap-key-binding next)))
        (setq consumed next)
        (cond
         ((null b) (setq done t))
         ((emacs-keymap-keymapp b) ) ; prefix — keep reading
         (t (setq done t)))))
    (setq emacs-keymap--this-command-keys consumed)
    consumed))

;;; G. newer kbd-style API  (9 APIs, Phase 1 §4.4)
;;
;; Host Emacs delegates parsing of "C-x C-f" and similar kbd-style
;; strings to upstream `keymap.el'.  Standalone NeLisp uses the small
;; fallback below instead: the upstream file is regexp-heavy and stalls
;; during bootstrap before the full regex/keymap stack is available.

(when (and (boundp 'emacs-version)
           (not (or (fboundp 'nl-write-file)
                    (fboundp 'nelisp--write-stdout-bytes))))
  (require 'keymap))

(defun emacs-keymap--standalone-bare-function-key-p (word)
  "Return non-nil when WORD is a bare kbd function-key token."
  (let ((index 0)
        (length-word (length word))
        (ok (> (length word) 1)))
    (while (and ok (< index length-word))
      (let ((ch (aref word index)))
        (setq ok
              (if (= index 0)
                  (or (and (>= ch ?A) (<= ch ?Z))
                      (and (>= ch ?a) (<= ch ?z)))
                (or (and (>= ch ?A) (<= ch ?Z))
                    (and (>= ch ?a) (<= ch ?z))
                    (and (>= ch ?0) (<= ch ?9))
                    (= ch ?-)))))
      (setq index (1+ index)))
    ok))

;; T102: `emacs-keymap--standalone-key-token' used to accumulate each
;; modifier's contribution to `bits' with a char-literal constant --
;; `?\A-\0', `?\C-\0', `?\H-\0', `?\M-\0', `?\S-\0', `?\s-\0' -- written
;; directly in this file's own source.  The standalone NeLisp reader's
;; character-literal decoder only special-cases the `\C-'/`\M-' modifier
;; prefixes; `\A-'/`\H-'/`\S-'/`\s-' fall through to its plain-escape
;; table (`\s' there means SPC, matching GNU's *unprefixed* `?\s'), so
;; NeLisp silently misread this file's own constants: `?\A-\0' came back
;; as plain `?A' (65), `?\H-\0' as `?H' (72), `?\S-\0' as `?S' (83),
;; `?\s-\0' as SPC (32), and even `?\C-\0'/`?\M-\0' (whose prefixes NeLisp
;; does special-case) came back wrong -- 28 and 134217776 (`(+ (expt 2 27)
;; ?0)', i.e. `\0' misread as the digit \"0\" instead of NUL) instead of
;; GNU's 67108864 / 134217728.  That corruption, not a logic bug in the
;; bit-accumulation algorithm below, is why `(kbd "s-a")' / `(kbd "H-a")'
;; / `(kbd "A-a")' / `(kbd "S-a")' returned wrong vectors while `(kbd
;; "C-a")' happened to work.  Fix: name the six modifier-bit values GNU
;; Emacs 31.1 actually uses (`src/dispnew.c'/`lisp.h' `CHAR_ALT' etc.,
;; confirmed against host `(logand ?\A-\0 ...)' byte-for-byte) as plain
;; decimal `defconst's instead of char literals, so this file's own
;; correctness no longer depends on the very reader gap it works around
;; for user key strings.
(defconst emacs-keymap--alt-modifier-bit #x0400000
  "GNU Emacs's Alt (`A-') modifier bit -- `(lsh 1 22)', 4194304.")
(defconst emacs-keymap--super-modifier-bit #x0800000
  "GNU Emacs's Super (`s-') modifier bit -- `(lsh 1 23)', 8388608.")
(defconst emacs-keymap--hyper-modifier-bit #x1000000
  "GNU Emacs's Hyper (`H-') modifier bit -- `(lsh 1 24)', 16777216.")
(defconst emacs-keymap--shift-modifier-bit #x2000000
  "GNU Emacs's Shift (`S-') modifier bit -- `(lsh 1 25)', 33554432.")
(defconst emacs-keymap--control-modifier-bit #x4000000
  "GNU Emacs's Control (`C-') modifier bit -- `(lsh 1 26)', 67108864.
Only used for control chars this substrate's ASCII-range folding below
does not cover (e.g. combined with another modifier, or a function-key
symbol); a bare `C-<ascii-letter>'/`C-@'..`C-_' folds into the low bits
instead, matching GNU.")
(defconst emacs-keymap--meta-modifier-bit #x8000000
  "GNU Emacs's Meta (`M-') modifier bit -- `(lsh 1 27)', 134217728.")

(defvar emacs-keymap--standalone-key-strict nil
  "Non-nil while `emacs-keymap--standalone-key-valid-p' parses a key string.
Strict mode keeps bare words as function-key symbols so validity checks
reject them the way GNU `key-valid-p' does.")

(defun emacs-keymap--standalone-key-token (token)
  "Parse one kbd-style TOKEN for the standalone NeLisp fallback.
Symbolic results (angle-bracket names and bare function-key names)
reuse the exact modifier prefix text consumed below, in the order it
was written, instead of rebuilding it from the `bits' sum -- GNU does
not canonicalize modifier order for these event symbols (`kbd \"M-C-<f1>\"'
and `kbd \"C-M-<f1>\"' are two distinct symbols, `M-C-f1' and `C-M-f1'),
and collapsing a combined prefix like \"C-M-\" down to a single bit
silently dropped every modifier but one (found via Doc 49 T49 host-vs-
standalone `key-parse' parity sweep: `kbd \"C-M-<up>\"' returned `[up]'
instead of `[C-M-up]')."
  (let ((bits 0)
        (prefix "")
        (ctrl nil)
        (done nil))
    (while (not done)
      (cond
       ((and (>= (length token) 2)
             (equal (substring token 0 2) "A-"))
        (setq bits (+ bits emacs-keymap--alt-modifier-bit)
              prefix (concat prefix "A-")
              token (substring token 2)))
       ((and (>= (length token) 2)
             (equal (substring token 0 2) "C-"))
        (setq bits (+ bits emacs-keymap--control-modifier-bit)
              ctrl t
              prefix (concat prefix "C-")
              token (substring token 2)))
       ((and (>= (length token) 2)
             (equal (substring token 0 2) "H-"))
        (setq bits (+ bits emacs-keymap--hyper-modifier-bit)
              prefix (concat prefix "H-")
              token (substring token 2)))
       ((and (>= (length token) 2)
             (equal (substring token 0 2) "M-"))
        (setq bits (+ bits emacs-keymap--meta-modifier-bit)
              prefix (concat prefix "M-")
              token (substring token 2)))
       ((and (>= (length token) 2)
             (equal (substring token 0 2) "S-"))
        (setq bits (+ bits emacs-keymap--shift-modifier-bit)
              prefix (concat prefix "S-")
              token (substring token 2)))
       ((and (>= (length token) 2)
             (equal (substring token 0 2) "s-"))
        (setq bits (+ bits emacs-keymap--super-modifier-bit)
              prefix (concat prefix "s-")
              token (substring token 2)))
       (t (setq done t))))
    (cond
     ((and (> (length token) 2)
           (equal (substring token 0 1) "<")
           (equal (substring token (- (length token) 1)) ">"))
      (intern (concat prefix (substring token 1 (- (length token) 1)))))
     ((equal token "NUL") (+ bits 0))
     ((equal token "RET") (+ bits ?\r))
     ((equal token "LFD") (+ bits ?\n))
     ((equal token "TAB") (+ bits ?\t))
     ((equal token "ESC") (+ bits ?\e))
     ((equal token "SPC") (+ bits ?\s))
     ((equal token "DEL") (+ bits 127))
     ;; GNU `key-parse' reads a modifier-free bare word such as "bar" or "f10"
     ;; as its characters (host Emacs 31.1: (key-parse "f10") is [102 49 48]);
     ;; only the strict `key-valid-p' check treats it as a function-key name.
     ((and (> (length token) 1)
           (not emacs-keymap--standalone-key-strict)
           (= bits 0)
           (equal prefix "")
           (emacs-keymap--standalone-bare-function-key-p token))
      (append token nil))
     ((and (> (length token) 1)
           (emacs-keymap--standalone-bare-function-key-p token))
      (intern (concat prefix token)))
     ((= (length token) 1)
      (let ((ch (aref token 0)))
        (if ctrl
            (cond
             ((and (>= ch ?a) (<= ch ?z))
              (+ (- bits emacs-keymap--control-modifier-bit) (- ch ?a -1)))
             ((and (>= ch ?@) (<= ch ?_))
              (+ (- bits emacs-keymap--control-modifier-bit) (- ch ?@)))
             (t (+ bits ch)))
          (+ bits ch))))
     ;; A token without modifiers may contain several literal characters.
     ;; Keep named function keys above as one event, while expanding runs
     ;; such as "]]" into the sequence expected by `key-parse'.
     ((and (= bits 0)
           (equal prefix "")
           (> (length token) 1)
           (let ((first (aref token 0)))
             (not (or (and (>= first ?A) (<= first ?Z))
                      (and (>= first ?a) (<= first ?z))
                      (and (>= first ?0) (<= first ?9))
                      (= first ?-)))))
      (let ((index 0)
            (events nil))
        (while (< index (length token))
          (setq events (cons (aref token index) events)
                index (1+ index)))
        (nreverse events)))
     (t
     (signal 'emacs-keymap-bad-key (list token))))))

(defun emacs-keymap--standalone-key-tokens (keys)
  "Split kbd-style KEYS on runs of literal spaces.
This parser is intentionally independent of `split-string': the standalone
bootstrap may expose a reduced regexp-backed implementation whose explicit
separator path retains empty fields.  Empty fields between key tokens are
separators in Emacs key syntax, not key events."
  (let ((index 0)
        (length-keys (length keys))
        (tokens nil))
    (while (< index length-keys)
      (while (and (< index length-keys)
                  (= (aref keys index) 32))
        (setq index (1+ index)))
      (let ((start index))
        (while (and (< index length-keys)
                    (/= (aref keys index) 32))
          (setq index (1+ index)))
        (when (< start index)
          (setq tokens (cons (substring keys start index) tokens)))))
    (nreverse tokens)))

(defun emacs-keymap--standalone-key-parse (keys)
  "Parse common kbd-style KEYS without relying on regexp features."
  (unless (and (stringp keys) (> (length keys) 0))
    (signal 'emacs-keymap-bad-key (list keys)))
  (let ((tokens (emacs-keymap--standalone-key-tokens keys))
        events)
    (unless tokens
      (signal 'emacs-keymap-bad-key (list keys)))
    (dolist (token tokens)
      (let ((parsed (emacs-keymap--standalone-key-token token)))
        (if (listp parsed)
            (dolist (event parsed)
              (push event events))
          (push parsed events))))
    (vconcat (nreverse events))))

(defun emacs-keymap--standalone-key-valid-p (keys)
  "Return non-nil when the standalone fallback can parse KEYS."
  (condition-case nil
      (let ((emacs-keymap--standalone-key-strict t))
        (emacs-keymap--standalone-key-parse keys)
        t)
    (error nil)))

(defun emacs-keymap--defvar-keymap-build (base parent suppress defs)
  "Build the keymap value for the `defvar-keymap' fallback.
BASE is the :keymap argument (an existing map to add to) or nil.
PARENT/SUPPRESS are the evaluated :parent/:suppress arguments.  DEFS
is the flat, already-evaluated (KEY DEF ...) list.  A KEY the
standalone parser cannot handle is skipped -- narrowing the old
drop-EVERYTHING fallback (which returned an always-empty keymap and
silently killed every keybinding of every vendor mode map defined via
`defvar-keymap': log-edit-mode-map, git-commit-mode-map, ...;
Doc 33 SS9 D2, measured 2026-08-14) down to just the genuinely
unparseable pair (e.g. \"<remap> <foo>\"), which was the original
motivation for dropping."
  (let ((map (or base (emacs-keymap-make-sparse-keymap))))
    (when suppress
      (suppress-keymap map (eq suppress 'nodigits)))
    (when parent
      (emacs-keymap-set-keymap-parent map parent))
    (while defs
      (let ((key (car defs))
            (def (car (cdr defs))))
        (setq defs (cdr (cdr defs)))
        (unless (eq key :menu)
          (condition-case nil
              (keymap-set map key def)
            (error nil)))))
    map))

;; GNU keymap.el's API (`key-parse', `kbd', `keymap-set', `define-keymap',
;; `defvar-keymap', ...) is staged verbatim in the native image; the
;; standalone fallbacks that used to replace it here are gone.

(defun emacs-keymap-key-parse (keys)
  "Convert KEYS, a kbd-style string, to an internal key vector.
Thin delegate to upstream `key-parse' under host Emacs.  Standalone
NeLisp calls the local `emacs-keymap--standalone-key-parse' fallback
directly instead of going through the unprefixed `key-parse' symbol,
because `emacs-keymap-builtins.el' may (re)install `key-parse' as an
alias to this very function; delegating through that symbol would
make the call recurse into itself forever."
  (if (or (fboundp 'nl-write-file)
          (fboundp 'nelisp--write-stdout-bytes)
          (not (boundp 'emacs-version)))
      (emacs-keymap--standalone-key-parse keys)
    (key-parse keys)))

;;;###autoload
(defun emacs-keymap-key-valid-p (keys)
  "Return non-nil iff KEYS is a valid kbd-style key description.
This is GNU's `key-valid-p' from keymap.el; the local parser only answers
where keymap.el is not loaded."
  (if (fboundp 'key-valid-p)
      (key-valid-p keys)
    (emacs-keymap--standalone-key-valid-p keys)))

;;;###autoload
(defun emacs-keymap-keymap-set (keymap key def)
  "Bind KEY (a kbd-style string) to DEF in KEYMAP.
Signals if KEY is not a valid kbd-style description.  When DEF is a
string it is treated as a key sequence and parsed via `key-parse'."
  (unless (key-valid-p key)
    (signal 'emacs-keymap-bad-key (list key)))
  (let ((d (if (stringp def)
               (progn (unless (key-valid-p def)
                        (signal 'emacs-keymap-bad-key (list def)))
                      (key-parse def))
             def)))
    (emacs-keymap-define-key keymap (key-parse key) d)
    d))

;;;###autoload
(defun emacs-keymap-keymap-lookup (keymap key &optional accept-default
                                          _no-remap _position)
  "Look up KEY (a kbd-style string) in KEYMAP.
ACCEPT-DEFAULT is forwarded to `emacs-keymap-lookup-key'.  _NO-REMAP
and _POSITION are accepted for ABI compatibility but ignored in
Phase 1 (= remap / position-aware lookup is Phase 9b scope)."
  (unless (key-valid-p key)
    (signal 'emacs-keymap-bad-key (list key)))
  (emacs-keymap-lookup-key keymap (key-parse key) accept-default))

;;;###autoload
(defun emacs-keymap-keymap-unset (keymap key &optional _remove)
  "Remove the binding for KEY (a kbd-style string) in KEYMAP.
_REMOVE is accepted for ABI compatibility but ignored — Phase 1
always sets the binding to nil rather than splicing the entry out
of the alist."
  (unless (key-valid-p key)
    (signal 'emacs-keymap-bad-key (list key)))
  (emacs-keymap-define-key keymap (key-parse key) nil))

;;;###autoload
(defun emacs-keymap-keymap-global-set (key command)
  "Bind KEY (kbd-style) to COMMAND in the current global map."
  (emacs-keymap-keymap-set (emacs-keymap-current-global-map) key command))

;;;###autoload
(defun emacs-keymap-keymap-local-set (key command)
  "Bind KEY (kbd-style) to COMMAND in the current local map.
Allocates a fresh sparse keymap and installs it via
`emacs-keymap-use-local-map' if no local map is in effect yet."
  (let ((local (emacs-keymap-current-local-map)))
    (unless local
      (setq local (emacs-keymap-make-sparse-keymap))
      (emacs-keymap-use-local-map local))
    (emacs-keymap-keymap-set local key command)))

;;;###autoload
(defun emacs-keymap-keymap-global-unset (key &optional remove)
  "Remove KEY's binding from the current global map.
REMOVE is forwarded to `emacs-keymap-keymap-unset'."
  (emacs-keymap-keymap-unset (emacs-keymap-current-global-map) key remove))

;;;###autoload
(defun emacs-keymap-keymap-local-unset (key &optional remove)
  "Remove KEY's binding from the current local map.
A no-op when no local map is in effect.  REMOVE is forwarded to
`emacs-keymap-keymap-unset'."
  (let ((local (emacs-keymap-current-local-map)))
    (when local
      (emacs-keymap-keymap-unset local key remove))))

(provide 'emacs-keymap)
;;; emacs-keymap.el ends here
