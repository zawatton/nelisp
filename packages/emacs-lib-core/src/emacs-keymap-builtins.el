;;; emacs-keymap-builtins.el --- Unprefixed keymap.c builtin bridges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Phase 11.C'' — Layer 2.
;;
;; Bridges the Emacs C-core *unprefixed* keymap builtins (= `make-keymap',
;; `define-key', `lookup-key', `key-binding', ...) to the existing
;; `emacs-keymap-*' prefixed implementations in `emacs-keymap.el',
;; mirroring the Phase 11.B' `emacs-search-builtins.el' pattern.
;;
;; Why this exists: until Phase 11.C'' the unprefixed names lived as
;; nil-stubs inside `emacs-stub.el', which meant standalone NeLisp
;; (= ANVIL_MODULE_FILES path) silently lost real keybinding behaviour
;; even though `emacs-keymap.el' had a working implementation.  The
;; bridge wires the two so callers using either spelling get the same
;; result.
;;
;; Loading inside a host Emacs is a cheap no-op (= host's C builtins
;; win).  Standalone NeLisp deliberately overwrites the earlier
;; `emacs-stub.el' no-op shims.
;;
;; Bridgeable today (= covered by `emacs-keymap.el'):
;;
;;   - `make-keymap' / `make-sparse-keymap' / `keymapp' / `copy-keymap'
;;   - `define-key' (including optional REMOVE)
;;   - `define-key-after'
;;   - `suppress-keymap'
;;   - `lookup-key' / `key-binding'
;;   - `set-keymap-parent' / `keymap-parent'
;;   - `current-global-map' / `current-local-map'
;;   - `use-global-map' / `use-local-map'
;;   - `where-is-internal'
;;   - `keymap-set' / `keymap-lookup' / `keymap-unset'
;;   - `keymap-global-set' / `keymap-local-set'
;;   - `keymap-global-unset' / `keymap-local-unset'
;;   - `global-set-key' / `local-set-key'
;;   - `global-unset-key' / `local-unset-key'
;;   - `key-parse' / `key-valid-p'
;;   - batch-compatible `easymenu.el' menu keymap construction and mutation
;;
;; Phase 11.C'' also deletes the duplicate stubs that this file
;; supersedes from `emacs-stub.el' (= same load-order shadowing risk
;; that Phase 11.A' / 11.B' fixed for buffer / search).

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- keymap primitives use the nemacs keymap representation.
;;; Code:

(require 'emacs-list)
(require 'emacs-keymap)

(defun emacs-keymap-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed by this bridge.
The NeLisp reader binds `emacs-version', so detect the standalone path
by the NeLisp-only `nl-write-file' primitive; otherwise the unprefixed
keymap builtins (`make-keymap', `define-key', ...) silently stay as the
`emacs-stub-bulk.el' nil-stubs in standalone."
  (or (fboundp 'nl-write-file)
      (fboundp 'nelisp--write-stdout-bytes)
      (get symbol 'emacs-stub-bulk)
      (not (boundp 'emacs-version))
      (not (fboundp symbol))))

(when (emacs-keymap-builtins--install-function-p 'event-modifiers)
  ;; The boot bundle loads that unit's byte code further on; requiring it here
  ;; would load the source first, and its guarded functions would stay so.
  (unless (or (fboundp 'internal-event-symbol-parse-modifiers)
              (boundp 'nelisp-bootstrap-bytecode-directory))
    (require 'emacs-cc-census-buffer-w202))
  (defun event-modifiers (event)
    "Return a list of symbols representing the modifier keys in event EVENT.
  The elements of the list may include `meta', `control',
  `shift', `hyper', `super', `alt', `click', `double', `triple', `drag',
  and `down'.
  EVENT may be an event or an event type.  If EVENT is a symbol
  that has never been used in an event that has been read as input
  in the current Emacs session, then this function may fail to include
  the `click' modifier."
    (declare (side-effect-free t))
    (unless (stringp event)
      (let ((type event))
        (if (listp type)
  	  (setq type (car type)))
        (if (symbolp type)
            ;; Don't read event-symbol-elements directly since we're not
            ;; sure the symbol has already been parsed.
  	  (cdr (internal-event-symbol-parse-modifiers type))
          (let ((list nil)
  	      (char (logand type (lognot (logior ?\M-\0 ?\C-\0 ?\S-\0
  					         ?\H-\0 ?\s-\0 ?\A-\0)))))
  	  (if (not (zerop (logand type ?\M-\0)))
  	      (push 'meta list))
  	  (if (or (not (zerop (logand type ?\C-\0)))
  		  (< char 32))
  	      (push 'control list))
  	  (if (or (not (zerop (logand type ?\S-\0)))
  		  (/= char (downcase char)))
  	      (push 'shift list))
  	  (or (zerop (logand type ?\H-\0))
  	      (push 'hyper list))
  	  (or (zerop (logand type ?\s-\0))
  	      (push 'super list))
  	  (or (zerop (logand type ?\A-\0))
  	      (push 'alt list))
  	  list))))))
(when (emacs-keymap-builtins--install-function-p 'event-basic-type)
  (unless (or (fboundp 'internal-event-symbol-parse-modifiers)
              (boundp 'nelisp-bootstrap-bytecode-directory))
    (require 'emacs-cc-census-buffer-w202))
  (defun event-basic-type (event)
    "Return the basic type of the given event (all modifiers removed).
  The value is a printing character (not upper case) or a symbol.
  EVENT may be an event or an event type.  If EVENT is a symbol
  that has never been used in an event that has been read as input
  in the current Emacs session, then this function may return nil."
    (declare (side-effect-free t))
    (unless (stringp event)
      (if (consp event)
          (setq event (car event)))
      (if (symbolp event)
          ;; Nothing here parses symbols as they are defined, so
          ;; parse on demand instead of reading the property.
          (car (internal-event-symbol-parse-modifiers event))
        (let* ((base (logand event (1- ?\A-\0)))
  	     (uncontrolled (if (< base 32) (logior base 64) base)))
          ;; There are some numbers that are invalid characters and
          ;; cause `downcase' to get an error.
          (condition-case ()
  	    (downcase uncontrolled)
  	  (error uncontrolled)))))))

(unless (boundp 'overriding-local-map)
  (defvar overriding-local-map emacs-keymap-overriding-local-map))

(unless (boundp 'overriding-terminal-local-map)
  (defvar overriding-terminal-local-map
    emacs-keymap-overriding-terminal-local-map))

(unless (boundp 'minor-mode-overriding-map-alist)
  (defvar minor-mode-overriding-map-alist
    emacs-keymap-minor-mode-overriding-map-alist))

(unless (boundp 'minor-mode-map-alist)
  (defvar minor-mode-map-alist emacs-keymap-minor-mode-map-alist))

(unless (boundp 'emulation-mode-map-alists)
  (defvar emulation-mode-map-alists
    emacs-keymap-emulation-mode-map-alists))

(unless (boundp 'prefix-help-command)
  (defvar prefix-help-command 'describe-prefix-bindings
    "Command used to describe the bindings following a prefix key."))

(defun emacs-keymap-builtins--require-keymap (object &optional strict)
  "Resolve OBJECT as a keymap, signaling GNU's argument error otherwise."
  (if (and (consp object) (eq (car object) 'keymap))
      object
    (or (emacs-keymap--get-keymap object (and strict 'strict))
        (signal 'wrong-type-argument (list 'keymapp object)))))

(defun emacs-keymap-builtins--key-events (key &optional allow-range)
  "Validate KEY and expand meta characters into ESC prefix events."
  (unless (or (stringp key) (vectorp key))
    (signal 'wrong-type-argument (list 'arrayp key)))
  (let ((size (length key))
        (unibyte (and (stringp key) (not (multibyte-string-p key))))
        (meta (if (and (integerp meta-prefix-char)
                       (/= 0 (logand meta-prefix-char #x8000000)))
                  27
                meta-prefix-char))
        events)
    (when (and (= size 1) (vectorp key) (stringp (aref key 0)))
      (let ((description (aref key 0)))
        (unless (fboundp 'key-valid-p)
          (error "`key-valid-p' is not defined, so this syntax can't be used: %s"
                 key))
        (when (key-valid-p description)
          (setq key (key-parse description) size (length key)
                unibyte (and (stringp key) (not (multibyte-string-p key))))
          (when (= size 0)
            (error "Invalid `key-parse' syntax: %S" description)))))
    (dotimes (i size)
      (let ((event (aref key i)))
        (cond
         ((and unibyte (>= event 128))
          (setq event (logior (- event 128) #x8000000)))
         ((consp event)
          ;; keymap.c order: a list such as (?a) or (control ?a) is an
          ;; event description, and only another cons is a (FROM . TO) range.
          (cond
           ((and (fboundp 'nelisp--event-lucid-list-p)
                 (nelisp--event-lucid-list-p event))
            (setq event (event-convert-list event)))
           ((and allow-range (characterp (car event)))
            (unless (characterp (cdr event))
              (signal 'wrong-type-argument (list 'characterp (cdr event)))))
           (t (setq event (car event))))))
        (unless (or (integerp event) (symbolp event) (stringp event)
                    (and allow-range (consp event)))
          (signal 'wrong-type-argument (list 'stringp event)))
        (when (and (integerp event) (/= 0 (logand event #x8000000)))
          (push meta events)
          (setq event (logand event (lognot #x8000000))))
        (push event events)))
    (nreverse events)))

(defun emacs-keymap-builtins--single-event (key)
  "Return KEY's event if it is a one-element vector needing no decoding."
  (when (and (vectorp key) (= (length key) 1))
    (let ((event (aref key 0)))
      (when (or (symbolp event)
                (and (integerp event) (= 0 (logand event 134217728))))
        event))))

(defun emacs-keymap-builtins--own-binding (keymap event)
  "Return KEYMAP's own binding cell for EVENT, preserving explicit nil."
  (let* ((tail (cdr keymap))
         (first (and (consp tail) (car tail))))
    (or (and (consp first) (eq (car first) event)
             (not (memq event '(keymap :emacs-keymap-parent t)))
             first)
        (let ((value (and (characterp event) (not (consp first))
                          (emacs-char-table-p first)
                          (emacs-char-table-ref first event))))
          (and value (cons event value)))
        (let* ((state (emacs-keymap--tail-state keymap event t))
               (slot (car state))
               (cell (cdr state)))
          (or cell
              (and slot (emacs-keymap--slot-char-p event slot)
                   (let ((value (emacs-keymap--slot-ref slot event)))
                     (and (or value (and (vectorp slot)
                                         (not (emacs-char-table-p slot))))
                          (cons event value))))
              ;; `make-composed-keymap' component maps are direct tail
              ;; elements.  GNU's transient maps use this shape when they
              ;; layer a temporary keymap over an existing override.
              (let ((tail (cdr keymap)) composed)
                (while (and (consp tail) (not composed))
                  (let ((entry (car tail)))
                    (when (and (emacs-keymap-keymapp entry)
                               (not (eq entry keymap)))
                      (setq composed
                            (emacs-keymap-builtins--binding entry event))))
                  (setq tail (cdr tail)))
                composed))))))

(defun emacs-keymap-builtins--compose-with-parent (cell keymap event)
  "Compose CELL's prefix map with PARENT's binding for EVENT, if both are maps.
keymap.c access_keymap_1: a prefix bound in a keymap and in its parent
reads as (keymap SUBMAP . PARENT-SUBMAP), so the parent's longer
sequences stay reachable."
  (let* ((own (and cell (emacs-keymap-builtins--key-definition (cdr cell) t)))
         (submap (and own (emacs-keymap--get-keymap own)))
         (parent (and submap (emacs-keymap-keymap-parent keymap)))
         (parent-cell (and parent (emacs-keymap-builtins--binding parent event)))
         (parent-def (and parent-cell
                          (emacs-keymap-builtins--key-definition
                           (cdr parent-cell) t)))
         (parent-submap (and parent-def (emacs-keymap--get-keymap parent-def))))
    (if (and parent-submap (not (eq parent-submap submap)))
        (cons (car cell) (cons 'keymap (cons submap parent-submap)))
      cell)))

(defun emacs-keymap-builtins--embedded-maps (keymap)
  "Return the keymaps embedded as elements in KEYMAP's own part.
A composition (keymap SUBMAP ... . PARENT) keeps bindings in them."
  (let ((tail (cdr-safe keymap)) maps)
    (while (and (consp tail) (not (eq (car tail) 'keymap)))
      (let ((entry (car tail)))
        (when (and (consp entry) (eq (car entry) 'keymap))
          (push entry maps)))
      (setq tail (cdr tail)))
    (nreverse maps)))

(defun emacs-keymap-builtins--binding (keymap event)
  "Return a binding cell for EVENT, including an explicitly nil binding."
  (let ((cell (emacs-keymap-builtins--own-binding keymap event)))
    (unless cell
      ;; keymap.c access_keymap_1 searches embedded keymaps in order.
      (let ((maps (emacs-keymap-builtins--embedded-maps keymap)))
        (while (and maps (not cell))
          (setq cell (emacs-keymap-builtins--binding (car maps) event)
                maps (cdr maps)))))
    (if cell
        (emacs-keymap-builtins--compose-with-parent cell keymap event)
      (let ((parent (emacs-keymap-keymap-parent keymap)))
        (and parent (emacs-keymap-builtins--binding parent event))))))

(defun emacs-keymap-builtins--key-definition (binding &optional resolve-filters)
  "Extract BINDING's menu definition, evaluating filters for actual lookups.
Reverse enumeration leaves RESOLVE-FILTERS nil, as GNU get_keyelt does."
  (while (and (consp binding)
              (or (stringp (car binding))
                  (and (eq (car binding) 'menu-item) (consp (cdr binding)))))
    (if (stringp (car binding))
        (setq binding (cdr binding))
      (let* ((item (cddr binding))
             (filter (and resolve-filters (consp item)
                          (plist-member (cdr item) :filter))))
        (setq binding (if (consp item) (car item) item))
        (when filter
          (setq binding
                (condition-case nil
                    (funcall (cadr filter) binding)
                  (error nil)))))))
  (unless (eq binding t) binding))

(defun emacs-keymap-builtins--store-binding (keymap event def remove)
  "Store DEF for EVENT in KEYMAP, or delete its own binding for REMOVE."
  ;; Keep the mutation bookkeeping in the pinned scalar store.
  (when emacs-keymap--where-is-cache
    (setq emacs-keymap--where-is-cache nil))
  (setq emacs-keymap-mutation-epoch (1+ emacs-keymap-mutation-epoch))
  ;; GNU copies the leading cons of a menu definition before storing it.
  (when (and (consp def)
             (or (eq (car def) 'menu-item) (stringp (car def))))
    (setq def (cons (car def) (cdr def))))
  (let* ((tail (cdr keymap))
         (first (and (consp tail) (car tail))))
    (cond
     ((eq event 'keymap)
      (error "`keymap' is reserved for embedded parent maps"))
     ((and (consp first) (eq (car first) event)
           (not (eq event :emacs-keymap-parent))
           (not (and (eq event t) (vectorp (cdr first)))))
      (if remove
          (setcdr keymap (cdr tail))
        (unless (eq (cdr first) def)
          (setcdr first def))))
     ((and (null tail) (fixnump event))
      (unless remove
        (setcdr keymap (list (cons event def)))))
     ((consp event)
      (emacs-keymap-builtins--store-range keymap event def remove))
     ((and first (not (consp first)) (characterp event)
           (emacs-char-table-p first))
      (emacs-keymap--slot-set first event (unless remove (or def t))))
     (t
      (emacs-keymap-builtins--store-alist keymap tail event def remove))))
  def)

(defun emacs-keymap-builtins--store-alist (keymap tail event def remove)
  "Scan KEYMAP's TAIL and update or remove its first binding for EVENT."
  (let ((previous keymap)
        (anchor keymap)
        (character (characterp event))
        (string-event (stringp event))
        stored)
    ;; Fresh sparse maps typically have a long run of ordinary bindings.
    ;; Stop at any entry that can affect the insertion point or inheritance.
    (unless string-event
      (let (head)
        (while (and (consp tail)
                    (setq head (car-safe (car tail)))
                    (not (eq head event))
                    (or (integerp head)
                        (and (not (eq head 'keymap))
                             (not (eq head :emacs-keymap-parent))
                             (not (eq head t)))))
          (setq previous tail tail (cdr tail)))))
    ;; Like store_in_keymap, stop at the first applicable binding and
    ;; keep the last table in front of any newly inserted alist entry.
    (while (and (consp tail) (not stored))
      (let ((entry (car tail)))
        (cond
         ((consp entry)
          (let ((head (car entry)))
            (cond
             ((eq head 'keymap)
              ;; A lookup can return a temporary composition. Mutate
              ;; its first component, which owns the actual binding.
              (setq tail entry anchor entry))
             ((eq head :emacs-keymap-parent)
              (setq tail nil))
             ((and (eq head t) (vectorp (cdr entry)))
              (when (and character (< event (length (cdr entry))))
                (aset (cdr entry) event (unless remove def))
                (setq stored t))
              (setq anchor tail))
             ((or (eq head event) (and string-event (equal head event)))
              (if remove
                  (setcdr previous (cdr tail))
                (setcdr entry def))
              (setq stored t)))))
         ((eq entry 'keymap)
          (setq tail nil))
         ((vectorp entry)
          (when (and character (< event (length entry)))
            (aset entry event def)
            (setq stored t))
          (setq anchor tail))
         ((emacs-char-table-p entry)
          (when character
            ;; Nil permits inheritance. An explicit nil definition
            ;; is stored as t in a char table.
            (emacs-keymap--slot-set entry event (unless remove (or def t)))
            (setq stored t))
          (setq anchor tail))))
      (when tail
        (setq previous tail tail (cdr tail))))
    (unless (or stored remove)
      (setcdr anchor (cons (cons event def) (cdr anchor))))))

(defun emacs-keymap-builtins--store-range (keymap range def remove)
  "Set or remove RANGE in KEYMAP."
  (let ((tail (cdr keymap))
        (previous keymap)
        (anchor keymap)
        (from (car range))
        (to (cdr range)))
    (catch 'stored
      (while (consp tail)
        (let ((entry (car tail)))
          (cond
           ((or (eq entry 'keymap) (eq (car-safe entry) :emacs-keymap-parent))
            (setq tail nil))
           ((and (consp entry) (eq (car entry) 'keymap))
            (setq tail (cdr entry) anchor entry previous entry))
           ((emacs-char-table-p entry)
            (set-char-table-range entry range (unless remove (or def t)))
            (throw 'stored def))
           ((or (vectorp entry) (and (eq (car-safe entry) t) (vectorp (cdr entry))))
            (let* ((vector (if (vectorp entry) entry (cdr entry)))
                   (last (min to (1- (length vector))))
                   (character from))
              (while (<= character last)
                (aset vector character (if remove nil def))
                (setq character (1+ character)))
              (when (= last to) (throw 'stored def)))
            (setq anchor tail previous tail tail (cdr tail)))
           ((consp entry)
            (cond
             ((and (characterp (car entry)) (<= from (car entry) to))
              (if remove
                  (setcdr previous (cdr tail))
                (setcdr entry def)
                (setq previous tail))
              (when (= from to) (throw 'stored def)))
             (t (setq previous tail)))
            (setq tail (cdr tail)))
           (t (setq previous tail tail (cdr tail))))))
      (unless remove
        (let ((table (emacs-char-table-make 'keymap)))
          (set-char-table-range table range (or def t))
          (setcdr anchor (cons table (cdr anchor))))))))

(defun emacs-keymap-builtins--define-key (keymap key def &optional remove)
  "Define KEY as DEF in KEYMAP, or remove its own binding for REMOVE."
  (unless (and (consp keymap) (eq (car keymap) 'keymap))
    (setq keymap (emacs-keymap-builtins--require-keymap keymap)))
  (let* ((vector-key (vectorp key))
         (size (and (or vector-key (stringp key)) (length key)))
         (event (and (eq size 1) (aref key 0))))
    (cond
     ((and event
           (if vector-key
               (or (symbolp event)
                   (and (integerp event) (= 0 (logand event #x8000000))))
             (< event 128)))
      (emacs-keymap-builtins--store-binding keymap event def remove))
     ((eq size 2)
      (let ((first (aref key 0))
            (second (aref key 1)))
        ;; ASCII characters have the same event representation in vectors
        ;; and strings.  Other string characters still need the decoder,
        ;; which distinguishes unibyte Meta bytes from multibyte characters.
        (if (if vector-key
                (and (characterp first) (characterp second))
              (and (< first 128) (< second 128)))
            (let* ((tail (cdr keymap))
                   (cell (and (consp tail) (car tail)))
                   (prefix (and (consp cell) (eq (car cell) first) (cdr cell))))
              ;; The first sparse entry already names the prefix map.
              ;; The general walk handles inherited and menu prefixes.
              (if (and (consp prefix) (eq (car prefix) 'keymap))
                  (emacs-keymap-builtins--store-binding prefix second def remove)
                (emacs-keymap-builtins--define-events
                 keymap key (list first second) def remove)))
          (emacs-keymap-builtins--define-events
           keymap key
           (if (and (eq first 'remap) (symbolp second))
               (list first second)
             (emacs-keymap-builtins--key-events key t))
           def remove))))
     (t (emacs-keymap-builtins--define-events
         keymap key (emacs-keymap-builtins--key-events key t) def remove)))))

(defun emacs-keymap-builtins--define-events (keymap key keys def remove)
  "Install decoded KEYS from KEY in KEYMAP."
  (let ((events keys))
    (when keys
      (while (cdr keys)
        (let* ((event (car keys))
               (own (emacs-keymap-builtins--own-binding keymap event))
               (binding (and own
                             (emacs-keymap-builtins--key-definition (cdr own))))
               (submap (cond
                        ((and (consp binding) (eq (car binding) 'keymap)) binding)
                        (binding (emacs-keymap--get-keymap binding)))))
          ;; A child may shadow an inherited command with a new prefix.
          ;; Only its own non-prefix binding makes the sequence invalid.
          (when (and own binding (not submap))
            (let* ((size (1+ (- (length events) (length keys))))
                   (prefix (make-vector size nil))
                   (index 0))
              (while (< index size)
                (aset prefix index (car events))
                (setq index (1+ index) events (cdr events)))
              (error "Key sequence %s starts with non-prefix key %s"
                     (key-description key) (key-description prefix))))
          ;; Fdefine_key uses access_keymap with NOINHERIT and creates a
          ;; plain sparse prefix. Lookup composes it with the current
          ;; inherited prefix, even if the parent binding later changes.
          (unless submap
            (setq submap (emacs-keymap-make-sparse-keymap))
            (emacs-keymap-builtins--store-binding keymap event submap nil))
          (setq keymap submap keys (cdr keys))))
      (emacs-keymap-builtins--store-binding keymap (car keys) def remove))))

(defvar emacs-keymap-builtins--unbound (make-symbol "unbound-key")
  "Sentinel for a missing entry in a keymap lookup.")

(defun emacs-keymap-builtins--symbol-lookup-tail (tail event)
  "Skip entries that cannot bind EVENT in a lookup without defaults."
  (let (entry head)
    (while (and (consp tail)
                (progn
                  (setq entry (car tail))
                  (if (consp entry)
                      (progn
                        (setq head (car entry))
                        (and (not (eq head event))
                             (not (eq head 'keymap))
                             (not (eq head :emacs-keymap-parent))))
                    (or (not (symbolp entry)) (null entry)))))
      (setq tail (cdr tail))))
  tail)

(defun emacs-keymap-builtins--access-keymap (map event accept-default)
  "Find EVENT in MAP's live spine, composing matching prefixes.
EVENT is already decoded.  ACCEPT-DEFAULT enables the t binding."
  (let ((tail (if (eq (car-safe map) 'keymap) (cdr map) map))
        (character (characterp event))
        (absent emacs-keymap-builtins--unbound)
        (result emacs-keymap-builtins--unbound)
        (default emacs-keymap-builtins--unbound)
        prefix prefix-tail done entry head parent value resolved submap)
    (when (and (symbolp event) (not accept-default))
      (setq tail (emacs-keymap-builtins--symbol-lookup-tail tail event)))
    (while (and tail (not done))
      (setq entry (car-safe tail)
            head (car-safe entry)
            parent (cond ((eq entry 'keymap) tail)
                         ((eq head :emacs-keymap-parent) (cdr entry))
                         ((symbolp tail) (emacs-keymap--get-keymap tail)))
            value absent resolved nil)
      (cond
       (parent
        (unless (null result)
          (setq value (emacs-keymap-builtins--access-keymap
                       parent event accept-default)
                resolved t))
        (setq done t))
       ((not (consp tail)) (setq done t))
       ((eq head 'keymap)
        (setq value (emacs-keymap-builtins--access-keymap
                     entry event accept-default)
              resolved t))
       ((and (symbolp entry) entry)
        (setq submap (emacs-keymap--get-keymap entry))
        (when submap
          (setq value (emacs-keymap-builtins--access-keymap
                       submap event accept-default)
                resolved t)))
       ((consp entry)
        (cond
         ((and (eq head t) (vectorp (cdr entry)))
          (when (and character (< event (length (cdr entry))))
            (setq value (aref (cdr entry) event))))
         ((eq head event) (setq value (cdr entry)))
         ((and accept-default (eq head t))
          (setq default (cdr entry) accept-default nil))))
       ((and character (emacs-char-table-p entry))
        (setq value (or (emacs-char-table-ref entry event) absent)))
       ((and character (vectorp entry) (< event (length entry)))
        (setq value (aref entry event))))
      (unless (eq value absent)
        (unless resolved
          (setq value (emacs-keymap-builtins--key-definition value t)))
        (setq submap (if (consp value)
                         (and (eq (car value) 'keymap) value)
                       (and (symbolp value) value
                            (emacs-keymap--get-keymap value))))
        (cond
         (submap
          (if prefix
              (if parent
                  (progn
                    (unless prefix-tail
                      (setq prefix-tail (cons prefix nil)
                            result (cons 'keymap prefix-tail)))
                    (setcdr prefix-tail submap))
                (let ((cell (list submap)))
                  (if prefix-tail
                      (setcdr prefix-tail cell)
                    (setq result (cons 'keymap (cons prefix cell))))
                  (setq prefix-tail cell)))
            (setq result value prefix submap)))
         (t
          (unless prefix (setq result value))
          (when value (setq done t)))))
      (setq tail (cdr-safe tail)))
    (if (and (eq result absent) (not (eq default absent)))
        (emacs-keymap-builtins--key-definition default t)
      result)))

(defun emacs-keymap-builtins--lookup-key (keymap key &optional accept-default)
  "Look up KEY in KEYMAP, returning the consumed length for non-prefixes.
A menu-bar vector that has no binding is tried again with its symbols in
lower case, then with their spaces as dashes (Bug#50752)."
  (let ((found (emacs-keymap-builtins--lookup-key-1 keymap key accept-default)))
    (if (and (or (null found) (numberp found))
             (vectorp key) (> (length key) 0) (eq (aref key 0) 'menu-bar))
        (emacs-keymap-builtins--lookup-menu-key keymap key accept-default found)
      found)))

(defun emacs-keymap-builtins--plain-menu-item-p (item)
  "Non-nil if ITEM of a menu key has no other spelling.
That is, it is no symbol, or an interned one whose name is ASCII without
capital letters and spaces.  The caller binds `case-fold-search' to nil."
  (or (not (symbolp item))
      (and (not (string-match-p "[^!-@[-~]" (symbol-name item)))
           (eq (intern-soft (symbol-name item)) item))))

(defun emacs-keymap-builtins--menu-key-symbols (key function)
  "Return KEY with FUNCTION applied to the name of each symbol in it.
FUNCTION changes only capital letters, spaces and non-ASCII characters."
  (let ((case-fold-search nil) (new (copy-sequence key)) (i (length key)))
    (while (> i 0)
      (setq i (1- i))
      (let ((item (aref key i)))
        (unless (emacs-keymap-builtins--plain-menu-item-p item)
          (aset new i (intern (funcall function (symbol-name item)))))))
    new))

(defun emacs-keymap-builtins--lower-menu-name (name)
  "NAME in lower case by the Unicode property `lowercase'."
  (if (not (multibyte-string-p name))
      (downcase name)
    (concat (mapcar (lambda (char)
                      (or (get-char-code-property char 'lowercase) char))
                    name))))

(defun emacs-keymap-builtins--undash-menu-name (name)
  "NAME with dashes for its spaces."
  (string-replace " " "-" name))

(defun emacs-keymap-builtins--plain-menu-key-p (key count)
  "Non-nil if none of the first COUNT items of KEY has another spelling."
  (let ((case-fold-search nil) (i (min count (length key))) (plain t))
    (while (and plain (> i 0))
      (setq i (1- i)
            plain (emacs-keymap-builtins--plain-menu-item-p (aref key i))))
    plain))

(defun emacs-keymap-builtins--lookup-menu-key (keymap key accept-default found)
  "Look up the menu KEY in KEYMAP by its older spellings, else return FOUND.
keymap.c Flookup_key: first by the Unicode lower case, then by that of the
current case table; Turkish downcases `I' differently."
  (if (and (eq (downcase ?I) ?i)
           ;; A number is where the lookup stopped: every spelling stops
           ;; there when the items up to it have one spelling.
           ;; `substitute-key-definition' asks this for every menu item of
           ;; the global map.
           (emacs-keymap-builtins--plain-menu-key-p
            key (or found (length key))))
      found
    (let (;; (SPELLING . RESULT), so that no spelling is looked up twice.
          (tried (list (cons key found)))
          (folds nil) (spaced nil) (ascii t) (i (length key)) done)
      (while (> i 0)
        (setq i (1- i))
        (let ((item (aref key i)))
          (when (symbolp item)
            (let ((name (symbol-name item)))
              (when (string-search " " name) (setq spaced t))
              (unless (= (string-bytes name) (length name)) (setq ascii nil))))))
      ;; For ASCII names both foldings are `downcase' under the usual table.
      (setq folds (if (and ascii (eq (downcase ?I) ?i)) '(downcase)
                    '(emacs-keymap-builtins--lower-menu-name downcase)))
      (while (and folds (not done))
        (let* ((candidate (emacs-keymap-builtins--menu-key-symbols
                           key (pop folds)))
               (dash spaced))
          (while (and candidate (not done))
            (let ((hit (assoc candidate tried)))
              (unless hit
                (setq hit (cons candidate (emacs-keymap-builtins--lookup-key-1
                                           keymap candidate accept-default))
                      tried (cons hit tried)))
              (setq found (cdr hit)
                    done (and found (not (numberp found)))))
            (setq candidate (and dash (emacs-keymap-builtins--menu-key-symbols
                                       candidate
                                       'emacs-keymap-builtins--undash-menu-name))
                  dash nil))))
      found)))

(defun emacs-keymap-builtins--lookup-key-1 (keymap key accept-default)
  "Look up KEY in KEYMAP as spelled; see `emacs-keymap-builtins--lookup-key'."
  (let ((event (emacs-keymap-builtins--single-event key)))
    (if (and event (consp keymap) (eq (car keymap) 'keymap))
        (let ((binding (emacs-keymap-builtins--access-keymap
                        keymap event accept-default)))
          (unless (eq binding emacs-keymap-builtins--unbound) binding))
      (emacs-keymap-builtins--lookup-sequence keymap key accept-default))))

(defun emacs-keymap-builtins--lookup-sequence (keymap key accept-default)
  "Look up KEY in KEYMAP, reading vector events as they are reached.
Menu filters can edit the remaining vector while a prefix is resolved."
  (let* ((map (if (listp keymap)
                  keymap
                (emacs-keymap-builtins--require-keymap keymap)))
         (size (and (vectorp key) (length key)))
         ;; A singleton string is a key description. A string in a
         ;; longer vector is a literal menu event.
         (stream (and size (not (and (= size 1) (stringp (aref key 0))))))
         (events (unless stream (emacs-keymap-builtins--key-events key)))
         (index 0)
         (consumed 0)
         (binding map)
         event)
    (while (or events (and stream (< index size)))
      (unless events
        (setq event (aref key index)
              index (1+ index))
        (unless (or (symbolp event) (stringp event)
                    (and (integerp event) (= 0 (logand event #x8000000))))
          (setq events (emacs-keymap-builtins--key-events (vector event)))))
      (when events (setq event (pop events)))
      (setq consumed (1+ consumed)
            binding (emacs-keymap-builtins--access-keymap map event accept-default))
      (when (or events (and stream (< index size)))
        (setq map (unless (eq binding emacs-keymap-builtins--unbound)
                    (emacs-keymap--get-keymap binding)))
        (unless map
          (setq binding consumed events nil stream nil))))
    (unless (eq binding emacs-keymap-builtins--unbound)
      binding)))

(defun emacs-keymap-builtins--describe-event (event)
  "Describe an integer, symbolic, string or composite key EVENT."
  (cond
   ((consp event)
    (cond
     ((and (integerp (car event)) (integerp (cdr event)))
      (concat (emacs-keymap-builtins--describe-event (car event)) ".."
              (emacs-keymap-builtins--describe-event (cdr event))))
     ((and (fboundp 'nelisp--event-lucid-list-p)
           (nelisp--event-lucid-list-p event))
      (emacs-keymap-builtins--describe-event (event-convert-list event)))
     (t (emacs-keymap-builtins--describe-event (car event)))))
   ((symbolp event)
    (let* ((name (symbol-name event))
           (index 0)
           (size (length name)))
      (while (and (< (+ index 3) size)
                  (= (aref name (1+ index)) ?-)
                  (memq (aref name index) '(?A ?C ?H ?M ?S ?s)))
        (setq index (+ index 2)))
      (if (= index 0)
          (concat "<" name ">")
        (concat (substring name 0 index) "<" (substring name index) ">"))))
   ((stringp event) event)
   ((integerp event)
    (let ((base (logand event #x3fffff))
          (modifiers (logand event #xfc00000)))
      ;; Control characters imply the control modifier, except named keys.
      (when (and (< base 32) (not (memq base '(13 27)))
                 (or (/= base 9) (/= 0 (logand modifiers #x8000000))))
        (setq modifiers (logior modifiers #x4000000)
              base (+ base (if (<= 1 base 26) 96 64))))
      (let ((name (cond ((= base 32) "SPC")
                        ((= base 9) "TAB")
                        ((= base 13) "RET")
                        ((= base 27) "ESC")
                        ((= base 127) "DEL")
                        (t (char-to-string base)))))
        (if (= modifiers 0) name
          (concat (unless (= 0 (logand modifiers #x0400000)) "A-")
                  (unless (= 0 (logand modifiers #x4000000)) "C-")
                  (unless (= 0 (logand modifiers #x1000000)) "H-")
                  (unless (= 0 (logand modifiers #x8000000)) "M-")
                  (unless (= 0 (logand modifiers #x2000000)) "S-")
                  (unless (= 0 (logand modifiers #x0800000)) "s-")
                  name)))))
   (t (error "KEY must be an integer, cons, symbol, or string"))))

(defun emacs-keymap-builtins--description-events (keys)
  "Validate KEYS and return its events, decoding unibyte meta characters."
  (unless (or (listp keys) (vectorp keys) (stringp keys))
    (signal 'wrong-type-argument (list 'sequencep keys)))
  ;; keymap.c measures a list first, which names GNU's cell of a cycle.
  (when (consp keys) (length keys))
  (let ((events (append keys nil)))
    (when (and (stringp keys) (not (multibyte-string-p keys)))
      (setq events (mapcar (lambda (event)
                            (if (>= event 128)
                                (logior (- event 128) 134217728)
                              event))
                          events)))
    events))

;;;; --- constructors ----------------------------------------------------

(when (emacs-keymap-builtins--install-function-p 'make-keymap)
  (defalias 'make-keymap #'emacs-keymap-make-keymap))

(when (emacs-keymap-builtins--install-function-p 'make-sparse-keymap)
  (defalias 'make-sparse-keymap #'emacs-keymap-make-sparse-keymap))

;; `keymapp' is the prelude's GNU keymap.c port (prefix symbols count).

(when (emacs-keymap-builtins--install-function-p 'copy-keymap)
  (defun copy-keymap (keymap)
    "Return an independent copy of KEYMAP and its direct subkeymaps."
    (emacs-keymap-copy-keymap
     (emacs-keymap-builtins--require-keymap keymap))))

;;;; --- mutation --------------------------------------------------------

(when (emacs-keymap-builtins--install-function-p 'define-key)
  (defalias 'define-key #'emacs-keymap-builtins--define-key))

(defun emacs-keymap-builtins--define-key-after (keymap key def &optional after)
  "In KEYMAP, define KEY as DEF after event AFTER, and return nil."
  (unless (keymapp keymap)
    (signal 'wrong-type-argument (list 'keymapp keymap)))
  (emacs-keymap-define-key-after keymap key def after)
  nil)

(when (emacs-keymap-builtins--install-function-p 'define-key-after)
  (defalias 'define-key-after #'emacs-keymap-builtins--define-key-after))

;; GNU 31.1's `woman-dired-define-keys' passes the result of
;; `(lookup-key dired-mode-map [menu-bar immediate])' here.  Keep the
;; public entry point on the keymap substrate so its empty-menu handling
;; applies even when a host or earlier bootstrap stub already defined it.
(when (or (fboundp 'nl-write-file)
          (fboundp 'nelisp--write-stdout-bytes))
  (defalias 'define-key-after #'emacs-keymap-builtins--define-key-after))

(when (emacs-keymap-builtins--install-function-p 'set-keymap-parent)
  (defun set-keymap-parent (keymap parent)
    "Set KEYMAP's parent to PARENT, a keymap or nil, and return PARENT.
Resolve keymap-valued function symbols and reject cyclic inheritance."
    (setq keymap (emacs-keymap-builtins--require-keymap keymap))
    (when parent
      (setq parent (emacs-keymap-builtins--require-keymap parent)))
    (let ((ancestor parent))
      (while ancestor
        (when (eq ancestor keymap)
          (error "Cyclic keymap inheritance"))
        (setq ancestor (emacs-keymap-keymap-parent ancestor))))
    (emacs-keymap-set-keymap-parent keymap parent)))

(when (emacs-keymap-builtins--install-function-p 'keymap-parent)
  (defun keymap-parent (keymap)
    "Return KEYMAP's parent keymap, or nil."
    (emacs-keymap-keymap-parent
     (emacs-keymap-builtins--require-keymap keymap))))

;;;; --- lookup ----------------------------------------------------------

(when (emacs-keymap-builtins--install-function-p 'lookup-key)
  (defalias 'lookup-key #'emacs-keymap-builtins--lookup-key))

(defun emacs-keymap-builtins--key-binding
    (key &optional accept-default no-remap position)
  "Return KEY's binding in the active keymaps (GNU keymap.c Fkey_binding).
Each active map is searched with the same lookup as `lookup-key', so a
prefix bound to a symbol (`Control-X-prefix') and char-table slots are
followed as in GNU.  POSITION may be a mouse position, whose clicked
string and window buffer supply the maps as in `current-active-maps'.
A command symbol is replaced by its remapping unless NO-REMAP is non-nil."
  (let ((chain (emacs-keymap-active-maps-at position))
        (result nil))
    (catch 'found
      (dolist (km chain)
        (let ((b (emacs-keymap-builtins--lookup-key km key accept-default)))
          (when (and b (not (numberp b)))
            (setq result b)
            (throw 'found t)))))
    (if no-remap result (emacs-keymap--remapped result chain))))

(when (emacs-keymap-builtins--install-function-p 'key-binding)
  (defalias 'key-binding #'emacs-keymap-builtins--key-binding))
(when (emacs-keymap-builtins--install-function-p 'key-description)
  (defun key-description (keys &optional prefix)
    "Return a pretty description of KEYS, preceded by PREFIX."
    (if (and (not prefix) (vectorp keys) (= (length keys) 1))
        (copy-sequence (emacs-keymap-builtins--describe-event (aref keys 0)))
      (let ((events (append (emacs-keymap-builtins--description-events prefix)
                            (emacs-keymap-builtins--description-events keys)))
            pending parts)
        (dolist (event events)
          (cond
           ((eq event meta-prefix-char)
            (when pending
              (push (emacs-keymap-builtins--describe-event event) parts))
            (setq pending t))
           (t
            (when pending
              (if (and (integerp event) (= 0 (logand event #x8000000)))
                  (setq event (logior event #x8000000))
                (push (emacs-keymap-builtins--describe-event meta-prefix-char)
                      parts))
              (setq pending nil))
            (push (emacs-keymap-builtins--describe-event event) parts))))
        (when pending
          (push (emacs-keymap-builtins--describe-event meta-prefix-char) parts))
        (mapconcat #'identity (nreverse parts) " ")))))

(defvar nelisp-keymap-builtins--key-description-implementation
  (symbol-function 'key-description))

(when (emacs-keymap-builtins--install-function-p 'key-description)
  (defun key-description (&rest arguments)
    "Return a pretty description of KEYS, optionally preceded by PREFIX."
    (unless (<= 1 (length arguments) 2)
      (signal 'wrong-number-of-arguments
              (list 'key-description (length arguments))))
    (apply nelisp-keymap-builtins--key-description-implementation arguments)))

;; GNU keymap.el's `kbd', `key-parse', `key-valid-p', `keymap-set',
;; `keymap-lookup', `keymap-unset' and the global/local set/unset commands
;; are staged verbatim in the native image; they are not replaced here.

;;;; --- global / local map ----------------------------------------------

(unless (boundp 'menu-bar-separator)
  (defvar menu-bar-separator '(menu-item "--")
    "Standard menu separator item for standalone menu keymaps."))

(unless (boundp 'menu-bar-options-menu)
  (defvar menu-bar-options-menu
    (let ((map (emacs-keymap-make-sparse-keymap "Options")))
      (emacs-keymap-define-key map [line-wrapping]
                               (emacs-keymap-make-sparse-keymap "Line Wrapping"))
      map)
    "Standalone `Options' menu keymap used by batch menu mutators."))

(unless (boundp 'help-map)
  (defvar help-map (emacs-keymap-make-sparse-keymap)
    "Standard help prefix keymap for standalone NeLisp."))

;; GNU bindings.el's `search-map' (M-s prefix); isearch.el binds into it at
;; load time (`isearch-forward-word' etc.).
(unless (boundp 'search-map)
  (defvar search-map
    (let ((map (emacs-keymap-make-sparse-keymap)))
      (emacs-keymap-define-key map "o" 'occur)
      (emacs-keymap-define-key map (kbd "M-w") 'eww-search-words)
      (emacs-keymap-define-key map "hr" 'highlight-regexp)
      (emacs-keymap-define-key map "hp" 'highlight-phrase)
      (emacs-keymap-define-key map "hl" 'highlight-lines-matching-regexp)
      (emacs-keymap-define-key map "h." 'highlight-symbol-at-point)
      (emacs-keymap-define-key map "hu" 'unhighlight-regexp)
      (emacs-keymap-define-key map "hf" 'hi-lock-find-patterns)
      (emacs-keymap-define-key map "hw" 'hi-lock-write-interactive-patterns)
      map)
    "Keymap for search related commands."))

;; `minibuffer-local-map' is normally supplied by the preloaded GNU
;; minibuffer implementation.  The standalone bootstrap has only the
;; nil-valued stub, while packages loaded from user init (notably
;; `evil-surround') copy this map before the late vendor-preload bridge runs.
;; Keep the existing real map when one is present, but turn the standalone
;; nil placeholder into the empty keymap that the preloaded runtime promises.
(when (fboundp 'nl-ffi-call)
  (defvar minibuffer-local-map nil
    "Base keymap for active minibuffer input."))
(unless (emacs-keymap-keymapp minibuffer-local-map)
  (setq minibuffer-local-map (emacs-keymap-make-sparse-keymap)))

(defun emacs-keymap-builtins--migrate-bootstrap-events (keymap)
  "Canonicalize legacy one-event vector cells in bootstrap KEYMAP.
Keep an existing event binding, including an explicit nil, in preference
to its legacy spelling.  This handoff is idempotent."
  ;; Early bootstrap maps stored single-event sequences as sparse keys.
  ;; GNU map-keymap consumers require event keys rather than vectors.
  (dolist (cell (copy-sequence (cdr keymap)))
    (when (and (consp cell) (vectorp (car cell))
               (= (length (car cell)) 1)
               (or (integerp (aref (car cell) 0))
                   (symbolp (aref (car cell) 0))))
      (let ((event (aref (car cell) 0))
            (binding (cdr cell)))
        (setcdr keymap (delq cell (cdr keymap)))
        (unless (emacs-keymap-builtins--own-binding keymap event)
          (emacs-keymap-builtins--store-binding
           keymap event binding nil)))))
  keymap)


(when (emacs-keymap-builtins--install-function-p 'current-global-map)
  (defalias 'current-global-map #'emacs-keymap-current-global-map))

;; The standalone reader's `defvar-local' is only `defvar'.  Register the
;; substrate variable with the real buffer swap engine and a nil default.
(when (and (or (fboundp 'nl-write-file)
               (fboundp 'nelisp--write-stdout-bytes))
           (fboundp 'emacs-buffer-declare-per-buffer))
  (emacs-buffer-declare-per-buffer 'emacs-keymap-local-map nil))

(when (emacs-keymap-builtins--install-function-p 'current-local-map)
  (defalias 'current-local-map #'emacs-keymap-current-local-map))

(when (emacs-keymap-builtins--install-function-p 'use-global-map)
  (defun use-global-map (keymap)
    "Set the standalone NeLisp global keymap to KEYMAP."
    (setq keymap (emacs-keymap-builtins--require-keymap keymap))
    (emacs-keymap-use-global-map keymap)
    (when (boundp 'global-map)
      (setq global-map keymap))
    nil))

(when (emacs-keymap-builtins--install-function-p 'use-local-map)
  (defun use-local-map (keymap)
    "Install KEYMAP in the current buffer; nil removes its local map."
    (when keymap
      (setq keymap (emacs-keymap-builtins--require-keymap keymap)))
    (emacs-keymap-use-local-map keymap)))

;;;; --- reverse lookup --------------------------------------------------

(defvar where-is-preferred-modifier nil)

(defun emacs-keymap-builtins--where-is-menu-event-p (event)
  "Return non-nil for menu and mouse prefixes excluded from shortcuts."
  (when (symbolp event)
    ;; `event-basic-type' knows only symbols parsed before; this parses.
    (let ((base (car (internal-event-symbol-parse-modifiers event))))
      (memq base '(menu-bar tab-bar tool-bar tab-line header-line mode-line
                   mouse-1 mouse-2 mouse-3 mouse-4 mouse-5)))))

(defun emacs-keymap-builtins--where-is-append (prefix event)
  "Append EVENT to PREFIX, folding an ESC prefix into an integer Meta event."
  (let ((size (length prefix)))
    (cond
     ((= size 0)
      (vector (if (consp event) (cons (car event) (cdr event)) event)))
     ((and (integerp event) (eq (aref prefix (1- size)) meta-prefix-char))
      (let ((keys (copy-sequence prefix)))
        (aset keys (1- size) (logior event 134217728))
        keys))
     (t
      (let ((keys (make-vector (1+ size) nil)))
        (dotimes (i size)
          (aset keys i (aref prefix i)))
        (aset keys size (if (consp event) (cons (car event) (cdr event)) event))
        keys)))))

(defun emacs-keymap-builtins--where-is-visit (event raw state)
  "Record a reverse lookup match and queue any unseen prefix map."
  (let* ((binding (if (consp raw)
                      (emacs-keymap-builtins--key-definition raw)
                    raw))
         (candidate (if (aref state 4) raw binding))
         (index (aref state 6))
         (prefix (aref state 0)))
    (if index
        (puthash candidate
                 (cons (emacs-keymap-builtins--where-is-append prefix event)
                       (gethash candidate index))
                 index)
      (let ((definition (aref state 3)))
        (when (or (eq candidate definition)
                  (and (consp definition) (equal candidate definition)))
          (aset state 7 (cons (emacs-keymap-builtins--where-is-append prefix event)
                             (aref state 7))))))
    ;; Most symbol bindings name commands. Only chase aliases and keymap
    ;; autoloads when the first function cell could lead to a prefix.
    (let* ((cell (if (and binding (symbolp binding))
                     (symbol-function binding)
                   binding))
           (head (and (consp cell) (car cell)))
           (map (cond ((eq head 'keymap) cell)
                      ((and cell (or (and (eq head 'autoload)
                                          (eq (nth 4 cell) 'keymap))
                                     (symbolp cell)))
                       (emacs-keymap--get-keymap binding 'classify)))))
      (when (consp map)
        (let* ((seen (aref state 2))
               (queued (and seen (gethash event seen)))
               (ancestors (aref state 1)))
          (unless (or (memq map queued) (memq map ancestors)
                      (and (aref state 5) (= (length prefix) 0)
                           (emacs-keymap-builtins--where-is-menu-event-p event)))
            (unless seen
              (setq seen (make-hash-table :test 'equal))
              (aset state 2 seen))
            (puthash event (cons map queued) seen)
            (aset state 8
                  (cons (list (emacs-keymap-builtins--where-is-append prefix event)
                              map (cons map ancestors))
                        (aref state 8)))))))))

(defun emacs-keymap-builtins--where-is-scan (definition maps noindirect nomenus &optional index)
  "Gather keys for DEFINITION in MAPS, in prefix breadth-first order.
NOINDIRECT keeps raw menu definitions.  NOMENUS skips menu and mouse prefixes.
When INDEX is given, collect all candidates in that reverse binding index."
  ;; Prefix, ancestors, seen, lookup arguments, results, next level.
  (let ((state (vector nil nil nil definition noindirect nomenus index nil nil)))
    (dolist (root maps)
      (let ((level (list (list [] root (list root)))))
        (while level
          (aset state 8 nil)
          (dolist (node level)
            (aset state 0 (car node))
            (aset state 1 (nth 2 node))
            (aset state 2 nil)
            (emacs-keymap-builtins--where-is-map state (cadr node)))
          (setq level (nreverse (aref state 8))))))
    (nreverse (aref state 7))))

(defun emacs-keymap-builtins--where-is-candidates (definition maps noindirect nomenus)
  "Return DEFINITION's candidate sequences before checking shadowing."
  (if (and nomenus (not noindirect))
      (let* ((cache emacs-keymap--where-is-cache)
             (index (and cache (equal maps (aref cache 0)) (aref cache 1))))
        (unless index
          (setq cache (vector t (make-hash-table))
                index (aref cache 1)
                emacs-keymap--where-is-cache cache)
          ;; A mutation or recursive lookup can invalidate a pending fill.
          (unwind-protect
              (progn
                (emacs-keymap-builtins--where-is-scan nil maps nil t index)
                (aset cache 0 maps))
            (when (and (eq cache emacs-keymap--where-is-cache)
                       (eq (aref cache 0) t))
              (setq emacs-keymap--where-is-cache nil))))
        (reverse (gethash definition index)))
    (setq emacs-keymap--where-is-cache nil)
    (emacs-keymap-builtins--where-is-scan definition maps noindirect nomenus)))

(defun emacs-keymap-builtins--where-is-map (state keymap)
  "Visit the bindings in KEYMAP, including inherited entries."
  (emacs-keymap-builtins--map-walk nil keymap state))

(defun emacs-keymap-builtins--where-is-preference (keys preferred)
  "Return 2 for KEYS with PREFERRED, 1 for plain keys, or 0 otherwise."
  (let ((rank 1) (i 0))
    (while (and (> rank 0) (< i (length keys)))
      (let ((event (aref keys i)))
        (if (integerp event)
            (let ((modifiers (logand event 130023424)))
              (cond ((= modifiers preferred) (setq rank 2))
                    ((/= modifiers 0) (setq rank 0))))
          (setq rank 0)))
      (setq i (1+ i)))
    rank))

(defun emacs-keymap-builtins--where-is-shadow-lookup (maps keys remapped)
  "Resolve KEYS in MAPS, with command remapping when REMAPPED is non-nil."
  (let ((binding (lookup-key (if (cdr maps) maps (car maps)) keys)))
    (unless (natnump binding)
      (or (and remapped (command-remapping binding nil maps)) binding))))

(defun emacs-keymap-builtins--where-is-internal (definition &optional keymap firstonly noindirect no-remap)
  "Return the active key sequences for DEFINITION.
KEYMAP may be a list of maps, a keymap to search before the global map,
or nil to search the active maps.  FIRSTONLY requests one result.
The value `non-ascii' accepts any first result.  Other non-nil values
prefer ordinary bindings and exclude menu prefixes.  NOINDIRECT keeps
menu definitions intact.  NO-REMAP disables command remapping."
  (let* ((first (car-safe keymap))
         (maps (if (and (consp first) (eq (car first) 'keymap) (null (cdr keymap)))
                   (list first)
                 (mapcar #'emacs-keymap-builtins--require-keymap
                       (cond ((and (consp keymap) (keymapp first)) keymap)
                             ;; An explicit global map already includes the fallback.
                             ;; Scanning it twice only produces duplicate candidates.
                             (keymap (let ((global (current-global-map)))
                                       (if (eq keymap global) (list global)
                                         (list keymap global))))
                             (t (let ((overriding-local-map nil)
                                      (overriding-terminal-local-map nil)
                                      (emacs-keymap-overriding-local-map nil)
                                      (emacs-keymap-overriding-terminal-local-map nil))
                                  (current-active-maps)))))))
         (nomenus (and firstonly (not (eq firstonly 'non-ascii))))
         (preferred (or (cdr (assq where-is-preferred-modifier
                                   '((A . 4194304) (alt . 4194304)
                                     (s . 8388608) (super . 8388608)
                                     (H . 16777216) (hyper . 16777216)
                                     (S . 33554432) (shift . 33554432)
                                     (C . 67108864) (control . 67108864))))
                        0))
         (target (or (and (not no-remap)
                          (command-remapping definition nil maps))
                     definition))
         (advertised (and firstonly (symbolp target)
                          (get target :advertised-binding)))
         found ascii remappings)
    (catch 'binding
      (when advertised
        (while (consp advertised)
          (when (eq target (emacs-keymap-builtins--where-is-shadow-lookup
                           maps (car advertised) nil))
            (throw 'binding (car advertised)))
          (setq advertised (cdr advertised)))
        (when (and advertised
                   (eq target (emacs-keymap-builtins--where-is-shadow-lookup
                               maps advertised nil)))
          (throw 'binding advertised)))
      (let ((keys-list (emacs-keymap-builtins--where-is-candidates
                        target maps noindirect nomenus))
            remapped)
        (while (or keys-list (and (not remapped) remappings))
          (unless keys-list
            (setq keys-list remappings remapped t))
          (let ((keys (pop keys-list)))
            (when (equal target (emacs-keymap-builtins--where-is-shadow-lookup
                                 maps keys remapped))
              (let* ((size (length keys))
                     (first (aref keys 0)))
                (cond
                 ((and (not no-remap) (not remapped) (= size 2)
                       (eq first 'remap) (symbolp (aref keys 1)))
                  (setq remappings
                        (append (emacs-keymap-builtins--where-is-candidates
                                 (aref keys 1) maps noindirect nomenus)
                                remappings)))
                 (t
                  (when (stringp (aref keys (1- size)))
                    (setq keys (copy-sequence keys))
                    (aset keys (1- size) "(any string)"))
                  (when (eq firstonly 'non-ascii) (throw 'binding keys))
                  (when nomenus
                    (let ((rank (emacs-keymap-builtins--where-is-preference keys preferred)))
                      (when (= rank 2) (throw 'binding keys))
                      (when (and (> rank 0) (not ascii)) (setq ascii keys))))
                  (unless (or (and (= size 1) (symbolp first) (get first 'non-key-event))
                              (member keys found))
                    (push keys found)))))))))
      (setq found (nreverse found))
      (if firstonly (or ascii (car found)) found))))

(when (emacs-keymap-builtins--install-function-p 'where-is-internal)
  (defalias 'where-is-internal #'emacs-keymap-builtins--where-is-internal))

(defun emacs-keymap-builtins--substitute-command-keys (original &rest args)
  "`:around' advice of `substitute-command-keys'.
A call with a wrong number of ARGS goes to ORIGINAL, which signals
with its own arity."
  (if (< 0 (length args) 4)
      (apply #'emacs-keymap-builtins--substitute-command-keys-1 original args)
    (apply original args)))

(defun emacs-keymap-builtins--substitute-command-keys-1 (original string &optional no-face include-menus)
  "Substitute ordinary command references without visiting every character in a buffer.
Use GNU Help's formatter and key lookup.  Full map summaries and
documentation links use ORIGINAL."
  (if (or (not (stringp string))
          (= (length string) 0)
          (text-properties-at 0 string)
          (next-property-change 0 string)
          (and (boundp 'help-buffer-under-preparation) help-buffer-under-preparation)
          (string-search "\\{" string))
      (funcall original string no-face include-menus)
    (save-match-data
      (let ((style (text-quoting-style))
            (map overriding-local-map)
            (length (length string))
            (start 0) (position 0)
            chunks)
        (while (setq position (string-match "[\\`']" string position))
          (let* ((character (aref string position))
                 (next (1+ position))
                 (escape (and (= character ?\\) (< next length) (aref string next)))
                 (close (cond ((eq escape ?\[) "]")
                              ((eq escape ?<) ">")
                              ((eq escape ?\`) "'")))
                 (end (and close (string-search close string (+ position 2))))
                 (replacement
                  (cond
                   ((and end (eq escape ?\`))
                   (let ((keys (substring string (+ position 2) end)))
                     (when (or (key-valid-p keys)
                               (string-match-p "\\`mouse-[1-9]" keys)
                               (string-match-p "\\`M-x " keys))
                       (setq next (1+ end))
                       (if no-face keys
                         (propertize keys 'face 'help-key-binding
                                     'font-lock-face 'help-key-binding)))))
                  ((and end (eq escape ?<))
                    (let ((name (intern (substring string (+ position 2) end))))
                      (setq next (1+ end)
                            map (and (boundp name) (keymapp (symbol-value name))
                                     (symbol-value name)))
                      (if map ""
                        (concat "\nUses keymap " (substitute-quotes "`")
                                (symbol-name name) (substitute-quotes "'")
                                ", which is not currently defined.\n"))))
                   (end
                    (let* ((command (intern (substring string (+ position 2) end)))
                           (keys (or (where-is-internal command (and map (list map)) t)
                                     (and map (where-is-internal command map t)))))
                      (setq next (1+ end))
                      (if keys
                          (if no-face (key-description keys)
                            (propertize (key-description keys)
                                        'face 'help-key-binding
                                        'font-lock-face 'help-key-binding))
                        (let ((name (symbol-name command)))
                          (if no-face (concat "M-x " name)
                            (concat (propertize "M-x " 'font-lock-face 'help-key-binding
                                                'face 'help-key-binding)
                                    (propertize name 'font-lock-face 'help-key-binding
                                                'face 'help-key-binding)))))))
                   ((and (eq escape ?=) (< (1+ next) length))
                    (setq next (+ next 2))
                    (substring string (- next 1) next))
                   ((eq character ?\`)
                    (cond ((eq style 'curve) "‘") ((eq style 'straight) "'")))
                   ((and (eq character ?') (eq style 'curve)) "’"))))
            (when replacement
              (push (substring string start position) chunks)
              (push replacement chunks)
              (setq start next))
            (setq position next)))
        (if chunks
            (apply #'concat (nreverse (cons (substring string start) chunks)))
          string)))))

;;;; --- easymenu batch/keymap substrate --------------------------------

(defun emacs-keymap-builtins--easy-menu-install-p (symbol)
  "Return non-nil when SYMBOL should use the local easymenu substrate.
Host Emacs keeps its own `easymenu.el'.  Standalone NeLisp replaces the
old load-only stubs because Org mutates menu keymaps during mode setup."
  (or (fboundp 'nl-write-file)
      (fboundp 'nelisp--write-stdout-bytes)
      (not (boundp 'emacs-version))
      (not (fboundp symbol))))

(when (emacs-keymap-builtins--install-function-p 'keymap-prompt)
  (defalias 'keymap-prompt #'emacs-keymap-keymap-prompt))

(defun emacs-keymap-builtins--map-table-item (event value data)
  "Dispatch a character-table binding.  DATA holds the callback and scan state."
  (let ((key (if (consp event) (cons (car event) (cdr event)) event))
        (binding (unless (eq value t) value))
        (state (cdr data)))
    (if state
        (emacs-keymap-builtins--where-is-visit key binding state)
      (funcall (car data) key binding))))

(defun emacs-keymap-builtins--map-direct (function tail &optional state)
  "Visit direct bindings in TAIL and return the remaining parent spine.
With STATE, visit bindings for reverse lookup instead of calling FUNCTION."
  (let ((direct t))
    (while (and direct (consp tail))
      (let ((entry (car tail)))
        (cond
         ((consp entry)
          (let ((event (car entry)) (binding (cdr entry)))
            (if (or (eq event 'keymap) (eq event :emacs-keymap-parent))
                (setq direct nil)
              (when (eq binding t) (setq binding nil))
              (if state
                  (emacs-keymap-builtins--where-is-visit event binding state)
                (funcall function event binding)))))
         ((symbolp entry)
          (when (or (eq entry 'keymap) (emacs-keymap--get-keymap entry 'classify))
            (setq direct nil)))
         ;; Owned char-tables use tagged vectors in the standalone image.
         ((emacs-char-table-p entry)
          (emacs-char-table--map-keymap #'emacs-keymap-builtins--map-table-item
                                       entry (cons function state)))
         ((vectorp entry)
          (let ((index 0) (size (length entry)))
            (while (< index size)
              (let ((binding (aref entry index)))
                (when (eq binding t) (setq binding nil))
                (if state
                    (emacs-keymap-builtins--where-is-visit index binding state)
                  (funcall function index binding)))
              (setq index (1+ index)))))))
      ;; Read the next link after calling out, as map_keymap_internal does.
      (when direct (setq tail (cdr tail))))
    tail))

(defun emacs-keymap-builtins--map-keymap-internal (function keymap)
  "Visit KEYMAP's direct bindings and return its unprocessed parent."
  (let ((tail (emacs-keymap-builtins--map-direct
               function (cdr (emacs-keymap-builtins--require-keymap keymap t)))))
    (if (eq (car-safe (car-safe tail)) :emacs-keymap-parent)
        (cdar tail)
      tail)))

(defun emacs-keymap-builtins--map-walk (function map state)
  "Walk MAP and its parents.  STATE is non-nil for reverse lookup."
  (let ((tail (cdr map)))
    (while tail
      (setq tail (emacs-keymap-builtins--map-direct function tail state))
      (cond
       ((null tail) nil)
       ((eq (car-safe tail) 'keymap)
        (setq tail (cdr tail)))
       ((eq (car-safe (car-safe tail)) :emacs-keymap-parent)
        (let ((parent (emacs-keymap--get-keymap
                       (cdar tail) (if state 'classify 'strict))))
          (setq tail (and (consp parent) (cdr parent)))))
       ((consp tail)
        (let ((parent (emacs-keymap--get-keymap
                       (car tail) (if state 'classify 'strict))))
          (when (consp parent)
            (emacs-keymap-builtins--map-walk function parent state)))
        (setq tail (cdr tail)))
       (t
        (let ((parent (emacs-keymap--get-keymap
                       tail (if state 'classify 'strict))))
          (setq tail (and (consp parent) (cdr parent)))))))
    nil))

(defun emacs-keymap-builtins--map-keymap (function keymap &optional sort-first)
  "Call FUNCTION on the event bindings in KEYMAP, including its parents.
SORT-FIRST delegates event ordering to `map-keymap-sorted'."
  (if sort-first
      (map-keymap-sorted function keymap)
    (emacs-keymap-builtins--map-walk
     function
     (if (and (consp keymap) (eq (car keymap) 'keymap))
         keymap
       (emacs-keymap-builtins--require-keymap keymap t))
     nil)))

(when (emacs-keymap-builtins--install-function-p 'map-keymap)
  (defalias 'map-keymap #'emacs-keymap-builtins--map-keymap))

(when (emacs-keymap-builtins--install-function-p 'map-keymap-internal)
  (defalias 'map-keymap-internal #'emacs-keymap-builtins--map-keymap-internal))

(defun emacs-keymap-builtins--current-active-maps (&optional _olp position)
  "Return active keymaps at POSITION through the shared lookup path."
  (emacs-keymap-active-maps-at position))

(when (emacs-keymap-builtins--install-function-p 'current-active-maps)
  (defun current-active-maps (&optional olp position)
    "Return active keymaps for POSITION, including clicked string maps."
    (emacs-keymap-builtins--current-active-maps olp position)))

(unless (boundp 'easy-menu-button-prefix)
  (defvar easy-menu-button-prefix '((radio . :radio) (toggle . :toggle))
    "Known easymenu button styles."))

(unless (boundp 'easy-menu-converted-items-table)
  (defvar easy-menu-converted-items-table (make-hash-table :test 'equal)
    "Memo table for `easy-menu-convert-item'."))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-intern)
  (defun easy-menu-intern (s)
    "Return S interned when S is a string, otherwise S."
    (if (stringp s) (intern s) s)))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-always-true-p)
  (defun easy-menu-always-true-p (x)
    "Return non-nil if form X is statically true for easymenu."
    (and (consp x) (eq (car x) 'quote) (cadr x))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-convert-item)
  (defun easy-menu-convert-item (item)
    "Convert easymenu ITEM to a keymap binding cell.
This ports the upstream keymap representation used by batch mode setup.
Display-only popup effects are intentionally outside this substrate.

The upstream cache returns the memoized cell directly because its menu
builders do not mutate the returned binding tail.  This substrate feeds
the result into local keymap mutation helpers, so return a deep copy of
the memoized value and keep the cache as a template only."
    (let ((cached (gethash item easy-menu-converted-items-table)))
      (copy-tree
       (or (and (stringp item) (string-match-p "^-+$" item)
                (cons (make-symbol "nil") menu-bar-separator))
           cached
           (let* ((result
                   (cond
                    ((stringp item)
                     (let ((key (if (string-match-p "^-+$" item) nil (easy-menu-intern item))))
                       (cons key
                             (if (string-match-p "\\`-+\\'" item)
                                 menu-bar-separator
                               (list 'menu-item item nil :enable nil)))))
                    ((and (vectorp item) (>= (length item) 2))
                     (let* ((name (aref item 0))
                            (command (aref item 1))
                            (active (and (> (length item) 2) (aref item 2)))
                            (props nil)
                            (i 2))
                       ;; A keyword in slot 2 starts the property list; it is
                       ;; not the item active predicate.
                       (when (keywordp active) (setq active nil))
                       (while (< i (length item))
                         (let ((key (aref item i)))
                           (if (and (keywordp key) (< (1+ i) (length item)))
                               (let ((value (aref item (1+ i))))
                                 (pcase key
                                   ((or :active :enable)
                                    (setq active value))
                                   (:visible
                                    (unless (easy-menu-always-true-p value)
                                      (setq props (plist-put props :visible value))))
                                   (:included
                                    (unless (easy-menu-always-true-p value)
                                      (setq props (plist-put props :visible value))))
                                   (:help
                                    (setq props (plist-put props :help value)))
                                   (:keys
                                    (setq props (plist-put props :keys value)))
                                   (:key-sequence
                                    (setq props (plist-put props :key-sequence value)))
                                   (:style
                                    (let ((button (cdr (assq value easy-menu-button-prefix))))
                                      (when button
                                        (setq props (plist-put props :button button)))))
                                   (:selected
                                    (let ((button (plist-get props :button)))
                                      (when button
                                        (setq props
                                              (plist-put props :button
                                                         (cons button value)))))))
                                 (setq i (+ i 2)))
                             (setq i (1+ i)))))
                       (when (and active (not (easy-menu-always-true-p active)))
                         (setq props (plist-put props :enable active)))
                       (cons (easy-menu-intern name)
                             (append (list 'menu-item name command) props))))
                    ((keymapp item)
                     (let ((prompt (or (keymap-prompt item) "")))
                       (cons (easy-menu-intern prompt)
                             (list 'menu-item prompt item))))
                    ((and (consp item) (stringp (car item))
                          (keymapp (cdr item)))
                     (cons (easy-menu-intern (car item))
                           (list 'menu-item (car item) (cdr item))))
                    ((and (consp item) (stringp (car item)))
                     (let ((submenu (easy-menu-create-menu (car item) (cdr item))))
                       (cons (easy-menu-intern (car item))
                             (list 'menu-item (car item) submenu))))
                    (t
                     (error "Invalid menu item in easymenu")))))
             (puthash item result easy-menu-converted-items-table)
             result))))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-create-menu)
  (defun easy-menu-create-menu (menu-name menu-items)
    "Create MENU-NAME keymap from easymenu MENU-ITEMS.
This follows the upstream keymap shape for batch/session consumers; GUI
display filtering is preserved as properties but not invoked here."
    (let ((menu (make-sparse-keymap menu-name))
          props keyword arg)
      (while (and menu-items
                  (cdr menu-items)
                  (keywordp (setq keyword (car menu-items))))
        (setq arg (cadr menu-items)
              menu-items (cddr menu-items))
        (pcase keyword
          ((or :enable :active)
           (unless (easy-menu-always-true-p arg)
             (setq props (plist-put props :enable arg))))
          ((or :included :visible)
           (unless (easy-menu-always-true-p arg)
             (setq props (plist-put props :visible arg))))
          (:filter
           (setq props (plist-put props :filter arg)))
          (:label
           (setq props (plist-put props :label arg)))
          (:help
           (setq props (plist-put props :help arg)))))
      (if (plist-get props :filter)
          ;; GNU easymenu leaves filtered menu items unconverted so the
          ;; filter receives their source form when the menu is displayed.
          (setq menu menu-items)
        (dolist (item menu-items)
          (let ((converted (easy-menu-convert-item item)))
            (when (cdr converted)
              (define-key-after menu (vector (car converted)) (cdr converted))))))
      ;; Put runtime sparse-keymap prompts where GNU keymap inspection exposes them.
      (let ((prompt (and (keymapp menu) (consp menu)
                         (fboundp (intern "keymap-prompt"))
                         (funcall (symbol-function (intern "keymap-prompt")) menu))))
        (when (and prompt (not (equal (cadr menu) prompt)))
          (setq menu
                (cons (intern "keymap")
                      (cons prompt
                            (funcall (symbol-function (intern "delq"))
                                     prompt (cdr menu)))))))
      (when props
        ;; Properties belong to the private function symbol, not to the
        ;; keymap/list itself (`put' only accepts symbols).
        (let ((menu-symbol (make-symbol "menu-function")))
          (fset menu-symbol menu)
          (setq menu menu-symbol))
        (put menu 'menu-prop props))
      menu)))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-binding)
  (defun easy-menu-binding (menu &optional item-name)
    "Return a menu-item binding for MENU.
Standalone/batch sessions keep the keymap structure; popup display is UI
adapter responsibility."
    (let ((props (and (symbolp menu) (get menu 'menu-prop))))
      (when (symbolp menu)
        (setq menu (symbol-function menu)))
      (append (list 'menu-item
                    (or item-name
                        (and (keymapp menu) (keymap-prompt menu))
                        "")
                    menu)
              props))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-define-key)
  (defun easy-menu-define-key (menu key item &optional before)
    "Add KEY => ITEM in MENU, with upstream easymenu replacement rules."
    (emacs-keymap--note-mutation)
    (if (symbolp menu) (setq menu (symbol-value menu)))
    (let ((inserted (null item))
          tail done)
      (while (not done)
        (cond
         ((or (setq done (or (null (cdr menu)) (keymapp (cdr menu))))
              (and before (easy-menu-name-match before (cadr menu))))
          (if (null key) (setq done t))
          (unless inserted
            (setcdr menu (cons (cons key item) (cdr menu)))
            (setq inserted t
                  menu (cdr menu)))
          (setq menu (cdr menu)))
         ((and key (equal (car-safe (cadr menu)) key))
          (if (or inserted
                  (and before
                       (setq tail (cddr menu))
                       (not (keymapp tail))
                       (not (easy-menu-name-match before (car tail)))))
              (setcdr menu (cddr menu))
            (setcdr (cadr menu) item)
            (setq inserted t
                  menu (cdr menu))))
         (t
          (setq menu (cdr menu))))))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-name-match)
  (defun easy-menu-name-match (name item)
    "Return non-nil if NAME names easymenu binding ITEM."
    (and (consp item)
         (if (symbolp name)
             (eq (car-safe item) name)
           (and (stringp name)
                (or (condition-case nil
                        (member-ignore-case name item)
                      (error nil))
                    (eq (car-safe item) (intern name))))))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-lookup-name)
  (defun easy-menu-lookup-name (map name)
    "Lookup menu item NAME in MAP by key or displayed string."
    (or (lookup-key map (vector (easy-menu-intern name)))
        (when (stringp name)
          (catch 'found
            (map-keymap
             (lambda (key item)
               (when (condition-case nil
                         (member name item)
                       (error nil))
                 (throw 'found (lookup-key map (vector key)))))
             map))))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-get-map)
  (defun easy-menu-get-map (map path &optional to-modify)
    "Return the keymap in MAP at easymenu PATH, creating it if needed."
    (setq map
          (catch 'found
            (if (and map (symbolp map) (not (keymapp map)))
                (setq map (symbol-value map)))
            (let ((maps (if map
                            (if (keymapp map) (list map) map)
                          (current-active-maps))))
              (unless map (push 'menu-bar path))
              (dolist (name path)
                (setq maps
                      (delq nil
                            (mapcar (lambda (candidate)
                                      (setq candidate
                                            (easy-menu-lookup-name
                                             candidate name))
                                      (and (keymapp candidate) candidate))
                                    maps))))
              (when to-modify
                (dolist (candidate maps)
                  (when (easy-menu-lookup-name candidate to-modify)
                    (throw 'found candidate))))
              (when maps (throw 'found (car maps)))
              (let* ((name (and path (format "%s" (car (last path)))))
                     (newmap (make-sparse-keymap name)))
                (define-key (or map (current-local-map) (current-global-map))
                  (apply #'vector (mapcar #'easy-menu-intern path))
                  (if name (cons name newmap) newmap))
                newmap))))
    (or (keymapp map) (error "Malformed menu in easy-menu: (%s)" map))
    map))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-add-item)
  (defun easy-menu-add-item (map path item &optional before)
    "Add easymenu ITEM under PATH in MAP."
    (setq map (easy-menu-get-map map path
                                 (and (null map) (null path)
                                      (stringp (car-safe item))
                                      (car item))))
    (when (or (keymapp item)
              (and (symbolp item) (boundp item) (keymapp (symbol-value item))
                   (setq item (symbol-value item))))
      (setq item (cons (keymap-prompt item) item)))
    (let ((converted (if (and (consp item) (consp (cdr item))
                              (eq (cadr item) 'menu-item))
                         (cons (easy-menu-intern (car item)) (cdr item))
                       (easy-menu-convert-item item))))
      (easy-menu-define-key map (car converted) (cdr converted) before))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-change)
  (defun easy-menu-change (path name items &optional before map)
    "Change submenu NAME at PATH to contain ITEMS.
This ports upstream `easymenu.el' keymap mutation; menu-bar rendering is
left to frontends."
    (easy-menu-add-item map path (easy-menu-create-menu name items) before)))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-item-present-p)
  (defun easy-menu-item-present-p (map path name)
    "Return non-nil when easymenu item NAME exists under PATH in MAP."
    (easy-menu-return-item (easy-menu-get-map map path) name)))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-remove-item)
  (defun easy-menu-remove-item (map path name)
    "Remove easymenu item NAME under PATH in MAP and return the old item."
    (setq map (easy-menu-get-map map path))
    (let ((ret (easy-menu-return-item map name)))
      (when ret
        (easy-menu-define-key map (easy-menu-intern name) nil))
      ret)))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-return-item)
  (defun easy-menu-return-item (menu name)
    "Return (NAME . ITEM) for easymenu item NAME in MENU, or nil."
    (let ((item (or (cdr (assq name menu))
                    (lookup-key menu (vector (easy-menu-intern name))))))
      (and item (cons name item)))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-do-define)
  (defun easy-menu-do-define (symbol maps doc menu)
    "Define easymenu MENU in MAPS.
The command is GNU's: `x-popup-menu' decides what a session without a
menu adapter can show."
    (let ((keymap (easy-menu-create-menu (car menu) (cdr menu))))
      (when symbol
        (set symbol keymap)
        (defalias symbol
          (lambda (event)
            (:documentation doc)
            (interactive "@e")
            (x-popup-menu event
                          (or (and (symbolp keymap)
                                   (funcall (or (plist-get (get keymap 'menu-prop)
                                                           :filter)
                                                #'identity)
                                            (symbol-function keymap)))
                              keymap))))
        ;; GNU keeps menu commands out of M-x completion while preserving
        ;; their command identity for key bindings and direct invocation.
        (function-put symbol 'completion-predicate #'ignore))
      (dolist (map (if (keymapp maps) (list maps) maps))
        (define-key map
          (vector 'menu-bar (if (symbolp (car menu))
                                (car menu)
                              (intern (downcase (car menu)))))
          (easy-menu-binding keymap (car menu)))))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-define)
  (defmacro easy-menu-define (symbol maps doc menu)
    "Define an easymenu MENU in batch-compatible keymap form."
    (declare (indent defun) (debug (symbolp body)) (doc-string 3))
    `(progn
       ,(if symbol `(defvar ,symbol nil ,doc))
       (easy-menu-do-define (quote ,symbol) ,maps ,doc ,menu))))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-remove)
  (defalias 'easy-menu-remove #'ignore))

(when (emacs-keymap-builtins--easy-menu-install-p 'easy-menu-add)
  (defalias 'easy-menu-add #'ignore))

;;; emacs-keymap-builtins.el ends here

;; T92: `input-decode-map' / `function-key-map' / `key-translation-map'
;; are real, always-bound sparse keymaps on host Emacs (`keyboard.c' /
;; `startup.el'), but `src/emacs-stub-bulk.el''s batched var-stub dolist
;; declares them `(defvar SYM nil)' when nothing else has bound them
;; yet, and nothing on the standalone boot path ever replaces that nil
;; with a real keymap.  `emacs-command-loop.el' already ships the exact
;; fix (`emacs-command-loop--ensure-translation-maps', Doc 06 A3) but no
;; caller ever invoked it, so the three variables stayed nil in
;; practice.  Evil's `evil-init-esc' (`evil-core.el') calls
;; `(define-key input-decode-map [?\e] ...)' unconditionally from
;; `evil-mode', and `define-key' signals `emacs-keymap-not-keymap' on a
;; nil keymap argument -- confirmed by instrumenting every
;; `emacs-keymap-not-keymap' call site in `emacs-keymap.el' and
;; observing only the `emacs-keymap-define-key' guard fire.
;;
;; `make-sparse-keymap' only becomes fboundp once this file's own
;; installer above runs (`emacs-command-loop.el' loads earlier in the
;; bootstrap bundle and cannot see it yet), so this is the first safe
;; point to call the existing ensure-helper; it is idempotent and
;; already a no-op wherever a real keymap is already bound (including
;; on host Emacs, where all three are always real).
(when (fboundp 'emacs-command-loop--ensure-translation-maps)
  (emacs-command-loop--ensure-translation-maps))

;; keyboard.c: the terminal's `local-function-key-map' inherits
;; `function-key-map'; `read-quoted-char' binds and reads it.
(unless (and (boundp 'local-function-key-map) local-function-key-map)
  (when (and (boundp 'function-key-map) (keymapp function-key-map))
    (setq local-function-key-map (make-sparse-keymap))
    (set-keymap-parent local-function-key-map function-key-map)))

;; GNU Emacs 31.1's global keymap tree (subr.el) is in the native image;
;; GNU bindings.el's key bindings are the generated emacs-bindings-gnu.el,
;; which the bootstrap loads after this file.

(provide 'emacs-keymap-builtins)

;;; emacs-keymap-builtins.el ends here
