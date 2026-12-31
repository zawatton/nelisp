;;; emacs-buffer-builtins.el --- Unprefixed Emacs C-core buffer builtins  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Phase 9 — Layer 2.
;;
;; Bridges the Emacs C-core *unprefixed* buffer builtins (= the names
;; that vanilla Elisp code expects: `generate-new-buffer',
;; `with-current-buffer', `point-min', `buffer-substring-no-properties',
;; ...) to NeLisp's `nelisp-emacs-compat' (= `nelisp-ec-*') primitives.
;;
;; Phase 8 shipped a pragmatic accumulator-string approximation for
;; `with-temp-buffer' / `insert' / `buffer-string' inside `emacs-stub.el'.
;; That sufficed to unblock anvil-memory tokenizer + worklog write paths
;; but failed once a caller wanted to manipulate two buffers at once
;; (the accumulator was a single global string), or wanted the natural
;; `(buffer-substring-no-properties (point-min) (point-max))' pattern.
;;
;; Phase 9 replaces the accumulator with the real `nelisp-ec-*' buffer
;; substrate (T39, ~31 APIs), which already implements multi-buffer
;; current-buffer dispatch, narrow/widen, markers, and search.  This
;; file is primarily a *naming bridge* — every definition is gated so
;; loading inside a host Emacs is a cheap no-op and the host's own C
;; builtins win.
;;
;; What this module unblocks (= deferred from Phase 8 commit):
;;
;;   - `anvil-worklog-export-org' (= multi-buffer; uses
;;     `generate-new-buffer' + `with-current-buffer' + `kill-buffer'
;;     in `unwind-protect' shape).
;;   - any future MCP tool that wants `buffer-substring-no-properties'
;;     of a non-temp buffer.
;;
;; Non-goals (= still deferred):
;;
;;   - `make-network-process' / `memory-serve-start' (Phase 10
;;     candidate, requires socket primitive separate from buffer).
;;   - file-coding handling beyond UTF-8 default
;;     (= `coding-system-for-write' is read but not enforced).
;;   - hooks like `before-change-functions' / `after-change-functions'
;;     (= callers in the 22/27 working set don't depend on them).

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- buffer/point/insert/print-stream primitives must operate on the ec-buffer layer.
;;; Code:

;; Several buffer fast-path macros below expand macros owned by
;; `files-standalone-buffer'.  Load that owner while byte-compiling this
;; file so callers contain the expansion rather than runtime macro calls.
;; Source discovery also loads this file; requiring the owner there perturbs
;; load-history and baked-provider capture, so require only during compilation.
(eval-when-compile
  (when (and (boundp 'byte-compile-current-file)
             byte-compile-current-file)
    (require 'files-standalone-buffer)))

(require 'cl-lib)
(require 'nelisp-emacs-compat)

(unless (boundp 'text-property-default-nonsticky)
  (defvar text-property-default-nonsticky nil
    "Default non-sticky text properties for inserted text."))
(make-variable-buffer-local 'text-property-default-nonsticky)

(defun emacs-buffer-builtins--standalone-p ()
  "Non-nil on a standalone NeLisp reader (nemacs).
nemacs binds the variable `emacs-version' for vendor compatibility, so a
classic boundp-of-`emacs-version' standalone test fails there: the global
buffer ops and the `with-temp-buffer' / `with-current-buffer' macros are
left as the broken `emacs-stub' no-ops while the working `nelisp-ec-*'
implementations sit unused, and a temp-buffer insert reads back as nil.
Key off the reader-only primitive `nelisp--write-stdout-bytes' (absent
under host Emacs) so this bridge's standalone install path -- which
replaces the whole buffer-op chain with `nelisp-ec-*' -- fires on nemacs."
  (or (not (boundp 'emacs-version))
      (fboundp 'nelisp--write-stdout-bytes)))

(defun emacs-buffer-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed by this bridge."
  ;; A standalone image can already provide a complete native implementation
  ;; from its prelude.  Preserve it exactly as host Emacs preserves a C subr;
  ;; only marked bulk stubs and genuinely absent names need this bridge.
  (or (get symbol 'emacs-stub-bulk)
      (not (fboundp symbol))))

(defun emacs-buffer-builtins--replace-buffer-family-p ()
  "Return non-nil when standalone needs the complete compatibility family.
Keep an already installed `current-buffer' as the owner of a coherent native
buffer API.  When it is absent, the compatibility aliases must still be
installed as one family rather than mixed with unrelated partial fallbacks."
  (and (emacs-buffer-builtins--standalone-p)
       (not (fboundp 'current-buffer))))

(defun emacs-buffer-builtins--ec-buffer-p (object)
  "Return non-nil when OBJECT is a nelisp-ec buffer."
  (and (fboundp 'nelisp-ec-buffer-p)
       (nelisp-ec-buffer-p object)))

(defun emacs-buffer-builtins--call-emacs-buffer (function args)
  "Lazy-load `emacs-buffer' and call FUNCTION with ARGS."
  (unless (fboundp function)
    (require 'emacs-buffer))
  (apply function args))

(defun emacs-buffer-builtins--sxhash-string (string)
  "Return a deterministic integer hash for STRING."
  (let ((hash 5381)
        (i 0)
        (len (length string)))
    (while (< i len)
      (setq hash (logand #x7FFFFFFF
                         (+ (* hash 33) (aref string i))))
      (setq i (1+ i)))
    hash))

(defun emacs-buffer-builtins--sxhash-object (object)
  "Return a deterministic session-stable integer hash for OBJECT."
  (emacs-buffer-builtins--sxhash-string (prin1-to-string object)))

(when (emacs-buffer-builtins--install-function-p 'sxhash)
  (defun sxhash (object)
    "Return a deterministic integer hash for OBJECT."
    (emacs-buffer-builtins--sxhash-object object)))

(defun emacs-buffer-builtins--sticky-member-p (property specification)
  "Return whether PROPERTY is selected by sticky SPECIFICATION."
  (and specification
       (or (not (listp specification)) (memq property specification))))

(defun emacs-buffer-builtins--inherited-properties (position)
  "Return sticky properties adjoining POSITION in the current buffer."
  (let (left right)
    (save-restriction
      (widen)
      (setq left (and (> position 1) (text-properties-at (1- position)))
            right (and (< position (point-max))
                       (text-properties-at position))))
    (let* ((rear (plist-get left 'rear-nonsticky))
           (left-front (plist-get left 'front-sticky))
           (right-front (plist-get right 'front-sticky))
           (right-rear (plist-get right 'rear-nonsticky))
           (rest left) fronts rears result)
      (while rest
        (let ((property (car rest)) (value (cadr rest)))
          (when (and (not (memq property '(front-sticky rear-nonsticky)))
                     (not (emacs-buffer-builtins--sticky-member-p property rear))
                     (not (cdr (assq property text-property-default-nonsticky))))
            (setq result (cons property (cons value result)))
            (when (emacs-buffer-builtins--sticky-member-p property left-front)
              (push property fronts))))
        (setq rest (cddr rest)))
      (setq rest right)
      (while rest
        (let ((property (car rest)) (value (cadr rest)))
          ;; A rear-sticky value on the left wins over a front-sticky value.
          (when (and (not (memq property '(front-sticky rear-nonsticky)))
                     (not (plist-get result property))
                     (emacs-buffer-builtins--sticky-member-p property right-front))
            (setq result (plist-put result property value))
            (push property fronts)
            (when (emacs-buffer-builtins--sticky-member-p property right-rear)
              (push property rears))))
        (setq rest (cddr rest)))
      (when rears (setq result (cons 'rear-nonsticky (cons rears result))))
      (if fronts (cons 'front-sticky (cons fronts result)) result))))

(defun emacs-buffer-builtins--string-property-runs (string)
  "Return STRING's property intervals without scanning individual characters."
  (or (emacs-buffer-builtins--call-string-property 'runs string)
      (let ((position 0) (limit (length string)) result)
        (while (< position limit)
          (let ((properties (text-properties-at position string))
                (end (or (next-property-change position string) limit)))
            (when properties (push (list position end properties) result))
            (setq position end)))
        (nreverse result))))

(defun emacs-buffer-builtins--insert-and-inherit (&rest args)
  "Insert ARGS at point, inheriting sticky properties from adjoining text."
  (dolist (argument args)
    (let* ((start (point))
           (properties (emacs-buffer-builtins--inherited-properties start))
           (runs (and (stringp argument)
                      (emacs-buffer-builtins--string-property-runs argument))))
      (insert argument)
      (let ((end (point)) (inhibit-read-only t))
        (when (< start end)
          (set-text-properties start end nil)
          (dolist (run runs)
            (add-text-properties (+ start (nth 0 run))
                                 (+ start (nth 1 run)) (nth 2 run)))
          ;; GNU's inherited values override the inserted string's values.
          (when properties (add-text-properties start end properties))))))
  nil)

;;;; --- batched trivial defaliases (Doc 51 Phase 5 boot perf) -----------
;;
;; Pattern source: commit d3c17fa (emacs-stub-bulk Phase 11.D batch).  The
;; nelisp standalone interpreter charges ~47ms per top-level form for the
;; original `(unless (fboundp X) (defalias X #'nelisp-ec-Y))' idiom — 23
;; clauses below + 14 in `emacs-fileio-builtins.el' add ~1.8s on every
;; bootstrap.  Collapsing through one dolist body keeps the gate semantics
;; identical (= each entry still does exactly one fboundp test) while
;; paying the per-form interpreter overhead only once.  Under host Emacs
;; the C subr wins fboundp so this is a no-op either way.

(defvar emacs-buffer-builtins--ec-owns-buffers
  (emacs-buffer-builtins--replace-buffer-family-p)
  "Non-nil when the nelisp-ec buffer family owns buffers in this session.
Captured once at load time, before this file installs its own
`current-buffer'.  When nil, the host or the prelude already provides a
native buffer family and this bridge must not replace it.")

(let ((--aliases--
       '((generate-new-buffer        . nelisp-ec-generate-new-buffer)
         (kill-buffer                . nelisp-ec-kill-buffer)
         (bufferp                    . nelisp-ec-buffer-p)
         (current-buffer             . nelisp-ec-current-buffer)
         (set-buffer                 . nelisp-ec-set-buffer)
         (point                      . nelisp-ec-point)
         (point-min                  . nelisp-ec-point-min)
         (point-max                  . nelisp-ec-point-max)
         (goto-char                  . nelisp-ec-goto-char)
         (buffer-size                . nelisp-ec-buffer-size)
         (insert                     . nelisp-ec-insert)
         (insert-and-inherit         . emacs-buffer-builtins--insert-and-inherit)
         (erase-buffer               . nelisp-ec-erase-buffer)
         (delete-region              . nelisp-ec-delete-region)
         (buffer-string              . nelisp-ec-buffer-string)
         (buffer-substring           . nelisp-ec-buffer-substring)
         ;; Phase 9 MVP: text properties are not yet stored on
         ;; `nelisp-ec-buffer'; the substring already carries no
         ;; properties so `-no-properties' is a plain alias.
         (buffer-substring-no-properties . nelisp-ec-buffer-substring)
         (narrow-to-region           . nelisp-ec-narrow-to-region)
         (widen                      . nelisp-ec-widen)
         (make-marker                . nelisp-ec-make-marker)
         (markerp                    . nelisp-ec-marker-p)
         (set-marker                 . nelisp-ec-set-marker)
         (move-marker                . nelisp-ec-set-marker)
         (marker-position            . nelisp-ec-marker-position)
         (marker-buffer              . nelisp-ec-marker-buffer)
         (marker-insertion-type      . nelisp-ec-marker-insertion-type)
         (set-marker-insertion-type  . nelisp-ec-set-marker-insertion-type)
         (point-marker               . nelisp-ec-point-marker)
         (insert-before-markers      . nelisp-ec-insert-before-markers))))
  (if emacs-buffer-builtins--ec-owns-buffers
      (dolist (--cell-- --aliases--)
        (fset (car --cell--) (cdr --cell--)))
    (dolist (--cell-- --aliases--)
      (let ((--name-- (car --cell--)) (--target-- (cdr --cell--)))
        (unless (fboundp --name--)
          (defalias --name-- --target--))))))

(require 'emacs-buffer)

(defvar emacs-buffer-builtins--indirect-families (make-hash-table :test 'eq)
  "Base buffer to buffers sharing its text, including the base itself.")

(defvar emacs-buffer-builtins--indirect-insert-owner nil
  "Buffer whose public edit is responsible for moving its siblings.")

(defun emacs-buffer-builtins--indirect-family (buffer)
  "Return BUFFER's shared-text family, or nil for an ordinary buffer."
  (let* ((ext (gethash buffer emacs-buffer--state))
         (base (or (and ext (emacs-buffer--ext-base-buffer ext)) buffer)))
    (gethash base emacs-buffer-builtins--indirect-families)))

(defun emacs-buffer-builtins--share-text (source)
  "Publish SOURCE's text and properties to its live indirect siblings.
Each sibling retains its own point and restriction.  Low-level edit advice
adjusts those positions before calling this function."
  (let ((family (emacs-buffer-builtins--indirect-family source))
        (source-ext (gethash source emacs-buffer--state)))
    (dolist (buffer family)
      (when (and (not (eq buffer source)) (buffer-live-p buffer))
        (let ((position (nelisp-point buffer))
              (ext (emacs-buffer--ensure-text-property-ext buffer)))
          (nelisp-buffer--copy-text buffer source)
          (setf (nelisp-buffer-text-properties buffer)
                (nelisp-buffer-text-properties source)
                (nelisp-buffer-tp-tail buffer) nil)
          (setf (nelisp-buffer-modified buffer) (nelisp-buffer-modified source))
          (if (emacs-buffer--native-buffer-p source)
              (when (emacs-buffer--ext-text-props ext)
                (emacs-buffer--set-ext-text-props ext nil))
            (when source-ext
              (setf (emacs-buffer--ext-text-props ext)
                    (emacs-buffer--ext-text-props source-ext))))
          (setf (nelisp-buffer-tick buffer) (nelisp-buffer-tick source)
                (nelisp-buffer-tcache buffer) nil
                (nelisp-buffer-pend buffer) nil)
          (nelisp-goto-char position buffer))))))

(defun emacs-buffer-builtins--share-text-properties (source)
  "Publish SOURCE's changed property root to its live indirect siblings.
Text and each sibling's point/restriction are unchanged by a property-only
mutation, so do not copy the buffer text."
  (let ((family (emacs-buffer-builtins--indirect-family source))
        (properties (nelisp-buffer-text-properties source))
        (modified (nelisp-buffer-modified source))
        (tick (nelisp-buffer-tick source)))
    (dolist (buffer family)
      (when (and (not (eq buffer source)) (buffer-live-p buffer))
        (setf (nelisp-buffer-text-properties buffer) properties
              (nelisp-buffer-tp-tail buffer) nil
              (nelisp-buffer-modified buffer) modified
              (nelisp-buffer-tick buffer) tick
              (nelisp-buffer-tcache buffer) nil
              (nelisp-buffer-pend buffer) nil)))))

(defun emacs-buffer-builtins--adjust-peers (positions operation start end size)
  "Move the positions of indirect siblings after an edit of their shared text.
POSITIONS holds (PEER . POINT) taken before the edit.  OPERATION is insert,
insert-before-markers, delete or erase; START..END is the edited span and
SIZE the change in length.  GNU keeps each sibling's point and restriction
in markers (buffer.c record_buffer_markers), so they move like markers:
point and BEGV do not advance on a plain insertion at them, every marker
advances on insert-before-markers, and ZV always advances."
  (let ((insert-p (memq operation '(insert insert-before-markers)))
        (before-p (eq operation 'insert-before-markers)))
    (dolist (entry positions)
      (let* ((peer (car entry))
             (map-position
              (lambda (pos)
                (if insert-p
                    (if (or (> pos start) (and before-p (= pos start))) (+ pos size) pos)
                  (cond ((<= pos start) pos)
                        ((>= pos end) (+ pos size))
                        (t start)))))
             (position (funcall map-position (cdr entry))))
        (when (nelisp-buffer-narrow-start peer)
          (setf (nelisp-buffer-narrow-start peer)
                (funcall map-position (nelisp-buffer-narrow-start peer))))
        (when (nelisp-buffer-narrow-end peer)
          (setf (nelisp-buffer-narrow-end peer)
                (if (and insert-p (>= (nelisp-buffer-narrow-end peer) start))
                    (+ (nelisp-buffer-narrow-end peer) size)
                  (funcall map-position (nelisp-buffer-narrow-end peer)))))
        (if insert-p
            (progn
              (if before-p
                  (nelisp-buffer--shift-markers-on-insert-before-markers
                   peer start size)
                (nelisp-buffer--shift-markers-on-insert peer start size))
              (nelisp-buffer--shift-overlays-on-insert peer start size))
          (nelisp-buffer--shift-markers-on-delete peer start end)
          (nelisp-buffer--shift-overlays-on-delete peer start end))
        ;; Record the mapped point without clamping to the old text size.
        (setf (nelisp-buffer-pend peer) position)))))

(defun emacs-buffer-builtins--peer-points (buffer)
  "Return (PEER . POINT) for BUFFER's live indirect siblings, or nil."
  (let ((positions nil))
    (dolist (peer (emacs-buffer-builtins--indirect-family buffer))
      (when (and (not (eq peer buffer)) (buffer-live-p peer))
        (push (cons peer (nelisp-point peer)) positions)))
    positions))

(defun emacs-buffer-builtins--indirect-edit-family
    (operation orig args buffer family marker-length marker-start)
  "Run OPERATION through ORIG for BUFFER, a member of indirect FAMILY.
Part of `emacs-buffer-builtins--indirect-edit', kept apart so that the
ordinary-buffer path does not share a function with the closure below:
the standalone VM runs such a function several times slower."
  (let* ((insert-p (memq operation '(insert insert-before-markers)))
         (start (cond (insert-p (nelisp-point buffer))
                      ((eq operation 'erase) 1)
                      (t (min (car args) (cadr args)))))
         (end (cond (insert-p start)
                    ((eq operation 'erase) (1+ (nelisp-buffer-size buffer)))
                    (t (max (car args) (cadr args)))))
         (size (if insert-p (length (car args)) (- start end)))
         (positions nil))
    (dolist (peer family)
      (when (and (not (eq peer buffer)) (buffer-live-p peer))
        (push (cons peer (nelisp-point peer)) positions)))
    (prog1 (apply orig args)
      (emacs-buffer-builtins--adjust-peers positions operation start end size)
      (when (and marker-length (> marker-length 0)
                 (not (emacs-buffer--native-buffer-p buffer))
                 (buffer-live-p buffer))
        (let* ((ext (emacs-buffer--ensure-text-property-ext buffer))
               (mapping
                (emacs-buffer--tp-after-plain-insert
                 (emacs-buffer--ext-text-props ext)
                 marker-start marker-length)))
          (emacs-buffer--set-ext-text-props ext mapping)
          (emacs-buffer--insert-string-properties
           ext marker-start (list (car args)))))
      (emacs-buffer-builtins--share-text buffer)
      (when (buffer-live-p buffer)
        (let ((ext (gethash buffer emacs-buffer--state)))
          (emacs-buffer--native-property-text-commit
           buffer (nelisp-buffer-size buffer)
           (and ext (emacs-buffer--ext-text-props ext))))))))

(defun emacs-buffer-builtins--indirect-edit (operation orig args)
  "Run text OPERATION through ORIG and adjust indirect sibling positions."
  (let* ((buffer (nelisp-buffer--ambient
                  (nth (cond ((eq operation 'delete) 2)
                             ((eq operation 'erase) 0) (t 1)) args)))
         (marker-insert-p (eq operation 'insert-before-markers))
         (marker-start (and marker-insert-p (nelisp-point buffer)))
         (marker-length (and marker-insert-p (stringp (car args))
                            (length (car args))))
         (family (emacs-buffer-builtins--indirect-family buffer)))
    (if (or (not family)
            (and (not marker-insert-p)
                 (eq buffer emacs-buffer-builtins--indirect-insert-owner)))
        (prog1 (apply orig args)
          (when (buffer-live-p buffer)
            (when (and marker-length (> marker-length 0)
                       (not (emacs-buffer--native-buffer-p buffer)))
              (let* ((ext (emacs-buffer--ensure-text-property-ext buffer))
                     (mapping
                      (emacs-buffer--tp-after-plain-insert
                       (emacs-buffer--ext-text-props ext)
                       marker-start marker-length)))
                (emacs-buffer--set-ext-text-props ext mapping)
                (emacs-buffer--insert-string-properties
                 ext marker-start (list (car args)))))
            (let ((ext (gethash buffer emacs-buffer--state)))
              (emacs-buffer--native-property-text-commit
               buffer (nelisp-buffer-size buffer)
               (and ext (emacs-buffer--ext-text-props ext))))))
      (emacs-buffer-builtins--indirect-edit-family
       operation orig args buffer family marker-length marker-start))))

;; The change-hook variables are C-level in GNU Emacs, so nothing in Lisp
;; defines them.  `emacs-buffer-builtins--change-edit' reads them on every
;; insert or delete, so this file declares them itself rather than
;; depending on a bridge that happened to load first.
(defvar before-change-functions nil
  "List of functions to call before each text change.")
(defvar after-change-functions nil
  "List of functions to call after each text change.")
(defvar first-change-hook nil
  "Hook run before the first change to an unmodified buffer.")
(defvar combine-after-change-calls nil
  "Non-nil means defer after-change notifications when possible.")
(defvar inhibit-modification-hooks nil
  "Non-nil means suppress buffer modification hooks.")

(defvar emacs-buffer-builtins--after-change-buffer nil
  "Target of GNU's single deferred notification queue.
The aggregate itself is stored in that buffer's event side table.")

(defmacro emacs-buffer-builtins--first-change-p ()
  "Non-nil when an uninhibited change needs to run `first-change-hook'.
It also does when the buffer visits a file to lock."
  '(and (or first-change-hook (bound-and-true-p buffer-file-truename))
        (not (files--current-native-buffer-modified-p))))

(defun emacs-buffer-builtins-run-first-change ()
  "Lock the visited file, then run `first-change-hook' (insdel.c)."
  (when (and (bound-and-true-p buffer-file-truename) buffer-file-name)
    (lock-file buffer-file-truename))
  (run-hooks 'first-change-hook))

(defmacro emacs-buffer-builtins--public-quiet-p ()
  "Non-nil when an edit now has nothing to notify and nothing to verify.
First-change and change hooks must be inactive or inhibited.  There
must be no overlays, text property intervals or pending insert hooks."
  '(and (or inhibit-modification-hooks
            (and (null before-change-functions) (null after-change-functions)
                 (not (emacs-buffer-builtins--first-change-p))
                 (null emacs-buffer-builtins--interval-insert-behind-hooks)
                 (null emacs-buffer-builtins--interval-insert-in-front-hooks)
                 (null (nelisp-buffer-overlays nelisp--current-buffer))))
        (null (nelisp-buffer-text-properties nelisp--current-buffer))))

;; The variables `nelisp--gb-edit' reads, in the order it expects them.
(defconst emacs-buffer-builtins--edit-gate
  [t buffer-read-only combine-after-change-calls
     emacs-buffer-builtins--after-change-buffer emacs-buffer-builtins--indirect-made
     emacs-buffer-builtins--interval-insert-behind-hooks
     emacs-buffer-builtins--interval-insert-in-front-hooks
     files--native-buffer-modified-p inhibit-modification-hooks
     before-change-functions after-change-functions first-change-hook
     buffer-undo-list undo-inhibit-record-point emacs-command-loop--undo-point
     files--undo-boundary-point undo-auto--undoably-changed-buffers
     undo-auto-current-boundary-timer files--buffer-save-ticks
     files--buffer-initial-tick emacs-buffer--state buffer-file-truename])

;; The variables, symbols and keys the native text-property writer
;; (`nl_tpw_run') reads, by the slot numbers documented there.
(defconst nelisp--tp-gate
  ;; Without the last slot of the edit gate, which only the edit reads.
  (vconcat (substring emacs-buffer-builtins--edit-gate 0 21)
           [nelisp--tp-string-properties emacs-buffer--string-state
            inhibit-read-only char-property-alias-alist default-text-properties
            emacs-buffer--native-char-tick-snapshots emacs-buffer--char-props-seen
            buffer-file-truename files--undo-auto-change-definition
            files--undo-auto-timer-definition undo-auto--undoable-change
            undo-auto--boundary-ensure-timer plain modification-hooks read-only
            category syntax-table field face]))

(defvar files--undo-auto-change-definition nil)
(defvar files--undo-auto-timer-definition nil)

(defmacro emacs-buffer-builtins--edit (from to string &optional hooked)
  "Replace FROM..TO by STRING natively, with the undo record; nil if declined.
FROM and TO nil mean point.
HOOKED non-nil means the caller runs the change hooks around it."
  (list 'and
        '(or (eq buffer-undo-list t)
             (and (eq (symbol-function 'undo-auto--undoable-change)
                      files--undo-auto-change-definition)
                  (eq (symbol-function 'undo-auto--boundary-ensure-timer)
                      files--undo-auto-timer-definition)))
        (list 'nelisp--gb-edit 'nelisp--current-buffer
              'emacs-buffer-builtins--edit-gate from to string hooked)))

(defun emacs-buffer-builtins--self-insert (char count)
  "Insert the ASCII CHAR at point natively when COUNT is 1.
Return nil with nothing done when the native edit does not apply; it
declines on hooks, text properties, overlays and unmodified buffers."
  (and (eq count 1) (< char #x80)
       (emacs-buffer-builtins--edit nil nil (unibyte-string char))))

(defmacro emacs-buffer-builtins--unmodified-p ()
  "Non-nil when the current buffer records undo and is still unmodified."
  '(and (not (eq buffer-undo-list t))
        (not (files--current-native-buffer-modified-p))))

(defun emacs-buffer-builtins--run-edit (operation original args public)
  "Perform the edit; PUBLIC edits call ORIGINAL directly."
  (if public
      ;; Primitives built on other primitives (erase-buffer on delete-region,
      ;; insert-before-markers on insert) must notify exactly once.
      (let ((inhibit-modification-hooks t))
        (apply original args))
    (emacs-buffer-builtins--indirect-edit operation original args)))

(defmacro emacs-buffer-builtins--walk-change-hook (hook &rest args)
  "Run HOOK with ARGS as insdel.c signal_before_change / signal_after_change do.
The value is read once and followed by its cdrs, t standing for the default
value, so functions added or removed while it runs behave as in GNU.  A
function that does not return leaves HOOK nil (rvoe, reset_var_on_error).
Calls `funcall' directly: `run-hook-with-args' costs 16,000 instructions."
  `(let ((functions ,hook) (returned nil) (inhibit-modification-hooks t))
     (unwind-protect
         (progn
           (if (or (not (consp functions)) (memq (car functions) '(lambda closure)))
               (when functions (funcall functions ,@args))
             (while (consp functions)
               (if (eq (car functions) t)
                   (let ((global (default-value ',hook)))
                     (if (or (not (consp global)) (memq (car global) '(lambda closure)))
                         (when global (funcall global ,@args))
                       (while (consp global)
                         (unless (eq (car global) t) (funcall (car global) ,@args))
                         (setq global (cdr global)))))
                 (funcall (car functions) ,@args))
               (setq functions (cdr functions))))
           (setq returned t))
       (unless returned (setq ,hook nil)))))

(defun emacs-buffer-builtins--run-before-change (beg end)
  "Run `before-change-functions' for BEG..END."
  (emacs-buffer-builtins--walk-change-hook before-change-functions beg end))

(defun emacs-buffer-builtins--run-after-change (beg end old-length)
  "Run `after-change-functions' for BEG..END replacing OLD-LENGTH characters."
  (emacs-buffer-builtins--walk-change-hook after-change-functions beg end old-length))

(defun emacs-buffer-builtins--change-edit (operation original args &optional public)
  "Run OPERATION through ORIGINAL, recording deferred change notifications.
PUBLIC non-nil means ARGS are those of the user-visible primitive: no
buffer argument, strings or characters for insertion.  ORIGINAL is then
called directly."
  (cond
   ;; An internal edit of the current buffer (`princ' to a buffer, ...)
   ;; notifies like a public one: GNU's C callers all reach the same
   ;; prepare/signal pair.
   ((and (not public) (not inhibit-modification-hooks)
         (fboundp 'emacs-buffer-builtins--public-change)
         (let ((b (nth (cond ((eq operation 'delete) 2)
                             ((eq operation 'erase) 0) (t 1))
                       args)))
           (or (null b) (eq b (current-buffer))))
         (not (emacs-buffer-builtins--public-quiet-p)))
    (let* ((insert-p (memq operation '(insert insert-before-markers)))
           (beg (cond (insert-p (point))
                      ((eq operation 'erase) 1)
                      (t (min (car args) (cadr args)))))
           (end (cond (insert-p beg)
                      ((eq operation 'erase) (1+ (buffer-size)))
                      (t (max (car args) (cadr args)))))
           (new-length (if insert-p (length (car args)) 0)))
      (if (= beg end new-length 0)
          (emacs-buffer-builtins--run-edit operation original args public)
        (if (and (= beg end) (= new-length 0))
            (emacs-buffer-builtins--run-edit operation original args public)
          (emacs-buffer-builtins--public-change
           beg end new-length
           (lambda () (emacs-buffer-builtins--run-edit operation original args public)))))))
   ((or inhibit-modification-hooks
          (and (null before-change-functions) (null after-change-functions)))
      (emacs-buffer-builtins--run-edit operation original args public))
   (t
    (let* ((buffer (nelisp-buffer--ambient
                    (and (not public)
                         (nth (cond ((eq operation 'delete) 2)
                                    ((eq operation 'erase) 0) (t 1)) args))))
           (size (nelisp-buffer-size buffer))
           (insert-p (memq operation '(insert insert-before-markers)))
           (beg (cond (insert-p (nelisp-point buffer))
                      ((eq operation 'erase) 1)
                      (t (min (car args) (cadr args)))))
           (end (cond (insert-p beg) ((eq operation 'erase) (1+ size))
                      (t (max (car args) (cadr args)))))
           (new-length (cond ((not insert-p) 0)
                            (public (emacs-buffer--insert-text-length args))
                            (t (length (car args)))))
           (old-length (- end beg)))
      (if (and (= old-length 0) (= new-length 0))
          (emacs-buffer-builtins--run-edit operation original args public)
        (unless (and combine-after-change-calls (null before-change-functions))
          (emacs-buffer-builtins--flush-after-change
           emacs-buffer-builtins--after-change-buffer))
        (when before-change-functions
          (emacs-buffer-builtins--run-before-change beg end))
        (prog1 (emacs-buffer-builtins--run-edit operation original args public)
          (if (and combine-after-change-calls (null before-change-functions))
              (progn
                (when (and emacs-buffer-builtins--after-change-buffer
                           (not (eq buffer emacs-buffer-builtins--after-change-buffer)))
                  (let ((previous emacs-buffer-builtins--after-change-buffer))
                    (emacs-buffer-builtins--flush-after-change previous)
                    ;; GNU re-records an inner flush under the outer combining
                    ;; scope, then assigns the queue to the edited buffer.
                    (emacs-buffer--set-pending-after-change buffer
                          (emacs-buffer--pending-after-change previous))
                    (emacs-buffer--set-pending-after-change previous nil)))
                (setq emacs-buffer-builtins--after-change-buffer buffer)
                (let* ((ext (emacs-buffer--ensure-ext buffer))
                       (pending (emacs-buffer--pending-after-change buffer))
                       ;; GNU records unchanged suffix space relative to BEG
                       ;; and the net size change, rather than the replaced end.
                       (tail (- size (1- beg)))
                       (delta (- new-length old-length)))
                  (if pending
                      (progn (aset pending 0 (min beg (aref pending 0)))
                             (aset pending 1 (min tail (aref pending 1)))
                             (aset pending 2 (+ delta (aref pending 2))))
                    (emacs-buffer--set-pending-after-change buffer
                          (vector beg tail delta)))))
            (when after-change-functions
              (emacs-buffer-builtins--run-after-change
               beg (+ beg new-length) old-length)))))))))

(defun emacs-buffer-builtins--flush-after-change (buffer)
  "Deliver and clear BUFFER's accumulated after-change notification."
  (let* ((ext (gethash buffer emacs-buffer--state))
         (pending (and ext (emacs-buffer--pending-after-change buffer))))
    (when (eq buffer emacs-buffer-builtins--after-change-buffer)
      (setq emacs-buffer-builtins--after-change-buffer nil))
    (when (and pending (buffer-live-p buffer))
      (emacs-buffer--set-pending-after-change buffer nil)
      (with-current-buffer buffer
        (let* ((size (nelisp-buffer-size buffer))
               (beg (min (1+ size) (aref pending 0)))
               (end (- (1+ size) (min size (aref pending 1))))
               (delta (aref pending 2))
               (old-length (- end beg delta)))
          (if (and combine-after-change-calls (null before-change-functions))
              ;; An inner flush records the aggregate again while the outer
              ;; combining scope remains active, matching GNU's internal API.
              (progn
                (setq emacs-buffer-builtins--after-change-buffer buffer)
                (emacs-buffer--set-pending-after-change buffer
                      (vector beg (- (1+ size) beg delta) delta)))
            (when after-change-functions
              (emacs-buffer-builtins--run-after-change beg end old-length)))))))
  nil)

(defun emacs-buffer-builtins--indirect-insert (orig &rest args)
  "Share ordinary native insertion across indirect buffers."
  (emacs-buffer-builtins--change-edit 'insert orig args))

(defun emacs-buffer-builtins--indirect-insert-before-markers (orig &rest args)
  "Share marker-advancing native insertion across indirect buffers."
  (emacs-buffer-builtins--change-edit 'insert-before-markers orig args))

(defun emacs-buffer-builtins--indirect-delete (orig &rest args)
  "Share native region deletion across indirect buffers."
  (emacs-buffer-builtins--change-edit 'delete orig args))

(defun emacs-buffer-builtins--indirect-erase (orig &rest args)
  "Share native erasure across indirect buffers."
  (emacs-buffer-builtins--change-edit 'erase orig args))

(defun emacs-buffer-builtins--share-current-text (&rest ignored)
  "Publish current-buffer sidecar properties after a standard edit."
  (ignore ignored)
  (when (and (current-buffer) (nelisp-buffer-p (current-buffer)))
    (emacs-buffer-builtins--share-text (current-buffer))))

(defun emacs-buffer-builtins--leave-windows (buffer)
  "Show another buffer in the windows of BUFFER where window.el is not loaded.
The X11 image starts without it; a window left with a dead buffer ended the
session at the next paint."
  ;; `window-list' would create the first windows during the start.
  (when (and (bound-and-true-p emacs-window--root)
             (fboundp 'other-buffer) (fboundp 'set-window-buffer))
    (dolist (window (emacs-window--leaves-of emacs-window--root))
      (when (eq (emacs-window-window-buffer window) buffer)
        (set-window-buffer window (other-buffer buffer))))))

(defun emacs-buffer-builtins--kill-one (orig buffer)
  "Remove BUFFER from the window state and then kill it with ORIG."
  ;; GNU kill-buffer replaces and unrecords the buffer while it is live.
  (when (buffer-live-p buffer)
    (if (featurep 'window)
        (replace-buffer-in-windows buffer)
      (emacs-buffer-builtins--leave-windows buffer)))
  (prog1 (funcall orig buffer)
    (when (and (not (buffer-live-p buffer))
               (fboundp 'files--forget-buffer-state))
      (files--forget-buffer-state buffer))
    ;; The weak-key case-table table does not currently release native buffer
    ;; keys when their buffers are killed.  Remove the sidecar at the same
    ;; lifecycle boundary as the file and buffer-local state.
    (when (and (not (buffer-live-p buffer))
               (boundp 'nelisp-casetab--buffer-tables)
               (hash-table-p nelisp-casetab--buffer-tables))
      (remhash buffer nelisp-casetab--buffer-tables))
    ;; The standalone multibyte flag table is another strong-key buffer
    ;; sidecar.  A dead key otherwise keeps its value live for the process
    ;; lifetime, even though the default for a missing buffer is `t'.
    (when (and (not (buffer-live-p buffer))
               (boundp 'nelisp--buffer-multibyte-table)
               (hash-table-p nelisp--buffer-multibyte-table))
      (remhash buffer nelisp--buffer-multibyte-table))))

(defun emacs-buffer-builtins--indirect-kill (orig buffer)
  "Kill BUFFER and its indirect children when BUFFER is a base buffer."
  (let* ((ext (gethash buffer emacs-buffer--state))
         (base (and ext (emacs-buffer--ext-base-buffer ext)))
         (family (gethash buffer emacs-buffer-builtins--indirect-families)))
    (when family
      (remhash buffer emacs-buffer-builtins--indirect-families)
      (dolist (peer family)
        (when (and (not (eq peer buffer)) (buffer-live-p peer))
          (emacs-buffer-builtins--kill-one orig peer)
          (remhash peer emacs-buffer--state))))
    (when base
      (let ((remaining (delq buffer
                             (gethash base emacs-buffer-builtins--indirect-families))))
        (if (cdr remaining)
            (puthash base remaining emacs-buffer-builtins--indirect-families)
          (remhash base emacs-buffer-builtins--indirect-families))))
    (prog1 (emacs-buffer-builtins--kill-one orig buffer)
      (when (not (buffer-live-p buffer))
        (remhash buffer emacs-buffer--state)))))

(defun emacs-buffer-builtins--indirect-set-modified (flag &optional buffer)
  "Publish BUFFER's modified FLAG to the rest of its indirect family."
  (setq buffer (nelisp-buffer--ambient buffer))
  (dolist (peer (emacs-buffer-builtins--indirect-family buffer))
    (when (buffer-live-p peer)
      (setf (nelisp-buffer-modified peer) (and flag t)))))

(when (and (emacs-buffer-builtins--standalone-p)
           (fboundp 'nelisp-insert))
  ;; Named wrappers installed in place of the edit primitives rather than
  ;; :around advice, whose generic dispatch cost about 5 us per edit.  Each
  ;; primitive is captured once, so loading this file again does not wrap
  ;; the wrapper.
  (unless (fboundp 'emacs-buffer-builtins--native-nelisp-insert)
    (defalias 'emacs-buffer-builtins--native-nelisp-insert
      (symbol-function 'nelisp-insert))
    (defalias 'emacs-buffer-builtins--native-nelisp-insert-before-markers
      (symbol-function 'nelisp-insert-before-markers))
    (defalias 'emacs-buffer-builtins--native-nelisp-delete-region
      (symbol-function 'nelisp-delete-region))
    (defalias 'emacs-buffer-builtins--native-nelisp-erase-buffer
      (symbol-function 'nelisp-erase-buffer))
    (defalias 'emacs-buffer-builtins--native-nelisp-kill-buffer
      (symbol-function 'nelisp-kill-buffer)))
  (defun emacs-buffer-builtins--nelisp-insert (text &optional buf)
    "Insert TEXT into BUF, sharing it across indirect buffers."
    (emacs-buffer-builtins--change-edit
     'insert #'emacs-buffer-builtins--native-nelisp-insert (list text buf)))
  (defalias 'nelisp-insert
    (symbol-function 'emacs-buffer-builtins--nelisp-insert))
  (defun emacs-buffer-builtins--nelisp-insert-before-markers (text &optional buf)
    "Insert TEXT into BUF before markers, sharing it across indirect buffers."
    (emacs-buffer-builtins--change-edit
     'insert-before-markers
     #'emacs-buffer-builtins--native-nelisp-insert-before-markers
     (list text buf)))
  (defalias 'nelisp-insert-before-markers
    (symbol-function 'emacs-buffer-builtins--nelisp-insert-before-markers))
  (defun emacs-buffer-builtins--nelisp-delete-region (start end &optional buf)
    "Delete START..END in BUF, sharing it across indirect buffers."
    (emacs-buffer-builtins--change-edit
     'delete #'emacs-buffer-builtins--native-nelisp-delete-region
     (list start end buf)))
  (defalias 'nelisp-delete-region
    (symbol-function 'emacs-buffer-builtins--nelisp-delete-region))
  (defun emacs-buffer-builtins--nelisp-erase-buffer (&optional buf)
    "Erase BUF, sharing it across indirect buffers."
    (emacs-buffer-builtins--change-edit
     'erase #'emacs-buffer-builtins--native-nelisp-erase-buffer (list buf)))
  (defalias 'nelisp-erase-buffer
    (symbol-function 'emacs-buffer-builtins--nelisp-erase-buffer))
  (defun emacs-buffer-builtins--nelisp-kill-buffer (buf)
    "Kill BUF and, for a base buffer, its indirect children."
    (emacs-buffer-builtins--indirect-kill
     #'emacs-buffer-builtins--native-nelisp-kill-buffer buf))
  (defalias 'nelisp-kill-buffer
    (symbol-function 'emacs-buffer-builtins--nelisp-kill-buffer))
  (advice-add 'nelisp-buffer-set-modified :after
              #'emacs-buffer-builtins--indirect-set-modified)
  ;; Named wrappers in place of the edit functions rather than :after
  ;; advice, whose dispatch cost about 5 us per edit.  Each function found
  ;; here is captured once.
  (unless (fboundp 'emacs-buffer-builtins--unshared-insert)
    (defalias 'emacs-buffer-builtins--unshared-insert
      (symbol-function 'insert))
    (defalias 'emacs-buffer-builtins--unshared-insert-before-markers
      (symbol-function 'insert-before-markers))
    (defalias 'emacs-buffer-builtins--unshared-delete-region
      (symbol-function 'delete-region))
    (defalias 'emacs-buffer-builtins--unshared-erase-buffer
      (symbol-function 'erase-buffer)))
  (defun emacs-buffer-builtins--shared-insert (&rest args)
    "`insert' that publishes the edit to indirect siblings."
    (if (not emacs-buffer-builtins--indirect-made)
        (apply #'emacs-buffer-builtins--unshared-insert args)
      (let ((peers (emacs-buffer-builtins--peer-points (current-buffer))))
        (if (null peers)
            (prog1 (apply #'emacs-buffer-builtins--unshared-insert args)
              (emacs-buffer-builtins--share-current-text))
          (let ((start (point)) (size (buffer-size))
                (emacs-buffer-builtins--indirect-insert-owner (current-buffer)))
            ;; The raw insert may fall back to the advised Lisp edit.  Only
            ;; this outer operation publishes, even if a later arg errors.
            (unwind-protect
                (apply #'emacs-buffer-builtins--unshared-insert args)
              (let ((added (- (buffer-size) size)))
                (when (> added 0)
                  (emacs-buffer-builtins--adjust-peers peers 'insert start start added)
                  (emacs-buffer-builtins--share-current-text)))))))))
  (defun emacs-buffer-builtins--shared-insert-before-markers (&rest args)
    "`insert-before-markers' that publishes the edit to indirect siblings.
Its native body reaches `nelisp-insert-before-markers', which already moves
the siblings' positions."
    (prog1 (apply #'emacs-buffer-builtins--unshared-insert-before-markers args)
      (emacs-buffer-builtins--share-current-text)))
  (defun emacs-buffer-builtins--shared-delete-region (start end)
    "`delete-region' that publishes the edit to indirect siblings."
    (if (not emacs-buffer-builtins--indirect-made)
        (emacs-buffer-builtins--unshared-delete-region start end)
      (let ((peers (emacs-buffer-builtins--peer-points (current-buffer))))
        (if (null peers)
            (prog1 (emacs-buffer-builtins--unshared-delete-region start end)
              (emacs-buffer-builtins--share-current-text))
          (let* ((lo (and (integer-or-marker-p start) (integer-or-marker-p end)
                          (min start end)))
                 (hi (and lo (max start end)))
                 (size (buffer-size)))
            (prog1 (let ((emacs-buffer-builtins--indirect-insert-owner (current-buffer)))
                     (emacs-buffer-builtins--unshared-delete-region start end))
              (when (and lo (/= size (buffer-size)))
                (emacs-buffer-builtins--adjust-peers peers 'delete lo hi (- lo hi)))
              (emacs-buffer-builtins--share-current-text)))))))
  (defun emacs-buffer-builtins--shared-erase-buffer ()
    "`erase-buffer' that publishes the edit to indirect siblings."
    (let ((peers (emacs-buffer-builtins--peer-points (current-buffer))))
      (if (null peers)
          (prog1 (emacs-buffer-builtins--unshared-erase-buffer)
            (emacs-buffer-builtins--share-current-text))
        (let ((size (buffer-size)))
          (prog1 (let ((emacs-buffer-builtins--indirect-insert-owner (current-buffer)))
                   (emacs-buffer-builtins--unshared-erase-buffer))
            (when (> size 0)
              (emacs-buffer-builtins--adjust-peers peers 'erase 1 (1+ size) (- size)))
            (emacs-buffer-builtins--share-current-text))))))
  (defalias 'insert
    (symbol-function 'emacs-buffer-builtins--shared-insert))
  (defalias 'insert-before-markers
    (symbol-function 'emacs-buffer-builtins--shared-insert-before-markers))
  (defalias 'delete-region
    (symbol-function 'emacs-buffer-builtins--shared-delete-region))
  (defalias 'erase-buffer
    (symbol-function 'emacs-buffer-builtins--shared-erase-buffer)))

;; `delete-char' and `insert-char' reach native leaves that do not publish.
;; Their wrappers pass these as the next definition once an indirect buffer
;; has been made, so buffers without one pay nothing.
(defun emacs-buffer-builtins--shared-delete-char (n &optional killflag)
  "`delete-char' below the wrapper, publishing to indirect siblings."
  (let ((peers (emacs-buffer-builtins--peer-points (current-buffer))))
    (if (null peers)
        (emacs-buffer-builtins--delete-char-next n killflag)
      (let ((pt (point))
            (size (buffer-size)))
        (prog1 (let ((emacs-buffer-builtins--indirect-insert-owner (current-buffer)))
                 (emacs-buffer-builtins--delete-char-next n killflag))
          (when (/= size (buffer-size))
            (emacs-buffer-builtins--adjust-peers
             peers 'delete (min pt (+ pt n)) (max pt (+ pt n)) (- (buffer-size) size))
            (emacs-buffer-builtins--share-current-text)))))))

(defun emacs-buffer-builtins--shared-insert-char (char &optional count inherit)
  "`insert-char' below the wrapper, publishing to indirect siblings."
  (let ((peers (emacs-buffer-builtins--peer-points (current-buffer))))
    (if (null peers)
        (emacs-buffer-builtins--insert-char-next char count inherit)
      (let ((start (point))
            (size (buffer-size))
            ;; An inheriting insert takes the Lisp path, which would publish too.
            (emacs-buffer-builtins--indirect-insert-owner (current-buffer)))
        (unwind-protect
            (emacs-buffer-builtins--insert-char-next char count inherit)
          (let ((added (- (buffer-size) size)))
            (when (> added 0)
              (emacs-buffer-builtins--adjust-peers peers 'insert start start added)
              (emacs-buffer-builtins--share-current-text))))))))

;;;; --- change hooks for the user-visible edit primitives ------------------
;; GNU runs `before-change-functions' / `after-change-functions' from the C
;; edit primitives themselves.  Here the public primitives are not built on
;; `nelisp-insert' / `nelisp-delete-region' (the advised layer above), so each
;; public name is wrapped around the same shared notification path.

;;;; --- GNU modification hooks of text properties and overlays ------------
;; GNU runs these from the edit primitives (insdel.c prepare_to_modify_buffer_1,
;; signal_before_change, signal_after_change), textprop.c
;; verify_interval_modification / report_interval_modification and buffer.c
;; report_overlay_modification.  The pending insert hooks and the collected
;; overlay hooks are global, as GNU keeps them: an insertion into a buffer
;; without intervals reports whatever the last verification left behind.

(defvar emacs-buffer-builtins--interval-insert-behind-hooks nil
  "GNU `interval_insert_behind_hooks': set before an insertion, run after it.")
(defvar emacs-buffer-builtins--interval-insert-in-front-hooks nil
  "GNU `interval_insert_in_front_hooks': set before an insertion, run after it.")
(defvar emacs-buffer-builtins--overlay-modification-hooks nil
  "GNU `last_overlay_modification_hooks': (HOOKS . OVERLAY) pairs, in order.")

(defun emacs-buffer-builtins--call-mod-hooks (list &rest args)
  "Call each function of LIST with ARGS (GNU `call_mod_hooks')."
  (while list
    (apply (car list) args)
    (setq list (cdr list))))

(defun emacs-buffer-builtins--verify-interval-modification (start end)
  "The hook part of GNU `verify_interval_modification' for START..END.
Read-only text is not checked here.  Reads the caller's
`inhibit-modification-hooks'."
  (setq emacs-buffer-builtins--interval-insert-behind-hooks nil
        emacs-buffer-builtins--interval-insert-in-front-hooks nil)
  (when (> start end) (let ((tmp start)) (setq start end end tmp)))
  (cond
   ((nelisp--tp-bare-p nelisp--current-buffer start end))
   ((= start end)
      (progn
        (when (> start (point-min))
          (setq emacs-buffer-builtins--interval-insert-behind-hooks
                (get-text-property (1- start) 'insert-behind-hooks)))
        (when (< start (point-max))
          (setq emacs-buffer-builtins--interval-insert-in-front-hooks
                (get-text-property start 'insert-in-front-hooks)))))
   (t (unless inhibit-modification-hooks
      (let ((pos start) (prev nil) (hooks nil))
        (while (and pos (< pos end))
          (let ((mod (get-text-property pos 'modification-hooks)))
            (when (and mod (not (eq mod prev)))
              (push mod hooks)
              (setq prev mod))
            (setq pos (text-property-not-all pos end 'modification-hooks mod))))
        (dolist (h (nreverse hooks))
          (emacs-buffer-builtins--call-mod-hooks h start end)))))))

(defun emacs-buffer-builtins--report-interval-modification (start end)
  "GNU `report_interval_modification': run the pending insert hooks."
  (let ((behind emacs-buffer-builtins--interval-insert-behind-hooks)
        (front emacs-buffer-builtins--interval-insert-in-front-hooks))
    (when behind
      (emacs-buffer-builtins--call-mod-hooks behind start end))
    (when (and front (not (eq front behind)))
      (emacs-buffer-builtins--call-mod-hooks front start end))))

(defun emacs-buffer-builtins--overlay-start-lessp (a b)
  (< (overlay-start a) (overlay-start b)))

(defun emacs-buffer-builtins--report-overlay-modification (start end after &optional lendel)
  "GNU `report_overlay_modification' for START..END.
Before the change (AFTER nil) collect the hooks of the overlays at
START..END and call them with (OVERLAY nil START END); after it, call the
collected ones with (OVERLAY t START END LENDEL)."
  (unless after
    (setq emacs-buffer-builtins--overlay-modification-hooks nil)
    (let ((insertion (= start end)) (found nil))
      (dolist (ov (sort (overlays-in (max 1 (1- start)) (min (1+ (buffer-size)) (1+ end)))
                        #'emacs-buffer-builtins--overlay-start-lessp))
        (let ((ob (overlay-start ov)) (oe (overlay-end ov)))
          (when (and ob oe
                     (<= (- start (if insertion 1 0)) oe)
                     (<= ob (+ end (if insertion 1 0))))
            (when (and insertion (or (= start ob) (= end ob)))
              (let ((prop (overlay-get ov 'insert-in-front-hooks)))
                (when prop (push (cons prop ov) found))))
            (when (and insertion (or (= start oe) (= end oe)))
              (let ((prop (overlay-get ov 'insert-behind-hooks)))
                (when prop (push (cons prop ov) found))))
            (when (and (> end ob) (< start oe))
              (let ((prop (overlay-get ov 'modification-hooks)))
                (when prop (push (cons prop ov) found)))))))
      (setq emacs-buffer-builtins--overlay-modification-hooks (nreverse found))))
  (dolist (entry emacs-buffer-builtins--overlay-modification-hooks)
    (let ((ov (cdr entry)))
      (when (eq (overlay-buffer ov) (current-buffer))
        (let ((list (car entry)))
          (while (consp list)
            (if after
                (funcall (car list) ov t start end lendel)
              (funcall (car list) ov nil start end))
            (setq list (cdr list))))))))

(defun emacs-buffer-builtins--signal-after-change (beg end old-length &optional buffer size)
  "Notify that BEG..END replaced OLD-LENGTH characters (insdel.c
signal_after_change).  BUFFER is the buffer which was changed and SIZE its
size before the change; both default from the current buffer.  The native
edit entries (`nl_fl_hooked') call this when the change hooks changed what
there is to do."
  (let ((buffer (or buffer (current-buffer)))
        (size (or size (- (buffer-size) (- end beg old-length)))))
    (if (and combine-after-change-calls (null before-change-functions)
             (not (nelisp-buffer-overlays nelisp--current-buffer)))
        (progn
          (when (and emacs-buffer-builtins--after-change-buffer
                     (not (eq buffer emacs-buffer-builtins--after-change-buffer)))
            (let ((previous emacs-buffer-builtins--after-change-buffer))
              (emacs-buffer-builtins--flush-after-change previous)
              (emacs-buffer--set-pending-after-change buffer
                    (emacs-buffer--pending-after-change previous))
              (emacs-buffer--set-pending-after-change previous nil)))
          (setq emacs-buffer-builtins--after-change-buffer buffer)
          (emacs-buffer--ensure-ext buffer)
          (let ((pending (emacs-buffer--pending-after-change buffer))
                (tail (- size (1- beg)))
                (delta (- end beg old-length)))
            (if pending
                (progn (aset pending 0 (min beg (aref pending 0)))
                       (aset pending 1 (min tail (aref pending 1)))
                       (aset pending 2 (+ delta (aref pending 2))))
              (emacs-buffer--set-pending-after-change buffer
                    (vector beg tail delta)))))
      (let ((behind emacs-buffer-builtins--interval-insert-behind-hooks)
            (front emacs-buffer-builtins--interval-insert-in-front-hooks))
        (when emacs-buffer-builtins--after-change-buffer
          (emacs-buffer-builtins--flush-after-change
           emacs-buffer-builtins--after-change-buffer))
        (let ((inhibit-modification-hooks t))
          (when after-change-functions
            (emacs-buffer-builtins--run-after-change beg end old-length))
          (setq emacs-buffer-builtins--interval-insert-behind-hooks behind
                emacs-buffer-builtins--interval-insert-in-front-hooks front)
          (when (nelisp-buffer-overlays nelisp--current-buffer)
            (emacs-buffer-builtins--report-overlay-modification
             beg end t old-length))
          (when (= old-length 0)
            (emacs-buffer-builtins--report-interval-modification
             beg end)))))))

(defun emacs-buffer-builtins--public-change (beg end new-length thunk &optional property-change notified span)
  "Run THUNK, one primitive change of BEG..END inserting NEW-LENGTH chars,
with GNU's modification notifications in GNU's order.  THUNK runs with
`inhibit-modification-hooks' t, so inner layers do not notify again.
NOTIFIED means the short edit path has already run `first-change-hook' and
`before-change-functions', and verified the intervals; `all' that the
overlays have been told as well.  SPAN, called after THUNK, returns the
\(BEG END OLD-LENGTH) to report after the change, or nil to report nothing,
for a change whose place the before hooks can move."
  (let ((overlays (nelisp-buffer-overlays nelisp--current-buffer))
        (old-length (- end beg)))
    (when (and (not notified) (nelisp-buffer-text-properties nelisp--current-buffer))
      (emacs-buffer-builtins--verify-interval-modification beg end))
    (if inhibit-modification-hooks
        (funcall thunk)
      (let ((buffer (current-buffer))
            (size (buffer-size)))
        ;; Skip only the pre-edit notification setup when it is known to be
        ;; empty.  The thunk can install after-change or pending state, so the
        ;; post-edit dispatch below must still inspect live state.
        (let ((first-change (and (not notified) (emacs-buffer-builtins--first-change-p))))
          (when (or (and before-change-functions (not notified)) first-change
                    (and overlays (not (eq notified 'all))))
            (let ((inhibit-modification-hooks t))
              (when first-change
                (emacs-buffer-builtins-run-first-change))
              (when (and before-change-functions (not notified))
                (emacs-buffer-builtins--run-before-change beg end))
              (when (and overlays (not (eq notified 'all)))
                (emacs-buffer-builtins--report-overlay-modification beg end nil)))))
        ;; A before-change function can change the text or narrowing.
        ;; Property commits use the original bounds, which must still fit.
        (when (and property-change
                   (if (eq buffer nelisp--current-buffer)
                       (or (< beg (point-min)) (> end (point-max)))
                     (with-current-buffer buffer
                       (or (< beg (point-min)) (> end (point-max))))))
          (signal 'args-out-of-range (list beg end)))
        (prog1 (let ((inhibit-modification-hooks t)) (funcall thunk))
          (if (not span)
              (emacs-buffer-builtins--signal-after-change
               beg (+ beg new-length) old-length buffer size)
            (let ((change (funcall span)))
              (when change
                (emacs-buffer-builtins--signal-after-change
                 (car change) (cadr change) (car (cddr change)) buffer size)))))))))

(defmacro emacs-buffer-builtins--quiet-edit-p ()
  "Like `emacs-buffer-builtins--plain-edit-p', but whatever the undo list."
  '(and (null buffer-read-only)
        (null combine-after-change-calls)
        (null emacs-buffer-builtins--after-change-buffer)
        (null emacs-buffer-builtins--indirect-made)
        (emacs-buffer-builtins--public-quiet-p)))

(defmacro emacs-buffer-builtins--plain-edit-p ()
  "Whether the current native buffer can be edited without the change protocol."
  '(and (eq buffer-undo-list t)
        (emacs-buffer-builtins--quiet-edit-p)))

(defun emacs-buffer-builtins--bare-delete-p (n)
  "Whether deleting N characters at point needs no change protocol.
The buffer has intervals, but the deleted text carries no property, the undo
list is off and nothing is to be notified."
  (and (eq buffer-undo-list t)
       (null buffer-read-only)
       (null combine-after-change-calls)
       (null emacs-buffer-builtins--after-change-buffer)
       (null emacs-buffer-builtins--indirect-made)
       (or inhibit-modification-hooks
           (and (null before-change-functions) (null after-change-functions)
                (not (emacs-buffer-builtins--first-change-p))
                (null emacs-buffer-builtins--interval-insert-behind-hooks)
                (null emacs-buffer-builtins--interval-insert-in-front-hooks)
                (null (nelisp-buffer-overlays nelisp--current-buffer))))
       (nelisp-buffer-text-properties nelisp--current-buffer)
       (let ((pos (+ (point) n)))
         (and (/= n 0) (<= (point-min) pos) (<= pos (point-max))
              (nelisp--tp-bare-p nelisp--current-buffer
                                 (min pos (point)) (max pos (point)))))))

(defun emacs-buffer-builtins--delete-char-other (n killflag)
  "`delete-char' of N characters when the plain native deletion does not apply.
Apart from the wrapper, so that its variables do not enlarge the frame that
every plain deletion sets up."
  (cond
   ;; cmds.c Fdelete_char: with KILLFLAG it is `kill-forward-chars', which
   ;; kills PT..PT+N (`args-out-of-range' outside the accessible text).
   ((and killflag (fixnump n))
    (when (and (< -2 n 2) (fboundp 'undo-auto-amalgamate))
      (undo-auto-amalgamate))
    (kill-region (point) (+ (point) n))
    nil)
   ((and (null killflag) (fixnump n)
         (emacs-buffer-builtins--bare-delete-p n))
    (emacs-buffer-builtins--delete-bare-char n))
   ((and (null killflag) (fixnump n) (/= n 0)
         (let ((other (+ (point) n)))
           (and (<= (point-min) other) (<= other (point-max))
                (emacs-buffer-builtins--short-delete
                 (min (point) other) (max (point) other) n))))
    ;; `delete-char' returns nil.
    nil)
   (t
    (emacs-buffer-builtins--public-delete-char
     (if emacs-buffer-builtins--indirect-made
         #'emacs-buffer-builtins--shared-delete-char
       #'emacs-buffer-builtins--delete-char-next)
     n killflag))))

(defun emacs-buffer-builtins--delete-bare-char (n)
  "Delete N characters that `emacs-buffer-builtins--bare-delete-p' accepted."
  (when (and (< -2 n 2) (fboundp 'undo-auto-amalgamate))
    (undo-auto-amalgamate))
  (let* ((buffer nelisp--current-buffer)
         (tick (nelisp-buffer-tick buffer))
         (lo (min (point) (+ (point) n))))
    (if (nelisp--gb-delete-interval buffer n)
        (nelisp--syntax-keys-shift buffer tick (1- lo) (- (abs n)))
      (emacs-buffer-builtins--delete-char-next n))))

(defun emacs-buffer-builtins--insert-arg-length (arg)
  (if (stringp arg) (length arg) 1))

(defun emacs-buffer-builtins--public-position (value)
  "Return VALUE as an integer position, or nil if it is not one."
  (cond ((integerp value) value)
        ((and (markerp value) (marker-buffer value)) (marker-position value))))

;; gnu562: with no change hook to run (none set, or inhibited), each public
;; wrapper below calls ORIG directly under `inhibit-modification-hooks' t,
;; which is what `emacs-buffer-builtins--change-edit' does for that case
;; (`emacs-buffer-builtins--run-edit', PUBLIC), without the closure, the
;; `apply' and the two calls (erase-buffer +35 us, delete-char +55 us).
(defmacro emacs-buffer-builtins--public-no-hooks-p ()
  "Non-nil when an edit now runs no `before-' or `after-change-functions'."
  '(or inhibit-modification-hooks (and (null before-change-functions) (null after-change-functions))))

(defun emacs-buffer-builtins--public-insert-each (orig args)
  "Insert ARGS one at a time through ORIG, notifying for each, as GNU's
`general_insert_function' does; an empty string notifies nothing."
  (dolist (arg args)
    (unless (or (and (stringp arg) (= (length arg) 0))
                (not (or (stringp arg) (characterp arg))))
      (let ((pt (point)))
        (emacs-buffer-builtins--public-change
         pt pt (emacs-buffer-builtins--insert-arg-length arg)
         (lambda () (funcall orig arg))
         nil nil
         ;; insdel.c reports a string from the old point, a character from
         ;; as far before the new point as it is long.
         (lambda () (list (if (stringp arg) pt (1- (point))) (point) 0)))))
    (unless (or (stringp arg) (characterp arg))
      (signal 'wrong-type-argument (list 'char-or-string-p arg))))
  nil)

(defun emacs-buffer-builtins--insert-interval (args)
  "Insert ARGS, one plain string, natively as an interval of its own.
For a buffer with intervals and nothing to notify, record or inherit.
Return nil, with nothing done, when that does not apply."
  (let ((string (car args))
        (buffer nelisp--current-buffer))
    (and (eq buffer-undo-list t)
         (null (cdr args))
         (stringp string)
         (nelisp-buffer-text-properties buffer)
         (not nelisp--tp-inherit)
         (null emacs-buffer-builtins--indirect-made)
         (null (gethash string nelisp--tp-string-properties))
         (nelisp--tp-bare-p buffer (point) (point))
         (let* ((tick (nelisp-buffer-tick buffer))
                (pos (1- (point)))
                (len (length string))
                (node (nelisp--tp-node len nil)))
           (when (or (nelisp--gb-insert-node buffer node string)
                     ;; Point is inside an interval: cut it first.  The boundary
                     ;; is GNU's whichever path inserts.
                     ;; It also declines an empty string, which must not cut.
                     (and
                      (> len 0)
                      (progn
                       (setf (nelisp-buffer-text-properties buffer)
                             (nelisp--tp-cut (nelisp-buffer-text-properties buffer) pos))
                       (nelisp--gb-insert-node buffer node string))))
             (setq emacs-buffer-builtins--interval-insert-behind-hooks nil
                   emacs-buffer-builtins--interval-insert-in-front-hooks nil)
             (nelisp--syntax-keys-shift buffer tick pos len)
             t)))))

(defun emacs-buffer-builtins--public-insert-args (orig args)
  "Insert ARGS through ORIG with GNU's notifications."
  (cond
   ((emacs-buffer-builtins--public-quiet-p)
    (let ((inhibit-modification-hooks t)) (apply orig args)))
   ;; Only text properties to verify: with no insert hook at point, none
   ;; can turn up for the later arguments either (inserted text inherits
   ;; nothing), so insert them at once, as in the quiet case.
   ((or inhibit-modification-hooks
        (and (null before-change-functions) (null after-change-functions)
             (not (emacs-buffer-builtins--first-change-p))
             (null (nelisp-buffer-overlays nelisp--current-buffer))))
    (cond
     ((and (eq orig 'emacs-buffer-builtins--insert-next)
           (emacs-buffer-builtins--insert-interval args)))
     ((and (nelisp-buffer-text-properties nelisp--current-buffer)
           (or (null (cdr args)) (not inhibit-modification-hooks)))
        (let ((pt (point)))
          (emacs-buffer-builtins--verify-interval-modification pt pt)
          (if (and (not inhibit-modification-hooks)
                   (or emacs-buffer-builtins--interval-insert-behind-hooks
                       emacs-buffer-builtins--interval-insert-in-front-hooks))
              (emacs-buffer-builtins--public-insert-each orig args)
            (let ((inhibit-modification-hooks t)) (apply orig args)))))
     (t (emacs-buffer-builtins--public-insert-each orig args))))
   (t (emacs-buffer-builtins--public-insert-each orig args))))

;; insdel.c prepare_to_modify_buffer_1 starts with Fbarf_if_buffer_read_only:
;; a read-only buffer refuses every non-empty change unless
;; `inhibit-read-only' is set or POS has an `inhibit-read-only' property.
(defun emacs-buffer-builtins--barf-if-buffer-read-only (pos &optional end)
  "Signal like insdel.c prepare_to_modify_buffer_1 before changing POS..END.
First Fbarf_if_buffer_read_only at POS, then textprop.c
`verify_interval_modification' for the `read-only' text property.  END
nil means an insertion at POS."
  (when (and (boundp 'buffer-read-only) buffer-read-only
             (not (and (boundp 'inhibit-read-only) inhibit-read-only))
             (not (and (integerp pos) (<= (point-min) pos) (<= pos (point-max))
                       (get-text-property pos 'inhibit-read-only))))
    (signal 'buffer-read-only (list (current-buffer))))
  (when (integerp pos)
    (emacs-buffer-builtins--verify-read-only-text pos (or end pos))))

(defun emacs-buffer-builtins--text-read-only (propval)
  "Signal `text-read-only' as textprop.c text_read_only does."
  (if (stringp propval)
      (signal 'text-read-only (list propval))
    (signal 'text-read-only nil)))

(defun emacs-buffer-builtins--tmem (sym set)
  "textprop.c TMEM: SYM is in SET, or SET is a non-nil non-list."
  (if (consp set) (memq sym set) set))

(defun emacs-buffer-builtins--verify-read-only-text (start end)
  "The read-only part of textprop.c `verify_interval_modification'.
The hook part is `emacs-buffer-builtins--verify-interval-modification'.
START = END is an insertion: the `read-only' property of the characters
around START blocks it according to `front-sticky' and `rear-nonsticky'.
Otherwise every part of START..END must be writable.  `category' supplies
the properties too, except where GNU reads the plist directly."
  ;; No text properties at all: GNU returns at once (no intervals).
  (when (and (nelisp-buffer-text-properties nelisp--current-buffer)
             (not (nelisp--tp-bare-p nelisp--current-buffer
                                     (min start end) (max start end))))
    (progn
      (when (> start end) (setq start (prog1 end (setq end start))))
      (let ((inhibit (and (boundp 'inhibit-read-only) inhibit-read-only)))
        (if (= start end)
            (when (or (null inhibit) (consp inhibit))
              (let ((after (and (< start (point-max))
                                (get-text-property start 'read-only)))
                    (before (and (> start (point-min))
                                 (get-text-property (1- start) 'read-only))))
                (when (and after (not (memq after (and (consp inhibit) inhibit))))
                  (let ((tem (get-text-property start 'front-sticky)))
                    (when (or (emacs-buffer-builtins--tmem 'read-only tem)
                              (and (null (plist-get (emacs-buffer-builtins--text-properties-at-private start) 'read-only))
                                   (emacs-buffer-builtins--tmem 'category tem)))
                      (emacs-buffer-builtins--text-read-only after))))
                (when (and before (not (memq before (and (consp inhibit) inhibit))))
                  (let ((tem (get-text-property (1- start) 'rear-nonsticky)))
                    (when (and (not (emacs-buffer-builtins--tmem 'read-only tem))
                               (or (plist-get (emacs-buffer-builtins--text-properties-at-private (1- start)) 'read-only)
                                   (not (emacs-buffer-builtins--tmem 'category tem))))
                      (emacs-buffer-builtins--text-read-only before))))))
          (let* ((buffer-ro (and (boundp 'buffer-read-only) buffer-read-only (null inhibit)))
                 ;; The property search includes categories, aliases and
                 ;; defaults, so it can skip all the writable runs up front.
                 (pos (if buffer-ro start
                        (or (text-property-not-all start end 'read-only nil) end))))
            (while (< pos end)
              (let* ((ro (get-text-property pos 'read-only))
                     (implied (or (null ro) (and inhibit (not (consp inhibit)))))
                     (express (or (get-text-property pos 'inhibit-read-only)
                                  (and (consp inhibit) (memq ro inhibit)))))
                (cond ((and (not implied) (not express))
                       (emacs-buffer-builtins--text-read-only ro))
                      ((and (not express) buffer-ro)
                       (signal 'buffer-read-only (list (current-buffer)))))
                (setq pos (or (next-property-change pos nil end) end))))))))))

(defun emacs-buffer-builtins--insert-args-nonempty-p (args)
  "Non-nil when GNU's argument loop would modify before any type error:
the first argument that is neither an empty string nor a valid one stops
the scan (the primitive then signals `wrong-type-argument' itself)."
  (let (found done)
    (while (and args (not done))
      (let ((a (car args)))
        (cond ((characterp a) (setq found t done t))
              ((stringp a) (when (> (length a) 0) (setq found t done t)))
              (t (setq done t))))
      (setq args (cdr args)))
    found))

(defun emacs-buffer-builtins--insertion-recording (orig args)
  "Apply ORIG to ARGS and record the insertion for undo when ORIG did not."
  (if (or (not (boundp 'buffer-undo-list)) (eq buffer-undo-list t)
          (not (fboundp 'files--record-insert)))
      (apply orig args)
    (let* ((beg (point))
           (unmodified (not (buffer-modified-p)))
           (head buffer-undo-list)
           (first (car-safe head))
           (first-cdr (cdr-safe first))
           (result (apply orig args)))
      (when (and (> (point) beg)
                 (eq buffer-undo-list head)
                 (eq (car-safe buffer-undo-list) first)
                 (equal (cdr-safe (car-safe buffer-undo-list)) first-cdr))
        (files--record-insert beg (point) unmodified))
      result)))

(defun emacs-buffer-builtins--public-insert (orig args)
  "Run ORIG (`insert') with change hooks."
  (when (and (not (and inhibit-read-only (not (consp inhibit-read-only))))
             (emacs-buffer-builtins--insert-args-nonempty-p args))
    (emacs-buffer-builtins--barf-if-buffer-read-only (point)))
  (emacs-buffer-builtins--public-insert-args orig args))

(defun emacs-buffer-builtins--public-insert-before-markers (orig args)
  "Run ORIG (`insert-before-markers') with change hooks.
insdel.c insert_from_string_before_markers records undo like `insert'."
  (when (and (not (and inhibit-read-only (not (consp inhibit-read-only))))
             (emacs-buffer-builtins--insert-args-nonempty-p args))
    (emacs-buffer-builtins--barf-if-buffer-read-only (point)))
  (emacs-buffer-builtins--public-insert-args
   (lambda (&rest a) (emacs-buffer-builtins--insertion-recording orig a))
   args))

(defun emacs-buffer-builtins--public-delete-region (orig start end)
  "Run ORIG (`delete-region') on START and END with change hooks."
  (let ((s (emacs-buffer-builtins--public-position start))
        (e (emacs-buffer-builtins--public-position end)))
    (cond ((and s e (not (and (<= (point-min) (min s e)) (<= (max s e) (point-max)))))
           ;; editfns.c validate_region signals before any read-only check.
           (signal 'args-out-of-range (list (current-buffer) start end)))
          ((not (and s e))
           (funcall orig start end))
          ;; insdel.c del_range_1: an empty range changes nothing and runs no
          ;; read-only check or hook.
          ((= s e) nil)
          (t
           (emacs-buffer-builtins--barf-if-buffer-read-only (min s e) (max s e))
           (if (or inhibit-modification-hooks
                   (emacs-buffer-builtins--public-quiet-p))
               (let ((inhibit-modification-hooks t))
                 (when (nelisp-buffer-text-properties nelisp--current-buffer)
                   (setq emacs-buffer-builtins--interval-insert-behind-hooks nil
                         emacs-buffer-builtins--interval-insert-in-front-hooks nil))
                 (emacs-buffer-builtins--delete-checked orig start end (min s e) (max s e)))
             (emacs-buffer-builtins--public-delete
              (min s e) (max s e)
              (lambda (from to)
                (if (and (= from (min s e)) (= to (max s e)))
                    (emacs-buffer-builtins--delete-checked orig start end from to)
                  (emacs-buffer-builtins--delete-checked orig from to from to)))))))))

(defun emacs-buffer-builtins--public-delete (beg end delete &optional notified)
  "Delete BEG..END by calling DELETE with the range, with change hooks.
As insdel.c `del_range_1', the start follows the before hooks' edits, the
end keeps the length within the accessible text, and an empty range then
deletes nothing."
  (let ((marker (copy-marker beg))
        (change nil))
    (emacs-buffer-builtins--public-change
     beg end 0
     (lambda ()
       (let* ((from (marker-position marker))
              (to (min (point-max) (+ from (- end beg)))))
         (set-marker marker nil)
         (when (< from to)
           (setq change (list from from (- to from)))
           (funcall delete from to))))
     nil notified
     (lambda () change))))

(defun emacs-buffer-builtins--delete-checked (orig start end beg finish)
  "Perform the deletion after read-only and hook preparation."
  (let ((inhibit-read-only t))
    (if (eq buffer-undo-list t)
        (funcall orig start end)
      (emacs-buffer-builtins--deletion-recording
       beg finish (lambda () (funcall orig start end)) t))))

(defvar nelisp--delete-marker-undo)

(defun emacs-buffer-builtins--deletion-recording (beg end thunk &optional shift-records)
  "Run THUNK, the primitive deletion of BEG..END, and record it for undo.
Callers run this inside the change protocol, between `before-change-functions'
and `after-change-functions', as del_range_2 calls record_delete: the text,
point and markers are those after the before hooks, and an error in an after
hook does not lose the record.  SHIFT-RECORDS means THUNK can record marker
adjustments as it shifts the native buffer's markers."
  (if (or (not (boundp 'buffer-undo-list)) (eq buffer-undo-list t)
          (not (fboundp 'files--record-delete)) (>= beg end))
      (funcall thunk)
    (let* ((string (buffer-substring beg end))
           (point-before (point))
           (unmodified (not (buffer-modified-p)))
           (capture (and shift-records
                         (nelisp-buffer-markers nelisp--current-buffer)
                         nelisp--current-buffer))
           (markers (unless shift-records (files--deletion-marker-adjustments beg end)))
           (undo-before buffer-undo-list)
           (result (if capture
                       (let ((nelisp--delete-marker-undo capture))
                         (prog1 (funcall thunk)
                           (unless (eq nelisp--delete-marker-undo capture)
                             (setq markers nelisp--delete-marker-undo))))
                     (funcall thunk))))
      ;; Only the primitive ran between the two reads (no hooks), so a moved
      ;; head means the primitive recorded this deletion itself.
      (when (eq buffer-undo-list undo-before)
        ;; The common record is one cons: a modified buffer, a local list
        ;; whose head is not a boundary and no marker to adjust leave
        ;; `files--record-delete' nothing else to add.
        (if (and (not unmodified) (null markers)
                 (consp undo-before) (car undo-before)
                 (local-variable-p 'buffer-undo-list))
            (progn
              (files--note-undoable-change)
              (setq buffer-undo-list
                    (cons (cons string (if (= point-before (+ beg (length string)))
                                           (- beg)
                                         beg))
                          buffer-undo-list)))
          (files--record-delete beg string point-before unmodified markers)))
      result)))

(defun emacs-buffer-builtins--public-erase-buffer (orig)
  "Run ORIG (`erase-buffer') with change hooks."
  ;; buffer.c Ferase_buffer: Fwiden, then del_range (BEG, Z).
  (widen)
  (if (= (buffer-size) 0)
      (let ((inhibit-modification-hooks t)) (funcall orig))
    (emacs-buffer-builtins--barf-if-buffer-read-only (point-min) (point-max))
    (if (emacs-buffer-builtins--public-quiet-p)
        (let ((inhibit-modification-hooks t))
          (if (eq buffer-undo-list t)
              (funcall orig)
            (emacs-buffer-builtins--deletion-recording
             (point-min) (point-max) (lambda () (funcall orig)))))
      (emacs-buffer-builtins--public-change
       (point-min) (point-max) 0
       (lambda ()
         (emacs-buffer-builtins--deletion-recording
          (point-min) (point-max) (lambda () (funcall orig))))))))

(defun emacs-buffer-builtins--insert-char-properties (buffer start length)
  "Keep the compatibility sidecar in sync for non-native buffers."
  (unless (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p buffer))
    (let ((ext (emacs-buffer--native-property-state buffer)))
      (when (and ext (emacs-buffer--ext-text-props ext))
        (let* ((mapping
                (emacs-buffer--tp-after-insert
                 (emacs-buffer--ext-text-props ext) start length))
               (properties
                (emacs-buffer-builtins--native-text-properties-at start buffer)))
          (setq mapping
                (if properties
                    (emacs-buffer--tp-merge mapping start (+ start length) properties)
                  (emacs-buffer--tp-clip mapping start (+ start length))))
          (emacs-buffer--native-property-text-commit
           buffer (nelisp-buffer-size buffer) mapping)
          (when (emacs-buffer-builtins--indirect-family buffer)
            (emacs-buffer-builtins--share-text buffer)))))))

(defun emacs-buffer-builtins--insert-char-recording (orig char count inherit)
  "Call ORIG (`insert-char') and record the insertion for undo, as GNU does."
  ;; Undo-disabled buffers need neither the starting point nor the save tick.
  (if (eq buffer-undo-list t)
      (funcall orig char count inherit)
    (let ((beg (point))
          (unmodified (not (files--current-native-buffer-modified-p))))
      (prog1 (funcall orig char count inherit)
        (when (and (fboundp 'files--record-insert)
                   (boundp 'buffer-undo-list)
                   (not (eq buffer-undo-list t))
                   (> (point) beg))
          (files--record-insert beg (point) unmodified))))))

(defun emacs-buffer-builtins--insert-char-inherit-p ()
  "Return non-nil if insertion needs the inheriting implementation."
  (let ((root (nelisp-buffer-text-properties nelisp--current-buffer)))
    (or (and root
             (let ((offset (1- (point))))
               ;; Sticky properties outside the accessible portion also count.
               (or (nelisp--tp-plist-at offset root)
                   (nelisp--tp-plist-at (1- offset) root))))
        ;; Inheriting inserts reach the Lisp edit path, which publishes to
        ;; indirect siblings.  The plain native leaf doesn't publish.
        (and emacs-buffer-builtins--indirect-made
             (emacs-buffer-builtins--indirect-family nelisp--current-buffer)))))

(defun emacs-buffer-builtins--public-insert-char (orig char &optional count inherit)
  "Run ORIG (`insert-char') with change hooks."
  (progn
    (unless (characterp char)
      (signal 'wrong-type-argument (list 'characterp char)))
    ;; editfns.c Finsert_char: CHECK_CHARACTER, then CHECK_FIXNUM on COUNT.
    (let ((n (or count 1)))
      (unless (fixnump n)
        (signal 'wrong-type-argument (list 'fixnump count)))
      (when (> n 0)
        (emacs-buffer-builtins--barf-if-buffer-read-only (point)))
      (cond
       ((emacs-buffer-builtins--public-quiet-p)
        ;; cmds.c sends one encoded character straight to the edit protocol.
        ;; Reuse the short edit when the caller selected the unshared buffer
        ;; implementation and this quiet change can insert one byte.
        (if (and (eq orig 'emacs-buffer-builtins--insert-char-next)
                 (= n 1) (< char #x80))
            (progn
              (if inhibit-modification-hooks
                  (emacs-buffer-builtins--short-insert-do
                   nelisp--current-buffer (unibyte-string char) (point))
                (let ((inhibit-modification-hooks t))
                  (emacs-buffer-builtins--short-insert-do
                   nelisp--current-buffer (unibyte-string char) (point))))
              nil)
          (setq inherit (and inherit emacs-buffer-builtins--indirect-made
                             (emacs-buffer-builtins--indirect-family nelisp--current-buffer)))
          (if inhibit-modification-hooks
              (emacs-buffer-builtins--insert-char-recording orig char count inherit)
            (let ((inhibit-modification-hooks t))
              (emacs-buffer-builtins--insert-char-recording orig char count inherit)))))
       ((<= n 0)
        (let ((inhibit-modification-hooks t))
          (emacs-buffer-builtins--insert-char-recording orig char count inherit)))
       (t
        ;; GNU inserts from a 4000-byte buffer, notifying once per chunk.
        (let* ((len (if enable-multibyte-characters
                        ;; Bytes of CHAR in Emacs's internal representation.
                        (cond ((< char #x80) 1) ((< char #x800) 2)
                              ((< char #x10000) 3) ((< char #x200000) 4)
                              ((< char #x3FFF80) 5) (t 2))
                      1))
               (chunk (/ (- 4000 (% 4000 len)) len)))
          (while (> n 0)
            (let ((k (min n chunk)) (pt (point)))
              (emacs-buffer-builtins--public-change
               pt pt k
               (lambda ()
                 (prog1 (emacs-buffer-builtins--insert-char-recording
                         orig char k
                         (and inherit (emacs-buffer-builtins--insert-char-inherit-p)))
                   (emacs-buffer-builtins--insert-char-properties
                    (current-buffer) pt k)))
               nil nil
               (lambda () (list (- (point) k) (point) 0)))
              (setq n (- n k))))
          nil))))))

(defun emacs-buffer-builtins--delete-char-sidecar (orig n killflag lo hi)
  "Call ORIG (native `delete-char') and shrink the property sidecar.
The native deletion updates the native intervals but not the sidecar that
`get-text-property' answers from, as `delete-region' does."
  (let ((buffer (current-buffer)))
    (prog1 (funcall orig n killflag)
      (unless (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p buffer))
        (let ((ext (gethash buffer emacs-buffer--state)))
          (when (and ext (emacs-buffer--ext-text-props ext))
            (emacs-buffer--set-ext-text-props
             ext (emacs-buffer--tp-after-delete
                  (emacs-buffer--ext-text-props ext) lo hi))
            (emacs-buffer--increment-ext-modified-tick ext)))))))

(defun emacs-buffer-builtins--public-delete-char (orig n &optional killflag)
  "Run ORIG (`delete-char') with change hooks."
  ;; cmds.c Fdelete_char: consecutive single-character deletions amalgamate.
  (when (and (integerp n) (< (abs n) 2) (fboundp 'undo-auto-amalgamate))
    (undo-auto-amalgamate))
  (cond ((not (and (integerp n) (not killflag)
                   (<= (point-min) (+ (point) n)) (<= (+ (point) n) (point-max))))
         (funcall orig n killflag))
        ((= n 0)
         (let ((inhibit-modification-hooks t)) (funcall orig n killflag)))
        (t
         (let ((lo (min (point) (+ (point) n))) (hi (max (point) (+ (point) n))))
           (emacs-buffer-builtins--barf-if-buffer-read-only lo hi)
           (if (emacs-buffer-builtins--public-quiet-p)
               (let ((inhibit-modification-hooks t))
                 (if (and (boundp 'buffer-undo-list) (eq buffer-undo-list t))
                     (emacs-buffer-builtins--delete-char-sidecar orig n killflag lo hi)
                   (emacs-buffer-builtins--deletion-recording
                    lo hi (lambda () (emacs-buffer-builtins--delete-char-sidecar
                                      orig n killflag lo hi)))))
             (emacs-buffer-builtins--public-delete
              lo hi
              (lambda (from to)
                (emacs-buffer-builtins--deletion-recording
                 from to
                 (lambda ()
                   (if (and (= from lo) (= to hi))
                       (emacs-buffer-builtins--delete-char-sidecar
                        orig n killflag from to)
                     (emacs-buffer-builtins--delete-region-next from to)))))))))))

;;;; --- the short path of an ordinary edit ----------------------------------
;; One string without properties inserted, or one stretch of one interval
;; deleted, in a buffer with nothing unusual: each condition is asked once, the
;; edit, its undo records and the change hooks follow in one function.  Any
;; doubt leaves the edit to the wrappers, with nothing done; a
;; `before-change-functions' that changed what was asked about sends the rest
;; of the edit to `emacs-buffer-builtins--public-change', which does not run
;; it again.

(defmacro emacs-buffer-builtins--short-conditions-p ()
  "Plain reads asked before and again after `before-change-functions'."
  '(and (null buffer-read-only)
        (null combine-after-change-calls)
        (null emacs-buffer-builtins--after-change-buffer)
        (null emacs-buffer-builtins--indirect-made)
        (null (nelisp-buffer-overlays nelisp--current-buffer))
        (not (emacs-buffer-builtins--first-change-p))))

(defun emacs-buffer-builtins--tame-plist-p (plist)
  "Non-nil when PLIST names no property that can refuse or watch an edit."
  (while (and plist
              (not (memq (car plist) '(read-only modification-hooks insert-behind-hooks
                                       insert-in-front-hooks category))))
    (setq plist (cdr (cdr plist))))
  (null plist))

(defun emacs-buffer-builtins--tame-text-p (buffer root beg end)
  "Non-nil when the intervals ROOT of BUFFER leave BEG..END alone.
BEG = END is an insertion and asks about its two neighbours; otherwise BEG..END
must lie inside one interval."
  (let ((size (aref root 4)) (s (1- beg)) (e (1- end)))
    (and (null default-text-properties)
         ;; The names `--tame-plist-p' looks for can have aliases (font-lock
         ;; sets the alist in every buffer, for `face' only).
         (or (null char-property-alias-alist)
             (not (or (assq 'read-only char-property-alias-alist)
                      (assq 'modification-hooks char-property-alias-alist)
                      (assq 'insert-behind-hooks char-property-alias-alist)
                      (assq 'insert-in-front-hooks char-property-alias-alist)
                      (assq 'category char-property-alias-alist))))
         (= size (aref buffer 14))
         (if (= s e)
             (and (or (= s 0)
                      (emacs-buffer-builtins--tame-plist-p
                       (aref (nelisp--tp-find root (1- s) nil) 3)))
                  (or (= s size)
                      (emacs-buffer-builtins--tame-plist-p
                       (aref (nelisp--tp-find root s nil) 3))))
           (let ((node (nelisp--tp-find root s nelisp--tp-fsbox)))
             (and (<= e (+ (aref nelisp--tp-fsbox 0) (aref node 2)))
                  (emacs-buffer-builtins--tame-plist-p (aref node 3))))))))

(defun emacs-buffer-builtins--insert-cleared (pos)
  "The properties an insertion at POS takes from its neighbours and drops.
insdel.c adjusts the intervals first: at a boundary where the sticky merge
of the two sides differs from both, the new text gets an interval of its own,
which `graft_intervals_into_buffer' then clears, recording each property."
  (let ((root (aref nelisp--current-buffer 9))
        (at (1- pos)))
    (when (and root (<= at (aref root 4)) (null default-text-properties))
      (let* ((size (aref root 4))
             (node (and (< at size) (nelisp--tp-find root at nelisp--tp-fsbox)))
             (next (and node (aref node 3))))
        (when (or (null node) (= at (aref nelisp--tp-fsbox 0)))
          (let* ((prev (and (> at 0) (aref (nelisp--tp-find root (1- at) nil) 3)))
                 (merged (and (or prev next) (nelisp--tp-merge-sticky prev next))))
            (and merged
                 (not (nelisp--tp-plists-equal merged prev nil))
                 (not (nelisp--tp-plists-equal merged next nil))
                 merged)))))))

(defun emacs-buffer-builtins--record-cleared (plist beg end)
  "Record for undo that PLIST was taken from the new text BEG..END."
  (unless (eq buffer-undo-list t)
    (while plist
      (push (cons nil (cons (car plist) (cons (car (cdr plist)) (cons beg end))))
            buffer-undo-list)
      (setq plist (cdr (cdr plist))))))

(defun emacs-buffer-builtins--short-insert (string)
  "Insert STRING at point and return t, or return nil with nothing done."
  (let ((buffer nelisp--current-buffer))
    (and (emacs-buffer-builtins--short-conditions-p)
         (not nelisp--tp-inherit)
         (/= (length string) 0)
         (null (gethash string nelisp--tp-string-properties))
         (let ((root (aref buffer 9))
               (pos (point)))
           (and (or (null root) (emacs-buffer-builtins--tame-text-p buffer root pos pos))
                (if (and before-change-functions (not inhibit-modification-hooks))
                    (let ((tick (nelisp-buffer-tick buffer)))
                      (emacs-buffer-builtins--run-before-change pos pos)
                      (if (and (eq buffer nelisp--current-buffer)
                               (= pos (point))
                               (= tick (nelisp-buffer-tick buffer))
                               (emacs-buffer-builtins--short-conditions-p))
                          (emacs-buffer-builtins--short-insert-do buffer string pos)
                        (emacs-buffer-builtins--public-change
                         ;; insdel.c `insert' reports from the old point to
                         ;; the end of the text, wherever a hook moved point.
                         pos pos (if (eq buffer nelisp--current-buffer)
                                     (+ (length string) (- (point) pos))
                                   (length string))
                         (lambda ()
                           (let ((beg (point))
                                 (unmodified (not (files--buffer-modified-value)))
                                 (cleared (emacs-buffer-builtins--insert-cleared (point))))
                             (emacs-buffer-builtins--insert-next string)
                             (files--record-insert beg (point) unmodified)
                             (when cleared
                               (emacs-buffer-builtins--record-cleared cleared beg (point)))))
                         nil t))
                      t)
                  (emacs-buffer-builtins--short-insert-do buffer string pos)
                  t))))))

(defun emacs-buffer-builtins--short-insert-do (buffer string pos)
  "Insert STRING at POS, point of BUFFER: edit, undo record, after hooks."
  (let ((root (aref buffer 9))
        (unmodified nil)
        (cleared nil)
        (end nil))
    (when (and root (not (eq buffer-undo-list t)))
      (setq unmodified (emacs-buffer-builtins--unmodified-p)
            cleared (emacs-buffer-builtins--insert-cleared pos)))
    (if (not root)
        (unless (emacs-buffer-builtins--edit pos pos string t)
          (setq unmodified (emacs-buffer-builtins--unmodified-p))
          (emacs-buffer--native-insert string)
          (setq end t))
      (setq emacs-buffer-builtins--interval-insert-behind-hooks nil
            emacs-buffer-builtins--interval-insert-in-front-hooks nil)
      (let* ((tick (nelisp-buffer-tick buffer))
             (len (length string))
             (node (nelisp--tp-node len nil)))
        (if (or (nelisp--gb-insert-node buffer node string)
                (progn
                  (setf (nelisp-buffer-text-properties buffer)
                        (nelisp--tp-cut (nelisp-buffer-text-properties buffer) (1- pos)))
                  (nelisp--gb-insert-node buffer node string)))
            (nelisp--syntax-keys-shift buffer tick (1- pos) len)
          (let ((inhibit-modification-hooks t))
            (emacs-buffer-builtins--insert-next string)))))
    ;; A nil END after the branch above means the native edit recorded itself.
    (let ((recorded (and (not root) (not end))))
      (setq end (point))
      (unless (or recorded (eq buffer-undo-list t))
        (files--record-edit pos end nil nil unmodified nil)))
    (when cleared
      (emacs-buffer-builtins--record-cleared cleared pos end))
    (when (and after-change-functions (not inhibit-modification-hooks))
      (emacs-buffer-builtins--run-after-change pos end 0))))

(defun emacs-buffer-builtins--short-delete (beg end count)
  "Delete BEG..END, which lies in the accessible text, and return t.
COUNT is the argument of `delete-char', or nil for `delete-region'.  Return
nil with nothing done when the short path does not apply."
  (let ((buffer nelisp--current-buffer))
    (and (emacs-buffer-builtins--short-conditions-p)
         (let ((root (aref buffer 9)))
           (or (null root) (emacs-buffer-builtins--tame-text-p buffer root beg end)))
         (progn
           ;; cmds.c Fdelete_char amalgamates before the change is prepared.
           (when (and count (< -2 count 2) (fboundp 'undo-auto-amalgamate))
             (undo-auto-amalgamate))
           (if (and before-change-functions (not inhibit-modification-hooks))
               (emacs-buffer-builtins--short-delete-hooked buffer beg end count)
             (emacs-buffer-builtins--short-delete-do buffer beg end count))
           t))))

(defvar emacs-buffer-builtins--spare-deletion-marker-table nil
  "One detached, small, empty marker table available to a hooked deletion.")

(defun emacs-buffer-builtins--short-delete-hooked (buffer beg end count)
  "`emacs-buffer-builtins--short-delete' with `before-change-functions' to run."
  (let ((point (point))
        (tick (nelisp-buffer-tick buffer))
        ;; insdel.c keeps the start in a marker across the hooks.  BEG is
        ;; already validated by the short path, so chain a fresh record
        ;; directly instead of going through the public marker operations.
        (marker (record 'nelisp-marker buffer beg)))
    (let ((table (aref buffer 5)))
      (unless table
        (setq table (or emacs-buffer-builtins--spare-deletion-marker-table
                        (make-hash-table :test 'eq :weakness 'key)))
        (setq emacs-buffer-builtins--spare-deletion-marker-table nil)
        (aset buffer 5 table))
      (puthash marker t table))
    (emacs-buffer-builtins--walk-change-hook before-change-functions beg end)
    (let* ((short (and (eq buffer nelisp--current-buffer)
                       (= point (point))
                       (= tick (nelisp-buffer-tick buffer))
                       ;; A hook may have narrowed the buffer.
                       (<= (point-min) beg)
                       (<= end (point-max))
                       (emacs-buffer-builtins--short-conditions-p)))
           ;; insdel.c clips the range to the buffer current after the hooks.
           (from (if short beg (max (marker-position marker) (point-min))))
           (to (if short end (min (+ from (- end beg)) (point-max))))
           ;; The hook may have rebuilt the marker table or switched buffers.
           (owner (aref marker 1))
           (table (and owner (aref owner 5))))
      (when table (remhash marker table))
      (aset marker 1 nil)
      (aset marker 2 1)
      ;; Drop the empty chain before editing, so it cannot force marker-aware
      ;; undo recording.  Reuse only small empty tables; live or large chains
      ;; stay with their buffer for the ordinary marker reclamation path.
      (when table
        (let ((meta (nelisp--hash-meta table)))
          (when (and (zerop (aref meta 1)) (<= (aref meta 3) 64))
            (aset owner 5 nil)
            (setq emacs-buffer-builtins--spare-deletion-marker-table table))))
      (if short
          (emacs-buffer-builtins--short-delete-do buffer beg end count)
        (when (< from to)
          (emacs-buffer-builtins--public-change
           from to 0
           (lambda ()
             ;; A hook that only moved point, or left for another buffer,
             ;; keeps the range.
             ;; COUNT characters from point are the range only when
             ;; the hooks moved, edited and clipped nothing.
             (if (and count
                      (eq buffer nelisp--current-buffer)
                      (= point (point))
                      (= tick (nelisp-buffer-tick buffer))
                      (= to (+ from (- end beg))))
                 (emacs-buffer-builtins--deletion-recording
                  from to (lambda () (emacs-buffer-builtins--delete-char-sidecar
                                      #'emacs-buffer-builtins--delete-char-next
                                      count nil from to)))
               (emacs-buffer-builtins--delete-checked
                #'emacs-buffer-builtins--delete-region-next from to from to)))
           nil t))))))

(defun emacs-buffer-builtins--short-delete-do (buffer beg end count)
  "Delete BEG..END of BUFFER: edit, undo records, after hooks."
  (setq emacs-buffer-builtins--interval-insert-behind-hooks nil
        emacs-buffer-builtins--interval-insert-in-front-hooks nil)
  (cond
   ((emacs-buffer-builtins--edit beg end nil t))
   ((eq buffer-undo-list t)
    (emacs-buffer-builtins--short-delete-text buffer beg end count))
   ;; Marker adjustments: the existing recording knows them.
   ((nelisp-buffer-markers buffer)
    (emacs-buffer-builtins--deletion-recording
     beg end (lambda () (emacs-buffer-builtins--short-delete-text buffer beg end count)) t))
   (t
    (let ((string (if (aref buffer 9)
                      (buffer-substring beg end)
                    (buffer-substring-no-properties beg end)))
          (point (point))
          (unmodified (not (files--current-native-buffer-modified-p)))
          (before buffer-undo-list))
      (emacs-buffer-builtins--short-delete-text buffer beg end count)
      (when (eq buffer-undo-list before)
        (files--record-edit beg end string point unmodified nil)))))
  (when (and after-change-functions (not inhibit-modification-hooks))
    (emacs-buffer-builtins--run-after-change beg beg (- end beg))))

(defun emacs-buffer-builtins--short-delete-text (buffer beg end count)
  "The native deletion of BEG..END of BUFFER, COUNT as for `delete-char'."
  (let ((n (or count
               (cond ((= (point) beg) (- end beg))
                     ((= (point) end) (- beg end))))))
    (cond
     ((and n (not (aref buffer 9)))
      (if (nelisp-buffer-markers buffer)
          ;; The leaf declines with markers, and the Lisp deletion behind it
          ;; must not run the change hooks again.
          (let ((inhibit-modification-hooks t))
            (emacs-buffer-builtins--delete-char-next n))
        (emacs-buffer-builtins--delete-char-next n)))
     ((not (let ((tick (nelisp-buffer-tick buffer)))
             (and n (nelisp--gb-delete-interval buffer n)
                  (progn (nelisp--syntax-keys-shift buffer tick (1- beg) (- beg end)) t))))
      (let ((inhibit-read-only t)
            (inhibit-modification-hooks t))
        (emacs-buffer-builtins--delete-region-next beg end))))))

;; gnu562: installed as named wrappers over the previous definitions (kept
;; as emacs-buffer-builtins--NAME-next), not as :around advice, whose
;; dispatch cost about 10 us per edit (delete-region +40 us over its
;; inner layers).  The public functions above receive the previous
;; definition as ORIG, as the advice did.
(when (and (emacs-buffer-builtins--standalone-p)
           (fboundp 'nelisp-insert))
  (when (fboundp 'insert)
    (unless (fboundp 'emacs-buffer-builtins--insert-next)
      (defalias 'emacs-buffer-builtins--insert-next (symbol-function 'insert)))
    (defun emacs-buffer-builtins--insert-wrapper (&rest args)
      "`insert' running the change hooks."
      (emacs-buffer-builtins--public-insert
       #'emacs-buffer-builtins--insert-next args))
    (defalias 'insert #'emacs-buffer-builtins--insert-wrapper))
  (when (fboundp 'insert-before-markers)
    (unless (fboundp 'emacs-buffer-builtins--insert-before-markers-next)
      (defalias 'emacs-buffer-builtins--insert-before-markers-next
        (symbol-function 'insert-before-markers)))
    (defun emacs-buffer-builtins--insert-before-markers-wrapper (&rest args)
      "Insert at point, advancing every marker there."
      (emacs-buffer-builtins--public-insert-before-markers
       #'emacs-buffer-builtins--insert-before-markers-next args))
    (defalias 'insert-before-markers
      #'emacs-buffer-builtins--insert-before-markers-wrapper))
  (when (fboundp 'delete-region)
    (unless (fboundp 'emacs-buffer-builtins--delete-region-next)
      (defalias 'emacs-buffer-builtins--delete-region-next
        (symbol-function 'delete-region)))
    (defun emacs-buffer-builtins--delete-region-wrapper (start end)
      "`delete-region' running the change hooks."
      (unless (or (and (fixnump start) (eq start end)
                       (<= (point-min) start) (<= start (point-max)))
                  (and (fixnump start) (fixnump end) (/= start end)
                       (emacs-buffer-builtins--edit (min start end) (max start end) nil)))
       (unless (and (fixnump start) (fixnump end) (/= start end)
                   (let ((beg (min start end))
                         (finish (max start end)))
                     (and (<= (point-min) beg) (<= finish (point-max))
                          (emacs-buffer-builtins--short-delete beg finish nil))))
        (emacs-buffer-builtins--public-delete-region
         #'emacs-buffer-builtins--delete-region-next start end))))
    (defalias 'delete-region
      (symbol-function 'emacs-buffer-builtins--delete-region-wrapper)))
  (when (fboundp 'erase-buffer)
    (unless (fboundp 'emacs-buffer-builtins--erase-buffer-next)
      (defalias 'emacs-buffer-builtins--erase-buffer-next
        (symbol-function 'erase-buffer)))
    (defun emacs-buffer-builtins--erase-buffer-wrapper ()
      "`erase-buffer' running the change hooks."
      (emacs-buffer-builtins--public-erase-buffer
       #'emacs-buffer-builtins--erase-buffer-next))
    (defalias 'erase-buffer #'emacs-buffer-builtins--erase-buffer-wrapper))
  (when (fboundp 'insert-char)
    (unless (fboundp 'emacs-buffer-builtins--insert-char-next)
      (defalias 'emacs-buffer-builtins--insert-char-next
        (symbol-function 'insert-char)))
    (defun emacs-buffer-builtins--insert-char-wrapper (char &optional count inherit)
      "`insert-char' running the change hooks."
      (emacs-buffer-builtins--public-insert-char
       (if emacs-buffer-builtins--indirect-made
           #'emacs-buffer-builtins--shared-insert-char
         #'emacs-buffer-builtins--insert-char-next)
       char count inherit))
    (defalias 'insert-char
      (symbol-function 'emacs-buffer-builtins--insert-char-wrapper)))
  (when (fboundp 'delete-char)
    (unless (fboundp 'emacs-buffer-builtins--delete-char-next)
      (defalias 'emacs-buffer-builtins--delete-char-next
        (symbol-function 'delete-char)))
    (defun emacs-buffer-builtins--delete-char-wrapper (n &optional killflag)
      "`delete-char' running the change hooks."
      (if (and (null killflag) (fixnump n)
               (emacs-buffer-builtins--plain-edit-p))
          (progn
            ;; The command-loop bookkeeping can affect other buffers' undo
            ;; histories even when the current buffer has undo disabled.
            (when (and (< -2 n 2) (fboundp 'undo-auto-amalgamate))
              (undo-auto-amalgamate))
            (emacs-buffer-builtins--delete-char-next n))
        (emacs-buffer-builtins--delete-char-other n killflag)))
    (defalias 'delete-char
      (symbol-function 'emacs-buffer-builtins--delete-char-wrapper))))

(defvar emacs-buffer-builtins--indirect-made nil
  "Non-nil once `make-indirect-buffer' has made an indirect buffer.")

(declare-function nelisp-itree--iter-start "nelisp-stdlib-prelude" (tree begin end order))
(declare-function nelisp-itree--iter-next "nelisp-stdlib-prelude" (it))
(declare-function nelisp-ov--build "nelisp-stdlib-prelude" (front-advance rear-advance plist))
(declare-function nelisp-ov--add "nelisp-stdlib-prelude" (b ov begin end))

(defun emacs-buffer-builtins--copy-overlays (from to)
  "Give the buffer TO copies of the overlays of FROM (GNU copy_overlays)."
  ;; An interval node is read with `aref': the prelude's `nelisp-itn-'
  ;; accessors are macros, unknown where this file is byte-compiled.
  (when (nelisp-buffer-overlays from)
    (let ((it (nelisp-itree--iter-start (nelisp-buffer-overlays from)
                                        -1 most-positive-fixnum 1))
          node)
      (while (setq node (nelisp-itree--iter-next it))
        (nelisp-ov--add to (nelisp-ov--build
                            (aref node 10)
                            (aref node 11)
                            (copy-sequence (nelisp-ov--plist (aref node 0))))
                        (aref node 4) (aref node 5))))))

(when (emacs-buffer-builtins--standalone-p)
  (defun buffer-base-buffer (&optional buffer)
    "Return the base buffer of BUFFER when it is an indirect clone."
    (if buffer
        (unless (bufferp buffer)
          (signal 'wrong-type-argument (list 'bufferp buffer)))
      (setq buffer (current-buffer)))
    ;; Line motion asks this on every call (about 6 us for the two table
    ;; lookups).  Until an indirect buffer exists the answer is nil: the
    ;; standalone path below sets the flag, and the clone path fills the
    ;; by-name table.
    (when (or emacs-buffer-builtins--indirect-made
              (> (hash-table-count emacs-buffer--indirect-base-by-name) 0))
      (let ((ext (gethash buffer emacs-buffer--state)))
        (or (and ext (emacs-buffer--ext-base-buffer ext))
            (gethash (buffer-name buffer)
                     emacs-buffer--indirect-base-by-name)))))

  (defun make-indirect-buffer (base-buffer name &optional clone inhibit-buffer-hooks)
    "Create an indirect buffer named NAME sharing BASE-BUFFER's text.
CLONE copies buffer-local bindings.  INHIBIT-BUFFER-HOOKS suppresses
buffer creation and killing hooks in the new buffer."
    (setq emacs-buffer-builtins--indirect-made t)
    (let ((base (get-buffer base-buffer)))
      (unless base (error "No such buffer: ‘%s’" base-buffer))
      (unless (stringp name)
        (signal 'wrong-type-argument (list 'stringp name)))
      (unless (buffer-live-p base) (error "Base buffer has been killed"))
      (when (get-buffer name) (error "Buffer name ‘%s’ is in use" name))
      (if (not (nelisp-buffer-p base))
          (emacs-buffer-clone-indirect-buffer name base)
        (let* ((root (or (buffer-base-buffer base) base))
               (multibyte (and (nelisp--buffer-multibyte-p root) t))
               (buffer (generate-new-buffer name inhibit-buffer-hooks))
               (ext (emacs-buffer--ensure-text-property-ext buffer)))
          (setf (emacs-buffer--ext-base-buffer ext) root)
          (nelisp-buffer-local--initialize-multibyte-cell buffer multibyte)
          (puthash buffer multibyte nelisp--buffer-multibyte-table)
          (nelisp-buffer--copy-text buffer base)
          (setf (nelisp-buffer-narrow-start buffer) (nelisp-buffer-narrow-start root))
          (setf (nelisp-buffer-narrow-end buffer) (nelisp-buffer-narrow-end root))
          (setf (nelisp-buffer-text-properties buffer) (nelisp-buffer-text-properties base)
                (nelisp-buffer-tp-tail buffer) nil)
          (setf (nelisp-buffer-modified buffer) (nelisp-buffer-modified base))
          (setf (nelisp-buffer-tick buffer) (nelisp-buffer-tick base))
          (nelisp-goto-char (nelisp-point root) buffer)
          (when clone
            (let ((base-mark (with-current-buffer base (mark t))))
              (when base-mark
                (with-current-buffer buffer
                  (set-mark base-mark))))
            (emacs-buffer-builtins--copy-overlays root buffer)
            (nelisp-buffer-local--clone root buffer)
            ;; GNU 31.1 buffer.c:944-955 constructor reset policy.
            (emacs-buffer-set-buffer-local-toplevel-value 'buffer-file-name nil buffer)
            (emacs-buffer-set-buffer-local-toplevel-value 'buffer-file-truename nil buffer)
            (emacs-buffer-set-buffer-local-toplevel-value 'buffer-backed-up nil buffer)
            (emacs-buffer-set-buffer-local-toplevel-value 'local-minor-modes nil buffer)
            (emacs-buffer-set-buffer-local-toplevel-value 'buffer-auto-save-file-name nil buffer)
            (emacs-buffer-set-buffer-local-toplevel-value 'buffer-save-without-query nil buffer)
            (emacs-buffer-set-buffer-local-toplevel-value 'buffer-file-number nil buffer))
          (emacs-buffer-set-buffer-local-toplevel-value
           'buffer-undo-list (buffer-local-value 'buffer-undo-list root) buffer)
          (emacs-buffer-set-buffer-local-toplevel-value 'buffer-display-count 0 buffer)
          (when inhibit-buffer-hooks
            (emacs-buffer-set-buffer-local-value 'kill-buffer-hook buffer nil)
            (emacs-buffer-set-buffer-local-value 'kill-buffer-query-functions buffer nil)
            (emacs-buffer-set-buffer-local-value 'buffer-list-update-hook buffer nil))
          (puthash root
                   (cons buffer (or (gethash root emacs-buffer-builtins--indirect-families)
                                    (list root)))
                   emacs-buffer-builtins--indirect-families)
          (when (and clone (local-variable-p 'buffer-stale-function base))
            (with-current-buffer buffer
              (nelisp-buffer-local-kill 'buffer-stale-function)))
          (when clone
            (with-current-buffer buffer
              (run-hooks 'clone-indirect-buffer-hook)))
          buffer)))))

(defun emacs-buffer-builtins--buffer-local-variables (&optional buffer &rest extra)
  "Return fresh bindings for BUFFER, using symbols for locally void values."
  (when extra
    (signal 'wrong-number-of-arguments
            (list 'buffer-local-variables (1+ (length extra)))))
  (setq buffer (or buffer (current-buffer)))
  (unless (bufferp buffer)
    (signal 'wrong-type-argument (list 'bufferp buffer)))
  (let* ((ext (gethash buffer emacs-buffer--state))
         (current (eq buffer (current-buffer))) result)
    (when ext
      (dolist (cell (emacs-buffer--ext-locals ext))
        (let ((symbol (car cell)))
          (push (if current
                    (if (boundp symbol) (cons symbol (symbol-value symbol))
                      symbol)
                  (cons symbol (cdr cell))) result))))
    (let ((cell (assq 'buffer-file-name result))
          (value (emacs-buffer-buffer-local-value 'buffer-file-name buffer)))
      (if cell
          (setcdr cell value)
        (push (cons 'buffer-file-name value) result)))
    (nreverse result)))

(defun emacs-buffer-builtins--kill-all-local-variables (&optional kill-permanent &rest extra)
  "Switch to Fundamental mode and remove current buffer local bindings.
Run `change-major-mode-hook' first.  Preserve `permanent-local' bindings
unless KILL-PERMANENT is non-nil; partially permanent hooks retain only
functions marked with `permanent-local-hook' and the global-hook marker.
Reset the local keymap, syntax and case tables, and mode-line display.

(fn &optional KILL-PERMANENT)"
  (when extra
    (signal 'wrong-number-of-arguments
            (list 'kill-all-local-variables (1+ (length extra)))))
  (unless (fboundp 'emacs-mode-builtins--reset-local-variable)
    (require 'emacs-mode-builtins))
  (run-hooks 'change-major-mode-hook)
  (emacs-mode-builtins--set-local-value 'major-mode 'fundamental-mode)
  (emacs-mode-builtins--set-local-value 'mode-name "Fundamental")
  (use-local-map nil)
  (dolist (binding (buffer-local-variables))
    (let* ((symbol (if (consp binding) (car binding) binding))
           (permanent (get symbol 'permanent-local)))
      (cond
       ;; These GNU buffer slots are always local and are not reset by
       ;; a major-mode change, even with KILL-PERMANENT.  Mode state and
       ;; invisibility are also always local but are reset explicitly.
       ((memq symbol '(major-mode mode-name buffer-invisibility-spec
                       buffer-file-name default-directory buffer-backed-up
                       buffer-saved-size buffer-auto-save-file-name
                       buffer-read-only buffer-undo-list local-minor-modes
                       mark-active point-before-scroll buffer-file-truename
                       buffer-file-format buffer-auto-save-file-format
                       buffer-display-count buffer-display-time
                       enable-multibyte-characters)))
       ((and (not kill-permanent)
             (memq symbol '(truncate-lines buffer-file-coding-system))))
       ;; GNU's resettable builtin buffer slots use native permanence
       ;; flags rather than the symbol's permanent-local property.
       ((memq symbol '(mode-line-format abbrev-mode overwrite-mode
                       auto-fill-function selective-display
                       selective-display-ellipses tab-width truncate-lines
                       word-wrap ctl-arrow fill-column left-margin
                       local-abbrev-table buffer-display-table
                       cache-long-scans bidi-display-reordering
                       bidi-paragraph-direction bidi-paragraph-separate-re
                       bidi-paragraph-start-re buffer-file-coding-system
                       left-margin-width right-margin-width
                       left-fringe-width right-fringe-width
                       fringes-outside-margins scroll-bar-width
                       scroll-bar-height vertical-scroll-bar
                       horizontal-scroll-bar indicate-empty-lines
                       indicate-buffer-boundaries fringe-indicator-alist
                       fringe-cursor-alist scroll-up-aggressively
                       scroll-down-aggressively header-line-format
                       tab-line-format cursor-type line-spacing
                       text-conversion-style cursor-in-non-selected-windows))
        (emacs-mode-builtins--reset-local-variable symbol))
       ((and (not kill-permanent) permanent)
        (when (and (eq permanent 'permanent-local-hook) (boundp symbol))
          (emacs-mode-builtins--set-local-value
           symbol (emacs-mode-builtins--permanent-hook-value
                   (symbol-value symbol)))))
       (t (emacs-mode-builtins--reset-local-variable symbol)))))
  (when (boundp 'buffer-invisibility-spec)
    (emacs-mode-builtins--set-local-value 'buffer-invisibility-spec t))
  (set-syntax-table (standard-syntax-table))
  (when (and (fboundp 'standard-case-table) (fboundp 'set-case-table))
    (set-case-table (standard-case-table)))
  (when (and (fboundp 'standard-category-table) (fboundp 'set-category-table))
    (set-category-table (standard-category-table)))
  (when (boundp 'local-abbrev-table)
    (setq local-abbrev-table (default-value 'local-abbrev-table)))
  (force-mode-line-update)
  nil)

(let ((--local-aliases--
       '((make-local-variable       . emacs-buffer-make-local-variable)
         (make-variable-buffer-local . emacs-buffer-make-variable-buffer-local)
         (buffer-local-variables    . emacs-buffer-builtins--buffer-local-variables)
         (buffer-local-value        . emacs-buffer-buffer-local-value)
         (local-variable-p          . emacs-buffer-local-variable-p)
         (default-value             . emacs-buffer-default-value)
         (default-boundp            . emacs-buffer-default-boundp)
         ;; Public set-default must update the live cell as setq-default does.
         ;; A table-only write leaves Custom :set callbacks' variables unbound.
         (set-default               . emacs-buffer-setq-default-1)
         (kill-local-variable       . emacs-buffer-kill-local-variable)
         (kill-all-local-variables  . emacs-buffer-builtins--kill-all-local-variables))))
  (cond
   ;; The core's own buffer-local primitives are correct; see
   ;; `emacs-buffer--core-locals-p'.
   ((emacs-buffer--core-locals-p) nil)
   (emacs-buffer-builtins--ec-owns-buffers
    (dolist (--cell-- --local-aliases--)
      (fset (car --cell--) (cdr --cell--))))
   (t
    (dolist (--cell-- --local-aliases--)
      (let ((--name-- (car --cell--))
            (--target-- (cdr --cell--)))
        (when (emacs-buffer-builtins--install-function-p --name--)
          (defalias --name-- --target--)))))))

(defun emacs-buffer-builtins-buffer-narrowed-p ()
  "Return non-nil if the current `nelisp-ec' buffer is narrowed."
  (let ((buf (nelisp-ec-current-buffer)))
    (and buf
         (or (nelisp-ec-buffer-narrow-start buf)
             (nelisp-ec-buffer-narrow-end buf))
         t)))

(defun emacs-buffer-builtins-copy-marker (&optional marker-or-integer type)
  "Return a fresh marker copied from MARKER-OR-INTEGER.
nil MARKER-OR-INTEGER returns a detached marker, matching Emacs."
  (let ((marker (nelisp-ec-make-marker)))
    (cond
     ((null marker-or-integer) nil)
     ((nelisp-ec-marker-p marker-or-integer)
      (nelisp-ec-set-marker marker
                            (nelisp-ec-marker-position marker-or-integer)
                            (nelisp-ec-marker-buffer marker-or-integer)))
     ((integerp marker-or-integer)
      (nelisp-ec-set-marker marker marker-or-integer))
     (t
      (signal 'wrong-type-argument
              (list '(or marker integer null) marker-or-integer))))
    (when type
      (nelisp-ec-set-marker-insertion-type marker type))
    marker))

(when (emacs-buffer-builtins--install-function-p 'copy-marker)
  (defalias 'copy-marker #'emacs-buffer-builtins-copy-marker))

(when (emacs-buffer-builtins--install-function-p 'point-min-marker)
  (defun point-min-marker ()
    "Return a marker at `point-min' in the current buffer."
    (copy-marker (point-min))))

(when (emacs-buffer-builtins--install-function-p 'point-max-marker)
  (defun point-max-marker ()
    "Return a marker at `point-max' in the current buffer."
    (copy-marker (point-max))))

(defun emacs-buffer-builtins--text-property-object (object)
  "Return a standalone buffer object, or :string-or-unsupported.

When OBJECT is nil and the standalone runtime already has a current buffer,
resolve that buffer eagerly instead of letting the lower `emacs-buffer' owner
re-discover it indirectly.  The implicit current-buffer path has proven brittle
under the live Magit bridge even when the actual current buffer is valid."
  (cond
   ((null object)
    (let ((buf (and (fboundp 'current-buffer)
                    (ignore-errors (current-buffer)))))
      (if (and buf
               (or (and (fboundp 'buffer-live-p)
                        (buffer-live-p buf))
                   (and (fboundp 'nelisp-ec-buffer-p)
                        (nelisp-ec-buffer-p buf))))
          buf
        nil)))
   ((or (and (fboundp 'nelisp-ec-buffer-p) (nelisp-ec-buffer-p object))
        (and (fboundp 'buffer-live-p) (buffer-live-p object)))
    object)
   ((stringp object) object)
   (t :string-or-unsupported)))

(defun emacs-buffer-builtins--property-target (object)
  "Resolve OBJECT and validate it as a buffer or string."
  (let ((target (emacs-buffer-builtins--text-property-object object)))
    (when (eq target :string-or-unsupported)
      (signal 'wrong-type-argument (list 'buffer-or-string-p object)))
    target))

(defun emacs-buffer-builtins--position (position)
  "Return POSITION as an integer, accepting markers."
  (cond ((integerp position) position)
        ((markerp position) (or (marker-position position) 0))
        (t (signal 'wrong-type-argument
                   (list 'integer-or-marker-p position)))))

(defun emacs-buffer-builtins--property-bounds (object)
  "Return the accessible bounds of buffer or string OBJECT."
  (cond
   ((stringp object) (list 0 (length object)))
   ;; An ec-buffer that the host `set-buffer' cannot select (no native
   ;; buffer bridge): read its bounds through the substrate instead.
   ((and (not (bufferp object))
         (fboundp 'nelisp-ec-buffer-p) (nelisp-ec-buffer-p object)
         (fboundp 'nelisp-ec-set-buffer))
    (let ((saved (nelisp-ec-current-buffer)))
      (unwind-protect
          (progn (nelisp-ec-set-buffer object)
                 (list (nelisp-ec-point-min) (nelisp-ec-point-max)))
        (when saved (nelisp-ec-set-buffer saved)))))
   ;; gnu562: the current buffer needs no switch (`with-current-buffer'
   ;; was most of a text-property read's validation).
   ((eq object (current-buffer)) (list (point-min) (point-max)))
   (t (with-current-buffer object (list (point-min) (point-max))))))

(defun emacs-buffer-builtins--property-range (start end object)
  "Validate and normalize a text-property range in OBJECT."
  (setq start (emacs-buffer-builtins--position start)
        end (emacs-buffer-builtins--position end))
  (let ((start0 start) (end0 end))
    (when (> start end)
      (setq start end0 end start0))
    ;; GNU accepts empty ranges even when they lie outside the object, and
    ;; reports the arguments as given (textprop.c validate_interval_range).
    (unless (= start end)
      (let ((bounds (emacs-buffer-builtins--property-bounds object)))
        (when (or (< start (car bounds)) (> end (cadr bounds)))
          (signal 'args-out-of-range (list start0 end0))))))
  (list start end))

(defun emacs-buffer-builtins--property-read-position (position object)
  "Validate POSITION for a text-property read in OBJECT."
  (setq position (emacs-buffer-builtins--position position))
  (let ((bounds (emacs-buffer-builtins--property-bounds object)))
    (when (or (< position (car bounds)) (> position (cadr bounds)))
      (signal 'args-out-of-range (list position position))))
  position)

(defun emacs-buffer-builtins--text-properties-at-arguments (position object)
  "Return validated POSITION and target OBJECT for `text-properties-at'."
  ;; GNU accepts killed buffers, whose only valid position is 1.
  (let ((target (if (and object (bufferp object))
                    object
                  (emacs-buffer-builtins--property-target object))))
    (setq position (emacs-buffer-builtins--checked-position position))
    (if (and (bufferp target) (not (buffer-live-p target)))
        (unless (= position 1)
          (signal 'args-out-of-range (list position position)))
      (setq position
            (emacs-buffer-builtins--property-read-position position target)))
    (cons position target)))

(defun emacs-buffer-builtins--call-string-property (operation string &rest args)
  "Call the shared string-property provider for STRING and ARGS."
  (emacs-buffer-builtins--call-emacs-buffer
   'emacs-buffer-string-text-property (cons operation (cons string args))))

(defvar buffer-invisibility-spec t
  "Standalone bridge for Emacs's per-buffer invisibility spec.")

(when (fboundp 'make-variable-buffer-local)
  (make-variable-buffer-local 'buffer-invisibility-spec))

;; Doc 33 §8 item 242 (buffer-local swap engine, M2 completion
;; blocker): register Emacs's own `DEFVAR_PER_BUFFER' variables so
;; every buffer switch swaps them regardless of whether a given buffer
;; ever called `make-local-variable' on them.  `buffer-read-only' is
;; the M2 minimal-repro symbol itself (Doc 33 §8: a brand-new buffer
;; must never read back a DIFFERENT buffer's `buffer-read-only' value);
;; `major-mode' and `default-directory' are the other two builtins the
;; M2 magit-status smoke path depends on.  Gated to standalone only —
;; under host Emacs these are genuine C-level per-buffer variables
;; already, so declaring them here too would fight the host's own
;; machinery instead of bridging a gap.
;;
;; `default-directory' is registered conditionally on `boundp': this
;; file (`emacs-buffer-builtins.el') loads BEFORE `emacs-fileio.el''s
;; own `(defvar default-directory "/" ...)' (`emacs-fileio.el' itself
;; `require's this file), so at this point in the load order the name
;; is not bound yet.  Passing an explicit `nil' default here regardless
;; would freeze `nil' into the registered default forever
;; (`emacs-buffer-declare-per-buffer' tracks "a default WAS given" via
;; its own `&rest' arity, so even an explicit `nil' would count) and
;; permanently shadow the real `"/"' default `emacs-fileio.el' goes on
;; to establish moments later — so the unbound case omits the DEFAULT
;; argument entirely, leaving `emacs-buffer-default-value''s ordinary
;; `boundp' fallback to pick up whatever value eventually gets
;; `defvar'd.
(when (and (emacs-buffer-builtins--standalone-p)
           (fboundp 'emacs-buffer-declare-per-buffer))
  ;; GNU's clone hook is a global special variable, not a buffer-local one.
  (defvar clone-indirect-buffer-hook nil
    "Hook run after creating an indirect buffer.")
  ;; An initialized defvar marks this intrinsic special without resetting an
  ;; existing bound value, so dynamic lets remain visible across caller files.
  (defvar buffer-read-only nil)
  (emacs-buffer-declare-per-buffer 'buffer-read-only nil)
  (emacs-buffer-declare-per-buffer 'major-mode 'fundamental-mode)
  ;; Like major-mode, the display name starts fresh in every new buffer.
  ;; Scratch's Lisp Interaction name must not become the global default.
  (emacs-buffer-declare-per-buffer 'mode-name "Fundamental")
  ;; Preserve any live value/default established before this reload.  The
  ;; core intrinsic-initial-value table supplies nil per buffer independently
  ;; of the variable's mutable default.
  (unless (boundp 'buffer-file-name)
    (setq buffer-file-name nil))
  (emacs-buffer-declare-per-buffer 'buffer-file-name nil)
  ;; GNU files.el reads this intrinsic slot before assigning a visited name.
  (defvar buffer-auto-save-file-name nil
    "Name of the current buffer's auto-save file, or nil.")
  (emacs-buffer-declare-per-buffer 'buffer-auto-save-file-name nil)
  (defvar buffer-display-count 0
    "Number of times this buffer has been displayed.")
  (emacs-buffer-declare-per-buffer 'buffer-display-count 0)
  (defvar buffer-backed-up nil
    "Non-nil if this buffer has been backed up.")
  (emacs-buffer-declare-per-buffer 'buffer-backed-up nil)
  (defvar local-minor-modes nil
    "List of minor modes enabled in this buffer.")
  (emacs-buffer-declare-per-buffer 'local-minor-modes nil)
  (if (boundp 'default-directory)
      (emacs-buffer-declare-per-buffer 'default-directory default-directory)
    (emacs-buffer-declare-per-buffer 'default-directory)))

(defun emacs-buffer-builtins--buffer-invisibility-spec ()
  "Return the current buffer's `buffer-invisibility-spec' value."
  (if (and (emacs-buffer-builtins--standalone-p)
           (fboundp 'nelisp-ec-current-buffer)
           (nelisp-ec-current-buffer)
           (fboundp 'emacs-buffer-local-variable-p)
           (emacs-buffer-local-variable-p 'buffer-invisibility-spec
                                          (nelisp-ec-current-buffer)))
      (emacs-buffer-builtins--call-emacs-buffer
       'emacs-buffer-buffer-local-value
       (list 'buffer-invisibility-spec (nelisp-ec-current-buffer)))
    buffer-invisibility-spec))

(defun emacs-buffer-builtins--set-buffer-invisibility-spec (value)
  "Set the current buffer's `buffer-invisibility-spec' to VALUE."
  (if (and (emacs-buffer-builtins--standalone-p)
           (fboundp 'nelisp-ec-current-buffer)
           (nelisp-ec-current-buffer))
      (emacs-buffer-builtins--call-emacs-buffer
       'emacs-buffer-set-buffer-local-value
       (list 'buffer-invisibility-spec (nelisp-ec-current-buffer) value))
    (setq buffer-invisibility-spec value)))

(defun emacs-buffer-builtins-add-to-invisibility-spec (element)
  "Add ELEMENT to `buffer-invisibility-spec'."
  (let ((spec (emacs-buffer-builtins--buffer-invisibility-spec)))
    (when (eq spec t)
      (setq spec (list t)))
    (emacs-buffer-builtins--set-buffer-invisibility-spec
     (cons element spec))))

(defun emacs-buffer-builtins-remove-from-invisibility-spec (element)
  "Remove ELEMENT from `buffer-invisibility-spec'."
  (let ((spec (emacs-buffer-builtins--buffer-invisibility-spec)))
    (emacs-buffer-builtins--set-buffer-invisibility-spec
     (if (consp spec)
         (delete element spec)
       (list t)))))

(defun emacs-buffer-builtins-invisible-p (prop)
  "Return t or 2 when PROP is invisible in the current buffer.
An integer or marker denotes a position whose `invisible' character
property is used.  A matching cons with non-nil cdr requests ellipses."
  (when (or (integerp prop) (markerp prop))
    (setq prop (get-char-property
                (emacs-buffer-builtins--position prop) 'invisible)))
  (when prop
    (let ((spec (and (boundp 'buffer-invisibility-spec)
                     (emacs-buffer-builtins--buffer-invisibility-spec))))
      (if (eq spec t)
          t
        ;; GNU checks the complete value first, then each element of a
        ;; list value in property order.  The first matching rule wins.
        (let ((value prop) (rest prop) (rules spec) result)
          (while (and (consp rules) (not result))
            (let ((entry (car rules)))
              (cond ((eq entry value) (setq result t))
                    ((and (consp entry) (eq (car entry) value))
                     (setq result (if (cdr entry) 2 t)))))
            (setq rules (cdr rules))
            (when (and (null rules) (consp rest))
              (setq value (car rest) rest (cdr rest) rules spec)))
          result)))))

(when (emacs-buffer-builtins--install-function-p 'get-text-property)
  (defun get-text-property (pos prop &optional object)
    "Return text property PROP at POS on buffer or string OBJECT."
    (let ((target (emacs-buffer-builtins--property-target object)))
      (setq pos (emacs-buffer-builtins--property-read-position pos target))
      (if (stringp target)
          (emacs-buffer-builtins--call-string-property 'get target pos prop)
        (emacs-buffer-builtins--call-emacs-buffer
         'emacs-buffer-get-text-property (list pos prop target))))))

(defun emacs-buffer-builtins--native-property-read-target (position object)
  "Return OBJECT's live native buffer for the `text-properties-at' fast path.
POSITION must already be an integer within that buffer's accessible bounds.
Returning nil leaves marker, string, invalid-range and killed-buffer cases to
the compatibility path, which preserves its GNU error data and sidecar rules."
  (let* ((current (current-buffer))
         (target (or object current)))
    (and (fboundp 'nelisp-buffer-p)
         (nelisp-buffer-p target)
         ;; One dynamic liveness check preserves function-cell redefinition
         ;; while replacing the bridge's two checks on the normal path.
         (buffer-live-p target)
         (integerp position)
         (if (eq target current)
             (and (>= position (point-min)) (<= position (point-max)))
           (with-current-buffer target
             (and (>= position (point-min)) (<= position (point-max)))))
         target)))

(defun emacs-buffer-builtins--get-text-property-around (pos prop object)
  "Read property PROP at POS in a string OBJECT with compatibility runs."
  ;; Use the general lookup to validate POS before consulting the sidecar.
  (nelisp--tp-read-property pos prop object)
  (emacs-buffer-string-text-property
   'get object (emacs-buffer-builtins--position pos) prop))

(defun emacs-buffer-builtins--whole-buffer-size (&optional buffer)
  "Return BUFFER's total character count, independent of narrowing."
  (setq buffer (or buffer (current-buffer)))
  (unless (bufferp buffer)
    (signal 'wrong-type-argument (list 'bufferp buffer)))
  (if (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p buffer))
      (nelisp-buffer-size buffer)
    (nelisp-ec-buffer-size buffer)))

(when (fboundp 'nelisp--repr)
  (defalias 'buffer-size #'emacs-buffer-builtins--whole-buffer-size))

;; Retained as a compatibility entry point for older call sites.  The public
;; native `get-text-property' cell remains authoritative for its flattened
;; FX fast path and calls the sidecar helper only for tracked strings.
(defun emacs-buffer-builtins--get-text-property
    (position prop &optional object &rest more)
  "Compatibility entry point for `get-text-property'."
  (when more
    (signal 'wrong-number-of-arguments
            (list 'get-text-property (+ 3 (length more)))))
  (get-text-property position prop object))

(defun emacs-buffer-builtins--text-properties-at-around (orig pos &optional object)
  "Read complete managed sidecar plists before native text properties."
  ;; Native-buffer intervals are the source of truth.  Let their reader do
  ;; final position validation after this guard confirms an in-bounds integer.
  ;; Keep the full path for markers, invalid positions and killed buffers.
  (let ((native-target
         (emacs-buffer-builtins--native-property-read-target pos object)))
    (if native-target
        (funcall orig pos object)
      (let* ((arguments
          (emacs-buffer-builtins--text-properties-at-arguments pos object))
         (pos (car arguments))
         (target (cdr arguments)))
    ;; Validate before ORIG: the native reader has different range errors.
    (unless (and (bufferp target) (not (buffer-live-p target)))
      (let* ((native-value (funcall orig pos object))
             (managed
              (cond
               ((stringp target)
                (gethash target emacs-buffer--string-state))
               ;; A native buffer's intervals are authoritative and keep
               ;; GNU's plist order (newly added properties first); the
               ;; sidecar mirror does not, and costs O(intervals) a read.
               ((and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p target))
                nil)
               (t (gethash target emacs-buffer--state))))
             ;; gnu562: read only when the answer uses it; POS is an
             ;; integer inside TARGET already, the sidecar's only checks.
             (sidecar-value
              (and managed
                   (if (stringp target)
                       (emacs-buffer-builtins--call-string-property
                        'at target pos)
                     (emacs-buffer-builtins--call-emacs-buffer
                      'emacs-buffer-text-property-at (list pos target))))))
        (if managed sidecar-value native-value)))))))

(defun emacs-buffer-builtins--text-properties-at
    (position &optional object &rest more)
  "Native `text-properties-at' that answers managed sidecar plists."
  (if more
      (signal 'wrong-number-of-arguments
              (list 'text-properties-at (+ 2 (length more))))
    (let ((plist (emacs-buffer-builtins--text-properties-at-around
                  #'emacs-buffer-builtins--native-text-properties-at position object)))
      (when (and plist (not (stringp object)))
        (nelisp--syntax-expose-buffer (or object nelisp--current-buffer)))
      plist)))

(defun emacs-buffer-builtins--text-properties-at-private (position &optional object)
  "Like `text-properties-at', for a caller that only reads the plist.
The plist is not retained, so the buffer is not marked as having handed out
a live interval plist; see `nelisp--syntax-expose-buffer'."
  (emacs-buffer-builtins--text-properties-at-around
   #'emacs-buffer-builtins--native-text-properties-at position object))

(when (and (fboundp 'nelisp--buffer-multibyte-p)
           (fboundp 'text-properties-at))
  (unless (fboundp 'emacs-buffer-builtins--native-text-properties-at)
    (defalias 'emacs-buffer-builtins--native-text-properties-at
      (symbol-function 'text-properties-at)))
  (defalias 'text-properties-at
    (symbol-function 'emacs-buffer-builtins--text-properties-at)))

(defun emacs-buffer-builtins--native-property-undo-records
    (target start end operation payload value)
  "Return GNU text-property undo records for OPERATION on TARGET."
  (let ((new-properties (if (eq operation 'put) (list payload value) payload))
        (replace (eq operation 'set))
        (remove-p (memq operation '(remove remove-list)))
        records)
    (dolist (run (nelisp--tp-buffer-undo-runs
                  (nelisp-buffer-text-properties target) start end replace))
      (let* ((begin (car run)) (finish (cadr run)) (old (caddr run)))
        (when replace
          (let ((tail old))
            (while (consp tail)
              (let* ((key (car tail)) (new (nelisp--tp-pl-find new-properties key)))
                (unless (and new (eq (cadr tail) (cadr new)))
                  (push (cons nil (cons key (cons (cadr tail) (cons begin finish))))
                        records)))
              (setq tail (cddr tail)))))
        (let ((tail new-properties) removed)
          (while (consp tail)
            (let* ((key (car tail)) (previous (nelisp--tp-pl-find old key)))
              (when (cond (remove-p (and previous (not (memq key removed))))
                          (replace (null previous))
                          (t (or (null previous) (not (eq (cadr tail) (cadr previous))))))
                (push (cons nil (cons key (cons (cadr previous) (cons begin finish))))
                      records)
                ;; textprop.c changes the interval key by key, so a repeated
                ;; key sees what the earlier one did.
                (cond (remove-p (push key removed))
                      ((not replace) (setq old (cons key (cons (cadr tail) old)))))))
            (setq tail (if (eq operation 'remove-list) (cdr tail) (cddr tail)))))))
    records))

(defvar emacs-buffer-builtins--modification-hooks-seen nil
  "Non-nil once a text-property mutation has set `modification-hooks' or
`category' anywhere: only then can a property change find text-property
modification hooks to run, so only then is its range scanned for them.")

(defun emacs-buffer-builtins--property-change-p (operation start end payload value)
  "Return whether OPERATION can change properties in START..END."
  (nelisp--tp-mutation-needed-p
   (nelisp-buffer-text-properties nelisp--current-buffer)
   start end operation payload value))

(defun emacs-buffer-builtins--property-hooks-p (root start end)
  "Return non-nil when ROOT supplies a modification hook in START..END."
  (and root
       (or emacs-buffer-builtins--modification-hooks-seen
           (assq 'modification-hooks char-property-alias-alist)
           (plist-get default-text-properties 'modification-hooks))
       (let ((low (1- start)) (high (1- end)) found)
         (nelisp--tp-do-span (node position root low high stop)
           (when (nelisp--tp-textget (aref node 3) 'modification-hooks)
             (setq stop t found t)))
         found)))

;; Slot numbers of `emacs-buffer--ext' (see its cl-defstruct): TEXT-PROPS 3,
;; MODIFIED-TICK 4, BASE-BUFFER 6, PROPERTY-DELTA 8 for `nelisp--record-ref'; a
;; record reads through `aref' one higher (the type tag is element 0), which is a
;; direct call, unlike `nelisp--record-ref'.
(defun emacs-buffer-builtins--note-property-commit (buffer)
  "Record a changed native property mapping on BUFFER.
Same effects as (emacs-buffer--native-property-mutation-committed BUFFER t)
for an ext that is already registered, without the generic accessor layers."
  (let ((ext (gethash buffer emacs-buffer--state)))
    (if (not (and ext (fboundp 'nelisp--record-ref)))
        (emacs-buffer--native-property-mutation-committed buffer t)
      (let* ((base (aref ext 7))
             (owner-ext (if base (emacs-buffer--ensure-text-property-ext base) ext)))
        (when (aref ext 4)
          (nelisp--record-set ext 3 nil))
        (when (and (not (eq owner-ext ext)) (aref owner-ext 4))
          (nelisp--record-set owner-ext 3 nil))
        (nelisp--record-set ext 4 (1+ (aref ext 5)))
        (let* ((owner (or base buffer))
               (tick (nelisp-buffer-tick owner))
               (snapshot (gethash owner emacs-buffer--native-char-tick-snapshots))
               (delta (aref owner-ext 9)))
          (unless (and snapshot (= (car snapshot) tick))
            (puthash owner (cons tick delta) emacs-buffer--native-char-tick-snapshots))
          (nelisp--record-set owner-ext 8 (1+ delta)))
        (setq emacs-buffer--char-props-seen t)
        nil))))

(defun emacs-buffer-builtins--commit-native-property-change
    (operation buffer start end payload value change-checked)
  "Apply an interval mutation and record its buffer effects.
CHANGE-CHECKED means preparation has already committed to notifying a change."
  (let* ((undo-enabled (not (eq buffer-undo-list t)))
         (modified-before (and undo-enabled (buffer-modified-p)))
         (records (and undo-enabled
                       (emacs-buffer-builtins--native-property-undo-records
                        buffer start end operation payload value)))
         (root (nelisp-buffer-text-properties buffer))
         (put-p (eq operation 'put))
         (result (nelisp--tp-apply-mutation
                  operation buffer root (1- start) (1- end) payload value)))
    (when (or change-checked result)
      (when (and (not change-checked) root)
        (setq emacs-buffer-builtins--interval-insert-behind-hooks nil
              emacs-buffer-builtins--interval-insert-in-front-hooks nil))
      (emacs-buffer-builtins--note-property-commit buffer)
      ;; textprop.c set_text_properties calls modify_text_properties even
      ;; when no property changes, so it can add the first-change entry alone.
      (when (and (or records (and (eq operation 'set) (not modified-before)))
                 (not (eq buffer-undo-list t)))
        (when (fboundp 'files--note-undoable-change) (files--note-undoable-change))
        (setq buffer-undo-list
              (nconc records (if modified-before buffer-undo-list
                               (cons (cons t 0) buffer-undo-list)))))
      (when (and emacs-buffer-builtins--indirect-made
                 (emacs-buffer-builtins--indirect-family buffer))
        (emacs-buffer-builtins--share-text-properties buffer)))
    (and (not put-p) result)))

(defun emacs-buffer-builtins--note-hook-key (operation payload)
  "Remember that a mutation named `modification-hooks' or `category'."
  (unless emacs-buffer-builtins--modification-hooks-seen
    (when (if (eq operation 'put)
              (memq payload '(modification-hooks category))
            (and (memq operation '(add set))
                 (or (plist-member payload 'modification-hooks)
                     (plist-member payload 'category))))
      (setq emacs-buffer-builtins--modification-hooks-seen t))))

(defun emacs-buffer-builtins--plain-property-keys-p (operation payload)
  "Non-nil when OPERATION on PAYLOAD names no key the interval caches track.
`syntax-table', `category' and `field' notify the syntax and field memos from
`nelisp--tp-apply-mutation' even when the write turns out to change nothing."
  (if (eq operation 'put)
      (not (memq payload '(syntax-table category field)))
    (let ((keys payload) (plistp (not (eq operation 'remove-list))) (plain t))
      (while (and plain (consp keys))
        (when (memq (car keys) '(syntax-table category field))
          (setq plain nil))
        (setq keys (if plistp (cdr-safe (cdr keys)) (cdr keys))))
      plain)))

(defun emacs-buffer-builtins--apply-property-change
    (operation buffer root start end payload value)
  "Apply a mutation that needs no undo record or notification, and commit it.
Same effects as `--commit-native-property-change' with undo disabled."
  (let ((result (nelisp--tp-apply-mutation
                 operation buffer root (1- start) (1- end) payload value)))
    (when result
      (when root
        (setq emacs-buffer-builtins--interval-insert-behind-hooks nil
              emacs-buffer-builtins--interval-insert-in-front-hooks nil))
      (emacs-buffer-builtins--note-property-commit buffer)
      (when (and emacs-buffer-builtins--indirect-made
                 (emacs-buffer-builtins--indirect-family buffer))
        (emacs-buffer-builtins--share-text-properties buffer)))
    (and (not (eq operation 'put)) result)))

(defun emacs-buffer-builtins--mutate-current-text-properties
    (operation start end payload value)
  "Apply a public text-property mutation to the current native buffer."
  (let ((buffer nelisp--current-buffer))
    (unless (integerp start)
      (setq start (emacs-buffer-builtins--checked-position start)))
    (unless (integerp end)
      (setq end (emacs-buffer-builtins--checked-position end)))
    (unless (or (= start end)
                (and (<= (or (nelisp-buffer-narrow-start buffer) 1)
                         (min start end))
                     (<= (max start end)
                         (or (nelisp-buffer-narrow-end buffer)
                             (1+ (nelisp-buffer-len buffer))))))
      ;; textprop.c reports the arguments as given, not sorted.
      (signal 'args-out-of-range (list start end)))
    (when (> start end)
      (let ((old-start start)) (setq start end end old-start)))
    (when (< start end)
      (let* ((root (nelisp-buffer-text-properties buffer))
             (check-read-only (not (and inhibit-read-only (not (consp inhibit-read-only)))))
             (silent inhibit-modification-hooks)
             ;; Font-lock's case (`with-silent-modifications'): nothing has to
             ;; look at the old properties, the write finds out what it changes.
             (direct (and silent (not check-read-only) (eq buffer-undo-list t)))
             ;; One walk over the range answers whether OPERATION changes
             ;; anything, and whether read-only or modification-hooks text
             ;; is in it (bits 1, 2 and 4 of FLAGS).
             (flags (unless direct
                      (let ((hooks-p (or emacs-buffer-builtins--modification-hooks-seen
                                         (assq 'modification-hooks char-property-alias-alist)
                                         (plist-get default-text-properties
                                                    'modification-hooks))))
                        (and root (not (eq operation 'set))
                             (nelisp--tp-range-probe root start end operation
                                                     payload value hooks-p)))))
             (known (and flags (if (= 0 (logand flags 1)) 'same 'diff))))
        (if (and (eq known 'same)
                 (or check-read-only
                     (emacs-buffer-builtins--plain-property-keys-p operation payload)))
            ;; The unchanged range has no read-only check, hook or undo work.
            (progn (emacs-buffer-builtins--note-hook-key operation payload) nil)
          (let* ((quiet (or silent
                            (and (null before-change-functions)
                                 (null after-change-functions)
                                 (not (emacs-buffer-builtins--first-change-p))
                                 (null combine-after-change-calls)
                                 (null emacs-buffer-builtins--after-change-buffer)
                                 (null (nelisp-buffer-overlays buffer))
                                 (not (if flags
                                          ;; Not `/=': its late compiler macro would make
                                          ;; the native row differ from the live code.
                                          (not (= 0 (logand flags 4)))
                                        (emacs-buffer-builtins--property-hooks-p
                                         root start end))))))
                 ;; No read-only text in the range and a writable buffer: nothing to check.
                 (read-only-clear (and flags check-read-only
                                       (= 0 (logand flags 2))
                                       (or inhibit-read-only
                                           (not (and (boundp 'buffer-read-only)
                                                     buffer-read-only))))))
            (emacs-buffer-builtins--note-hook-key operation payload)
            (cond
             ((or direct (and quiet (not check-read-only) (eq buffer-undo-list t)))
              ;; Nothing has to inspect the old properties before the write, and
              ;; with undo disabled there is nothing to record.
              ;; JIT Lock often invalidates a uniformly unfontified run.
              ;; A missing property is distinct from an explicit nil value.
              (unless (and (eq payload 'fontified) (null value) direct root
                           (not (or (aref root 0) (aref root 1)))
                           (eq operation 'put)
                           (let* ((plist (aref root 3))
                                  (entry (if (eq (car plist) 'fontified)
                                             plist
                                           (cddr plist))))
                             (and (eq (car entry) 'fontified)
                                  (null (cadr entry)))))
                (emacs-buffer-builtins--apply-property-change
                 operation buffer root start end payload value)))
             ((and quiet read-only-clear (eq known 'diff) (eq buffer-undo-list t))
              (emacs-buffer-builtins--apply-property-change
               operation buffer root start end payload value))
             ((or (eq known 'diff)
                  (emacs-buffer-builtins--property-change-p
                   operation start end payload value))
              (when (and check-read-only (not read-only-clear))
                (emacs-buffer-builtins--barf-if-buffer-read-only start end))
              (if quiet
                  (progn
                    (when root
                      (setq emacs-buffer-builtins--interval-insert-behind-hooks nil
                            emacs-buffer-builtins--interval-insert-in-front-hooks nil))
                    (emacs-buffer-builtins--commit-native-property-change
                     operation buffer start end payload value t))
                (emacs-buffer-builtins--public-change
                 start end (- end start)
                 (lambda ()
                   (emacs-buffer-builtins--commit-native-property-change
                    operation buffer start end payload value t))
                 t))))))))))

(defun emacs-buffer-builtins--mutate-buffer-text-properties
    (operation object start end payload value)
  "Apply a text-property mutation with OBJECT's buffer locals and hooks."
  (if (eq object nelisp--current-buffer)
      (emacs-buffer-builtins--mutate-current-text-properties
       operation start end payload value)
    (unless (and (nelisp-buffer-p object) (buffer-live-p object))
      (signal 'wrong-type-argument (list 'buffer-or-string-p object)))
    (with-current-buffer object
      (emacs-buffer-builtins--mutate-current-text-properties
       operation start end payload value))))

(defun emacs-buffer-builtins--mirror-string-mutation
    (operation string start end payload value)
  "Keep managed string runs in sync with their native intervals."
  ;; The prelude owns ordinary string intervals. Only strings already
  ;; carrying compatibility runs need a second update.
  (when (and (boundp 'emacs-buffer--string-state)
             (gethash string emacs-buffer--string-state))
    (when (eq operation 'remove-list)
      (let ((properties nil))
        (while (consp payload)
          (push (car payload) properties)
          (push nil properties)
          (setq payload (cdr payload)))
        (setq operation 'remove payload (nreverse properties))))
    (emacs-buffer-string-text-property operation string start end payload value)))

(defun emacs-buffer-builtins-text-properties-at (pos &optional object)
  "Return all text properties at POS in buffer or string OBJECT."
  (let* ((arguments
          (emacs-buffer-builtins--text-properties-at-arguments pos object))
         (pos (car arguments))
         (target (cdr arguments)))
    (unless (and (bufferp target) (not (buffer-live-p target)))
      (if (stringp target)
          (emacs-buffer-builtins--call-string-property 'at target pos)
        (emacs-buffer-builtins--call-emacs-buffer
         'emacs-buffer-text-property-at (list pos target))))))

(when (emacs-buffer-builtins--install-function-p 'text-properties-at)
  (defalias 'text-properties-at
    #'emacs-buffer-builtins-text-properties-at))

(when (emacs-buffer-builtins--install-function-p 'get-char-property)
  (defun get-char-property (pos prop &optional object)
    "Return char property PROP at POS on buffer OBJECT."
    (if (and (null object)
             (fixnump pos)
             ;; No overlays, intervals or default properties: nil, without
             ;; the overlay and sidecar layers.
             (null (nelisp-buffer-overlays nelisp--current-buffer))
             (null default-text-properties)
             (<= (point-min) pos) (<= pos (point-max))
             (nelisp-ov--native-properties-empty-p nelisp--current-buffer))
        nil
      (let ((target (emacs-buffer-builtins--text-property-object object)))
        (unless (eq target :string-or-unsupported)
          (if (stringp target)
              (emacs-buffer-builtins--call-string-property 'get target pos prop)
            (emacs-buffer-builtins--call-emacs-buffer
             'emacs-buffer-get-char-property
             (list pos prop target))))))))

(when (emacs-buffer-builtins--install-function-p 'invisible-p)
  (defalias 'invisible-p #'emacs-buffer-builtins-invisible-p))

(when (emacs-buffer-builtins--install-function-p 'add-to-invisibility-spec)
  (defalias 'add-to-invisibility-spec
    #'emacs-buffer-builtins-add-to-invisibility-spec))

(when (emacs-buffer-builtins--install-function-p 'remove-from-invisibility-spec)
  (defalias 'remove-from-invisibility-spec
    #'emacs-buffer-builtins-remove-from-invisibility-spec))

(defun emacs-buffer-builtins-next-property-change (pos &optional object limit)
  "Return next property change after POS in OBJECT.
String property scans are not yet represented in the standalone
substrate, so unsupported objects return LIMIT or nil."
  (let ((target (emacs-buffer-builtins--text-property-object object)))
    (if (eq target :string-or-unsupported)
        limit
      (emacs-buffer-builtins--call-emacs-buffer
       'emacs-buffer-next-property-change
       (list pos target limit)))))

(defun emacs-buffer-builtins-previous-property-change (pos &optional object limit)
  "Return previous property change before POS in OBJECT.
String property scans are not yet represented in the standalone
substrate, so unsupported objects return LIMIT or nil."
  (let ((target (emacs-buffer-builtins--text-property-object object)))
    (if (eq target :string-or-unsupported)
        limit
      (emacs-buffer-builtins--call-emacs-buffer
       'emacs-buffer-previous-property-change
       (list pos target limit)))))

(defun emacs-buffer-builtins-next-single-property-change
    (pos prop &optional object limit)
  "Return next change after POS for text property PROP in OBJECT."
  (let ((target (emacs-buffer-builtins--text-property-object object)))
    (if (eq target :string-or-unsupported)
        limit
      (emacs-buffer-builtins--call-emacs-buffer
       'emacs-buffer-next-single-property-change
       (list pos prop target limit)))))

(defun emacs-buffer-builtins-previous-single-property-change
    (pos prop &optional object limit)
  "Return previous change before POS for text property PROP in OBJECT."
  (let ((target (emacs-buffer-builtins--text-property-object object)))
    (if (eq target :string-or-unsupported)
        limit
      (emacs-buffer-builtins--call-emacs-buffer
       'emacs-buffer-previous-single-property-change
       (list pos prop target limit)))))

(when (emacs-buffer-builtins--install-function-p 'next-property-change)
  (defalias 'next-property-change
    #'emacs-buffer-builtins-next-property-change))

(when (emacs-buffer-builtins--install-function-p 'previous-property-change)
  (defalias 'previous-property-change
    #'emacs-buffer-builtins-previous-property-change))

(when (emacs-buffer-builtins--install-function-p 'next-single-property-change)
  (defalias 'next-single-property-change
    #'emacs-buffer-builtins-next-single-property-change))

(when (emacs-buffer-builtins--install-function-p 'previous-single-property-change)
  (defalias 'previous-single-property-change
    #'emacs-buffer-builtins-previous-single-property-change))

(defun emacs-buffer-builtins--single-char-property-change
    (pos prop object limit backward)
  "Scan PROP in OBJECT from POS toward LIMIT, including overlays.
BACKWARD selects the previous boundary.  Compare values using `eq'."
  (let* ((target (emacs-buffer-builtins--property-target object))
         (bounds (emacs-buffer-builtins--property-bounds target))
         (lo (car bounds)) (hi (cadr bounds))
         (string (stringp target)))
    (setq pos (emacs-buffer-builtins--position pos))
    (when limit (setq limit (emacs-buffer-builtins--position limit)))
    ;; GNU returns an explicit LIMIT immediately when POS is already beyond
    ;; it in the requested direction, before checking POS against the object
    ;; bounds.  In particular, a backward scan at 0 with limit 1, or at 99
    ;; with limit 100, returns that limit even for a short buffer.
    (unless (and (not string) backward
                 (<= pos (or limit lo)))
      (when (or (< pos lo) (> pos hi))
        (signal 'args-out-of-range
                (if string (list pos pos) (list pos)))))
    (if string
        (let* ((stop (or limit (if backward lo hi)))
               (edge (if backward (max lo stop) (min hi stop)))
               (scan (if backward (1- pos) pos))
               (value (and (>= scan lo) (< scan hi)
                           (get-text-property scan prop target)))
               (found nil))
          (if backward
              (while (and (> scan edge) (not found))
                (if (eq value (get-text-property (1- scan) prop target))
                    (setq scan (1- scan))
                  (setq found scan)))
            (setq scan (1+ scan))
            (while (and (< scan edge) (not found))
              (if (eq value (get-text-property scan prop target))
                  (setq scan (1+ scan))
                (setq found scan))))
          (or found stop))
      (with-current-buffer target
        (let ((stop (if (null limit) (if backward lo hi) limit)))
          (if backward
              (if (<= pos stop)
                  (max lo stop)
                (let ((initial-value
                       (get-char-property (if (<= 0 pos) (1- pos) pos)
                                          prop target))
                      (done nil))
                  (while (not done)
                    (setq pos (previous-char-property-change pos stop))
                    (if (<= pos stop)
                        (progn (setq pos (max lo stop)) (setq done t))
                      (unless (eq (get-char-property (1- pos) prop target)
                                  initial-value)
                        (setq done t))))
                  pos))
            (if (>= pos stop)
                (min hi stop)
              (let ((initial-value (get-char-property pos prop target))
                    (done nil))
                (while (not done)
                  (setq pos (next-char-property-change pos stop))
                  (if (>= pos stop)
                      (progn (setq pos (min hi stop)) (setq done t))
                    (let ((value (get-char-property pos prop target)))
                      (when (or (not (eq value initial-value)) (>= pos hi))
                        (setq done t)))))
                pos))))))))

(when (emacs-buffer-builtins--install-function-p 'next-single-char-property-change)
  (defun next-single-char-property-change (pos prop &optional object limit)
    "Return the next change of PROP, considering overlays and text properties."
    (emacs-buffer-builtins--single-char-property-change
     pos prop object limit nil)))

(when (emacs-buffer-builtins--install-function-p 'previous-single-char-property-change)
  (defun previous-single-char-property-change (pos prop &optional object limit)
    "Return the previous change of PROP, considering overlays and text properties."
    (emacs-buffer-builtins--single-char-property-change
     pos prop object limit t)))

(defvar emacs-buffer-builtins--syntax-property-query-cache nil
  "Last negative whole-buffer syntax property query and its validation state.")

(defun emacs-buffer-builtins--syntax-property-query-around
    (find start end prop value &optional object)
  "Reuse a negative FIND result for repeated whole-buffer syntax queries."
  (if (and (eq prop 'syntax-table) (null value) (null object)
           (integerp start) (integerp end)
           (null default-text-properties)
           (not (or (assq 'syntax-table char-property-alias-alist)
                    (assq 'category char-property-alias-alist)))
           (null (get nil 'syntax-table))
           (= start (point-min)) (= end (point-max)))
      (let* ((buffer (current-buffer))
             (tick (buffer-modified-tick))
             (cached emacs-buffer-builtins--syntax-property-query-cache))
        (if (and cached (eq buffer (aref cached 0))
                 (= tick (aref cached 1))
                 (= start (aref cached 2)) (= end (aref cached 3)))
            (cond
             ((eq (aref cached 4) 'plain) nil)
             ((eq (aref cached 4) 'category)
              (funcall find start end prop value))
             ;; A category can acquire syntax via its symbol plist without
             ;; changing the buffer tick. Check for categories on the first
             ;; reuse, when another whole-buffer search would run anyway.
             ((funcall find start end 'category nil)
              (aset cached 4 'category)
              (funcall find start end prop value))
             (t (aset cached 4 'plain) nil))
          (let ((result (funcall find start end prop value)))
            (unless result
              (setq emacs-buffer-builtins--syntax-property-query-cache
                    (vector buffer tick start end nil)))
            result)))
    (funcall find start end prop value object)))

(when (emacs-buffer-builtins--install-function-p 'text-property-not-all)
  (defun text-property-not-all (start end prop value &optional object)
    "Return the position in [START, END) of OBJECT where PROP first
differs (via `eq') from VALUE, or nil if it never does.  OBJECT may be
a buffer, nil for the current buffer, or a string."
    (let ((target (emacs-buffer-builtins--text-property-object object)))
      (if (stringp target)
          (emacs-buffer-builtins--call-string-property
           'not-all target start end prop value)
        (emacs-buffer-builtins--call-emacs-buffer
         'emacs-buffer-text-property-not-all
         (list start end prop value target))))))

(when (emacs-buffer-builtins--install-function-p 'text-property-any)
  (defun text-property-any (start end prop value &optional object)
    "Return the position in [START, END) of OBJECT where PROP first
matches VALUE via `eq', or nil if it never does.  OBJECT may be a
buffer, nil for the current buffer, or a string."
    (let ((target (emacs-buffer-builtins--text-property-object object)))
      (if (stringp target)
          (emacs-buffer-builtins--call-string-property
           'any target start end prop value)
        (emacs-buffer-builtins--call-emacs-buffer
         'emacs-buffer-text-property-any
         (list start end prop value target))))))

(defun emacs-buffer-builtins-ensure-initial-buffer (&optional name)
  "Ensure standalone NeLisp has a selected initial buffer.
NAME defaults to \"*scratch*\".  If a current buffer already exists,
return it.  Otherwise reuse an existing buffer named NAME or create it,
select it, and return it."
  (let* ((buffer-name (or name "*scratch*"))
         (buf (or (nelisp-ec-current-buffer)
                  (cdr (assoc buffer-name nelisp-ec--buffers))
                  (nelisp-ec-generate-new-buffer buffer-name))))
    (unless (eq (nelisp-ec-current-buffer) buf)
      (nelisp-ec-set-buffer buf))
    buf))

(when (and (emacs-buffer-builtins--standalone-p)
           emacs-buffer-builtins--ec-owns-buffers
           (not (nelisp-ec-current-buffer)))
  (emacs-buffer-builtins-ensure-initial-buffer))

;;;; --- overlays ---------------------------------------------------------

;; Overlay support lives in `emacs-buffer.el', which is large because it
;; also carries text-properties, buffer-local variables, modified ticks,
;; and undo metadata.  Standalone bootstrap does not need that whole layer
;; until an overlay API is actually called, so these unprefixed wrappers
;; lazy-load it on demand.

(when (emacs-buffer-builtins--install-function-p 'overlayp)
  (defun overlayp (object)
    "Return non-nil if OBJECT is an overlay."
    (and (fboundp 'emacs-buffer-overlayp)
         (emacs-buffer-overlayp object))))

(defun emacs-buffer-builtins--call-overlay (function args)
  "Call overlay FUNCTION with the coherent native buffer owner in ARGS."
  (let* ((buffer (current-buffer))
         (slot (cdr (assq function
                          '((emacs-buffer-make-overlay . 3)
                            (emacs-buffer-move-overlay . 4)
                            (emacs-buffer-remove-overlays . 5)
                            (emacs-buffer-overlays-at . 2)
                            (emacs-buffer-overlays-in . 3)
                            (emacs-buffer-next-overlay-change . 2)
                            (emacs-buffer-previous-overlay-change . 2)
                            (emacs-buffer-overlay-lists . 1))))))
    (when (and slot (not (nelisp-ec-buffer-p buffer)))
      (setq args (copy-sequence args))
      (while (< (length args) slot)
        (setq args (append args (list nil))))
      (when (or (null (nth (1- slot) args))
                (eq function 'emacs-buffer-overlays-at))
        (setcar (nthcdr (1- slot) args) buffer)))
    (emacs-buffer-builtins--call-emacs-buffer function args)))

(defun emacs-buffer-builtins--checked-position (position)
  "Return POSITION as an integer, rejecting detached markers."
  (if (integerp position)
      position
    (when (and (markerp position) (not (marker-position position)))
      (signal 'error '("Marker does not point anywhere")))
    (emacs-buffer-builtins--position position)))

(defun emacs-buffer-builtins--overlay-operation (name function args)
  "Apply overlay NAME with GNU argument checks and detached overlay semantics."
  (let* ((arity (cdr (assq name
                         '((overlay-start 1 1) (overlay-end 1 1)
                           (overlay-buffer 1 1) (overlay-properties 1 1)
                           (overlay-put 3 3) (overlay-get 2 2)
                           (move-overlay 3 4) (delete-overlay 1 1)
                           (overlays-at 1 2) (overlays-in 2 2)
                           (previous-overlay-change 1 1)
                           (overlay-lists 0 0)))))
         (count (length args)))
    (when (or (< count (car arity)) (> count (cadr arity)))
      (signal 'wrong-number-of-arguments (list name count))))
  (let ((overlay (car args)))
    (when (memq name '(overlay-start overlay-end overlay-buffer
                      overlay-properties overlay-put overlay-get
                      move-overlay delete-overlay))
      (unless (emacs-buffer-overlayp overlay)
        (signal 'wrong-type-argument (list 'overlayp overlay)))
      ;; Buffer deletion detaches GNU overlays.  Observe that lazily so no
      ;; buffer-wide sweep or kill hook is required by the bridge.
      (let ((buffer (emacs-buffer--overlay-rec-buffer overlay)))
        (when (and buffer (not (buffer-live-p buffer)))
          (setf (emacs-buffer--overlay-rec-buffer overlay) nil))))
    (cond
     ((eq name 'overlay-properties)
      (copy-sequence (emacs-buffer--overlay-rec-properties overlay)))
     ((eq name 'overlay-put)
      (setf (emacs-buffer--overlay-rec-properties overlay)
            (plist-put (emacs-buffer--overlay-rec-properties overlay)
                       (cadr args) (nth 2 args)))
      (nth 2 args))
     ((eq name 'overlay-get)
      (let* ((property (cadr args))
             (properties (emacs-buffer--overlay-rec-properties overlay))
             (value (plist-get properties property))
             (category (plist-get properties 'category)))
        (if (plist-member properties property) value
          (and (symbolp category) category (get category property)))))
     ((eq name 'move-overlay)
      (let* ((old (emacs-buffer--overlay-rec-buffer overlay))
             (buffer (or (nth 3 args) old (current-buffer))))
        (unless (bufferp buffer)
          (signal 'wrong-type-argument (list 'bufferp buffer)))
        (unless (buffer-live-p buffer)
          (signal 'error '("Attempt to move overlay to a dead buffer")))
        (dolist (position (list (cadr args) (nth 2 args)))
          (when (and (markerp position) (not (eq (marker-buffer position) buffer)))
            (signal 'error (list "Marker points into wrong buffer" position))))
        (let* ((start (emacs-buffer-builtins--checked-position (cadr args)))
               (end (emacs-buffer-builtins--checked-position (nth 2 args)))
               (limit (1+ (buffer-size buffer)))
               (low (max 1 (min limit (min start end))))
               (high (max 1 (min limit (max start end)))))
          (when old (emacs-buffer--overlay-remove-rec old overlay))
          (setf (emacs-buffer--overlay-rec-start overlay) low
                (emacs-buffer--overlay-rec-end overlay) high
                (emacs-buffer--overlay-rec-buffer overlay) buffer)
          (emacs-buffer--overlay-insert-sorted buffer overlay)
          overlay)))
     ((eq name 'overlay-lists)
      (let ((ext (gethash (current-buffer) emacs-buffer--state)))
        (list (and ext (copy-sequence (emacs-buffer--ext-overlays ext))))))
     ((eq name 'overlays-at)
      (let* ((position (emacs-buffer-builtins--checked-position (car args)))
             (overlays (emacs-buffer-overlays-at position (current-buffer))))
        (if (not (cadr args)) overlays
          (sort overlays #'emacs-buffer-builtins--overlay-priority-less-p))))
     ((eq name 'overlays-in)
      (let* ((start (emacs-buffer-builtins--checked-position (car args)))
             (end (emacs-buffer-builtins--checked-position (cadr args)))
             (ext (gethash (current-buffer) emacs-buffer--state)) result)
        (when (and ext (<= start end))
          (dolist (ov (emacs-buffer--ext-overlays ext))
            (let ((low (emacs-buffer--overlay-rec-start ov))
                  (high (emacs-buffer--overlay-rec-end ov)))
              (when (or (and (< low end) (> high start))
                        (and (= low high) (<= start low)
                             (or (< low end) (= start end low))))
                (push ov result)))))
        (nreverse result)))
     ((eq name 'previous-overlay-change)
      (let* ((position (emacs-buffer-builtins--checked-position (car args)))
             (previous (point-min))
             (ext (gethash (current-buffer) emacs-buffer--state)))
        (when ext
          (dolist (ov (emacs-buffer--ext-overlays ext))
            (let ((low (emacs-buffer--overlay-rec-start ov))
                  (high (emacs-buffer--overlay-rec-end ov)))
              (when (and (< low position) (> low previous))
                (setq previous low))
              (when (and (< high position) (> high previous))
                (setq previous high)))))
        previous))
     (t (emacs-buffer-builtins--call-overlay function args)))))

(defun emacs-buffer-builtins--overlay-priority-less-p (left right)
  "Return non-nil if LEFT has greater overlay priority than RIGHT."
  (let* ((left-value (overlay-get left 'priority))
         (right-value (overlay-get right 'priority))
         (left-primary (if (consp left-value) (car left-value) left-value))
         (right-primary (if (consp right-value) (car right-value) right-value))
         (left-secondary (and (consp left-value) (cdr left-value)))
         (right-secondary (and (consp right-value) (cdr right-value)))
         (left-start (overlay-start left))
         (left-end (overlay-end left))
         (right-start (overlay-start right))
         (right-end (overlay-end right)))
    (setq left-primary (if (integerp left-primary) left-primary 0)
          right-primary (if (integerp right-primary) right-primary 0))
    (cond
     ((/= left-primary right-primary) (> left-primary right-primary))
     ((and (>= left-start right-start) (<= left-end right-end)
           (or (> left-start right-start) (< left-end right-end))) t)
     ((and (>= right-start left-start) (<= right-end left-end)
           (or (> right-start left-start) (< right-end left-end))) nil)
     (t (> (if (integerp left-secondary) left-secondary 0)
           (if (integerp right-secondary) right-secondary 0))))))

(dolist (--cell--
         '((make-overlay       . emacs-buffer-make-overlay)
           (overlay-start      . emacs-buffer-overlay-start)
           (overlay-end        . emacs-buffer-overlay-end)
           (overlay-buffer     . emacs-buffer-overlay-buffer)
           (overlay-properties . emacs-buffer-overlay-properties)
           (overlay-put        . emacs-buffer-overlay-put)
           (overlay-get        . emacs-buffer-overlay-get)
           (move-overlay       . emacs-buffer-move-overlay)
           (delete-overlay     . emacs-buffer-delete-overlay)
           (remove-overlays    . emacs-buffer-remove-overlays)
           (overlays-at        . emacs-buffer-overlays-at)
           (overlays-in        . emacs-buffer-overlays-in)
           (next-overlay-change . emacs-buffer-next-overlay-change)
           (previous-overlay-change . emacs-buffer-previous-overlay-change)
           (overlay-lists      . emacs-buffer-overlay-lists)
           (copy-overlay       . emacs-buffer-copy-overlay)))
  (let ((--name-- (car --cell--))
        (--target-- (cdr --cell--)))
    (when (emacs-buffer-builtins--install-function-p --name--)
      (fset --name--
            (list 'lambda '(&rest args)
                  (if (memq --name-- '(overlay-start overlay-end overlay-buffer
                                      overlay-properties overlay-put overlay-get
                                      move-overlay delete-overlay overlays-at
                                      overlays-in previous-overlay-change overlay-lists))
                      (list 'emacs-buffer-builtins--overlay-operation
                            (list 'quote --name--)
                            (list 'quote --target--) 'args)
                    (list 'emacs-buffer-builtins--call-overlay
                          (list 'quote --target--) 'args)))))))

(when (emacs-buffer-builtins--install-function-p 'overlay-recenter)
  (defun overlay-recenter (pos)
    "Set the overlay search center to POS in the current buffer.
The sidecar stores overlays in a flat list, so no repartition is needed."
    (emacs-buffer-builtins--position pos)
    nil))

;;;; --- creation / liveness -----------------------------------------------

(when (emacs-buffer-builtins--install-function-p 'buffer-live-p)
  (defun buffer-live-p (object)
    "Return non-nil when OBJECT is a live (non-killed) buffer."
    (and (nelisp-ec-buffer-p object)
         (not (nelisp-ec-buffer-killed-p object)))))

(when (emacs-buffer-builtins--install-function-p 'buffer-name)
  (defun buffer-name (&optional buffer)
    "Return the name of BUFFER (default = current buffer)."
    (cond
     ((null buffer)
      (let ((b (nelisp-ec-current-buffer)))
        (and b (nelisp-ec-buffer-name b))))
     ((nelisp-ec-buffer-p buffer)
      (nelisp-ec-buffer-name buffer))
     (t nil))))

;; Doc 200 adds a distinct unibyte representation for strings, but this
;; compatibility bridge does not implement Emacs's in-place buffer storage
;; conversion.  Measured on NeLisp v1.1.0+1 after loading this bridge, a fresh
;; `nelisp-ec' buffer produced `(t nil t t t)' for (MODE-BEFORE RETURN-NIL
;; MODE-AFTER-NIL RETURN-T MODE-AFTER-T).  Preserve that buffer-layer behavior:
;; return FLAG without changing the underlying `nelisp-text-buffer' mode.
(when (emacs-buffer-builtins--install-function-p 'set-buffer-multibyte)
  (defun set-buffer-multibyte (flag)
    flag))

;;;; --- registry lookup (Phase L1, 2026-05-03) --------------------------

;; S2 coverage batch 5 (2026-09-28): on the standalone, a NATIVE `get-buffer'
;; primitive is already `fboundp' at this point (bound to the reader's own
;; buffer family: `nelisp-buffer-p'/`nelisp-get-buffer', operating on the
;; *scratch* buffer the runtime creates at startup), so
;; the buffer-builtins install predicate used to skip installing this
;; polyfill entirely.  That native `get-buffer' has no notion of this
;; bridge's own `nelisp-ec-buffer' struct (the type `buffer-list' below
;; returns), so `(get-buffer SOME-NELISP-EC-BUFFER)' fell through its `cond'
;; to a `(signal (list \\='stringp buffer-or-name))' clause -- observed via
;; `(with-current-buffer (car (buffer-list)) ...)', which expands (using the
;; native `with-current-buffer') to exactly that call.  Real Emacs's own
;; `get-buffer' accepts either a buffer or a name, so this is a genuine gap,
;; not a deliberate native/bridge split.  Fixed by always installing this
;; polyfill on the standalone (`emacs-buffer-builtins--standalone-p'), and
;; keeping the pre-existing implementation (native primitive or an earlier
;; stub) as an explicit fallback for anything this bridge's own registry
;; does not know about -- e.g. `(get-buffer "*Messages*")' when the native
;; `message' primitive created that buffer natively before this bridge's
;; own `nelisp-ec-generate-new-buffer' ever ran (the same native-buffer case
;; `emacs-special-buffers--ensure-core-buffer' already documents above).
;; Host Emacs is unaffected: `emacs-buffer-builtins--standalone-p' is nil
;; there, so the original `install-function-p' gate alone still applies and
;; the genuine C `get-buffer' is left untouched.
(defvar emacs-buffer-builtins--native-get-buffer
  (and (fboundp 'get-buffer) (symbol-function 'get-buffer))
  "The `get-buffer' implementation in place before this file's own
polyfill replaces it (a native primitive on the standalone, or an earlier
stub).  `get-buffer' below falls back to this for anything it does not
recognize as one of its own `nelisp-ec-buffer' structs or registry
entries, so buffers created outside this bridge keep resolving exactly
as before.")

(when (fboundp 'nl-ffi-call)
  (when (or (emacs-buffer-builtins--install-function-p 'get-buffer)
            (emacs-buffer-builtins--standalone-p))
    (defun get-buffer (buffer-or-name)
      "Phase L1 polyfill: look BUFFER-OR-NAME up in the `nelisp-ec' registry.
When BUFFER-OR-NAME is a buffer object, return it if live else nil.
When it is a string, return the matching buffer record if this bridge
has one; otherwise fall back to `emacs-buffer-builtins--native-get-buffer'
(covers native-only buffers such as *Messages*, and host Emacs's own
buffers when this polyfill is active there)."
      (cond
       ((nelisp-ec-buffer-p buffer-or-name)
	(if (nelisp-ec-buffer-killed-p buffer-or-name)
            nil
          buffer-or-name))
       ((stringp buffer-or-name)
        ;; Resolve once: the compatibility registry may contain many buffers.
        (let ((entry (assoc buffer-or-name nelisp-ec--buffers)))
          (if entry (cdr entry)
            (when emacs-buffer-builtins--native-get-buffer
              (funcall emacs-buffer-builtins--native-get-buffer buffer-or-name)))))
       (emacs-buffer-builtins--native-get-buffer
	(funcall emacs-buffer-builtins--native-get-buffer buffer-or-name))
       (t (signal 'wrong-type-argument (list 'stringp buffer-or-name)))))))

(when (emacs-buffer-builtins--install-function-p 'get-buffer-create)
  (defun get-buffer-create (buffer-or-name &optional inhibit-buffer-hooks)
    "Phase L1 polyfill: get an existing buffer or create a fresh one.
INHIBIT-BUFFER-HOOKS is accepted for API parity but no buffer-hook
subsystem exists yet to honor it.

Creates through the plain `generate-new-buffer' symbol, not the
`nelisp-ec'-prefixed constructor, so the object returned is always the
same buffer representation the currently active `get-buffer' recognizes
-- mirroring GNU's own `Fget_buffer_create' (buffer.c), which builds
through the same primitives `Fget_buffer' uses and never a foreign
buffer representation.  On a standalone image whose prelude already
ships a complete native buffer family (`get-buffer'/`bufferp'/
`current-buffer'/`generate-new-buffer' already `fboundp', so
the buffer-builtins install predicate leaves that family installed
as-is per its C-subr-preservation policy), `generate-new-buffer'
resolves to the SAME native constructor `get-buffer' already
understands.  Calling `nelisp-ec-generate-new-buffer' unconditionally
here used to hand back this repo's own `nelisp-ec-buffer' struct even on
such an image, which the native `get-buffer'/`with-current-buffer' only
recognize via their own `nelisp-buffer-p' record -- the very next lookup
of that buffer then hit their `(t (signal \\='wrong-type-argument
(list \\='stringp buffer-or-name)))' fallback (see
`test/nemacs-process-sync-smoke.el' and
`emacs-buffer-builtins-test/get-buffer-create-buffer-is-recognized-by-get-buffer')."
    (ignore inhibit-buffer-hooks)
    (or (get-buffer buffer-or-name)
        (generate-new-buffer
         (cond
          ((stringp buffer-or-name) buffer-or-name)
          ((nelisp-ec-buffer-p buffer-or-name)
           (nelisp-ec-buffer-name buffer-or-name))
          (t " *unnamed*"))))))

(defun emacs-buffer-builtins--publish-native-buffer-directory (buffer directory)
  "Publish a newly allocated native BUFFER's inherited DIRECTORY."
  (emacs-buffer-builtins--call-emacs-buffer
   #'emacs-buffer-set-buffer-local-value
   (list 'default-directory buffer directory)))

(when (emacs-buffer-builtins--install-function-p 'buffer-list)
  (defun buffer-list (&optional frame)
    "Phase L1 polyfill: return a list of every live buffer in the registry.
FRAME is accepted for API parity (host filters by frame) but the
prefixed substrate has no per-frame buffer affinity, so all live
buffers are returned regardless."
    (ignore frame)
    (let ((acc nil))
      (dolist (cell nelisp-ec--buffers)
        (let ((buf (cdr cell)))
          (when (and buf (not (nelisp-ec-buffer-killed-p buf)))
            (setq acc (cons buf acc)))))
      ;; Reverse for registry-insertion order (= push above prepended).
      (let ((rev nil))
        (while acc
          (setq rev (cons (car acc) rev))
          (setq acc (cdr acc)))
        ;; A native runtime owns one coherent public buffer family.  Legacy
        ;; compatibility objects cannot be passed to its current-buffer,
        ;; bufferp or indirect-buffer APIs.  Their private registry remains
        ;; available to explicit nelisp-ec consumers, not GNU buffer-list.
        (if (fboundp 'nelisp-buffer-list)
            (nelisp-buffer-list)
          rev)))))

;;;; --- current buffer ---------------------------------------------------

;; current-buffer / set-buffer batched into the dolist near the top.

(when (emacs-buffer-builtins--install-function-p 'with-current-buffer)
  (defmacro with-current-buffer (buf &rest body)
    "Phase 9 polyfill: forward to `nelisp-ec-with-current-buffer'."
    (declare (indent 1) (debug (form body)))
    (cons 'nelisp-ec-with-current-buffer (cons buf body))))

(defun emacs-buffer-builtins-buffer-modified-tick (&optional buffer)
  "Return BUFFER's standalone modified tick."
  (emacs-buffer-builtins--call-emacs-buffer
   'emacs-buffer-buffer-chars-modified-tick
   (list buffer)))

;; Previous (possibly native) definition, captured once.  `defvar' keeps the
;; first capture on reload; the bridge function itself is never captured.
(defvar emacs-buffer-builtins--native-buffer-modified-tick
  (and (fboundp 'buffer-modified-tick)
       (not (eq (symbol-function 'buffer-modified-tick)
                'emacs-buffer-builtins-bridge-buffer-modified-tick))
       (symbol-function 'buffer-modified-tick))
  "Definition of `buffer-modified-tick' preceding this bridge, or nil.")

(defun emacs-buffer-builtins--tick-dispatch (native buffer)
  "Return the tick of BUFFER via NATIVE for non-ec buffers, else the ec path."
  (if (or (null native)
          (emacs-buffer-builtins--ec-buffer-p (or buffer (current-buffer))))
      (emacs-buffer-builtins-buffer-modified-tick buffer)
    (let ((value (funcall native buffer)))
      (let* ((target (or buffer (current-buffer)))
             (ext (emacs-buffer--native-property-state target)))
        (+ value (if ext (emacs-buffer--ext-property-delta ext) 0))))))

(defun emacs-buffer-builtins-bridge-buffer-modified-tick (&optional buffer)
  "Return BUFFER's modified tick, deferring to the native one for native buffers."
  ;; gnu562: `emacs-buffer-builtins--tick-dispatch' and
  ;; `emacs-buffer-builtins--ec-buffer-p' inlined (about 2 us of 10).
  (let ((native emacs-buffer-builtins--native-buffer-modified-tick)
        (target (or buffer (current-buffer))))
    (if (or (null native)
            ;; `nelisp-ec-buffer-p' is the costly check: ask it last.
            (and (not (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p target)))
                 ;; An ec buffer is no `bufferp', so check that only after it.
                 (or (and (fboundp 'nelisp-ec-buffer-p) (nelisp-ec-buffer-p target))
                     (unless (bufferp target)
                       (signal 'wrong-type-argument (list 'bufferp target))))))
        (emacs-buffer-builtins-buffer-modified-tick buffer)
      (+ (funcall native buffer)
         (let ((ext (emacs-buffer--native-property-state target)))
           (if ext (emacs-buffer--ext-property-delta ext) 0))))))

(when (emacs-buffer-builtins--install-function-p 'buffer-modified-tick)
  (defalias 'buffer-modified-tick
    #'emacs-buffer-builtins-bridge-buffer-modified-tick))

(defun emacs-buffer-builtins--chars-modified-tick (&optional buffer)
  "Return BUFFER's modified tick as of its most recent text edit."
  (setq buffer (or buffer (current-buffer)))
  (unless (bufferp buffer)
    (signal 'wrong-type-argument (list 'bufferp buffer)))
  (if (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p buffer))
      (let* ((raw (nelisp-buffer-tick buffer))
             (owner (emacs-buffer--native-property-owner buffer))
             (snapshot (gethash owner emacs-buffer--native-char-tick-snapshots))
             (state (gethash owner emacs-buffer--state)))
        (+ 1 raw (cond ((and snapshot (= raw (car snapshot))) (cdr snapshot))
                       (state (emacs-buffer--ext-property-delta state))
                       (t 0))))
    (1+ (nelisp-ec-buffer-text-tick buffer))))

(when (emacs-buffer-builtins--install-function-p 'buffer-chars-modified-tick)
  (defalias 'buffer-chars-modified-tick
    #'emacs-buffer-builtins--chars-modified-tick))

;;;; --- positions ---------------------------------------------------------

;; point / point-min / point-max / goto-char batched into the dolist near
;; the top.

(when (emacs-buffer-builtins--install-function-p 'forward-char)
  (defun forward-char (&optional n)
    "Phase 9 polyfill: move point N (default 1) characters forward.
Bound to C-f / <right>.

Matches the real Emacs C `forward-char' end-of-buffer semantics: when
the target lies past the accessible end, point is clamped to point-max
and `end-of-buffer' is signaled (not `nelisp-ec-args-out-of-range' from
the underlying primitive).  The command loop catches the signal as a
soft non-fatal end-of-buffer message; non-loop callers can wrap in
`condition-case' against `end-of-buffer'."
    (interactive "p")
    (let* ((n (or n 1))
           (p (nelisp-ec-point))
           (lo (nelisp-ec-point-min))
           (hi (nelisp-ec-point-max))
           (target (+ p n)))
      (cond
       ((< target lo)
        (nelisp-ec-goto-char lo)
        (signal 'beginning-of-buffer nil))
       ((> target hi)
        (nelisp-ec-goto-char hi)
        (signal 'end-of-buffer nil))
       (t
        (nelisp-ec-goto-char target)
        t)))))

(when (emacs-buffer-builtins--install-function-p 'backward-char)
  (defun backward-char (&optional n)
    "Phase 9 polyfill: move point N (default 1) characters backward.
Bound to C-b / <left>.

Symmetric to `forward-char' for `beginning-of-buffer' / `end-of-buffer'
clamp + signal semantics."
    (interactive "p")
    (setq n (or n 1))
    (unless (integerp n)
      (signal 'wrong-type-argument (list 'fixnump n)))
    (let ((target (- (point) n)) (lo (point-min)) (hi (point-max)))
      (cond ((< target lo) (goto-char lo) (signal 'beginning-of-buffer nil))
            ((> target hi) (goto-char hi) (signal 'end-of-buffer nil))
            (t (goto-char target) nil)))))

;; buffer-size batched into the dolist near the top.

;;;; --- text mutation + accessors ----------------------------------------

;; insert / erase-buffer / delete-region batched into the dolist near the
;; top.

(defun emacs-buffer-builtins--ec-char-after (&optional pos)
  "Return character at POS, or nil at end of accessible buffer."
  (let ((p (or pos (nelisp-ec-point))))
    (if (and (integerp p)
             (>= p (nelisp-ec-point-min))
             (< p (nelisp-ec-point-max)))
        (aref (nelisp-ec-buffer-substring p (1+ p)) 0)
      nil)))

(defun emacs-buffer-builtins--ec-char-before (&optional pos)
  "Return character before POS, or nil at beginning of accessible buffer."
  (let ((p (or pos (nelisp-ec-point))))
    (if (and (integerp p)
             (> p (nelisp-ec-point-min))
             (<= p (nelisp-ec-point-max)))
        (aref (nelisp-ec-buffer-substring (1- p) p) 0)
      nil)))

(defun emacs-buffer-builtins-following-char ()
  "Return character at point, or 0 at end of accessible buffer."
  (or (emacs-buffer-builtins--ec-char-after) 0))

(defun emacs-buffer-builtins-preceding-char ()
  "Return character before point, or 0 at beginning of accessible buffer."
  (or (emacs-buffer-builtins--ec-char-before) 0))

(dolist (--cell--
         '((char-after     . emacs-buffer-builtins-char-after)
           (char-before    . emacs-buffer-builtins-char-before)
           (following-char . emacs-buffer-builtins-following-char)
           (preceding-char . emacs-buffer-builtins-preceding-char)))
  (let ((--name-- (car --cell--))
        (--target-- (cdr --cell--)))
    (when (emacs-buffer-builtins--install-function-p --name--)
      (defalias --name-- --target--))))

(defun emacs-buffer-builtins--substrate-subst-char-in-region
    (start end fromchar tochar)
  "Replace FROMCHAR with TOCHAR in the nelisp-ec current buffer."
  (let ((text (nelisp-ec-buffer-substring start end))
        (i 0) (changed nil) (replacement ""))
    (while (< i (length text))
      (let ((ch (aref text i)))
        (when (= ch fromchar)
          (setq ch tochar changed t))
        (setq replacement (concat replacement (string ch))))
      (setq i (1+ i)))
    (when changed
      (nelisp-ec-save-excursion
        (nelisp-ec-goto-char start)
        (nelisp-ec-delete-region start end)
        (nelisp-ec-insert replacement)))
    nil))

(defun emacs-buffer-builtins--subst-char-region-position (position)
  "Validate POSITION as `subst-char-in-region' does, then resolve markers."
  (unless (or (integerp position) (markerp position))
    (signal 'wrong-type-argument (list 'integer-or-marker-p position)))
  (emacs-buffer-builtins--position position))

(defun emacs-buffer-builtins-subst-char-in-region
    (start end fromchar tochar &optional noundo)
  "Replace FROMCHAR with TOCHAR between START and END.
Preserve point, markers and text properties.  NOUNDO suppresses
recording replacement undo."
  (setq start (emacs-buffer-builtins--subst-char-region-position start)
        end (emacs-buffer-builtins--subst-char-region-position end))
  (if (emacs-buffer-builtins--ec-current-p)
      (emacs-buffer-builtins--ec-subst-char-in-region
       start end fromchar tochar)
    (emacs-buffer-builtins--host-subst-char-in-region
     start end fromchar tochar noundo)))

(defun emacs-buffer-builtins--ec-current-p ()
  "Return non-nil when the current buffer lives on the ec substrate only.
That is the case when no native buffer bridge exists and the ec current
buffer is set, so the host `current-buffer' is unrelated to it."
  (and (not (fboundp 'nelisp--repr))
       (fboundp 'nelisp-ec-current-buffer)
       (let ((cur (nelisp-ec-current-buffer)))
         (and cur (nelisp-ec-buffer-p cur)))))

(defun emacs-buffer-builtins--ec-subst-char-in-region
    (start end fromchar tochar)
  "`subst-char-in-region' over the ec current buffer, preserving point."
  (unless (characterp fromchar)
    (signal 'wrong-type-argument (list 'characterp fromchar)))
  (unless (characterp tochar)
    (signal 'wrong-type-argument (list 'characterp tochar)))
  (when (> start end)
    (let ((saved start)) (setq start end end saved)))
  (when (or (< start (nelisp-ec-point-min)) (> end (nelisp-ec-point-max)))
    (signal 'args-out-of-range
            (list (nelisp-ec-current-buffer) start end)))
  (let ((text (copy-sequence (nelisp-ec-buffer-substring start end)))
        (i 0) (changed nil))
    (while (< i (length text))
      (when (= (aref text i) fromchar)
        (aset text i tochar)
        (setq changed t))
      (setq i (1+ i)))
    (when changed
      (let ((saved-point (nelisp-ec-point)))
        (nelisp-ec-goto-char start)
        (nelisp-ec-delete-region start end)
        (nelisp-ec-insert text)
        (nelisp-ec-goto-char saved-point))))
  nil)

(defun emacs-buffer-builtins--host-subst-char-in-region
    (start end fromchar tochar &optional noundo)
  "`subst-char-in-region' over the native current buffer."
  (when (> start end)
    (let ((saved start)) (setq start end end saved)))
  (when (or (< start (point-min)) (> end (point-max)))
    (signal 'args-out-of-range (list (current-buffer) start end)))
  (unless (characterp fromchar)
    (signal 'wrong-type-argument (list 'characterp fromchar)))
  (unless (characterp tochar)
    (signal 'wrong-type-argument (list 'characterp tochar)))
  (when (and (if (and (fboundp 'nelisp--buffer-multibyte-p)
                       (nelisp-buffer-p (current-buffer)))
                  (nelisp--buffer-multibyte-p (current-buffer))
                (and (boundp 'enable-multibyte-characters)
                     enable-multibyte-characters))
             (/= (string-bytes (string fromchar))
                 (string-bytes (string tochar))))
    (error "Characters in ‘subst-char-in-region’ have different byte-lengths"))
  (if (not (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p (current-buffer))))
      (let ((text (buffer-substring start end)) (saved-point (point)))
        (when (memq fromchar (append text nil))
          (unwind-protect
              (progn (goto-char start) (delete-region start end)
                     (insert (mapconcat (lambda (c) (string (if (eq c fromchar) tochar c)))
                                        text "")))
            (goto-char saved-point))))
    (unless (nelisp--buffer-multibyte-p (current-buffer))
      ;; GNU keeps the low byte of each character.
      (setq fromchar (logand fromchar 255) tochar (logand tochar 255)))
    (let ((first (emacs-buffer-builtins--subst-char-next fromchar start end)))
      (when first
        ;; editfns.c Fsubst_char_in_region: the first match calls modify_text
        ;; (POS, END), whose prepare_to_modify_buffer checks the buffer and the
        ;; text from there to END and runs the before-change hooks.
        (emacs-buffer-builtins--barf-if-buffer-read-only first end)
        (emacs-buffer-builtins--subst-char-prepare first end)
        ;; The hooks may have changed the text: GNU starts over.
        (when (or (< start (point-min)) (> end (point-max)))
          (signal 'args-out-of-range (list (current-buffer) start end)))
        (let ((pos (emacs-buffer-builtins--subst-char-next fromchar start end))
              (places nil))
          (while pos
            (setq places (cons pos places)
                  pos (emacs-buffer-builtins--subst-char-next fromchar (1+ pos) end)))
          (if (null places)
              (emacs-buffer-builtins--subst-char-touch first end noundo)
            (let* ((changed (car (last places))) (size (- (1+ (car places)) changed)))
              ;; signal_after_change covers the first to the last match.
              (emacs-buffer-builtins--public-change
               changed (+ changed size) size
               (lambda ()
                 (emacs-buffer-builtins--subst-char-replace
                  (nreverse places) first end fromchar tochar noundo))
               nil 'all)))))))
  nil)

(defun emacs-buffer-builtins--subst-char-next (char start end)
  "Return the first position from START and before END holding CHAR, or nil."
  (and (< start end)
       (let ((index (nelisp--gb-find-char nelisp--current-buffer char
                                          (1- start) (1- end) 1)))
         (and (>= index 0) (1+ index)))))

(defun emacs-buffer-builtins--subst-char-prepare (beg end)
  "Verify and announce a change of BEG..END, as insdel.c prepare_to_modify_buffer."
  (when (nelisp-buffer-text-properties nelisp--current-buffer)
    (emacs-buffer-builtins--verify-interval-modification beg end))
  (unless inhibit-modification-hooks
    (let ((first-change (emacs-buffer-builtins--first-change-p))
          (inhibit-modification-hooks t))
      (when first-change (emacs-buffer-builtins-run-first-change))
      (when before-change-functions
        (emacs-buffer-builtins--run-before-change beg end))
      (when (nelisp-buffer-overlays nelisp--current-buffer)
        (emacs-buffer-builtins--report-overlay-modification beg end nil)))))

(defun emacs-buffer-builtins--subst-char-touch (first end noundo)
  "Count the change of FIRST..END, as insdel.c modify_text; NOUNDO as given."
  (let* ((buffer nelisp--current-buffer)
         (old-native (nelisp-buffer-modified buffer)) (old (buffer-modified-p))
         ;; One tick of a NOUNDO change leaves the buffer unmodified.
         (keep (and noundo (= (- end first) 1))))
    (setf (nelisp-buffer-tick buffer)
          (+ (nelisp-buffer-tick buffer) (nelisp--case-modiff-ticks (- end first)))
          (nelisp-buffer-tcache buffer) nil
          (nelisp-buffer-modified buffer) (if keep old-native t))
    (emacs-buffer-builtins--share-text buffer)
    ;; The file layer can own a separate saved-modification flag.
    (when (fboundp 'set-buffer-modified-p)
      (if keep
          (if (fboundp 'restore-buffer-modified-p)
              (restore-buffer-modified-p old)
            (set-buffer-modified-p old))
        (set-buffer-modified-p t)))))

(defun emacs-buffer-builtins--subst-char-replace (places first end fromchar tochar noundo)
  "Store TOCHAR over FROMCHAR at PLACES, a change announced for FIRST..END.
The text is replaced in place, so markers and property intervals stay.  GNU
records every character on its own (undo.c record_change), unless NOUNDO."
  (let* ((buffer nelisp--current-buffer) (point (point))
         (wide (nelisp--buffer-multibyte-p buffer))
         (new (if wide (string tochar) (unibyte-string tochar)))
         (undo (and (not noundo) (not (eq buffer-undo-list t))))
         (records buffer-undo-list))
    (when undo
      ;; undo.c record_point, before the first change record of a command.
      (unless (buffer-modified-p) (setq records (cons (cons t 0) records)))
      (when (and (null (car-safe buffer-undo-list)) (fboundp 'files--undo-point-context))
        (let ((context (files--undo-point-context)))
          (when (and context (eq (car context) buffer) (/= (cdr context) (car places)))
            (setq records (cons (cdr context) records)))))
      (dolist (pos places)
        (setq records
              (cons (cons pos (1+ pos))
                    (cons (cons (if wide (string fromchar) (unibyte-string fromchar))
                                (if (= point (1+ pos)) (- pos) pos))
                          records))))
      (when (fboundp 'files--note-undoable-change) (files--note-undoable-change))
      (setq buffer-undo-list records))
    (dolist (pos places) (nelisp--gb-overwrite buffer (1- pos) new))
    (emacs-buffer-builtins--subst-char-touch first end noundo)))

(defun emacs-buffer-builtins--install-subst-char-in-region-p ()
  "Return non-nil when the subst-char-in-region bridge should be installed."
  (or (get 'subst-char-in-region 'emacs-stub-bulk)
      (not (fboundp 'subst-char-in-region))
      (not (boundp 'emacs-version))
      (fboundp 'nelisp--write-stdout-bytes)))

(when (emacs-buffer-builtins--install-subst-char-in-region-p)
  (defalias 'subst-char-in-region
    #'emacs-buffer-builtins-subst-char-in-region))

(when (emacs-buffer-builtins--install-function-p 'delete-char)
  (defun delete-char (n &optional killflag)
    "Phase 9 polyfill: delete N characters forward (negative = backward).
KILLFLAG accepted for host API parity but ignored in MVP.
Forwards to `nelisp-ec-delete-char'.  Bound to C-d.

The `(interactive \"p\")' form supplies N from the prefix-arg, so a
keymap dispatch with no prefix passes N=1.  Without this form,
`call-interactively' would build an empty arg list and crash on the
required N parameter (= the same lambda-arity-mismatch that bit
`delete-backward-char' before its 2026-05-04 fix)."
    (interactive "p")
    (ignore killflag)
    (if (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p (current-buffer)))
        ;; The standalone core's buffers (`with-temp-buffer',
        ;; `find-file-noselect', ...) are native; the ec layer below never sees
        ;; them.  Same contract as Fdelete_char.
        (let ((pos (+ (point) n)))
          (cond ((< pos (point-min)) (signal 'beginning-of-buffer nil))
                ((> pos (point-max)) (signal 'end-of-buffer nil))
                (t (delete-region (min pos (point)) (max pos (point)))))
          nil)
      (nelisp-ec-delete-char n))))

;; buffer-string / buffer-substring / buffer-substring-no-properties
;; batched into the dolist near the top.

;;;; --- save-* family ----------------------------------------------------

(when (emacs-buffer-builtins--install-function-p 'save-excursion)
  (defmacro save-excursion (&rest body)
    "Phase 9 polyfill: expand to `nelisp-ec-save-excursion' semantics."
    (declare (indent 0) (debug (body)))
    (nelisp-ec--save-excursion-form body)))

(when (emacs-buffer-builtins--install-function-p 'save-restriction)
  (defmacro save-restriction (&rest body)
    "Phase 9 polyfill: expand to `nelisp-ec-save-restriction' semantics."
    (declare (indent 0) (debug (body)))
    (nelisp-ec--save-restriction-form body)))

(when (emacs-buffer-builtins--install-function-p 'save-current-buffer)
  (defmacro save-current-buffer (&rest body)
    "Phase 9 polyfill: expand to `nelisp-ec-save-current-buffer' semantics."
    (declare (indent 0) (debug (body)))
    (nelisp-ec--save-current-buffer-form body)))

;; Doc 33 §8 item 242: the vendor NeLisp stdlib's own `setq-default'
;; (`vendor/nelisp/lisp/nelisp-stdlib-eval-special.el') is a plain
;; `setq' alias ("NeLisp has no buffer-local"), so without this
;; polyfill every buffer would share one poisoned default the moment
;; ANY buffer ran `setq-default' on a per-buffer symbol — e.g.
;; the magit bridge buffer-defaults helper's own
;; `(setq-default buffer-read-only nil)' would otherwise never persist
;; once `magit-section-mode' next sets the GLOBAL `buffer-read-only' to
;; `t' via ordinary `setq'.  Each SYM/VALUE pair routes through
;; `emacs-buffer-setq-default-1' (function, not macro, since macro
;; expansion here just needs to call something once per pair).
(when (emacs-buffer-builtins--install-function-p 'setq-default)
  (defmacro setq-default (&rest pairs)
    "Phase 9/Doc 33 item 242 polyfill: route through the swap engine.
Supersedes the vendor NeLisp stdlib `setq-default' (plain `setq' alias)
— see the commentary immediately above this form."
    (let (forms (rest pairs))
      (while rest
        (push (list 'emacs-buffer-setq-default-1
                     (list 'quote (car rest)) (cadr rest))
              forms)
        (setq rest (cddr rest)))
      (cons 'progn (nreverse forms)))))

(defun emacs-buffer-builtins--restriction-limits (buffer)
  "Return BUFFER's innermost labeled restriction, if it has a non-nil label."
  (let* ((ext (gethash buffer emacs-buffer--state))
         (entry (and ext (car (emacs-buffer--labeled-restrictions buffer)))))
    (and entry (car entry) entry)))

(defun emacs-buffer-builtins--restricted-narrow (original start end &optional buffer)
  "Call ORIGINAL narrowing to START and END within BUFFER's label limits."
  (setq buffer (or buffer (current-buffer)))
  (let ((entry (emacs-buffer-builtins--restriction-limits buffer)))
    (if entry
        (let* ((lo (marker-position (nth 1 entry)))
               (hi (marker-position (nth 2 entry)))
               (s (max lo (min hi (min start end))))
               (e (max lo (min hi (max start end)))))
          (funcall original s e buffer))
      (funcall original start end buffer))))

(defun emacs-buffer-builtins--restricted-widen (original &optional buffer)
  "Widen BUFFER up to its current labeled restriction."
  (setq buffer (or buffer (current-buffer)))
  (let ((entry (emacs-buffer-builtins--restriction-limits buffer)))
    (if entry
        (nelisp-narrow-to-region (marker-position (nth 1 entry))
                                (marker-position (nth 2 entry)) buffer)
      (funcall original buffer))))

(defun emacs-buffer-builtins--save-labeled-restriction (original &rest body)
  "Save labels and the core restriction around BODY."
  (ignore original)
  (let ((state (make-symbol "restriction-state")))
    (list 'let (list (list state '(emacs-buffer-builtins--save-restriction-state)))
          (list 'unwind-protect (cons 'progn body)
                (list 'emacs-buffer-builtins--restore-restriction-state state)))))

(defun emacs-buffer-builtins--save-restriction-state ()
  "Save the accessible range and any active labels for the current buffer."
  (let* ((buffer nelisp--current-buffer)
         (state (nelisp--save-restriction))
         (stack (and emacs-buffer--event-states
                     (emacs-buffer-builtins--label-stack buffer))))
    (if stack (vector buffer stack state) state)))

(defun emacs-buffer-builtins--restore-restriction-state (state)
  "Restore the accessible range and any labels in STATE."
  (cond
   ((vectorp state)
    (unwind-protect
        (emacs-buffer-builtins--restore-label-stack (aref state 0) (aref state 1))
      (nelisp--restore-restriction (aref state 2))))
   (emacs-buffer--event-states
    (let ((buffer (if (consp state) (nelisp-marker-buffer (car state)) state)))
      (unwind-protect
          (when buffer (emacs-buffer-builtins--restore-label-stack buffer nil))
        (nelisp--restore-restriction state))))
   (t (nelisp--restore-restriction state))))

(defun emacs-buffer-builtins--label-stack (buffer)
  "Retain the label stack for BUFFER without allocating state."
  (let ((state (emacs-buffer--event-state buffer)))
    (when state
      (emacs-buffer-builtins--retain-label-stack (aref state 0)))))

(defun emacs-buffer-builtins--retain-label-stack (stack)
  "Retain STACK's head; each head in turn owns its tail."
  (when stack
    (let ((count (nthcdr 3 (car stack))))
      (setcar count (1+ (car count)))))
  stack)

(defun emacs-buffer-builtins--release-label-stack (stack)
  "Release STACK and detach markers belonging to newly unreachable entries."
  (while stack
    (let ((count (nthcdr 3 (car stack))))
      (setcar count (1- (car count)))
      (if (> (car count) 0)
          (setq stack nil)
        (set-marker (nth 1 (car stack)) nil)
        (set-marker (nth 2 (car stack)) nil)
        (setq stack (cdr stack))))))

(defun emacs-buffer-builtins--restore-label-stack (buffer stack)
  "Restore BUFFER's STACK before restoring its saved accessible range."
  (let ((state (emacs-buffer--event-state buffer)))
    (if (and state (buffer-live-p buffer))
        (progn
          (emacs-buffer-builtins--release-label-stack (aref state 0))
          (aset state 0 stack))
      (when stack (emacs-buffer-builtins--release-label-stack stack)))))

(defvar emacs-buffer-builtins--restriction-bridge-installed nil
  "Non-nil after labeled narrowing has connected to native narrowing.")

(defun emacs-buffer-builtins--install-restriction-bridge ()
  "Connect native narrowing and saved restrictions to the label stack."
  (unless emacs-buffer-builtins--restriction-bridge-installed
    (setq emacs-buffer-builtins--restriction-bridge-installed t)
    (advice-add 'nelisp-narrow-to-region :around #'emacs-buffer-builtins--restricted-narrow)
    (advice-add 'nelisp-widen :around #'emacs-buffer-builtins--restricted-widen)
    (when (boundp 'nelisp-bytecode-restriction-provider)
      (setq nelisp-bytecode-restriction-provider
            (cons #'emacs-buffer-builtins--save-restriction-state
                  #'emacs-buffer-builtins--restore-restriction-state)))
    (if (fboundp 'nelisp--set-special-form-implementation)
        (nelisp--set-special-form-implementation
         'save-restriction
         (cons 'macro
               (lambda (&rest body)
                 (apply #'emacs-buffer-builtins--save-labeled-restriction nil body))))
      (advice-add 'save-restriction :around #'emacs-buffer-builtins--save-labeled-restriction))))

;;;; --- narrow / widen ---------------------------------------------------

;; narrow-to-region / widen batched into the dolist near the top.

;;;; --- markers ----------------------------------------------------------

;; make-marker / set-marker / marker-position / marker-buffer /
;; point-marker batched into the dolist near the top.

;;;; --- with-temp-buffer / with-temp-file (Phase 9 rewrite) -------------

;; Phase 8 used a global string accumulator (`emacs-stub--current-temp-buffer')
;; which collapsed under multi-buffer scenarios.  Phase 9 replaces the body
;; with a real `nelisp-ec' buffer that participates in the current-buffer
;; dispatch and respects narrow / point.

(when (emacs-buffer-builtins--install-function-p 'with-temp-buffer)
  (defmacro with-temp-buffer (&rest body)
    "Phase 9 polyfill: real-buffer rewrite of `with-temp-buffer'.
A fresh `nelisp-ec' buffer named ` *temp*' is created, made current
for BODY, then killed unconditionally on exit (= via `unwind-protect')."
    (declare (indent 0) (debug (body)))
    (let ((buf (make-symbol "buf")))
      (list 'let (list (list buf (list 'nelisp-ec-generate-new-buffer
                                       " *temp*")))
            (list 'unwind-protect
                  (cons 'nelisp-ec-with-current-buffer (cons buf body))
                  (list 'nelisp-ec-kill-buffer buf))))))

(when (emacs-buffer-builtins--install-function-p 'with-temp-file)
  (defmacro with-temp-file (path &rest body)
    "Phase 9 polyfill: real-buffer rewrite of `with-temp-file'.
BODY runs inside a fresh `nelisp-ec' buffer; on normal exit the buffer
contents are written to PATH via `nl-write-file' (when available),
falling back to `write-region' under host Emacs."
    (declare (indent 1) (debug (form body)))
    (let ((buf (make-symbol "buf"))
          (p (make-symbol "p"))
          (s (make-symbol "s")))
      (list 'let (list (list p path)
                       (list buf (list 'nelisp-ec-generate-new-buffer
                                       " *temp-file*")))
            (list 'unwind-protect
                  (list 'prog1
                        (cons 'nelisp-ec-with-current-buffer
                              (cons buf (or body (list buf))))
                        (list 'let (list (list s
                                               (list
                                                'nelisp-ec-with-current-buffer
                                                buf
                                                '(nelisp-ec-buffer-string))))
                              (list 'cond
                                    (list (list 'fboundp (list 'quote
                                                               'nl-write-file))
                                          (list 'nl-write-file p s))
                                    (list (list 'fboundp (list 'quote
                                                               'write-region))
                                          (list 'write-region s nil p)))))
                  (list 'nelisp-ec-kill-buffer buf))))))

;; ---- buffer-hash (C builtin) ----
;; A non-cryptographic content hash used to detect buffer changes.  Callers
;; only compare two hashes for equality.  The runtime's sxhash / md5 /
;; secure-hash are stubbed (return nil) here, so use a deterministic djb2
;; digest over the buffer text -- content-sensitive and dependency-free.

(defun emacs-buffer-builtins--internal-bytes (s)
  "Return the internal byte representation of the multibyte string S.
UTF-8, except that a raw byte B is the two bytes 0xC0|(B>>6&1), 0x80|(B&0x3F)."
  (if (not (string-match-p "[^[:ascii:][:nonascii:]]" s))
      (encode-coding-string s 'utf-8)
    (let ((pos 0) (n (length s)) (start 0) (parts nil))
      (while (< pos n)
        (let ((c (aref s pos)))
          (when (>= c #x3fff80)
            (when (< start pos)
              (setq parts (cons (encode-coding-string (substring s start pos) 'utf-8)
                                parts)))
            (let ((b (- c #x3fff00)))
              (setq parts (cons (unibyte-string (logior #xc0 (logand (ash b -6) 1))
                                                (logior #x80 (logand b #x3f)))
                                parts)))
            (setq start (1+ pos))))
        (setq pos (1+ pos)))
      (when (< start n)
        (setq parts (cons (encode-coding-string (substring s start n) 'utf-8) parts)))
      (apply #'concat (nreverse parts)))))

(unless (fboundp 'buffer-hash)
  (defun buffer-hash (&optional buffer-or-name)
    "Return the SHA-1 of the whole text of BUFFER-OR-NAME.
Narrowing is ignored.  A multibyte buffer is hashed as its internal
representation (UTF-8, raw bytes as two bytes), a unibyte one as its bytes."
    (let ((buf (cond ((null buffer-or-name) (current-buffer))
                     ((stringp buffer-or-name)
                      (or (get-buffer buffer-or-name)
                          (error "No such buffer: %s" buffer-or-name)))
                     ((bufferp buffer-or-name) buffer-or-name)
                     (t (signal 'wrong-type-argument
                                (list 'bufferp buffer-or-name)))))
          (s nil))
      ;; Capture the text via `setq': `with-current-buffer' and
      ;; `save-restriction' do not propagate the body value here.
      (save-current-buffer
        (set-buffer buf)
        (save-restriction
          (widen)
          (setq s (buffer-substring-no-properties (point-min) (point-max))))
        (secure-hash 'sha1
                     (if enable-multibyte-characters
                         (emacs-buffer-builtins--internal-bytes s)
                       s))))))

;; Consumer `nelisp-ec' buffers and markers are also valid print/read
;; streams.  The standalone reader's native stream helpers only know its
;; own buffer representation, so bridge these objects at the helper level.
(defvar emacs-buffer-builtins--native-valid-print-stream-p nil)
(defvar emacs-buffer-builtins--native-emit-to-stream nil)
(defvar emacs-buffer-builtins--native-read-dispatch nil)
(defvar emacs-buffer-builtins--native-prn-to-string nil)

(defun emacs-buffer-builtins-valid-print-stream-p (stream)
  "Return non-nil when STREAM is a supported print stream."
  (or (nelisp-ec-buffer-p stream)
      (nelisp-ec-marker-p stream)
      (and emacs-buffer-builtins--native-valid-print-stream-p
           (funcall emacs-buffer-builtins--native-valid-print-stream-p stream))))

(defun emacs-buffer-builtins--emit-to-ec-marker (str marker)
  "Emit STR at MARKER while preserving the marker's buffer and point."
  (let ((mbuf (nelisp-ec-marker-buffer marker)))
    (unless mbuf
      (signal 'error (list "Marker does not point anywhere")))
    (let ((saved-buffer nelisp-ec--current-buffer))
      (unwind-protect
          (let ((nelisp-ec--current-buffer mbuf))
             (let* ((orig-point (nelisp-ec-point))
                   (ins-pos (nelisp-ec-marker-position marker))
                   (n (length str))
                   (completed nil))
              (when (or (< ins-pos (nelisp-ec-point-min))
                        (> ins-pos (nelisp-ec-point-max)))
                (signal 'error
                        (list "Marker is outside the accessible part of the buffer"
                              marker)))
              (unwind-protect
                  (progn
                    (nelisp-ec-goto-char ins-pos)
                    (nelisp-ec-insert str)
                    (nelisp-ec-goto-char (if (>= orig-point ins-pos)
                                              (+ orig-point n) orig-point))
                    (nelisp-ec-set-marker marker (+ ins-pos n) mbuf)
                    (setq completed t))
                (when (and (not completed)
                           (nelisp-ec-buffer-p mbuf)
                           (not (nelisp-ec-buffer-killed-p mbuf)))
                  (nelisp-ec-goto-char orig-point)))))
        (setq nelisp-ec--current-buffer saved-buffer)))))

(defun emacs-buffer-builtins-emit-to-stream (str stream)
  "Emit STR to an EC buffer/marker or delegate to the native helper."
  (cond
   ((nelisp-ec-buffer-p stream)
    (let ((saved nelisp-ec--current-buffer))
      (unwind-protect
          (let ((nelisp-ec--current-buffer stream)) (nelisp-ec-insert str))
        (setq nelisp-ec--current-buffer saved))))
   ((nelisp-ec-marker-p stream)
    (emacs-buffer-builtins--emit-to-ec-marker str stream))
   (emacs-buffer-builtins--native-emit-to-stream
    (funcall emacs-buffer-builtins--native-emit-to-stream str stream))
   (t (princ str))))

(defun emacs-buffer-builtins-read-dispatch (stream)
  "Read one form from an EC buffer/marker or delegate natively."
  (cond
   ((nelisp-ec-buffer-p stream)
    (let ((saved nelisp-ec--current-buffer))
      (unwind-protect
          (let ((nelisp-ec--current-buffer stream))
            (let* ((base (1- (nelisp-ec-point-min)))
                   (start (- (1- (nelisp-ec-point)) base))
                   (full (nelisp-ec-buffer-string))
                   (r (condition-case nil
                          (read-from-string full start)
                        (end-of-file (signal 'end-of-file (list stream))))))
              (nelisp-ec-goto-char (+ (nelisp-ec-point-min) (cdr r)))
              (car r)))
        (setq nelisp-ec--current-buffer saved))))
   ((nelisp-ec-marker-p stream)
    (let ((mbuf (nelisp-ec-marker-buffer stream)))
      (unless mbuf (signal 'error (list "Marker does not point anywhere")))
      (let ((saved nelisp-ec--current-buffer))
        (unwind-protect
            (let ((nelisp-ec--current-buffer mbuf))
              ;; Marker streams ignore narrowing on GNU Emacs.  Read the
              ;; complete buffer, then restore both restriction and point.
              (let* ((orig-point (nelisp-ec-point))
                     (saved-lo (nelisp-ec-buffer-narrow-start mbuf))
                     (saved-hi (nelisp-ec-buffer-narrow-end mbuf)))
                (unwind-protect
                    (progn
                      (nelisp-ec-widen)
                      (let* ((full (nelisp-ec-buffer-string))
                             (start (1- (nelisp-ec-marker-position stream)))
                             (r (read-from-string full start)))
                        (nelisp-ec-set-marker stream (1+ (cdr r)) mbuf)
                        (car r)))
                  (nelisp-ec--set-buffer-narrow-start mbuf saved-lo)
                  (nelisp-ec--set-buffer-narrow-end mbuf saved-hi)
                  (nelisp-ec-goto-char orig-point))))
          (setq nelisp-ec--current-buffer saved)))))
   (emacs-buffer-builtins--native-read-dispatch
    (funcall emacs-buffer-builtins--native-read-dispatch stream))
   (t (signal (if (symbolp stream) 'void-function 'invalid-function)
              (list stream)))))


(defun emacs-buffer-builtins-prn-to-string (obj escape &optional depth)
  "Print EC buffers/markers in Emacs's opaque object notation."
  (cond
   ((nelisp-ec-buffer-p obj)
    (if (nelisp-ec-buffer-killed-p obj) "#<killed buffer>"
      (format "#<buffer %s>" (nelisp-ec-buffer-name obj))))
   ((nelisp-ec-marker-p obj)
    (let ((buf (nelisp-ec-marker-buffer obj)))
      (if buf (format "#<marker at %d in %s>"
                      (nelisp-ec-marker-position obj)
                      (nelisp-ec-buffer-name buf))
        "#<marker in no buffer>")))
   (emacs-buffer-builtins--native-prn-to-string
    (funcall emacs-buffer-builtins--native-prn-to-string obj escape depth))
   (t (format "#<unprintable %S>" obj))))

(when (emacs-buffer-builtins--standalone-p)
  (when (and (fboundp 'nelisp--valid-print-stream-p)
             (not emacs-buffer-builtins--native-valid-print-stream-p))
    (setq emacs-buffer-builtins--native-valid-print-stream-p
          (symbol-function 'nelisp--valid-print-stream-p))
    (fset 'nelisp--valid-print-stream-p #'emacs-buffer-builtins-valid-print-stream-p))
  (when (and (fboundp 'nelisp--emit-to-stream)
             (not emacs-buffer-builtins--native-emit-to-stream))
    (setq emacs-buffer-builtins--native-emit-to-stream
          (symbol-function 'nelisp--emit-to-stream))
    (fset 'nelisp--emit-to-stream #'emacs-buffer-builtins-emit-to-stream))
  (when (and (fboundp 'nelisp--read-dispatch)
             (not emacs-buffer-builtins--native-read-dispatch))
    (setq emacs-buffer-builtins--native-read-dispatch
          (symbol-function 'nelisp--read-dispatch))
    (fset 'nelisp--read-dispatch #'emacs-buffer-builtins-read-dispatch))
  (when (and (fboundp 'nelisp--prn-to-string)
             (not emacs-buffer-builtins--native-prn-to-string))
    (setq emacs-buffer-builtins--native-prn-to-string
          (symbol-function 'nelisp--prn-to-string))
    (fset 'nelisp--prn-to-string #'emacs-buffer-builtins-prn-to-string)))

(when (and (emacs-buffer-builtins--standalone-p)
           (fboundp 'nelisp-narrow-to-region))
  (emacs-buffer-builtins--install-restriction-bridge))


;;;; --- native marker position arguments --------------------------------

(defvar emacs-buffer-builtins--native-substring-no-properties nil)
(defun emacs-buffer-builtins--marker-position-argument (position)
  "Resolve marker POSITION while leaving other validation to the native."
  (if (markerp position)
      (or (marker-position position) (error "Marker does not point anywhere"))
    position))
(defun emacs-buffer-builtins-buffer-substring-no-properties (start end)
  "Compatibility entry point for a substring with marker bounds."
  (let ((native (or emacs-buffer-builtins--native-substring-no-properties
                    (symbol-function 'buffer-substring-no-properties))))
    (funcall native
             (emacs-buffer-builtins--marker-position-argument start)
             (emacs-buffer-builtins--marker-position-argument end))))

(defvar emacs-buffer-builtins--native-goto-char nil)
(defun emacs-buffer-builtins-goto-char (position)
  "Move native point to integer or marker POSITION, returning POSITION."
  ;; gnu562: by name (see the bridge installer); `funcall' of the variable
  ;; cost about 0.5 us of a 2 us `goto-char'.
  (emacs-buffer-builtins--native-goto-char-fn
   (emacs-buffer-builtins--checked-position position))
  position)
(defvar emacs-buffer-builtins--native-char-after nil)
(defvar emacs-buffer-builtins--native-char-before nil)
;; The substrate (nelisp-ec) accessors defined earlier in this file remain
;; the implementation until a native accessor has been captured.
(defvar emacs-buffer-builtins--substrate-char-after
  (and (fboundp 'emacs-buffer-builtins-char-after)
       (symbol-function 'emacs-buffer-builtins-char-after)))
(defvar emacs-buffer-builtins--substrate-char-before
  (and (fboundp 'emacs-buffer-builtins-char-before)
       (symbol-function 'emacs-buffer-builtins-char-before)))
(defun emacs-buffer-builtins-char-after (&optional position)
  "Return the native character at optional integer or marker POSITION."
  (let ((position (and position (emacs-buffer-builtins--checked-position position))))
    (if emacs-buffer-builtins--native-char-after
        (funcall emacs-buffer-builtins--native-char-after position)
      ;; Bridge not installed yet: defer to the earlier `char-after'.
      (emacs-buffer-builtins--ec-char-after position))))
(defun emacs-buffer-builtins-char-before (&optional position)
  "Return the native character preceding integer or marker POSITION."
  (let ((position (and position (emacs-buffer-builtins--checked-position position))))
    (if emacs-buffer-builtins--native-char-before
        (funcall emacs-buffer-builtins--native-char-before position)
      ;; Bridge not installed yet: defer to the earlier `char-before'.
      (emacs-buffer-builtins--ec-char-before position))))
(defun emacs-buffer-builtins--install-native-marker-position-bridges ()
  "Keep marker validation at the shared buffer boundary after IO loads."
  ;; Capture once: the IO adapter may itself capture this bridge, so capturing
  ;; its replacement later would form a cycle through that adapter.
  (unless emacs-buffer-builtins--native-goto-char
    (setq emacs-buffer-builtins--native-goto-char (symbol-function 'goto-char)))
  (defalias 'emacs-buffer-builtins--native-goto-char-fn
    emacs-buffer-builtins--native-goto-char)
  (unless emacs-buffer-builtins--native-char-after
    (setq emacs-buffer-builtins--native-char-after (symbol-function 'char-after)))
  (unless emacs-buffer-builtins--native-char-before
    (setq emacs-buffer-builtins--native-char-before (symbol-function 'char-before)))
  ;; GNU implements these in C and accepts markers itself.  The native subrs
  ;; already validate integer-or-marker arguments, reject detached markers
  ;; and return the same values, so a Lisp wrapper over them only adds
  ;; ~2 us per call.  Wrap only a non-subr (Lisp fallback) implementation.
  (if (subrp emacs-buffer-builtins--native-goto-char)
      (defalias 'goto-char emacs-buffer-builtins--native-goto-char)
    (defalias 'goto-char #'emacs-buffer-builtins-goto-char))
  (if (subrp emacs-buffer-builtins--native-char-after)
      (defalias 'char-after emacs-buffer-builtins--native-char-after)
    (defalias 'char-after #'emacs-buffer-builtins-char-after))
  (if (subrp emacs-buffer-builtins--native-char-before)
      (defalias 'char-before emacs-buffer-builtins--native-char-before)
    (defalias 'char-before #'emacs-buffer-builtins-char-before)))
(when (emacs-buffer-builtins--standalone-p)
  (emacs-buffer-builtins--install-native-marker-position-bridges)
  ;; Standalone provide executes named feature callbacks. This also handles
  ;; concatenated bootstrap source, where the IO adapter is evaluated later.
  (let ((entry (assq 'files-standalone-buffer after-load-alist)))
    (if entry
        (unless (memq 'emacs-buffer-builtins--install-native-marker-position-bridges (cdr entry))
          (setcdr entry
                  (cons 'emacs-buffer-builtins--install-native-marker-position-bridges (cdr entry))))
      (setq after-load-alist
            (cons (list 'files-standalone-buffer
                        'emacs-buffer-builtins--install-native-marker-position-bridges)
                  after-load-alist)))))

;; casefiddle.c casify_region: modify_text (START, END) checks the buffer
;; and the read-only text of the whole region once, then converts in place.
;; The native case commands check each character themselves and ignore the
;; `inhibit-read-only' text property, so check here the GNU way and let the
;; native conversion run unchecked.  They record no undo entries either:
;; casify_region records the deletion of the old text and the insertion of
;; the new one, even when the conversion changes nothing, and reports to
;; `after-change-functions' only the span from the first to the last changed
;; character.
(defun emacs-buffer-builtins--case-region-around (orig start end &rest more)
  "Run ORIG, a native region case command, after GNU's read-only check."
  (prog1 (emacs-buffer-builtins--case-region-checked orig start end more)
    (when (and emacs-buffer-builtins--indirect-made
               (emacs-buffer-builtins--indirect-family (current-buffer)))
      (emacs-buffer-builtins--share-current-text))))

(defun emacs-buffer-builtins--case-region-checked (orig start end more)
  "Run ORIG on START, END and MORE with GNU's check, undo and change hooks."
  (if (or (car more) (not (integerp (emacs-buffer-builtins--public-position start)))
          (not (integerp (emacs-buffer-builtins--public-position end))))
      (apply orig start end more)
    (let ((lo (min (emacs-buffer-builtins--public-position start)
                   (emacs-buffer-builtins--public-position end)))
          (hi (max (emacs-buffer-builtins--public-position start)
                   (emacs-buffer-builtins--public-position end))))
      (if (or (>= lo hi) (< lo (point-min)) (> hi (point-max)))
          (apply orig start end more)
        (emacs-buffer-builtins--barf-if-buffer-read-only lo hi)
        (emacs-buffer-builtins--run-change-hook 'before-change-functions lo hi)
        (let* ((record (and (boundp 'buffer-undo-list)
                            (not (eq buffer-undo-list t))
                            (fboundp 'files--record-delete)))
               (notify (and after-change-functions
                            (not inhibit-modification-hooks)))
               (old (and (or record notify) (buffer-substring lo hi)))
               (point-before (point))
               (unmodified (and record (not (buffer-modified-p))))
               (size (buffer-size)))
          (prog1 (let ((inhibit-read-only t) (inhibit-modification-hooks t))
                   (apply orig start end more))
            (let ((new-end (+ hi (- (buffer-size) size))))
              (when record
                (files--record-delete lo old point-before unmodified nil)
                (files--record-insert lo new-end nil))
              (when notify
                (emacs-buffer-builtins--case-after-change lo old new-end)))))))))

(defun emacs-buffer-builtins--case-after-change (lo old new-end)
  "Report the changed part of the case conversion of OLD, now LO..NEW-END."
  (let* ((new (buffer-substring lo new-end))
         (len (length old))
         (new-len (length new))
         (limit (min len new-len))
         (first 0)
         (last 0))
    (while (and (< first limit) (= (aref old first) (aref new first)))
      (setq first (1+ first)))
    (unless (and (= first len) (= len new-len))
      (while (and (< last (- limit first))
                  (= (aref old (- len last 1)) (aref new (- new-len last 1))))
        (setq last (1+ last)))
      (emacs-buffer-builtins--run-change-hook
       'after-change-functions (+ lo first) (- new-end last)
       (- len first last)))))

(when (emacs-buffer-builtins--standalone-p)
  (dolist (name '(upcase-region downcase-region capitalize-region
                  upcase-initials-region))
    ;; The region primitives are Lisp definitions themselves, so no
    ;; closure test here: without the advice there is no undo and no hook.
    (when (and (fboundp name) (subrp (symbol-function name)))
      (advice-add name :around #'emacs-buffer-builtins--case-region-around))))

;; casefiddle.c casify_word: convert the words from point as one region
;; edit.  A negative ARG leaves point where it was relative to the text.
(defun emacs-buffer-builtins--casify-word (casify arg)
  "Run CASIFY, a region case command, on ARG words from point."
  (unless (fixnump arg)
    (signal 'wrong-type-argument (list 'fixnump arg)))
  (let* ((beg (point))
         (end (save-excursion
                (let ((inhibit-field-text-motion t))
                  (forward-word arg))
                (point)))
         (size (buffer-size)))
    (funcall casify (min beg end) (max beg end))
    (goto-char (+ (max beg end) (- (buffer-size) size))))
  nil)

;; search.c Freplace_match -> insdel.c replace_range: the buffer and the
;; read-only text of the match are checked before anything changes, so a
;; rejected replacement leaves point where it was.
;; search.c update_search_regs: the match data follow the replacement, so
;; `match-end' after it is the end of the new text (org-list.el relies on it).
(defvar nlre--last-caps)

(defun emacs-buffer-builtins--update-match-data (old-start old-end change)
  "Move the match registers by CHANGE for a replaced OLD-START..OLD-END.
The registers are written directly: a round trip through `match-data' and
`set-match-data' costs more than a short replacement itself."
  (let ((caps (nlre--caps-vector nlre--last-caps)))
    (cond
     ((vectorp caps)
      (let* ((n (length caps)) (new (make-vector n nil)) (i 0) span start end)
        (while (< i n)
          (when (setq span (aref caps i))
            (setq start (car span) end (cdr span))
            (aset new i
                  (cons (cond ((<= start old-start) start)
                              ((>= start old-end) (+ start change))
                              (t old-start))
                        (cond ((>= end old-end) (+ end change))
                              ((> end old-start) old-start)
                              (t end)))))
          (setq i (1+ i)))
        (setq nlre--last-caps new))))))

(defun emacs-buffer-builtins--replaced-intervals (beg end)
  "The intervals wholly inside BEG..END that carry properties, in order.
Each element is (START END . PLIST), in offsets."
  (let ((root (aref nelisp--current-buffer 9))
        (from (1- beg))
        (to (1- end))
        (found nil))
    (when root
      (let ((at from))
        (while (and (< at to) (< at (aref root 4)))
          (let* ((node (nelisp--tp-find root at nelisp--tp-fsbox))
                 (first (aref nelisp--tp-fsbox 0))
                 (last (+ first (aref node 2))))
            (when (and (aref node 3) (>= first from) (<= last to))
              (push (cons first (cons last (copy-sequence (aref node 3)))) found))
            (setq at last)))))
    (nreverse found)))

(defun emacs-buffer-builtins--record-replaced-properties (intervals beg grown)
  "Record the properties that replacing text at BEG took from INTERVALS.
insdel.c replace_range first adjusts the intervals by GROWN characters at BEG,
then `graft_intervals_into_buffer' clears the new text: textprop.c
set_properties records each interval that lies wholly inside it."
  (dolist (interval intervals)
    (let ((first (max (1- beg) (+ (car interval) grown)))
          (last (+ (car (cdr interval)) grown))
          (plist (cdr (cdr interval))))
      (when (> last first)
        (while plist
          (push (cons nil (cons (car plist)
                                (cons (car (cdr plist)) (cons (1+ first) (1+ last)))))
                buffer-undo-list)
          (setq plist (cdr (cdr plist))))))))

(defun emacs-buffer-builtins--replace-recording
    (sub newtext fixedcase literal subexp)
  "Replace group SUB in the buffer and record it as insdel.c replace_range.
GNU records the new text as inserted at the end of the old text, then the old
text as deleted, and no marker adjustments.  So the primitive runs with undo
off here.  The registers are read again after the before hooks."
  (let ((beg (match-beginning sub))
        (end (match-end sub)))
    (if (or (not (boundp 'buffer-undo-list)) (eq buffer-undo-list t)
            (not (fboundp 'files--record-delete))
            (null beg) (null end) (< beg (point-min)) (< (point-max) end))
        (emacs-buffer-builtins--primitive-replace-match
         newtext fixedcase literal nil subexp)
      (let ((old (buffer-substring beg end))
            (point-before (point))
            (unmodified (not (buffer-modified-p)))
            (list nil)
            (new-end nil)
            (intervals (emacs-buffer-builtins--replaced-intervals beg end)))
        (unless (local-variable-p 'buffer-undo-list)
          (make-local-variable 'buffer-undo-list))
        (setq list buffer-undo-list)
        (setq buffer-undo-list t)
        (unwind-protect
            (emacs-buffer-builtins--primitive-replace-match
             newtext fixedcase literal nil subexp)
          (setq buffer-undo-list list))
        ;; Point ends after the new text.
        (setq new-end (+ end (- (point) beg)))
        (cond
         ((< end new-end) (files--record-insert end new-end unmodified))
         ((< beg end)
          ;; GNU records an empty insertion too.
          (files--record-insert end (1+ end) unmodified)
          (setcdr (car buffer-undo-list) end)))
        (cond
         ((< beg end)
          (files--record-delete beg old point-before unmodified nil))
         ((< end new-end)
          ;; And an empty deletion.
          (when unmodified
            (setq buffer-undo-list
                  (cons (cons t (if (fboundp 'visited-file-modtime)
                                    (visited-file-modtime)
                                  0))
                        buffer-undo-list)))
          (setq buffer-undo-list
                (cons (cons old (if (= point-before beg) (- beg) beg))
                      buffer-undo-list))))
        ;; A replacement with intervals of its own is grafted as it is: nothing
        ;; is cleared.  The text of a `\\N' or `\\&' expansion has none.
        (when (and intervals
                   (not (and (gethash newtext nelisp--tp-string-properties)
                             (or literal (not (string-search "\\" newtext))))))
          (emacs-buffer-builtins--record-replaced-properties
           intervals beg (- new-end end end (- beg))))
        nil))))

;; The ordinary case of insdel.c replace_range: nothing is read-only, no hook,
;; indirect buffer or property is involved.  `nelisp--gb-replace-plain'
;; declines before any change when the buffer has intervals or overlays, or
;; the range or text is not plain; the general path then runs unchanged.
(defun emacs-buffer-builtins--replace-match-plain
    (b e newtext fixedcase literal &optional sub)
  "Replace B..E by NEWTEXT as `replace-match' does, or return nil untouched.
B..E is the match of group SUB."
  (and (< b e) (stringp newtext)
       (null buffer-read-only)
       (null before-change-functions) (null after-change-functions)
       (null combine-after-change-calls)
       (null emacs-buffer-builtins--after-change-buffer)
       (null emacs-buffer-builtins--indirect-made)
       (not (emacs-buffer-builtins--first-change-p))
       ;; Overlays may have modification hooks; the full path reports them.
       (null (nelisp-buffer-overlays nelisp--current-buffer))
       (let ((replacement
              (if (and fixedcase literal)
                  newtext
                (nelisp--cc03-expand-replacement
                 newtext literal nil
                 (and (not fixedcase)
                      (nelisp--cc03-replacement-case (buffer-substring b e)))
                 sub))))
         (and (null (gethash replacement nelisp--tp-string-properties))
              (cond
               ((emacs-buffer-builtins--edit b e replacement))
               ((eq buffer-undo-list t)
                (nelisp--gb-replace-plain
                 nelisp--current-buffer b e replacement))
               (t
                (and (fboundp 'files--record-delete)
                     (let ((point-before (point))
                           (unmodified (not (buffer-modified-p)))
                           (old (nelisp--gb-substring
                                 nelisp--current-buffer (1- b) (1- e))))
                       (and (nelisp--gb-replace-plain
                             nelisp--current-buffer b e replacement)
                            (progn
                              (emacs-buffer-builtins--record-plain-replacement
                               b e (+ e (- (point) b))
                               old point-before unmodified)
                              t))))))))))

(defun emacs-buffer-builtins--record-plain-replacement
    (beg end new-end old point-before unmodified)
  "Push the undo records `emacs-buffer-builtins--replace-recording' makes.
OLD at BEG..END was replaced by text now ending, after OLD, at NEW-END."
  ;; As `files--record-edit': `local-variable-p' costs as much as the edit.
  (let ((redirect (and (bound-and-true-p nelisp--native-variable-aliases)
                       (nelisp--env-globals-op
                        'variable-entry-slot 'buffer-undo-list 5))))
    (unless (if (vectorp redirect)
                (assq nelisp--current-buffer (aref redirect 1))
              (local-variable-p 'buffer-undo-list))
      (make-local-variable 'buffer-undo-list)))
  ;; The insertion, at the end of the old text.
  (files--note-undoable-change)
  (let* ((list buffer-undo-list)
         (context (and (or (not (consp list)) (null (car list)))
                       (files--undo-point-context))))
    (when unmodified
      (setq list (cons (cons t (if (fboundp 'visited-file-modtime)
                                   (visited-file-modtime)
                                 0))
                       list)))
    (when (and context (eq (car context) (current-buffer))
               (/= (cdr context) end))
      (setq list (cons (cdr context) list)))
    (let ((head (and (consp list) (car list))))
      (if (and (consp head) (integerp (car head))
               (integerp (cdr head)) (= (cdr head) end))
          (setcdr head new-end)
        (setq list (cons (cons end new-end) list))))
    (setq buffer-undo-list list))
  ;; Then the deletion of the old text.
  (files--note-undoable-change)
  (when unmodified
    (setq buffer-undo-list
          (cons (cons t (if (fboundp 'visited-file-modtime)
                            (visited-file-modtime)
                          0))
                buffer-undo-list)))
  (setq buffer-undo-list
        (cons (cons old (if (= point-before end) (- beg) beg))
              buffer-undo-list)))

(defconst emacs-buffer-builtins--replace-match-context
  [buffer-undo-list buffer-read-only before-change-functions after-change-functions
   combine-after-change-calls emacs-buffer-builtins--after-change-buffer
   emacs-buffer-builtins--indirect-made match-beginning match-end
   nelisp--match-beginning-words nelisp--match-end-words])

(defun emacs-buffer-builtins--replace-match-around
    (newtext &optional fixedcase literal string subexp)
  "`replace-match' with GNU's read-only check, change hooks and match data."
  (if (or string
          (and fixedcase (null literal) (null subexp)
               (nelisp--replace-match-same-capture newtext)))
      ;; Strings need no buffer work; a replacement by the captured text is done.
      (and string
           (emacs-buffer-builtins--primitive-replace-match
            newtext fixedcase literal string subexp))
    (let* ((sub (or subexp 0))
           (b (match-beginning sub))
           (e (match-end sub)))
      (if (not (and (integerp b) (integerp e)
                    (<= (point-min) (min b e)) (<= (max b e) (point-max))))
          (emacs-buffer-builtins--primitive-replace-match
           newtext fixedcase literal nil subexp)
        (if (emacs-buffer-builtins--replace-match-plain
             b e newtext fixedcase literal sub)
            (let ((change (- (point) e))
                  (caps nlre--last-caps))
              (if (integerp caps)
                  (unless (= change 0) (setq nlre--last-caps (+ caps change)))
                (emacs-buffer-builtins--update-match-data b e change))
              nil)
          (let* ((lo (min b e)) (hi (max b e))
		 ;; A before hook may edit elsewhere; only then measure the whole
		 ;; buffer, else point ends HI plus the size change.
		 (first-change (and (not inhibit-modification-hooks)
				    (emacs-buffer-builtins--first-change-p)))
		 (overlays (and (not inhibit-modification-hooks)
				(nelisp-buffer-overlays nelisp--current-buffer)))
		 (size (and (or before-change-functions first-change overlays)
			    (buffer-size))))
            (emacs-buffer-builtins--barf-if-buffer-read-only lo (if (= lo hi) nil hi))
            ;; replace_range notifies once: before-change for the match, then
            ;; after-change for the replacement with the match's old length.
            (when first-change
              (run-hooks 'first-change-hook))
            (when before-change-functions
              (emacs-buffer-builtins--run-change-hook 'before-change-functions lo hi))
            (when overlays
              (let ((inhibit-modification-hooks t))
                (emacs-buffer-builtins--report-overlay-modification lo hi nil)))
            (prog1 (let ((inhibit-modification-hooks t))
                     (prog1 (emacs-buffer-builtins--replace-recording
                             sub newtext fixedcase literal subexp)
                       (setq size (if size (- (buffer-size) size) (- (point) hi)))
                       ;; A packed register holds the whole match, END in its low bits.
                       (let ((caps nlre--last-caps))
			 (if (integerp caps)
                             (unless (= size 0) (setq nlre--last-caps (+ caps size)))
                           (emacs-buffer-builtins--update-match-data lo hi size)))))
              (when after-change-functions
		(emacs-buffer-builtins--run-change-hook
		 'after-change-functions lo (+ hi size) (- hi lo)))
              (when overlays
                (let ((inhibit-modification-hooks t))
                  (emacs-buffer-builtins--report-overlay-modification
                   lo (+ hi size) t (- hi lo)))))))))))

;; A named wrapper, as for `delete-region'; reloading must not wrap twice.
;; It is no advice any more, but keeps its name: the native row and tier
;; checks follow functions by name.
(when (and (emacs-buffer-builtins--standalone-p) (fboundp 'replace-match))
  (unless (fboundp 'emacs-buffer-builtins--primitive-replace-match)
    (defalias 'emacs-buffer-builtins--primitive-replace-match
      (symbol-function 'replace-match)))
  (defalias 'replace-match
    (symbol-function 'emacs-buffer-builtins--replace-match-around)))

;; The native inheriting inserts give the new text its sticky neighbours'
;; properties in the native intervals, but the sidecar update treats them
;; as plain inserts (no properties).  Copy the native result into the
;; sidecar so every property reader agrees (insdel.c insert_and_inherit).
(defun emacs-buffer-builtins--sidecar-from-native (buffer start end)
  "Make BUFFER's property sidecar match its native intervals on START..END."
  (unless (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p buffer))
    (let ((ext (emacs-buffer--native-property-state buffer)))
      (when (and ext (< start end))
        (let ((mapping (emacs-buffer--tp-clip (emacs-buffer--ext-text-props ext) start end))
              (pos start))
          (while (< pos end)
            (let ((props (emacs-buffer-builtins--native-text-properties-at pos buffer)))
              (when props
                (setq mapping (emacs-buffer--tp-merge mapping pos (1+ pos) props))))
            (setq pos (1+ pos)))
          (emacs-buffer--set-ext-text-props ext mapping)
          (emacs-buffer--increment-ext-modified-tick ext))))))

(defun emacs-buffer-builtins--inherit-insert-around (orig &rest args)
  "Run ORIG, a native inheriting insert, and sync the property sidecar."
  (let ((buffer (current-buffer)))
    (if (and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p buffer))
        (apply orig args)
      (let ((start (point)) (size (buffer-size)))
        (prog1 (apply orig args)
          (let ((added (- (buffer-size) size)))
            (when (and (> added 0) (nelisp-buffer-text-properties nelisp--current-buffer))
              (emacs-buffer-builtins--sidecar-from-native buffer start (+ start added))
              ;; The sidecar written above is the text owner's; indirect
              ;; siblings read their own copy, which `share-text' published
              ;; before inheritance was known.
              (let ((owner (emacs-buffer--native-property-state buffer)))
                (dolist (peer (emacs-buffer-builtins--indirect-family buffer))
                  (when (buffer-live-p peer)
                    (let ((ext (emacs-buffer--ensure-text-property-ext peer)))
                      (unless (eq ext owner)
                        (setf (emacs-buffer--ext-text-props ext)
                              (emacs-buffer--ext-text-props owner))))))))))))))

(when (emacs-buffer-builtins--standalone-p)
  (dolist (name '(insert-and-inherit insert-before-markers-and-inherit))
    ;; Only around a native subr: a primitive written in Lisp answers
    ;; `subrp' too, and advising it recurses while the image is baked.
    (when (and (fboundp name) (subrp (symbol-function name))
               (not (nelisp--closure-p (symbol-function name))))
      (advice-add name :around #'emacs-buffer-builtins--inherit-insert-around))))

(defun emacs-buffer-builtins--run-change-hook (hook &rest args)
  "Run HOOK with ARGS as insdel.c signal_before_change / signal_after_change
do: not at all under `inhibit-modification-hooks', which they bind to t."
  ;; insdel.c prepare_to_modify_buffer sets `deactivate-mark' whatever the hooks.
  (when (eq hook 'before-change-functions)
    (setq deactivate-mark t))
  (unless (and (boundp 'inhibit-modification-hooks) inhibit-modification-hooks)
    (cond ((eq hook 'before-change-functions)
           (apply #'emacs-buffer-builtins--run-before-change args))
          (t (apply #'emacs-buffer-builtins--run-after-change args)))))

;; editfns.c Fsubst_char_in_region: the first match runs modify_text (POS,
;; END), i.e. the read-only check and before-change-functions for POS..END;
;; after the last change one after-change call covers the changed span.
(defun emacs-buffer-builtins--subst-char-around
    (orig start end fromchar tochar &optional noundo)
  "Run ORIG (`subst-char-in-region') with GNU's change notifications."
  (if (not (and (integerp start) (integerp end) (characterp fromchar) (characterp tochar)
                (<= (point-min) (min start end)) (<= (max start end) (point-max))))
      (funcall orig start end fromchar tochar noundo)
    (let* ((lo (min start end)) (hi (max start end))
           (text (buffer-substring-no-properties lo hi))
           (first nil) (last nil) (i 0))
      (while (< i (length text))
        (when (= (aref text i) fromchar)
          (unless first (setq first (+ lo i)))
          (setq last (+ lo i)))
        (setq i (1+ i)))
      (if (not first)
          (funcall orig start end fromchar tochar noundo)
        (emacs-buffer-builtins--barf-if-buffer-read-only first hi)
        (emacs-buffer-builtins--run-change-hook 'before-change-functions first hi)
        (prog1 (let ((inhibit-modification-hooks t))
                 (funcall orig start end fromchar tochar noundo))
          (emacs-buffer-builtins--run-change-hook
           'after-change-functions first (1+ last) (- (1+ last) first)))))))

(unless (fboundp 'clone-indirect-buffer)
(defun clone-indirect-buffer (newname display-flag &optional norecord)
  "Create an indirect buffer that is a twin copy of the current buffer.

Give the indirect buffer name NEWNAME.  Interactively, read NEWNAME
from the minibuffer when invoked with a prefix arg.  If NEWNAME is nil
or if not called with a prefix arg, NEWNAME defaults to the current
buffer's name.  The name is modified by adding a `<N>' suffix to it
or by incrementing the N in an existing suffix.  Trying to clone a
buffer whose major mode symbol has a non-nil `no-clone-indirect'
property results in an error.

DISPLAY-FLAG non-nil means show the new buffer with `pop-to-buffer'.
This is always done when called interactively.

Optional third arg NORECORD non-nil means do not put this buffer at the
front of the list of recently selected ones.

Returns the newly created indirect buffer."
  (interactive
   (progn
     (if (get major-mode 'no-clone-indirect)
	 (error "Cannot indirectly clone a buffer in %s mode" mode-name))
     (list (if current-prefix-arg
	       (read-buffer "Name of indirect buffer: " (current-buffer)))
	   t)))
  (if (get major-mode 'no-clone-indirect)
      (error "Cannot indirectly clone a buffer in %s mode" mode-name))
  (setq newname (or newname (buffer-name)))
  (if (string-match "<[0-9]+>\\'" newname)
      (setq newname (substring newname 0 (match-beginning 0))))
  (let* ((name (generate-new-buffer-name newname))
	 (buffer (make-indirect-buffer (current-buffer) name t)))
    (when display-flag
      (pop-to-buffer buffer nil norecord))
    buffer))
)

(when (and (emacs-buffer-builtins--standalone-p)
           (fboundp 'emacs-buffer-builtins-subst-char-in-region))
  (advice-add 'emacs-buffer-builtins-subst-char-in-region :around
              #'emacs-buffer-builtins--subst-char-around))

(provide 'emacs-buffer-builtins)

;;; emacs-buffer-builtins.el ends here
