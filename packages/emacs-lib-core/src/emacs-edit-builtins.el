;;; emacs-edit-builtins.el --- Editing commands + kill-ring (Track E MVP)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track E (2026-05-03) — Layer 2.
;;
;; The β-stage editing-command surface that the user-facing edit cycle
;; needs once the command loop dispatches keys to commands:
;;
;;   - `self-insert-command' / `newline' / `delete-backward-char'
;;   - `ensure-empty-lines'
;;   - kill-ring infra: `kill-ring' / `kill-new' / `copy-region-as-kill'
;;     / `kill-region' / `kill-line' / `kill-word' / `kill-sentence'
;;     / `kill-sexp' / `yank'
;;   - word motion: `forward-word' / `backward-word' (current syntax
;;     table, with script/category boundaries when the runtime supplies
;;     the corresponding tables).
;;
;; Out of scope (= deferred):
;;
;;   - `buffer-undo-list' / `undo' / `primitive-undo': will be a
;;     dedicated Phase once we agree on the record-list shape.
;;   - `open-line' / `indent-*': depend on mode hooks or selection
;;     state we don't yet model.
;;
;; Each definition is gated on `unless (fboundp ...)' / `unless
;; (boundp ...)' so loading inside a host Emacs is a cheap no-op.

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- editing/scan primitives operate on ec-buffers.
;;; Code:

(require 'nelisp-emacs-compat)
(require 'emacs-buffer-builtins)
(require 'emacs-line-builtins)

(declare-function emacs-undo-record-delete "emacs-undo")
(declare-function emacs-undo-record-insert "emacs-undo")

(defconst emacs-edit-builtins--genuine-gnu-commands
  '(forward-paragraph backward-paragraph forward-sentence backward-sentence
    kill-sentence backward-kill-sentence fill-paragraph tab-to-tab-stop
    delete-backward-char backward-sexp)
  "Commands whose owner is the vendored GNU Lisp when native buffers own buffers.
The ec polyfills below read the `nelisp-ec-buffer' layer and fail inside a
native buffer.  GNU implements these in simple.el, paragraphs.el, fill.el,
indent.el and lisp.el, which the bootstrap bundle loads unmodified.")

(defun emacs-edit-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed by this bridge."
  (and (not (and (memq symbol emacs-edit-builtins--genuine-gnu-commands)
                 (not emacs-buffer-builtins--ec-owns-buffers)))
       (emacs-edit-builtins--install-function-p-1 symbol)))

(defun emacs-edit-builtins--install-function-p-1 (symbol)
  "Return non-nil when SYMBOL passes the stub/absent install gate."
  ;; Standalone NeLisp loads `emacs-stub-bulk' first, so many of these names
  ;; are already `fboundp' as nil-returning shims.  The NeLisp bootstrap now
  ;; also binds `emacs-version', so do not use that alone as the host/standalone
  ;; discriminator.
  ;; Native-first, like `emacs-buffer-builtins--install-function-p': a
  ;; primitive the NeLisp core already implements (skip-chars-forward, ...)
  ;; operates on the native buffer that `with-temp-buffer' creates, whereas
  ;; this bridge's polyfills read the separate ec-buffer layer and silently
  ;; did nothing there.  Only nil-returning bulk stubs and absent names are
  ;; installed.
  (or (get symbol 'emacs-stub-bulk)
      ;; GNU's retained Lisp `newline' delegates to native primitives.
      ;; This shared command also supports the explicit ec-buffer adapter
      ;; while ordinary native commands keep their current buffer.
      (and (eq symbol 'newline)
           (fboundp 'nelisp--write-stdout-bytes))
      (not (boundp 'emacs-version))
      (not (fboundp symbol))))

(defvar emacs-edit--pure-buffer-context nil
  "Non-nil while the shared dispatcher edits its explicit ec-buffer.
Ordinary native commands always use `current-buffer', even when an unrelated
ec-buffer exists.  The shared key-dispatch adapter binds this context.")

(defun emacs-edit--pure-buffer-p ()
  "Return non-nil when the selected editing owner is an ec-buffer."
  (and (nelisp-ec-current-buffer)
       (or emacs-edit--pure-buffer-context
           (nelisp-ec-buffer-p (current-buffer)))))

;;;; --- last-command-event placeholder ---------------------------------

;; Real Emacs sets `last-command-event' inside the command loop;
;; for now we only care that the variable exists so callers (=
;; `self-insert-command' default arg) don't void-variable.

(unless (boundp 'last-command-event)
  (defvar last-command-event nil
    "Phase E placeholder for the command-loop-set last input event."))

;; GNU's retained auto-save-mode reads this editing slot before the first
;; save (SKK disables auto-save on its dictionary buffers).  Native buffers
;; need the same zero default and per-buffer assignment behavior as GNU.
(unless (boundp 'buffer-saved-size)
  (defvar-local buffer-saved-size 0
    "Buffer size recorded by the last save; negative values suspend auto-save."))
;; The standalone reader does not implement defvar-local registration.
(when (fboundp 'nelisp--write-stdout-bytes)
  (emacs-buffer-declare-per-buffer 'buffer-saved-size 0))

;; GNU buffer.c's per-buffer `list-buffers-directory' (default nil): the
;; directory Buffer Menu shows for a non-file buffer.  PCL-CVS sets it in
;; its *cvs* buffer (`cvs-make-cvs-buffer').
(unless (boundp 'list-buffers-directory)
  (defvar-local list-buffers-directory nil
    "String to display in buffer listings for buffers not visiting a file."))
(when (fboundp 'nelisp--write-stdout-bytes)
  (emacs-buffer-declare-per-buffer 'list-buffers-directory nil))

;;;; --- character insertion --------------------------------------------

(unless (boundp 'overwrite-mode)
  (defvar overwrite-mode nil
    "Phase 2.AI placeholder: non-nil = `self-insert-command' replaces
the char at point instead of inserting (= mirrors `overwrite-mode'
minor-mode in real Emacs).  Set to t / nil; richer values like
`overwrite-mode-binary' are deferred."))

(unless (boundp 'line-move-ignore-invisible)
  (defvar line-move-ignore-invisible t
    "Non-nil means line motion ignores invisible text."))

(unless (boundp 'auto-fill-inhibit-regexp)
  (defvar auto-fill-inhibit-regexp nil
    "Regexp matching lines where Auto Fill should be inhibited."))

(defun emacs-edit-overwrite-mode-active-p ()
  "Return non-nil when overwrite-mode should affect insertion."
  (and (boundp 'overwrite-mode)
       overwrite-mode
       (not (eq overwrite-mode 'nelisp--unbound-marker))))

(defun emacs-edit-self-insert-direct (char &optional prefer-fast)
  "Insert CHAR directly and return a plist describing the edit.
The result contains `:beg', `:end', `:text', and `:overwrote'.
When PREFER-FAST is non-nil, a standalone-safe fast primitive may be
used for non-overwrite integer insertion."
  (let* ((text (cond
                ((stringp char) char)
                ((integerp char) (string char))
                (t (signal 'wrong-type-argument
                           (list 'character-or-string char)))))
         (single-integer (and (integerp char) char)))
    (cond
     ((and (fboundp 'nelisp-buffer-p) (nelisp-buffer-p (current-buffer))
           (not (emacs-edit--pure-buffer-p)))
      (let ((beg (point)))
        (emacs-edit--self-insert-command 1 char)
        (list :beg beg :end (point) :text text :overwrote nil)))
     ((and prefer-fast
           single-integer
           (not (emacs-edit-overwrite-mode-active-p))
           ;; The standalone primitive currently returns without updating
           ;; `nelisp-ec-buffer-string'.  Keep the host/test fast path, but
           ;; use the general insert path in the real NeLisp runtime.
           (not (fboundp 'nl-write-file))
           (fboundp 'nelisp-ec-insert-char-code-fast))
      (let* ((end (nelisp-ec-insert-char-code-fast single-integer))
             (beg (- end (length text))))
        (when (fboundp 'emacs-undo-record-insert)
          (emacs-undo-record-insert beg end))
        (when (fboundp 'emacs-font-lock-mark-dirty-region)
          (emacs-font-lock-mark-dirty-region beg end))
        (list :beg beg :end end :text text :overwrote nil)))
     ((and (fboundp 'nelisp-ec-point)
           (fboundp 'nelisp-ec-insert))
      (let* ((beg (nelisp-ec-point))
             (overwrote nil))
        (when (and (emacs-edit-overwrite-mode-active-p)
                   (< beg (nelisp-ec-point-max))
                   (not (eq (emacs-edit-char-at beg) ?\n)))
          (let ((deleted (nelisp-ec-buffer-substring beg (1+ beg))))
            (nelisp-ec-delete-region beg (1+ beg))
            (setq overwrote t)
            (when (fboundp 'emacs-undo-record-delete)
              (emacs-undo-record-delete deleted beg))))
        (nelisp-ec-insert text)
        (let ((end (nelisp-ec-point)))
          (when (fboundp 'emacs-undo-record-insert)
            (emacs-undo-record-insert beg end))
          (when (fboundp 'emacs-font-lock-mark-dirty-region)
            (emacs-font-lock-mark-dirty-region beg end))
          (list :beg beg :end end :text text :overwrote overwrote))))
     (t
      (self-insert-command 1 char)
      (list :beg nil :end nil :text text :overwrote nil)))))

(defun emacs-edit-delete-backward-direct (&optional n)
  "Delete up to N characters before point and return an edit plist.
N defaults to 1.  The result contains `:beg', `:end', `:text',
`:delete-len', `:delete-text', and `:deleted-newline'.  `:beg' and
`:end' describe the deleted range in the pre-edit buffer.  When point
is at `point-min', the range and text are nil."
  (save-match-data
    (let* ((count (or n 1))
         (end (nelisp-ec-point))
         (start (max (nelisp-ec-point-min) (- end count))))
    (cond
     ((or (<= count 0) (<= end start))
      (list :beg nil :end nil :text nil :deleted-newline nil))
     (t
      (let ((text (nelisp-ec-buffer-substring start end)))
        (nelisp-ec-delete-region start end)
        (when (fboundp 'emacs-undo-record-delete)
          (emacs-undo-record-delete text start))
        ;; Doc 51 Track S — mark dirty for jit-lock.  After a delete,
        ;; the surviving region around START needs re-syntax-state-walk;
        ;; we mark a single-char interval at START to keep it minimal.
        (when (fboundp 'emacs-font-lock-mark-dirty-region)
          (emacs-font-lock-mark-dirty-region start (1+ start)))
        (list :beg start
              :end end
              :text text
              :delete-len (length text)
              :delete-text text
              :deleted-newline (and (stringp text)
                                    (string-match-p "\n" text)
                                    t))))))))

(defun emacs-edit-run-quoted-insert-command (char)
  "Insert literal CHAR and return a command-result plist.
The result contains `:status', `:message', and `:edit'."
  (let ((edit (emacs-edit-self-insert-direct char)))
    (list :status 'inserted
          :message (format "quoted-insert: %c (#%d)" char char)
          :edit edit)))

(defvar undo-auto--this-command-amalgamating)

(defun emacs-edit--self-insert-overwrite (beg c n)
  "Clear and pad the columns for N copies of C to overwrite at BEG."
  (let ((end beg)
        (padding 0))
    (if (eq overwrite-mode 'overwrite-mode-binary)
        (setq end (min (+ beg n) (point-max)))
      ;; Preserve newlines and tabs that extend past the target column.
      ;; Fill the unused columns of a partially covered wide character.
      (unless (eq c ?\n)
        (let* ((column (current-column))
               (target (+ column
                          (if (eq c ?\t)
                              (+ (- tab-width (% column tab-width))
                                 (* (1- n) tab-width))
                            (* n (char-width c)))))
               (scanning t))
          (while (and scanning (< end (point-max)) (< column target))
            (let* ((next (char-after end))
                   (width (if (eq next ?\t)
                              (- tab-width (% column tab-width))
                            (char-width next))))
              (if (or (eq next ?\n)
                      (and (eq next ?\t) (> (+ column width) target)))
                  (setq scanning nil)
                (setq end (1+ end)
                      column (+ column width))
                (when (> column target)
                  (setq padding (- column target)))))))))
    (let ((deleted (buffer-substring beg end)))
      (delete-region beg end)
      (when (fboundp 'emacs-undo-record-delete)
        (emacs-undo-record-delete deleted beg)))
    (when (> padding 0)
      (insert-char ?\s padding t)
      (when (fboundp 'emacs-undo-record-insert)
        (emacs-undo-record-insert beg (point))))
    (goto-char beg)))

(defmacro emacs-edit--modification-tick ()
  "Read the current text and property tick for abbrev amalgamation."
  ;; MODIFF includes property changes. The native buffer's text counter is
  ;; separate from the property delta, which belongs to the base buffer.
  '(let ((buffer (bound-and-true-p nelisp--current-buffer)))
     (if buffer
         (let* ((ext (gethash buffer emacs-buffer--state))
                (base (and ext (aref ext 7)))
                (owner (if base (gethash base emacs-buffer--state) ext)))
           (+ (nelisp-buffer-tick buffer) (if owner (aref owner 9) 0)))
       (buffer-modified-tick))))

;; The values `nelisp--self-insert-usual' reads, in the order it expects them.
(defvar files--undo-auto-amalgamate-definition nil)
(defconst emacs-edit--self-insert-gate
  (vector emacs-buffer-builtins--edit-gate
          'last-command-event 'overwrite-mode 'abbrev-mode
          'auto-fill-function 'auto-fill-chars 'font-lock-mode
          'emacs-font-lock--state :dirty 'undo-auto--last-boundary-cause
          'undo-auto--this-command-amalgamating 'this-command 'last-command
          'amalgamating-undo-limit
          'emacs-buffer-builtins--run-before-change
          'emacs-buffer-builtins--run-after-change
          'emacs-edit--self-insert-hooked))

(defun emacs-edit--self-insert-hooked (c)
  "Insert C where `nelisp--self-insert-usual' cannot any more.
It has run `before-change-functions', which left a state its insertion
does not handle; the rest of the change is done here."
  (let ((beg (point)))
    (let ((inhibit-modification-hooks t))
      (insert-char c 1 t)
      (when (fboundp 'emacs-undo-record-insert)
        (emacs-undo-record-insert beg (point))))
    (emacs-buffer-builtins--run-after-change beg (point) 0)
    (when (and (or (bound-and-true-p font-lock-mode)
                   (and (boundp 'emacs-font-lock--state)
                        (gethash (current-buffer) emacs-font-lock--state)))
               (fboundp 'emacs-font-lock-mark-dirty-region))
      (emacs-font-lock-mark-dirty-region beg (point)))))

(defun emacs-edit--self-insert-command (n char)
  "Insert CHAR N times in the current buffer, running insertion hooks."
  (if (and files--undo-auto-amalgamate-definition
           (eq (symbol-function 'undo-auto-amalgamate)
               files--undo-auto-amalgamate-definition)
           (eq (symbol-function 'undo-auto--undoable-change)
               files--undo-auto-change-definition)
           (eq (symbol-function 'undo-auto--boundary-ensure-timer)
               files--undo-auto-timer-definition)
           (not (and (bound-and-true-p nelisp-ec--current-buffer)
                     (emacs-edit--pure-buffer-p)))
           (nelisp--self-insert-usual n char nelisp--current-buffer
                                      emacs-edit--self-insert-gate))
      (when (bound-and-true-p post-self-insert-hook)
        (run-hooks 'post-self-insert-hook))
      ;; `fixnump', `characterp' and the two predicates below are written out:
      ;; a call costs over 1,000 instructions for every typed character.
      (unless (and (integerp n)
                   (>= n most-negative-fixnum) (<= n most-positive-fixnum))
        (signal 'wrong-type-argument (list 'fixnump n)))
      (when char
        (setq last-command-event char))
      (when (< n 0)
        (error "Negative repetition argument %d" n))
      ;; cmds.c calls this even when N is zero or the event isn't a character.
      (when (and (< n 2) (fboundp 'undo-auto-amalgamate))
        (undo-auto-amalgamate))
      (let ((c (or char last-command-event))
            (boundary nil)
            (skip nil))
        (cond
         ((not (and (integerp c) (>= c 0) (<= c #x3fffff))) (ding))
         ((and (bound-and-true-p nelisp-ec--current-buffer)
               (emacs-edit--pure-buffer-p))
          (let ((remaining n))
            (while (> remaining 0)
              (emacs-edit-self-insert-direct c)
              (setq remaining (1- remaining)))))
         (t
          (when (and (> n 0) buffer-read-only (not inhibit-read-only))
            (barf-if-buffer-read-only))
          (when (and (bound-and-true-p abbrev-mode)
                     (not (eq (char-syntax c) ?w))
                     (eq (char-syntax (preceding-char)) ?w))
            (let* ((tick (emacs-edit--modification-tick))
                   (abbrev (expand-abbrev))
                   (hook (and abbrev (symbolp abbrev) (symbol-function abbrev))))
              (setq skip (and hook (symbolp hook) (get hook 'no-self-insert))
                    boundary (not (= (emacs-edit--modification-tick) tick)))))
          (unless skip
            (let ((beg (point)))
              (when (and (> n 0) (< beg (point-max))
                         overwrite-mode
                         (not (eq overwrite-mode 'nelisp--unbound-marker)))
                (emacs-edit--self-insert-overwrite beg c n)
                (setq boundary t))
              ;; cmds.c inserts through the edit protocol, not through
              ;; `insert-char'; the native edit records its own undo entry.
              (unless (and (fboundp 'emacs-buffer-builtins--self-insert)
                           (emacs-buffer-builtins--self-insert c n))
                (insert-char c n t)
                (when (fboundp 'emacs-undo-record-insert)
                  (emacs-undo-record-insert beg (point))))
              ;; Fill on the previous line when the inserted character is LF.
              (when (and (bound-and-true-p auto-fill-function)
                         (if (and (boundp 'auto-fill-chars) (char-table-p auto-fill-chars))
                             (aref auto-fill-chars c)
                           (memq c '(?\s ?\n))))
                (when (eq c ?\n) (goto-char (1- (point))))
                (when (internal-auto-fill) (setq boundary t))
                (when (and (eq c ?\n) (< (point) (point-max)))
                  (goto-char (1+ (point)))))
              ;; A buffer that font lock never touched has nothing to redo.
              (when (and (or (bound-and-true-p font-lock-mode)
                             (and (boundp 'emacs-font-lock--state)
                                  (gethash (current-buffer) emacs-font-lock--state)))
                         (fboundp 'emacs-font-lock-mark-dirty-region))
                (emacs-font-lock-mark-dirty-region beg (point)))))))
        (when (and (integerp c) (>= c 0) (<= c #x3fffff)
                   (not skip) (bound-and-true-p post-self-insert-hook))
          (run-hooks 'post-self-insert-hook))
        (when (and boundary (not skip))
          (setq undo-auto--this-command-amalgamating nil))))
  nil)

(when (emacs-edit-builtins--install-function-p 'self-insert-command)
  (defun self-insert-command (n &optional char)
    "Insert CHAR, or `last-command-event', N times.
N must be a nonnegative integer.  Honor `overwrite-mode', expand abbrevs
before inserting a non-word character, and run Auto Fill when appropriate.
Run `post-self-insert-hook' once after the insertion, even when N is zero."
    (interactive (list (prefix-numeric-value current-prefix-arg)
                       last-command-event))
    (emacs-edit--self-insert-command n char)))

(defvar emacs-edit--newline-margin-functions nil
  "The standard indentation functions used by the quiet newline case.")

(defun emacs-edit--capture-newline-margin-functions (&optional file)
  "Capture the GNU indentation helpers once indent has loaded.
FILE is the name just loaded, or nil when inspecting startup history."
  (unless emacs-edit--newline-margin-functions
    (let ((regexp (load-history-regexp "indent")))
      (when (if file (string-match-p regexp file)
              (load-history-filename-element regexp))
        (setq emacs-edit--newline-margin-functions
              (vector (symbol-function 'move-to-left-margin)
                      (symbol-function 'current-left-margin)
                      (symbol-function 'looking-at)
                      (symbol-function 'get-text-property))))))
  (when emacs-edit--newline-margin-functions
    (remove-hook 'after-load-functions
                 #'emacs-edit--capture-newline-margin-functions)))

(emacs-edit--capture-newline-margin-functions)
(unless emacs-edit--newline-margin-functions
  (add-hook 'after-load-functions #'emacs-edit--capture-newline-margin-functions))

;; Like GNU 31.1 simple.el `newline', this inserts through
;; `self-insert-command', so the newline inherits sticky properties
;; (insert-and-inherit), auto-fill and abbrevs run, and an interactive call
;; runs `post-self-insert-hook' (`electric-indent-mode' indents the new line).
(defun emacs-edit--gnu-newline (&optional arg interactive)
  "Body of GNU's `newline' for ARG and INTERACTIVE."
  (barf-if-buffer-read-only)
  (when (and arg
             (< (prefix-numeric-value arg) 0))
    (error "Repetition argument has to be non-negative"))
  (let* ((was-page-start (and (bolp) (looking-at page-delimiter)))
         (beforepos (point))
         (last-command-event ?\n)
         (inhibit-auto-fill (or (bound-and-true-p inhibit-auto-fill) arg))
         (arg (prefix-numeric-value arg))
         (procsym (and interactive (make-symbol "newline-postproc")))
         (postproc
          (lambda ()
            (when procsym
              (remove-hook 'post-self-insert-hook procsym t))
            (if (bound-and-true-p use-hard-newlines)
                (set-hard-newline-properties
                 (- (point) arg) (point)))
            (save-excursion
              (goto-char beforepos)
              (beginning-of-line)
              (and (not (and (not procsym)
                             (eolp)
                             emacs-edit--newline-margin-functions
                             (eq (symbol-function 'looking-at)
                                 (aref emacs-edit--newline-margin-functions 2))))
                   (looking-at "[ \t]+$")
                   (> (current-left-margin) 0)
                   (delete-region (point)
                                  (line-end-position))))
            (or was-page-start
                ;; On an empty final line the standard margin code has
                ;; nothing to fix if no left margin is in effect.
                (unless (and (not procsym)
                             (eobp)
                             (eq (char-before) ?\n)
                             (eq left-margin 0)
                             (not (minibufferp))
                             emacs-edit--newline-margin-functions
                             (eq (symbol-function 'move-to-left-margin)
                                 (aref emacs-edit--newline-margin-functions 0))
                             (eq (symbol-function 'current-left-margin)
                                 (aref emacs-edit--newline-margin-functions 1))
                             (eq (symbol-function 'get-text-property)
                                 (aref emacs-edit--newline-margin-functions 3))
                             (not (get-text-property (1- (point)) 'left-margin)))
                  (move-to-left-margin nil t))))))
    (if (not interactive)
        (let ((post-self-insert-hook (list postproc)))
          (self-insert-command arg))
      (fset procsym postproc)
      (unwind-protect
          (progn
            (add-hook 'post-self-insert-hook procsym nil t)
            (self-insert-command arg))
        (remove-hook 'post-self-insert-hook procsym t))))
  nil)


(when (emacs-edit-builtins--install-function-p 'newline)
  (defun newline (&optional n interactive)
    "Insert N newlines in the selected editing buffer (default one).
Native commands use `current-buffer' and its change hooks/undo.  The shared
pure-buffer adapter records changes in its ec-buffer undo history."
    (interactive "*P\np")
    (let ((count (prefix-numeric-value n)))
      (when (< count 0) (error "Repetition argument has to be non-negative"))
      (if (not (emacs-edit--pure-buffer-p))
          (emacs-edit--gnu-newline n interactive)
        (let ((beg (nelisp-ec-point)))
          (nelisp-ec-insert (make-string count ?\n))
          (when (fboundp 'emacs-undo-record-insert)
            (emacs-undo-record-insert beg (nelisp-ec-point)))
          (when (fboundp 'emacs-font-lock-mark-dirty-region)
            (emacs-font-lock-mark-dirty-region beg (nelisp-ec-point))))))
    nil))

(when (emacs-edit-builtins--install-function-p 'ensure-empty-lines)
  (defun ensure-empty-lines (&optional lines)
    "Ensure that LINES empty lines appear immediately before point.
LINES defaults to 1.  If point is not at beginning of line, insert a
newline first, matching Emacs `subr.el' behavior."
    (interactive "p")
    (when (condition-case _ (current-buffer) (error nil))
      (let ((target (or lines 1)))
        (unless (bolp)
          (nelisp-ec-insert "\n"))
        (let* ((p (nelisp-ec-point))
               (lo (nelisp-ec-point-min))
               (before (nelisp-ec-buffer-substring lo p))
               (idx (1- (length before)))
               (count 0))
          (while (and (>= idx 0)
                      (eq (aref before idx) ?\n))
            (setq count (1+ count)
                  idx (1- idx)))
          (cond
           ((> count target)
            (nelisp-ec-delete-region (- p (- count target)) p))
           ((< count target)
            (let ((n (- target count)))
              (while (> n 0)
                (nelisp-ec-insert "\n")
                (setq n (1- n)))))))))
    nil))

(when (emacs-edit-builtins--install-function-p 'delete-backward-char)
  (defun delete-backward-char (&optional n killflag)
    "Phase E polyfill: delete N characters backward (default 1).
KILLFLAG (= prefix-arg-driven `kill-region' route) is accepted for
API parity but ignored in MVP.

Track E.2: captures the deleted text and records it on
`buffer-undo-list' so `undo' can re-insert it."
    (interactive "p")
    (ignore killflag)
    (let ((n (or n 1)))
      (cond
       ((> n 0)
        (emacs-edit-delete-backward-direct n)
        nil)
       (t
        (nelisp-ec-delete-char (- n)))))))

;;;; --- kill ring -----------------------------------------------------

(unless (boundp 'kill-ring)
  (defvar kill-ring nil
    "Phase E placeholder: list of killed strings, most recent first."))

(unless (boundp 'kill-ring-max)
  (defvar kill-ring-max 120
    "Phase E placeholder: maximum length of `kill-ring'."))

(unless (boundp 'kill-ring-yank-pointer)
  (defvar kill-ring-yank-pointer nil
    "Phase E placeholder: cdr-pointer into `kill-ring' for `yank-pop'.
Set to `kill-ring' on each fresh kill."))

(defvar emacs-edit--last-yank-bounds nil
  "Track D Phase 2.AA: cons cell (START . END) of the most recent
`yank' / `yank-pop' insertion in the current buffer.  `yank-pop'
uses this to know what range to delete + replace.  Set to nil when
no recent yank, or when the buffer changed underneath.")

(unless (boundp 'interprogram-cut-function)
  (defvar interprogram-cut-function nil
    "Function called by `kill-new' to mirror a kill onto an external
clipboard.  The function is called with one argument STRING — the
text just pushed onto `kill-ring'.  Set by display backends
(= GTK / X11 / etc.) at boot; nil under TUI / batch."))

(unless (boundp 'interprogram-paste-function)
  (defvar interprogram-paste-function nil
    "Function called to fetch text from an external clipboard for
`yank'.  The function is called with no arguments and should return
either a string (= clipboard text) or nil (= nothing newer than the
head of `kill-ring').  Set by display backends at boot."))

(defun emacs-edit--trim-kill-ring ()
  "Truncate `kill-ring' to `kill-ring-max' entries."
  (let ((c kill-ring) (i 1))
    (while (and c (< i kill-ring-max))
      (setq c (cdr c))
      (setq i (+ i 1)))
    (when c (setcdr c nil))))

(defun emacs-edit--kill-new (string &optional replace)
  "Pure-Elisp body for `kill-new'."
  (when (and (stringp string) (> (length string) 0))
    (cond
     ((and replace kill-ring)
      (setcar kill-ring string))
     (t
      (setq kill-ring (cons string kill-ring))
      (emacs-edit--trim-kill-ring)))
    (setq kill-ring-yank-pointer kill-ring)
    (when (and interprogram-cut-function
               (functionp interprogram-cut-function))
      (funcall interprogram-cut-function string)))
  string)

(defun emacs-edit-copy-region-direct (start end &optional replace)
  "Copy START..END to `kill-ring' and return an edit plist.
The result contains `:beg', `:end', `:text', and `:deleted-newline'.
REPLACE is passed through to `kill-new'."
  (let* ((s (min start end))
         (e (max start end))
         (text (nelisp-ec-buffer-substring s e)))
    (kill-new text replace)
    (list :beg s
          :end e
          :text text
          :deleted-newline (and (stringp text)
                                (string-match-p "\n" text)
                                t))))

(defun emacs-edit-kill-region-direct (start end &optional replace)
  "Kill START..END and return an edit plist.
The result contains `:beg', `:end', `:text', `:delete-len',
`:delete-text', and `:deleted-newline'.  REPLACE is passed through to
`kill-new'.  `:beg' and `:end' describe the deleted range in the
pre-edit buffer."
  (let* ((edit (emacs-edit-copy-region-direct start end replace))
         (s (plist-get edit :beg))
         (e (plist-get edit :end))
         (text (plist-get edit :text)))
    (when (< s e)
      (setq edit (append edit (list :delete-len (length text)
                                    :delete-text text)))
      (nelisp-ec-delete-region s e)
      (when (fboundp 'emacs-undo-record-delete)
        (emacs-undo-record-delete text s))
      (when (fboundp 'emacs-font-lock-mark-dirty-region)
        (emacs-font-lock-mark-dirty-region s (1+ s))))
    edit))

(defun emacs-edit-kill-line-direct (&optional arg)
  "Kill from point to end of line and return an edit plist.
ARG is accepted for API parity; multi-line behavior is deferred like
the `kill-line' polyfill.  The result contains `:beg', `:end', `:text',
`:delete-len', `:delete-text', and `:deleted-newline'.  At end of
buffer, returns a no-op plist with nil range."
  (ignore arg)
  (let* ((start (nelisp-ec-point))
         (em (nelisp-ec-point-max))
         (eol (emacs-line--eol-pos))
         (end (cond
               ((and (= start eol) (< eol em)) (1+ eol))
               ((< start eol) eol)
               (t nil))))
    (cond
     (end
      (emacs-edit-kill-region-direct start end))
     (t
      (list :beg nil :end nil :text nil :deleted-newline nil)))))

(defun emacs-edit-kill-whole-line-direct ()
  "Kill the current line and return an edit plist.
The final line is killed without a trailing newline; other lines include
the trailing newline.  An empty buffer returns a no-op plist with
`:status' set to `empty-buffer'."
  (let* ((start (emacs-line--bol-pos))
         (eol (emacs-line--eol-pos))
         (pmax (nelisp-ec-point-max)))
    (cond
     ((= start eol pmax)
      (list :beg nil :end nil :text nil :status 'empty-buffer
            :deleted-newline nil))
     ((>= eol pmax)
      (append (emacs-edit-kill-region-direct start eol)
              (list :status 'last-line)))
     (t
      (append (emacs-edit-kill-region-direct start (1+ eol))
              (list :status 'whole-line))))))

(defun emacs-edit-transform-region-direct (start end transform)
  "Replace START..END with TRANSFORM applied to its text.
Return an edit plist compatible with frontend edit-result adapters.
TRANSFORM is called with the original string and must return a string."
  (let* ((s (min start end))
         (e (max start end))
         (old (nelisp-ec-buffer-substring s e))
         (new (funcall transform old)))
    (unless (stringp new)
      (signal 'wrong-type-argument (list 'stringp new)))
    (nelisp-ec-delete-region s e)
    (when (fboundp 'emacs-undo-record-delete)
      (emacs-undo-record-delete old s))
    (nelisp-ec-goto-char s)
    (nelisp-ec-insert new)
    (let ((new-end (nelisp-ec-point)))
      (when (fboundp 'emacs-undo-record-insert)
        (emacs-undo-record-insert s new-end))
      (when (fboundp 'emacs-font-lock-mark-dirty-region)
        (emacs-font-lock-mark-dirty-region s new-end))
      (list :beg s
            :end new-end
            :text new
            :replacement t
            :delete-len (length old)
            :delete-text old
            :deleted-newline (and (stringp old)
                                  (string-match-p "\n" old)
                                  t)))))

(defun emacs-edit-run-transform-region-command
    (mark-pos mark-buffer active-buffer-name transform label)
  "Run a region TRANSFORM command and return a command-result plist.
MARK-POS, MARK-BUFFER, and ACTIVE-BUFFER-NAME describe frontend region
state.  TRANSFORM and LABEL are passed to
`emacs-edit-transform-region-direct' and the resulting status message.
The result contains `:status', `:message', and, on success, `:edit'."
  (cond
   ((null mark-pos)
    (list :status 'no-mark
          :message "no mark set"))
   (t
    (let ((bounds (emacs-edit-region-bounds-direct
                   mark-pos mark-buffer active-buffer-name)))
      (cond
       ((null bounds)
        (list :status 'empty-region
              :message "empty region"))
       (t
        (let* ((edit (emacs-edit-transform-region-direct
                      (car bounds) (cdr bounds) transform))
               (chars (or (plist-get edit :delete-len)
                          (length (or (plist-get edit :text) "")))))
          (list :status 'transformed
                :message (format "%s: %d chars" label chars)
                :edit edit))))))))

(defun emacs-edit-delete-region-direct (start end &optional status)
  "Delete START..END without touching `kill-ring' and return an edit plist.
When STATUS is non-nil, include it as `:status'."
  (let ((s (min start end))
        (e (max start end)))
    (cond
     ((<= e s)
      (append (list :beg nil :end nil :text nil :deleted-newline nil)
              (when status (list :status status))))
     (t
      (let ((old (nelisp-ec-buffer-substring s e)))
        (nelisp-ec-delete-region s e)
        (when (fboundp 'emacs-undo-record-delete)
          (emacs-undo-record-delete old s))
        (when (fboundp 'emacs-font-lock-mark-dirty-region)
          (emacs-font-lock-mark-dirty-region s (1+ s)))
        (append (list :beg s
                      :end s
                      :text old
                      :delete-len (length old)
                      :delete-text old
                      :deleted-newline (and (stringp old)
                                            (string-match-p "\n" old)
                                            t))
                (when status (list :status status))))))))

(defun emacs-edit-line-bounds-at (pos)
  "Return `(BOL . EOL)' for the logical line containing POS."
  (let ((pmin (nelisp-ec-point-min))
        (pmax (nelisp-ec-point-max))
        (bol pos)
        (eol pos))
    (while (and (> bol pmin)
                (not (eq (emacs-edit-char-at (1- bol)) ?\n)))
      (setq bol (1- bol)))
    (while (and (< eol pmax)
                (not (eq (emacs-edit-char-at eol) ?\n)))
      (setq eol (1+ eol)))
    (cons bol eol)))

(defun emacs-edit-blank-line-at-p (pos)
  "Return non-nil when POS is on a line containing only spaces or tabs."
  (let* ((bounds (emacs-edit-line-bounds-at pos))
         (p (car bounds))
         (eol (cdr bounds))
         (blank t))
    (while (and blank (< p eol))
      (unless (memq (emacs-edit-char-at p) '(?\s ?\t))
        (setq blank nil))
      (setq p (1+ p)))
    blank))

(defun emacs-edit-empty-line-at-p (pos)
  "Return non-nil when POS is on a zero-width line."
  (let ((bounds (emacs-edit-line-bounds-at pos)))
    (= (car bounds) (cdr bounds))))

(defun emacs-edit-next-line-bol (pos)
  "Return the beginning position of the line after POS."
  (let* ((pmax (nelisp-ec-point-max))
         (eol (cdr (emacs-edit-line-bounds-at pos))))
    (if (and (< eol pmax)
             (eq (emacs-edit-char-at eol) ?\n))
        (1+ eol)
      pmax)))

(defun emacs-edit-previous-line-bol (pos)
  "Return the beginning position of the line before POS."
  (let* ((pmin (nelisp-ec-point-min))
         (bol (car (emacs-edit-line-bounds-at pos))))
    (if (<= bol pmin)
        pmin
      (car (emacs-edit-line-bounds-at (1- bol))))))

(defun emacs-edit-line-commented-p (bol eol)
  "Return non-nil when line BOL..EOL starts with `;;' after whitespace."
  (let ((text (nelisp-ec-buffer-substring bol eol))
        (idx 0))
    (while (and (< idx (length text))
                (memq (aref text idx) '(?\s ?\t)))
      (setq idx (1+ idx)))
    (and (<= (+ idx 2) (length text))
         (eq (aref text idx) ?\;)
         (eq (aref text (1+ idx)) ?\;))))

(defun emacs-edit-line-bols-in-range (beg end)
  "Return line beginning positions touched by BEG..END.
The end position is exclusive: when END is exactly at the beginning of a
line, that following line is not included."
  (let ((p (min beg end))
        (limit (max beg end))
        (bols '()))
    (while (< p limit)
      (let* ((bounds (emacs-edit-line-bounds-at p))
             (bol (car bounds))
             (eol (cdr bounds)))
        (push bol bols)
        (setq p (if (and (< eol limit)
                         (< eol (nelisp-ec-point-max)))
                    (1+ eol)
                  limit))))
    (nreverse (delete-dups bols))))

(defun emacs-edit-toggle-line-comment-direct (bol eol)
  "Toggle `;; ' line comment for BOL..EOL and return an edit plist.
This preserves the legacy GTK behavior: commenting inserts `;; ' at BOL;
uncommenting removes the first `;;' after leading whitespace and one
following space when present."
  (let ((text (nelisp-ec-buffer-substring bol eol)))
    (cond
     ((emacs-edit-line-commented-p bol eol)
      (let ((idx 0))
        (while (and (< idx (length text))
                    (memq (aref text idx) '(?\s ?\t)))
          (setq idx (1+ idx)))
        (let* ((remove-len (if (and (< (+ idx 2) (length text))
                                    (eq (aref text (+ idx 2)) ?\s))
                               3
                             2))
               (start (+ bol idx))
               (end (+ start remove-len))
               (deleted (nelisp-ec-buffer-substring start end)))
          (nelisp-ec-delete-region start end)
          (when (fboundp 'emacs-undo-record-delete)
            (emacs-undo-record-delete deleted start))
          (when (fboundp 'emacs-font-lock-mark-dirty-region)
            (emacs-font-lock-mark-dirty-region start (1+ start)))
          (list :beg start
                :end end
                :text deleted
                :delete-len (length deleted)
                :delete-text deleted
                :deleted-newline nil))))
     (t
      (nelisp-ec-goto-char bol)
      (nelisp-ec-insert ";; ")
      (when (fboundp 'emacs-undo-record-insert)
        (emacs-undo-record-insert bol (+ bol 3)))
      (when (fboundp 'emacs-font-lock-mark-dirty-region)
        (emacs-font-lock-mark-dirty-region bol (+ bol 3)))
      (list :beg bol
            :end (+ bol 3)
             :text ";; "
             :deleted-newline nil)))))

(defun emacs-edit-comment-dwim-direct (&optional bounds)
  "Toggle comment on the current line or every line in BOUNDS.
BOUNDS is a cons `(BEG . END)' using an exclusive END.  Return a plist
with `:status' (`line' or `region') and `:edits', the list of edit-result
plists produced by `emacs-edit-toggle-line-comment-direct'."
  (let ((edits '()))
    (cond
     (bounds
      (dolist (bol (reverse (emacs-edit-line-bols-in-range
                             (car bounds) (cdr bounds))))
        (let ((line (emacs-edit-line-bounds-at bol)))
          (push (emacs-edit-toggle-line-comment-direct
                 (car line) (cdr line))
                edits)))
      (list :status 'region
            :line-count (length edits)
            :edits (nreverse edits)))
     (t
      (let ((line (emacs-edit-line-bounds-at (nelisp-ec-point))))
        (push (emacs-edit-toggle-line-comment-direct
               (car line) (cdr line))
              edits))
      (list :status 'line
            :line-count 1
            :edits (nreverse edits))))))

(defun emacs-edit-transpose-chars-direct ()
  "Transpose adjacent chars around point and return an edit plist.
This preserves the legacy GTK behavior: at EOB, transpose the final two
characters; before the second character, do nothing."
  (let ((p (nelisp-ec-point))
        (pmin (nelisp-ec-point-min))
        (pmax (nelisp-ec-point-max)))
    (cond
     ((< p (+ pmin 2))
      (list :beg nil :end nil :text nil :deleted-newline nil))
     (t
      (when (= p pmax)
        (setq p (1- p)))
      (let* ((start (1- p))
             (end (1+ p))
             (old (nelisp-ec-buffer-substring start end))
             (new (concat (substring old 1 2)
                          (substring old 0 1))))
        (nelisp-ec-delete-region start end)
        (when (fboundp 'emacs-undo-record-delete)
          (emacs-undo-record-delete old start))
        (nelisp-ec-insert new)
        (let ((new-end (nelisp-ec-point)))
          (nelisp-ec-goto-char new-end)
          (when (fboundp 'emacs-undo-record-insert)
            (emacs-undo-record-insert start new-end))
          (when (fboundp 'emacs-font-lock-mark-dirty-region)
            (emacs-font-lock-mark-dirty-region start new-end))
          (list :beg start
                :end new-end
                :text new
                :replacement t
                :delete-len (length old)
                :delete-text old
                :deleted-newline nil)))))))

(defun emacs-edit-horizontal-whitespace-bounds-around (p)
  "Return the horizontal whitespace run touching P, or nil.
The returned cons is `(BEG . END)' using buffer positions.  Horizontal
whitespace is space or tab."
  (let* ((s (nelisp-ec-buffer-string))
         (pmin (nelisp-ec-point-min))
         (idx (- p pmin))
         (len (length s))
         (ws-p (lambda (c) (or (eq c ?\s) (eq c ?\t)))))
    (let ((b idx)
          (e idx))
      (while (and (> b 0) (funcall ws-p (aref s (1- b))))
        (setq b (1- b)))
      (while (and (< e len) (funcall ws-p (aref s e)))
        (setq e (1+ e)))
      (unless (= b e)
        (cons (+ pmin b) (+ pmin e))))))

(defun emacs-edit-delete-horizontal-space-direct (&optional point)
  "Delete horizontal whitespace touching POINT and return an edit plist.
POINT defaults to the current point.  When no whitespace touches POINT,
return a no-op plist."
  (let ((bounds (emacs-edit-horizontal-whitespace-bounds-around
                 (or point (nelisp-ec-point)))))
    (cond
     ((null bounds)
      (list :beg nil :end nil :text nil :deleted-newline nil))
     (t
      (let* ((start (car bounds))
             (end (cdr bounds))
             (old (nelisp-ec-buffer-substring start end)))
        (nelisp-ec-delete-region start end)
        (when (fboundp 'emacs-undo-record-delete)
          (emacs-undo-record-delete old start))
        (when (fboundp 'emacs-font-lock-mark-dirty-region)
          (emacs-font-lock-mark-dirty-region start (1+ start)))
        (list :beg start
              :end start
              :text old
              :delete-len (length old)
              :delete-text old
              :deleted-newline nil))))))

(defun emacs-edit-just-one-space-direct (&optional point)
  "Collapse horizontal whitespace touching POINT to one space.
POINT defaults to the current point.  Return an edit plist compatible
with frontend edit-result adapters."
  (let ((bounds (emacs-edit-horizontal-whitespace-bounds-around
                 (or point (nelisp-ec-point)))))
    (cond
     ((null bounds)
      (list :beg nil :end nil :text nil :deleted-newline nil))
     (t
      (let* ((start (car bounds))
             (end (cdr bounds))
             (old (nelisp-ec-buffer-substring start end))
             (new " "))
        (nelisp-ec-delete-region start end)
        (when (fboundp 'emacs-undo-record-delete)
          (emacs-undo-record-delete old start))
        (nelisp-ec-insert new)
        (let ((new-end (nelisp-ec-point)))
          (when (fboundp 'emacs-undo-record-insert)
            (emacs-undo-record-insert start new-end))
          (when (fboundp 'emacs-font-lock-mark-dirty-region)
            (emacs-font-lock-mark-dirty-region start new-end))
          (list :beg start
                :end new-end
                :text new
                :replacement t
                :delete-len (length old)
                :delete-text old
                :deleted-newline nil)))))))

(defun emacs-edit-delete-indentation-direct ()
  "Join the current line with the previous line and return an edit plist.
This removes the preceding newline plus leading spaces/tabs on the
current line.  It inserts one space at the join point unless the
preceding character is already a space or tab.  At BOB, return a no-op
plist with `:status' set to `bob'."
  (let* ((bol (emacs-line--bol-pos))
         (pmin (nelisp-ec-point-min)))
    (cond
     ((<= bol pmin)
      (list :beg nil :end nil :text nil :status 'bob
            :deleted-newline nil))
     (t
      (let* ((start (1- bol))
             (skip bol)
             (pmax (nelisp-ec-point-max)))
        (while (and (< skip pmax)
                    (memq (emacs-edit--char-at skip) '(?\s ?\t)))
          (setq skip (1+ skip)))
        (let* ((old (nelisp-ec-buffer-substring start skip))
               (prev (and (> start pmin)
                          (emacs-edit--char-at (1- start))))
               (insert-text (if (and prev (not (memq prev '(?\s ?\t))))
                                " "
                              "")))
          (nelisp-ec-delete-region start skip)
          (when (fboundp 'emacs-undo-record-delete)
            (emacs-undo-record-delete old start))
          (nelisp-ec-goto-char start)
          (when (> (length insert-text) 0)
            (nelisp-ec-insert insert-text))
          (let ((new-end (nelisp-ec-point)))
            (when (and (> (length insert-text) 0)
                       (fboundp 'emacs-undo-record-insert))
              (emacs-undo-record-insert start new-end))
            (when (fboundp 'emacs-font-lock-mark-dirty-region)
              (emacs-font-lock-mark-dirty-region start (max (1+ start) new-end)))
            (list :beg start
                  :end new-end
                  :text insert-text
                  :replacement t
                  :delete-len (length old)
                  :delete-text old
                  :deleted-newline t
                  :status 'joined))))))))

(defun emacs-edit-scan-forward-to-char (ch &optional limit)
  "Scan forward from point for CH up to LIMIT.
Return the position one past CH, or nil when CH is not found.  LIMIT
defaults to `point-max'.  This does not move point."
  (let ((p (nelisp-ec-point))
        (end (or limit (nelisp-ec-point-max)))
        found)
    (while (and (< p end) (null found))
      (when (eq (emacs-edit--char-at p) ch)
        (setq found (1+ p)))
      (setq p (1+ p)))
    found))

(defun emacs-edit-zap-to-char-direct (ch &optional limit)
  "Kill from point through the next CH and return an edit plist.
LIMIT defaults to `point-max'.  When CH is not found, return a no-op
plist with `:status' set to `not-found'."
  (let* ((start (nelisp-ec-point))
         (end (emacs-edit-scan-forward-to-char
               ch (or limit (nelisp-ec-point-max)))))
    (cond
     ((null end)
      (list :beg nil :end nil :text nil :target ch :status 'not-found
            :deleted-newline nil))
     (t
      (append (emacs-edit-kill-region-direct start end)
              (list :target ch :status 'killed))))))

(defun emacs-edit-sort-lines-direct (start end &optional reverse)
  "Sort lines in START..END and return an edit plist.
With REVERSE non-nil, sort in descending order.  The result preserves a
trailing newline when the input region has one and includes
`:line-count' for frontend status messages."
  (save-match-data
    (let* ((s (min start end))
           (e (max start end))
           (text (nelisp-ec-buffer-substring s e))
           (trailing-nl (and (> (length text) 0)
                             (eq (aref text (1- (length text))) ?\n)))
           (chunk (if trailing-nl
                      (substring text 0 (1- (length text)))
                    text))
           (lines (split-string chunk "\n"))
           (sorted (sort (copy-sequence lines) (function string<)))
           (ordered (if reverse (nreverse sorted) sorted))
           (rejoined (concat (mapconcat (function identity) ordered "\n")
                             (if trailing-nl "\n" ""))))
      (append (emacs-edit-transform-region-direct
               s e (lambda (_old) rejoined))
              (list :line-count (length lines)
                    :status (quote sorted))))))

(defun emacs-edit-delete-blank-lines-direct ()
  "Delete blank lines around point and return an edit plist.
On a blank line, collapse the surrounding blank run to one blank line.
On a non-blank line, delete the blank lines immediately following it."
  (let* ((pmin (nelisp-ec-point-min))
         (pmax (nelisp-ec-point-max))
         (p (nelisp-ec-point))
         (bol (car (emacs-edit-line-bounds-at p))))
    (cond
     ((emacs-edit-blank-line-at-p p)
      (let ((run-start bol)
            (run-end-bol bol))
        (catch 'done-up
          (while (> run-start pmin)
            (let ((prev-bol (1- run-start)))
              (while (and (> prev-bol pmin)
                          (not (eq (emacs-edit-char-at (1- prev-bol)) ?\n)))
                (setq prev-bol (1- prev-bol)))
              (cond
               ((emacs-edit-blank-line-at-p prev-bol)
                (setq run-start prev-bol))
               (t
                (throw 'done-up nil))))))
        (let ((next-bol bol))
          (catch 'done-down
            (while (< next-bol pmax)
              (let ((eol (cdr (emacs-edit-line-bounds-at next-bol))))
                (when (and (< eol pmax)
                           (eq (emacs-edit-char-at eol) ?\n))
                  (setq next-bol (1+ eol))
                  (cond
                   ((and (< next-bol pmax)
                         (emacs-edit-blank-line-at-p next-bol))
                    (setq run-end-bol next-bol))
                   (t
                    (throw 'done-down nil))))
                (when (= eol pmax)
                  (throw 'done-down nil))))))
        (let* ((run-end-eol (cdr (emacs-edit-line-bounds-at run-end-bol)))
               (run-end (if (and (< run-end-eol pmax)
                                  (eq (emacs-edit-char-at run-end-eol) ?\n))
                             (1+ run-end-eol)
                           run-end-eol))
               (keep-end (min run-end (1+ run-start))))
          (cond
           ((>= keep-end run-end)
            (list :beg nil :end nil :text nil :deleted-newline nil
                  :status 'nothing-to-remove))
           (t
            (let ((edit (emacs-edit-delete-region-direct
                         keep-end run-end 'deleted)))
              (nelisp-ec-goto-char run-start)
              edit))))))
     (t
      (let* ((line-end (cdr (emacs-edit-line-bounds-at bol)))
             (next-bol (if (and (< line-end pmax)
                                (eq (emacs-edit-char-at line-end) ?\n))
                           (1+ line-end)
                         line-end))
             (scan next-bol))
        (while (and (< scan pmax)
                    (emacs-edit-blank-line-at-p scan))
          (let ((eol (cdr (emacs-edit-line-bounds-at scan))))
            (setq scan (if (and (< eol pmax)
                                (eq (emacs-edit-char-at eol) ?\n))
                           (1+ eol)
                         pmax))))
        (cond
         ((> scan next-bol)
          (emacs-edit-delete-region-direct next-bol scan 'deleted))
         (t
          (list :beg nil :end nil :text nil :deleted-newline nil
                :status 'none-to-delete))))))))

(defun emacs-edit-trailing-whitespace-ranges ()
  "Return trailing space/tab deletion ranges for the current buffer.
Ranges are cons cells `(START . END)' using buffer positions.  They are
returned in descending order so callers can delete them without shifting
later ranges."
  (let* ((text (nelisp-ec-buffer-string))
         (tlen (length text))
         (i 0)
         (line-start 0)
         (ranges '()))
    (while (< i tlen)
      (let ((c (aref text i)))
        (when (or (eq c ?\n) (= i (1- tlen)))
          (let ((eol (if (eq c ?\n) i (1+ i))))
            (let ((j eol))
              (while (and (> j line-start)
                          (memq (aref text (1- j)) '(?\s ?\t)))
                (setq j (1- j)))
              (when (< j eol)
                (push (cons (1+ j) (1+ eol)) ranges)))
            (setq line-start (1+ i)))))
      (setq i (1+ i)))
    ranges))

(defun emacs-edit-delete-trailing-whitespace-direct ()
  "Delete trailing spaces/tabs in the current buffer and return a plist.
The result includes `:delete-ranges' in descending pre-edit buffer
positions, plus `:char-count' and `:line-count' for status messages.
When nothing is deleted, `:status' is `none'."
  (let ((ranges (emacs-edit-trailing-whitespace-ranges))
        (char-count 0)
        (line-count 0)
        (edits '()))
    (cond
     ((null ranges)
      (list :beg nil :end nil :text nil :deleted-newline nil
            :delete-ranges nil :char-count 0 :line-count 0
            :status 'none))
     (t
      (dolist (range ranges)
        (let* ((start (car range))
               (end (cdr range))
               (edit (emacs-edit-delete-region-direct
                      start end 'deleted-trailing-whitespace)))
          (setq char-count (+ char-count (or (plist-get edit :delete-len) 0)))
          (setq line-count (1+ line-count))
          (push edit edits)))
      (list :beg (plist-get (car (last edits)) :beg)
            :end (plist-get (car edits) :end)
            :text nil
            :deleted-newline nil
            :delete-ranges ranges
            :edits (nreverse edits)
            :char-count char-count
            :line-count line-count
            :status 'deleted)))))

(defun emacs-edit-fill-paragraph-bounds ()
  "Return `(START . END)' bounds for the paragraph around point.
Paragraphs are delimited by zero-width empty lines, preserving the
legacy GTK fill behavior."
  (let* ((pmin (nelisp-ec-point-min))
         (pmax (nelisp-ec-point-max))
         (start (nelisp-ec-point)))
    (when (emacs-edit-empty-line-at-p start)
      (setq start (emacs-edit-next-line-bol start)))
    (while (and (> start pmin)
                (not (emacs-edit-empty-line-at-p start)))
      (setq start (emacs-edit-previous-line-bol start)))
    (when (emacs-edit-empty-line-at-p start)
      (setq start (emacs-edit-next-line-bol start)))
    (let ((end start))
      (while (and (< end pmax)
                  (not (emacs-edit-empty-line-at-p end)))
        (setq end (emacs-edit-next-line-bol end)))
      (cons start end))))

(defun emacs-edit-canonicalize-fill-text (text)
  "Collapse space, tab, and newline runs in TEXT to single spaces."
  (let ((i 0)
        (n (length text))
        (canon "")
        (last-ws nil))
    (while (< i n)
      (let ((ch (aref text i)))
        (cond
         ((or (eq ch ?\s) (eq ch ?\t) (eq ch ?\n))
          (unless last-ws
            (setq canon (concat canon " "))
            (setq last-ws t)))
         (t
          (setq canon (concat canon (string ch)))
          (setq last-ws nil))))
      (setq i (1+ i)))
    (when (and (> (length canon) 0)
               (eq (aref canon (1- (length canon))) ?\s))
      (setq canon (substring canon 0 (1- (length canon)))))
    canon))

(defun emacs-edit-wrap-fill-text (text column)
  "Greedily wrap canonical TEXT at COLUMN."
  (let ((parts '())
        (col 0)
        (j 0)
        (m (length text)))
    (while (< j m)
      (while (and (< j m) (eq (aref text j) ?\s))
        (setq j (1+ j)))
      (let ((wstart j))
        (while (and (< j m) (not (eq (aref text j) ?\s)))
          (setq j (1+ j)))
        (let* ((word (substring text wstart j))
               (wlen (length word))
               (sep (if (= col 0) "" " ")))
          (cond
           ((= wlen 0))
           ((= col 0)
            (push word parts)
            (setq col wlen))
           ((<= (+ col 1 wlen) column)
            (push sep parts)
            (push word parts)
            (setq col (+ col 1 wlen)))
           (t
            (push "\n" parts)
            (push word parts)
            (setq col wlen))))))
    (apply #'concat (nreverse parts))))

(defun emacs-edit-fill-paragraph-direct (&optional column)
  "Fill the paragraph around point and return an edit plist.
COLUMN defaults to 70.  The result includes `:old-length',
`:new-length', and `:status' for frontend status messages."
  (let* ((column (or column 70))
         (bounds (emacs-edit-fill-paragraph-bounds))
         (start (car bounds))
         (end (cdr bounds)))
    (cond
     ((>= start end)
      (list :beg nil :end nil :text nil :deleted-newline nil
            :old-length 0 :new-length 0 :status 'empty))
     (t
      (let* ((text (nelisp-ec-buffer-substring start end))
             (canon (emacs-edit-canonicalize-fill-text text))
             (rebuilt (emacs-edit-wrap-fill-text canon column)))
        (append (emacs-edit-transform-region-direct
                 start end (lambda (_old) rebuilt))
                (list :old-length (length text)
                      :new-length (length rebuilt)
                      :status 'filled)))))))

(defun emacs-edit-run-fill-paragraph-command (&optional column)
  "Run `fill-paragraph' semantics and return a command-result plist.
The result contains `:status', `:message', and `:edit'."
  (let ((edit (emacs-edit-fill-paragraph-direct column)))
    (list :status (plist-get edit :status)
          :message (if (eq (plist-get edit :status) 'empty)
                       "fill-paragraph: empty"
                     (format "fill-paragraph: %d→%d chars"
                             (plist-get edit :old-length)
                             (plist-get edit :new-length)))
          :edit edit)))

(defun emacs-edit-forward-paragraph-position (&optional pos)
  "Return the forward paragraph target from POS.
This preserves the legacy GTK behavior: skip zero-width empty lines,
then advance through non-empty lines until the next empty line or EOB."
  (let ((p (or pos (nelisp-ec-point)))
        (pmax (nelisp-ec-point-max)))
    (while (and (< p pmax)
                (emacs-edit-empty-line-at-p p))
      (setq p (emacs-edit-next-line-bol p)))
    (while (and (< p pmax)
                (not (emacs-edit-empty-line-at-p p)))
      (setq p (emacs-edit-next-line-bol p)))
    p))

(defun emacs-edit-backward-paragraph-position (&optional pos)
  "Return the backward paragraph target from POS.
This preserves the legacy GTK behavior: move one line up, skip empty
lines upward, then continue upward through non-empty lines."
  (let ((p (emacs-edit-previous-line-bol (or pos (nelisp-ec-point))))
        (pmin (nelisp-ec-point-min)))
    (while (and (> p pmin)
                (emacs-edit-empty-line-at-p p))
      (setq p (emacs-edit-previous-line-bol p)))
    (while (and (> p pmin)
                (not (emacs-edit-empty-line-at-p p)))
      (setq p (emacs-edit-previous-line-bol p)))
    p))

(defun emacs-edit-set-mark-direct (&optional buffer-name)
  "Return a frontend-neutral mark plist for the current point.
BUFFER-NAME, when non-nil, is copied to `:buffer'.  The current point is
reported as `:mark' and `:point'."
  (let ((point (nelisp-ec-point)))
    (list :status 'marked
          :mark point
          :point point
          :buffer buffer-name
          :shift-region nil
          :message (format "Mark set @ %d" point))))

(defun emacs-edit-region-bounds-direct
    (mark-pos mark-buffer active-buffer-name)
  "Return active region bounds for MARK-POS in ACTIVE-BUFFER-NAME.
MARK-BUFFER must equal ACTIVE-BUFFER-NAME.  The current buffer's point is
used as the other endpoint.  Returns nil when no active, non-empty region
exists."
  (when (and mark-pos
             (equal mark-buffer active-buffer-name))
    (let ((point (nelisp-ec-point)))
      (cond
       ((= point mark-pos) nil)
       ((< mark-pos point) (cons mark-pos point))
       (t (cons point mark-pos))))))

(defun emacs-edit-shift-selection-plan (event mods &rest plist)
  "Return a frontend-neutral shift-selection state plan.
PLIST accepts `:shift-mask', `:motion-events', `:point', `:mark-pos',
`:mark-buffer', `:active-buffer-name', and `:shift-region'.  The result
contains `:action', one of `activate', `deactivate', or `none'."
  (let* ((shift-mask (plist-get plist :shift-mask))
         (motion-events (plist-get plist :motion-events))
         (point (plist-get plist :point))
         (mark-pos (plist-get plist :mark-pos))
         (mark-buffer (plist-get plist :mark-buffer))
         (active-buffer-name (plist-get plist :active-buffer-name))
         (shift-region (plist-get plist :shift-region))
         (motion-p (memq event motion-events))
         (shift-p (and shift-mask
                       (= (logand mods shift-mask) shift-mask)))
         (active-here (and mark-pos
                           (equal mark-buffer active-buffer-name))))
    (cond
     ((not motion-p)
      (list :action 'none))
     ((and shift-p (not active-here))
      (list :action 'activate
            :mark point
            :buffer active-buffer-name
            :shift-region t
            :message "Mark activated"))
     ((and (not shift-p) shift-region)
      (list :action 'deactivate))
     (t
      (list :action 'none)))))

(defun emacs-edit-mouse-drag-region-plan
    (press-point point mark-pos mark-buffer active-buffer-name)
  "Return frontend-neutral mark state for a mouse drag.
PRESS-POINT is the remembered mouse-1 press position.  POINT is the drag
target.  MARK-POS and MARK-BUFFER describe the current frontend mark.
ACTIVE-BUFFER-NAME is the current frontend buffer name."
  (cond
   ((null press-point)
    (list :status 'no-press))
   (t
    (let* ((active-here (and mark-pos
                             (equal mark-buffer active-buffer-name)))
           (mark (if active-here mark-pos press-point)))
      (list :status (if active-here 'extended 'anchored)
            :mark mark
            :buffer active-buffer-name
            :shift-region nil
            :point point
            :message (format "drag → %d..%d" mark point))))))

(defun emacs-edit-page-scroll-direct (direction viewport-height)
  "Move point by one page and return a scroll result plist.
DIRECTION is `up' or `down'.  VIEWPORT-HEIGHT is the number of text rows
available in the frontend.  The page delta matches GTK's existing rule:
`max(1, VIEWPORT-HEIGHT - 2)'."
  (let* ((delta (max 1 (- viewport-height 2)))
         (signed-delta (pcase direction
                         ('up (- delta))
                         ('down delta)
                         (_ (signal 'wrong-type-argument
                                    (list '(member up down) direction)))))
         (old-point (nelisp-ec-point))
         (new-point old-point))
    (dotimes (_ (abs signed-delta))
      (setq new-point
            (if (< signed-delta 0)
                (emacs-edit-previous-line-bol new-point)
              (emacs-edit-next-line-bol new-point))))
    (nelisp-ec-goto-char new-point)
    (list :status 'moved
          :direction direction
          :delta signed-delta
          :old-point old-point
          :point (nelisp-ec-point))))

(defun emacs-edit-mark-paragraph-bounds (&optional pos)
  "Return `(START . END)' bounds for `mark-paragraph' from POS.
When POS is on an empty line, select the preceding paragraph, matching
the existing GTK command behavior."
  (let ((p (or pos (nelisp-ec-point)))
        (pmin (nelisp-ec-point-min))
        (pmax (nelisp-ec-point-max)))
    (while (and (> p pmin)
                (emacs-edit-empty-line-at-p p))
      (setq p (emacs-edit-previous-line-bol p)))
    (while (and (> p pmin)
                (not (emacs-edit-empty-line-at-p p)))
      (setq p (emacs-edit-previous-line-bol p)))
    (when (emacs-edit-empty-line-at-p p)
      (setq p (emacs-edit-next-line-bol p)))
    (let ((start p)
          (end p))
      (while (and (< end pmax)
                  (not (emacs-edit-empty-line-at-p end)))
        (setq end (emacs-edit-next-line-bol end)))
      (cons start end))))

(defun emacs-edit-forward-paragraph-direct ()
  "Move point forward by a paragraph and return a movement plist."
  (let* ((old (nelisp-ec-point))
         (new (emacs-edit-forward-paragraph-position old)))
    (nelisp-ec-goto-char new)
    (list :old-point old :point new :status 'moved)))

(defun emacs-edit-backward-paragraph-direct ()
  "Move point backward by a paragraph and return a movement plist."
  (let* ((old (nelisp-ec-point))
         (new (emacs-edit-backward-paragraph-position old)))
    (nelisp-ec-goto-char new)
    (list :old-point old :point new :status 'moved)))

(defun emacs-edit-mark-paragraph-direct ()
  "Move point to paragraph end and return mark bounds.
The returned plist contains `:beg' for mark position and `:end' / `:point'
for the new point."
  (let* ((bounds (emacs-edit-mark-paragraph-bounds))
         (start (car bounds))
         (end (cdr bounds)))
    (nelisp-ec-goto-char end)
    (list :beg start :end end :point end :status 'marked)))

(defun emacs-edit-run-mark-paragraph-command (&optional buffer-name)
  "Run `mark-paragraph' semantics and return frontend-neutral mark state.
BUFFER-NAME, when non-nil, is copied to `:buffer'.  The result contains
`:message', `:mark', `:point', `:buffer', and `:shift-region'."
  (let ((mark (emacs-edit-mark-paragraph-direct)))
    (append mark
            (list :mark (plist-get mark :beg)
                  :buffer buffer-name
                  :shift-region nil
                  :message "Mark paragraph"))))

(defun emacs-edit-goto-buffer-boundary-direct (boundary)
  "Move point to buffer BOUNDARY and return a movement plist.
BOUNDARY must be `beginning' or `end'."
  (let* ((old (nelisp-ec-point))
         (target (pcase boundary
                   ('beginning (nelisp-ec-point-min))
                   ('end (nelisp-ec-point-max))
                   (_ (signal 'wrong-type-argument
                              (list '(member beginning end) boundary))))))
    (nelisp-ec-goto-char target)
    (list :status 'moved
          :boundary boundary
          :old-point old
          :point target)))

(defun emacs-edit-mark-whole-buffer-direct (&optional buffer-name)
  "Mark the whole buffer and return frontend-neutral mark state.
BUFFER-NAME, when non-nil, is copied to `:buffer'."
  (let ((beg (nelisp-ec-point-min))
        (end (nelisp-ec-point-max)))
    (nelisp-ec-goto-char end)
    (list :status 'marked
          :beg beg
          :end end
          :point end
          :mark beg
          :buffer buffer-name
          :shift-region nil
          :char-count (- end beg)
          :message (format "Selected whole buffer (%d chars)"
                           (- end beg)))))

(defun emacs-edit-exchange-point-and-mark-direct
    (mark-pos mark-buffer active-buffer-name)
  "Exchange point and mark using frontend mark state.
MARK-POS and MARK-BUFFER describe the current frontend mark.
ACTIVE-BUFFER-NAME is the current frontend buffer name."
  (cond
   ((or (null mark-pos)
        (not (equal mark-buffer active-buffer-name)))
    (list :status 'no-mark
          :message "exchange-point-and-mark: no mark"))
   (t
    (let ((point (nelisp-ec-point)))
      (nelisp-ec-goto-char mark-pos)
      (list :status 'exchanged
            :point mark-pos
            :mark point
            :buffer active-buffer-name
            :shift-region nil
            :message "Exchange point and mark")))))

(defun emacs-edit-beginning-of-defun-position (&optional pos)
  "Return the nearest preceding line-starting `(' from POS.
This is the substrate-MVP definition of `beginning-of-defun': any `(' at
column zero is treated as a top-level form opener.  Return nil when no
such opener exists before POS."
  (let ((pmin (nelisp-ec-point-min))
        (pmax (nelisp-ec-point-max))
        (p (or pos (nelisp-ec-point)))
        found)
    (setq p (min pmax (max pmin p)))
    (catch 'done
      (while (>= p pmin)
        (let ((bol p))
          (while (and (> bol pmin)
                      (not (eq (emacs-edit-char-at (1- bol)) ?\n)))
            (setq bol (1- bol)))
          (when (and (< bol pmax)
                     (eq (emacs-edit-char-at bol) ?\())
            (setq found bol)
            (throw 'done nil))
          (if (<= bol pmin)
              (throw 'done nil)
            (setq p (1- bol))))))
    found))

(defun emacs-edit-defun-bounds (&optional pos)
  "Return bounds plist for the top-level form before POS.
The result contains `:beg', `:end', and `:status'.  Status is `ok',
`no-top-level', or `scan-error'.  This helper restores point before
returning."
  (let ((old (nelisp-ec-point))
        (start (emacs-edit-beginning-of-defun-position pos))
        end)
    (cond
     ((null start)
      (list :beg nil :end nil :status 'no-top-level))
     (t
      (nelisp-ec-goto-char start)
      (setq end (emacs-edit-scan-sexp-forward (nelisp-ec-point-max)))
      (nelisp-ec-goto-char old)
      (cond
       ((null end)
        (list :beg start :end nil :status 'scan-error))
       (t
        (list :beg start :end end :status 'ok)))))))

(defun emacs-edit-mark-defun-direct ()
  "Move point to defun start and return mark-defun bounds plist.
The caller owns frontend mark activation.  Status is `marked',
`no-top-level', or `scan-error'."
  (let ((bounds (emacs-edit-defun-bounds)))
    (cond
     ((eq (plist-get bounds :status) 'ok)
      (nelisp-ec-goto-char (plist-get bounds :beg))
      (list :beg (plist-get bounds :beg)
            :end (plist-get bounds :end)
            :point (plist-get bounds :beg)
            :status 'marked))
     ((eq (plist-get bounds :status) 'scan-error)
      (nelisp-ec-goto-char (plist-get bounds :beg))
      (append bounds (list :point (plist-get bounds :beg))))
     (t
      bounds))))

(defun emacs-edit-narrow-to-defun-direct ()
  "Narrow to the current top-level form and return a bounds plist.
Status is `narrowed', `no-top-level', or `scan-error'.  On success,
point is left at the end of the narrowed defun, matching the former GTK
adapter behavior."
  (let ((bounds (emacs-edit-defun-bounds)))
    (cond
     ((eq (plist-get bounds :status) 'ok)
      (if (fboundp 'nelisp-ec-narrow-to-region)
          (nelisp-ec-narrow-to-region (plist-get bounds :beg)
                                      (plist-get bounds :end))
        (narrow-to-region (plist-get bounds :beg)
                          (plist-get bounds :end)))
      (nelisp-ec-goto-char (plist-get bounds :end))
      (list :beg (plist-get bounds :beg)
            :end (plist-get bounds :end)
            :point (plist-get bounds :end)
            :status 'narrowed))
     ((eq (plist-get bounds :status) 'scan-error)
      (nelisp-ec-goto-char (plist-get bounds :beg))
      (append bounds (list :point (plist-get bounds :beg))))
     (t
      bounds))))

(defun emacs-edit-count-words-in-range (beg end)
  "Return the number of ASCII word runs in BEG..END.
Words use `emacs-edit-word-char-p', matching the current edit builtins
word-motion semantics."
  (let ((p (min beg end))
        (limit (max beg end))
        (in-word nil)
        (count 0))
    (while (< p limit)
      (let ((ch (emacs-edit-char-at p)))
        (cond
         ((emacs-edit-word-char-p ch)
          (unless in-word
            (setq count (1+ count)
                  in-word t)))
         (t
          (setq in-word nil))))
      (setq p (1+ p)))
    count))

(defun emacs-edit-count-lines-in-range (beg end)
  "Return the logical line count in BEG..END.
This counts newlines, plus one for a non-empty range that does not end
with a newline."
  (let ((s (min beg end))
        (e (max beg end))
        (count 0))
    (let ((p s))
      (while (< p e)
        (when (eq (emacs-edit-char-at p) ?\n)
          (setq count (1+ count)))
        (setq p (1+ p))))
    (cond
     ((= s e) 0)
     ((eq (emacs-edit-char-at (1- e)) ?\n) count)
     (t (1+ count)))))

(defun emacs-edit-count-range (beg end)
  "Return a plist of line, word, and character counts for BEG..END."
  (let ((s (min beg end))
        (e (max beg end)))
    (list :beg s
          :end e
          :lines (emacs-edit-count-lines-in-range s e)
          :words (emacs-edit-count-words-in-range s e)
          :chars (- e s)
          :status 'counted)))

(defun emacs-edit-dabbrev-word-at-point-prefix ()
  "Return `(BEG . PREFIX)' for the word fragment before point.
Return nil when point is not adjacent to a word character."
  (let ((p (nelisp-ec-point))
        (pmin (nelisp-ec-point-min)))
    (let ((q p))
      (while (and (> q pmin)
                  (emacs-edit-word-char-p
                   (emacs-edit-char-at (1- q))))
        (setq q (1- q)))
      (unless (= q p)
        (cons q (nelisp-ec-buffer-substring q p))))))

(defun emacs-edit-dabbrev-find-completion (prefix scan-from cycled)
  "Search backward from SCAN-FROM for a dabbrev completion of PREFIX.
CYCLED is a list of words to skip.  Return `(BEG END WORD NEW-SCAN-FROM)'
on hit, or nil on miss."
  (let ((p scan-from)
        (pmin (nelisp-ec-point-min))
        (pmax (nelisp-ec-point-max))
        (plen (length prefix))
        hit)
    (while (and (> p pmin) (null hit))
      (setq p (1- p))
      (when (emacs-edit-word-char-p (emacs-edit-char-at p))
        (let ((bow p))
          (while (and (> bow pmin)
                      (emacs-edit-word-char-p
                       (emacs-edit-char-at (1- bow))))
            (setq bow (1- bow)))
          (let ((eow p))
            (while (and (< eow pmax)
                        (emacs-edit-word-char-p
                         (emacs-edit-char-at eow)))
              (setq eow (1+ eow)))
            (let ((word (nelisp-ec-buffer-substring bow eow)))
              (when (and (> (length word) plen)
                         (string= prefix (substring word 0 plen))
                         (not (member word cycled)))
                (setq hit (list bow eow word bow)))))
          (setq p bow))))
    hit))

(defun emacs-edit-dabbrev-expand-direct (start end word)
  "Replace START..END with dabbrev WORD and return an edit plist."
  (append (emacs-edit-transform-region-direct
           start end (lambda (_old) word))
          (list :word word
                :status 'expanded)))

(defun emacs-edit-current-column-in-line ()
  "Return point's zero-based column within the current line."
  (let ((p (nelisp-ec-point))
        (q (nelisp-ec-point))
        (pmin (nelisp-ec-point-min)))
    (while (and (> q pmin)
                (not (eq (emacs-edit-char-at (1- q)) ?\n)))
      (setq q (1- q)))
    (- p q)))

(defun emacs-edit-tab-to-tab-stop-direct (&optional stop-width)
  "Insert spaces to the next tab stop and return an edit plist.
STOP-WIDTH defaults to 4.  At least one space is inserted."
  (let* ((stop (or stop-width 4))
         (col (emacs-edit-current-column-in-line))
         (delta (- stop (mod col stop)))
         (n (if (= delta 0) stop delta))
         (text (make-string n ?\s)))
    (append (emacs-edit-self-insert-direct text)
            (list :columns-added n
	          :old-column col
	          :new-column (+ col n)
	          :status 'inserted))))

(defconst emacs-edit-electric-pair-default-open-pairs
  '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\}) (?\" . ?\"))
  "Default opener-to-closer pairs for `emacs-edit-electric-pair-direct'.")

(defconst emacs-edit-electric-pair-default-close-set
  '(?\) ?\] ?\} ?\")
  "Default closer chars for `emacs-edit-electric-pair-direct'.")

(defun emacs-edit-electric-pair-direct (char &optional open-pairs close-set)
  "Apply electric-pair insertion for CHAR and return an edit plist.
OPEN-PAIRS is an alist mapping opener chars to closer chars.  CLOSE-SET
is the list of closer chars that should step past a matching next char.

The result has `:status' set to `paired', `skipped', or `inserted'.
Paired and inserted results include the edit range from
`emacs-edit-self-insert-direct'.  Skipped results move point only and do
not include an edit range."
  (let* ((pairs (or open-pairs emacs-edit-electric-pair-default-open-pairs))
         (closers (or close-set emacs-edit-electric-pair-default-close-set))
         (p (nelisp-ec-point))
         (pmax (nelisp-ec-point-max))
         (next (and (< p pmax) (emacs-edit-char-at p)))
         (open-pair (assq char pairs)))
    (cond
     ((and (memq char closers)
           (eq next char))
      (nelisp-ec-goto-char (1+ p))
      (list :old-point p
            :point (nelisp-ec-point)
            :char char
            :status 'skipped))
     (open-pair
      (let ((close (cdr open-pair)))
        (let ((edit (emacs-edit-self-insert-direct (string char close))))
          (nelisp-ec-goto-char (1+ p))
          (append edit
                  (list :point (nelisp-ec-point)
                        :char char
                        :close close
                        :status 'paired)))))
     (t
      (append (emacs-edit-self-insert-direct char)
              (list :point (nelisp-ec-point)
                    :char char
                    :status 'inserted))))))

(defun emacs-edit-run-electric-pair-command
    (char &optional open-pairs close-set)
  "Run electric-pair command semantics for CHAR.
OPEN-PAIRS and CLOSE-SET have the same meaning as in
`emacs-edit-electric-pair-direct'.  Return a command-result plist with
`:status', `:message', and `:edit'."
  (let* ((edit (emacs-edit-electric-pair-direct char open-pairs close-set))
         (status (plist-get edit :status))
         (message
          (cond
           ((eq status 'skipped)
            (format "electric-pair: skip %c" char))
           ((eq status 'paired)
            (format "electric-pair: %c%c" char (plist-get edit :close)))
           (t
            (format "electric-pair: %c (no match)" char)))))
    (list :status status
          :message message
          :edit edit)))

(defun emacs-edit-register-put (registers char value)
  "Return REGISTERS with CHAR set to VALUE.
The register store is an alist keyed by character."
  (cons (cons char value)
        (assq-delete-all char registers)))

(defun emacs-edit-register-value (registers char)
  "Return CHAR's value in REGISTERS, or nil when absent."
  (cdr (assq char registers)))

(defun emacs-edit-register-point-value-p (value)
  "Return non-nil when VALUE is a point-register record."
  (and (consp value)
       (eq (car value) :point)
       (stringp (nth 1 value))
       (integerp (nth 2 value))))

(defun emacs-edit-copy-to-register-direct (registers char start end)
  "Copy START..END into CHAR in REGISTERS and return a result plist.
The result includes the updated register store as `:registers'."
  (let* ((s (min start end))
         (e (max start end))
         (text (nelisp-ec-buffer-substring s e))
         (new-registers (emacs-edit-register-put registers char text)))
    (list :registers new-registers
          :char char
          :value text
          :beg s
          :end e
          :text text
          :status 'stored)))

(defun emacs-edit-insert-register-direct (registers char)
  "Insert CHAR's string register value and return an edit plist.
When CHAR is empty or stores a point record, no buffer mutation happens
and `:status' is `empty' or `position'."
  (let* ((cell (assq char registers))
         (value (cdr cell)))
    (cond
     ((null cell)
      (list :char char :status 'empty))
     ((stringp value)
      (append (emacs-edit-self-insert-direct value)
              (list :char char
                    :value value
                    :status 'inserted)))
     ((emacs-edit-register-point-value-p value)
      (list :char char
            :value value
            :status 'position))
     (t
      (list :char char
            :value value
            :status 'unsupported)))))

(defun emacs-edit-point-to-register-direct (registers char buffer-name
                                                      &optional point)
  "Store BUFFER-NAME and POINT in CHAR and return a result plist.
POINT defaults to the current point.  The updated register store is
returned as `:registers'."
  (let* ((pos (or point (nelisp-ec-point)))
         (value (list :point buffer-name pos))
         (new-registers (emacs-edit-register-put registers char value)))
    (list :registers new-registers
          :char char
          :value value
          :buffer buffer-name
          :point pos
          :status 'stored)))

(defun emacs-edit-jump-to-register-target (registers char)
  "Return CHAR's point-register target from REGISTERS as a plist.
`:status' is `point', `empty', `string', or `unsupported'."
  (let* ((cell (assq char registers))
         (value (cdr cell)))
    (cond
     ((null cell)
      (list :char char :status 'empty))
     ((emacs-edit-register-point-value-p value)
      (list :char char
            :value value
            :buffer (nth 1 value)
            :point (nth 2 value)
            :status 'point))
     ((stringp value)
      (list :char char
            :value value
            :status 'string))
     (t
      (list :char char
            :value value
            :status 'unsupported)))))

(defun emacs-edit-goto-position-direct (pos)
  "Clamp POS to the current buffer and move point there.
Return a plist with the requested and actual point."
  (let ((clamped (max (nelisp-ec-point-min)
                      (min pos (nelisp-ec-point-max)))))
    (nelisp-ec-goto-char clamped)
    (list :requested-point pos
          :point clamped
          :status 'moved)))

(defun emacs-edit-goto-register-position-direct (pos)
  "Clamp register POS to the current buffer and move point there.
Return a plist with the requested and actual point."
  (emacs-edit-goto-position-direct pos))

(when (emacs-edit-builtins--install-function-p 'transpose-chars)
  (defun transpose-chars (&optional arg)
    "MVP polyfill for `transpose-chars'."
    (interactive "p")
    (ignore arg)
    (emacs-edit-transpose-chars-direct)
    nil))

(when (emacs-edit-builtins--install-function-p 'delete-horizontal-space)
  (defun delete-horizontal-space (&optional backward-only)
    "MVP polyfill for `delete-horizontal-space'."
    (interactive "*P")
    (ignore backward-only)
    (emacs-edit-delete-horizontal-space-direct)
    nil))

(when (emacs-edit-builtins--install-function-p 'tab-to-tab-stop)
  (defun tab-to-tab-stop ()
    "MVP polyfill for `tab-to-tab-stop'."
    (interactive)
    (emacs-edit-tab-to-tab-stop-direct
     (if (and (boundp 'tab-width) (integerp tab-width) (> tab-width 0))
         tab-width
       4))
    nil))

(when (emacs-edit-builtins--install-function-p 'just-one-space)
  (defun just-one-space (&optional n)
    "MVP polyfill for `just-one-space'."
    (interactive "*p")
    (ignore n)
    (emacs-edit-just-one-space-direct)
    nil))

(when (emacs-edit-builtins--install-function-p 'delete-indentation)
  (defun delete-indentation (&optional arg)
    "MVP polyfill for `delete-indentation'."
    (interactive "*P")
    (ignore arg)
    (emacs-edit-delete-indentation-direct)
    nil))

(when (emacs-edit-builtins--install-function-p 'zap-to-char)
  (defun zap-to-char (&optional arg char)
    "MVP polyfill for `zap-to-char'."
    (interactive "p\ncZap to char: ")
    (ignore arg)
    (unless char
      (signal 'wrong-type-argument (list 'characterp char)))
    (emacs-edit-zap-to-char-direct char)
    nil))

(when (emacs-edit-builtins--install-function-p 'sort-lines)
  (defun sort-lines (&optional reverse beg end)
    "MVP polyfill for `sort-lines'."
    (interactive "P\nr")
    (emacs-edit-sort-lines-direct beg end reverse)
    nil))

(when (emacs-edit-builtins--install-function-p 'delete-blank-lines)
  (defun delete-blank-lines ()
    "MVP polyfill for `delete-blank-lines'."
    (interactive)
    (emacs-edit-delete-blank-lines-direct)
    nil))

(when (emacs-edit-builtins--install-function-p 'delete-trailing-whitespace)
  (defun delete-trailing-whitespace (&optional start end)
    "MVP polyfill for `delete-trailing-whitespace'."
    (interactive)
    (ignore start end)
    (emacs-edit-delete-trailing-whitespace-direct)
    nil))

(when (emacs-edit-builtins--install-function-p 'fill-paragraph)
  (defun fill-paragraph (&optional justify region)
    "MVP polyfill for `fill-paragraph'."
    (interactive "P")
    (ignore justify region)
    (emacs-edit-fill-paragraph-direct
     (if (boundp 'fill-column) fill-column 70))
    nil))

(when (emacs-edit-builtins--install-function-p 'forward-paragraph)
  (defun forward-paragraph (&optional arg)
    "MVP polyfill for `forward-paragraph'."
    (interactive "p")
    (let ((count (or arg 1)))
      (cond
       ((>= count 0)
        (dotimes (_ count)
          (emacs-edit-forward-paragraph-direct)))
       (t
        (dotimes (_ (- count))
          (emacs-edit-backward-paragraph-direct)))))
    nil))

(when (emacs-edit-builtins--install-function-p 'backward-paragraph)
  (defun backward-paragraph (&optional arg)
    "MVP polyfill for `backward-paragraph'."
    (interactive "p")
    (forward-paragraph (- (or arg 1)))))

(when (emacs-edit-builtins--install-function-p 'kill-new)
  (defun kill-new (string &optional replace)
    "Phase E polyfill: prepend STRING to `kill-ring'.
With REPLACE non-nil, mutate the head entry instead of pushing.
When `interprogram-cut-function' is set, also mirror STRING onto the
external clipboard (= GUI display backends bridge to GtkClipboard /
X selection here)."
    (emacs-edit--kill-new string replace)))

(when (emacs-edit-builtins--install-function-p 'copy-region-as-kill)
  (defun copy-region-as-kill (start end &optional region)
    "Phase E polyfill: push the START..END region onto `kill-ring'."
    (ignore region)
    (emacs-edit-copy-region-direct start end)
    nil))

(when (emacs-edit-builtins--install-function-p 'kill-region)
  (defun kill-region (start end &optional region)
    "Phase E polyfill: push the START..END region to `kill-ring' AND delete it.
Track E.2: records the deleted text on `buffer-undo-list'."
    (save-match-data
      (ignore region)
      (emacs-edit-kill-region-direct start end)
      nil)))

(when (emacs-edit-builtins--install-function-p 'kill-line)
  (defun kill-line (&optional arg)
    "Phase E polyfill: kill from point to end of line.
At EOL (= no chars to kill on the current line) and not at EOB,
kills the trailing `\\n' so successive `kill-line' calls collapse
the cursor toward EOB.  ARG (= multi-line variant) deferred.
Bound to C-k in `nemacs-main-keymap'."
    (interactive "P")
    (emacs-edit-kill-line-direct arg)
    nil))

(defun emacs-edit-yank-direct (&optional arg)
  "Insert a kill-ring entry at point and return an edit plist.
The result contains `:beg', `:end', `:text', and `:deleted-newline'.
ARG selects the kill-ring entry using the same MVP rules as `yank'."
  (when (and (null arg)
             interprogram-paste-function
             (functionp interprogram-paste-function))
    (let ((external (funcall interprogram-paste-function)))
      (when (and (stringp external) (> (length external) 0)
                 ;; Avoid duplicates when our own cut just pushed
                 ;; this same text onto the clipboard.
                 (not (equal external (car-safe kill-ring))))
        (setq kill-ring (cons external kill-ring))
        (emacs-edit--trim-kill-ring)
        (setq kill-ring-yank-pointer kill-ring))))
  (let* ((idx (cond
               ((null arg) 0)
               ((integerp arg) (max 0 (- arg 1)))
               (t 0)))
         (cell kill-ring)
         entry)
    (while (and cell (> idx 0))
      (setq cell (cdr cell)
            idx (1- idx)))
    (setq entry (and cell (car cell)))
    (setq kill-ring-yank-pointer (or cell kill-ring))
    (cond
     ((and entry (fboundp 'nelisp-buffer-p)
           (nelisp-buffer-p (current-buffer)) (null (nelisp-ec-current-buffer)))
      (let ((beg (point)))
        ;; GNU yank remembers the inserted span without activating it.
        (push-mark beg nil)
        (insert entry)
        (setq emacs-edit--last-yank-bounds (cons beg (point)))
        (list :beg beg :end (point) :text entry :deleted-newline nil)))
     (entry
      (let ((beg (nelisp-ec-point)))
        (nelisp-ec-insert entry)
        (let ((end (nelisp-ec-point)))
          (setq emacs-edit--last-yank-bounds (cons beg end))
          (when (fboundp 'emacs-undo-record-insert)
            (emacs-undo-record-insert beg end))
          (when (fboundp 'emacs-font-lock-mark-dirty-region)
            (emacs-font-lock-mark-dirty-region beg end))
          (list :beg beg :end end :text entry :deleted-newline nil))))
     (t
      (list :beg nil :end nil :text nil :deleted-newline nil)))))

(defun emacs-edit-mouse-yank-primary-direct (point &optional arg)
  "Move to POINT, yank, and return an edit plist.
ARG is forwarded to `emacs-edit-yank-direct'.  The result also contains
`:point', the pre-yank target point selected by the frontend."
  (unless (integerp point)
    (signal 'wrong-type-argument (list 'integerp point)))
  (nelisp-ec-goto-char point)
  (append (emacs-edit-yank-direct arg)
          (list :point point)))

(defun emacs-edit-run-mouse-yank-primary-command (&rest plist)
  "Run a frontend mouse primary paste command.
PLIST accepts `:event', `:point-function', `:current-buffer',
`:apply-function', `:status-function', and `:arg'.  EVENT is expected to
carry row/column values at indexes 2 and 3, matching the GUI mouse event
shape used by frontends."
  (let* ((event (plist-get plist :event))
         (point-function (plist-get plist :point-function))
         (current-buffer-function (plist-get plist :current-buffer))
         (apply-function (plist-get plist :apply-function))
         (status-function (plist-get plist :status-function))
         (arg (plist-get plist :arg)))
    (when event
      (let* ((row (nth 2 event))
             (col (nth 3 event))
             (point (and point-function
                         (funcall point-function row col)))
             (buffer (if current-buffer-function
                         (funcall current-buffer-function)
                       (current-buffer)))
             (result (with-current-buffer buffer
                       (emacs-edit-mouse-yank-primary-direct point arg))))
        (when apply-function
          (funcall apply-function result))
        (when status-function
          (funcall status-function
                   (format "mouse-2 yank @ point %d" point)))
        result))))

(defun emacs-edit--yank (arg)
  "Pure-Elisp body for `yank'."
  (emacs-edit-yank-direct arg)
  nil)

(defun emacs-edit-yank-pop-direct (&optional arg)
  "Replace the most recent yank with another kill-ring entry.
Return an edit plist containing `:beg', `:end', `:text', `:delete-len',
`:delete-text', `:replacement', and `:deleted-newline'.  `:beg' and
`:end' describe the new inserted range after replacement."
  (let* ((bounds emacs-edit--last-yank-bounds)
         (n (or arg 1)))
    (cond
     ((null bounds)
      (signal 'error '("Previous command was not a yank")))
     ((not (= (nelisp-ec-point) (cdr bounds)))
      (signal 'error '("Previous command was not a yank")))
     ((null kill-ring)
      (signal 'error '("Kill ring is empty")))
     (t
      (let* ((ring kill-ring)
             (len (length ring))
             (cur (or kill-ring-yank-pointer ring))
             (cur-idx (let ((i 0)
                            (cell ring))
                        (while (and cell (not (eq cell cur)))
                          (setq cell (cdr cell)
                                i (1+ i)))
                        (if cell i 0)))
             (new-idx (mod (+ cur-idx n) len))
             (new-cell (nthcdr new-idx ring))
             (entry (and new-cell (car new-cell)))
             (start (car bounds))
             (end (cdr bounds)))
        (when entry
          (let ((deleted (nelisp-ec-buffer-substring start end)))
            (nelisp-ec-delete-region start end)
            (when (fboundp 'emacs-undo-record-delete)
              (emacs-undo-record-delete deleted start))
            (when (fboundp 'emacs-font-lock-mark-dirty-region)
              (emacs-font-lock-mark-dirty-region start (1+ start)))
            (nelisp-ec-goto-char start)
            (nelisp-ec-insert entry)
            (let ((new-end (nelisp-ec-point)))
              (setq emacs-edit--last-yank-bounds (cons start new-end))
              (when (fboundp 'emacs-undo-record-insert)
                (emacs-undo-record-insert start new-end))
              (when (fboundp 'emacs-font-lock-mark-dirty-region)
                (emacs-font-lock-mark-dirty-region start new-end))
              (setq kill-ring-yank-pointer new-cell)
              (list :beg start
                    :end new-end
                    :text entry
                    :replacement t
                    :delete-len (length deleted)
                    :delete-text deleted
                    :deleted-newline (and (stringp deleted)
                                          (string-match-p "\n" deleted)
                                          t))))))))))

(defun emacs-edit-yank-pop-result-direct (&optional arg)
  "Run `emacs-edit-yank-pop-direct' and return a frontend result plist.
On success, the edit plist is returned with `:status' set to `ok' and
`:message' set to \"yank-pop\".  On failure, no edit is performed and
the result contains `:status' `error', `:condition', `:data', and
`:message'."
  (condition-case err
      (append (emacs-edit-yank-pop-direct arg)
              (list :status 'ok
                    :message "yank-pop"))
    (error
     (let ((reason (or (cadr err) (car err))))
       (list :status 'error
	     :condition (car err)
	     :data (cdr err)
	     :message (format "yank-pop: %s" reason))))))

(defun emacs-edit-run-yank-pop-command (&rest plist)
  "Run a frontend yank-pop command through the shared edit result API.
PLIST accepts `:current-buffer', `:arg', `:apply-function', and
`:status-function'.  The result plist from
`emacs-edit-yank-pop-result-direct' is returned."
  (let* ((current-buffer-function (plist-get plist :current-buffer))
         (arg (or (plist-get plist :arg) 1))
         (apply-function (plist-get plist :apply-function))
         (status-function (plist-get plist :status-function))
         (buffer (if current-buffer-function
                     (funcall current-buffer-function)
                   (current-buffer)))
         (result (with-current-buffer buffer
                   (emacs-edit-yank-pop-result-direct arg))))
    (when (and apply-function (eq 'ok (plist-get result :status)))
      (funcall apply-function result))
    (when status-function
      (funcall status-function (plist-get result :message)))
    result))

(defun emacs-edit--yank-pop (arg)
  "Pure-Elisp body for `yank-pop'."
  (emacs-edit-yank-pop-direct arg)
  nil)

(when (emacs-edit-builtins--install-function-p 'yank-pop)
  (defun yank-pop (&optional arg)
    "Phase 2.AA polyfill: replace the just-yanked text with an older
kill-ring entry.  Bound to `M-y' in the GUI; only meaningful right
after `yank' / `yank-pop' (= the previous command must have left
the inserted bounds in `emacs-edit--last-yank-bounds' AND point at
the end of that insertion).

ARG (= step count, default 1) advances the yank pointer that many
entries.  Negative ARG steps backward.  Wraps around at the end.

Records the replacement on `buffer-undo-list' (= one delete + one
insert) so a subsequent `undo' restores the buffer."
    (interactive "p")
    (emacs-edit--yank-pop arg)))

;;;; --- word motion (ASCII alnum) -------------------------------------

(defun emacs-edit--word-char-p (ch)
  "Phase E MVP: ASCII alnum-or-underscore = word constituent."
  (and ch
       (or (and (>= ch ?a) (<= ch ?z))
           (and (>= ch ?A) (<= ch ?Z))
           (and (>= ch ?0) (<= ch ?9))
           (eq ch ?_))))

(defun emacs-edit-word-char-p (ch)
  "Return non-nil when CH is an ASCII word constituent.
This is the public wrapper for `emacs-edit--word-char-p', intended for
frontends and feature modules that need the editor-core word predicate
without depending on a private helper."
  (emacs-edit--word-char-p ch))

(defun emacs-edit--char-at (pos)
  "Return the char at POS, or nil when out of buffer range."
  (let* ((bm (nelisp-ec-point-min))
         (em (nelisp-ec-point-max)))
    (when (and (>= pos bm) (< pos em))
      (let ((s (nelisp-ec-buffer-substring pos (+ pos 1))))
        (and (> (length s) 0) (aref s 0))))))

(defun emacs-edit-char-at (pos)
  "Return the character at POS, or nil when POS is outside the buffer.
This is the public wrapper for `emacs-edit--char-at', intended for
frontends and feature modules that need point-relative inspection without
depending on a private helper."
  (emacs-edit--char-at pos))

(defun emacs-edit-buffer-line-count ()
  "Return the logical line count for the current buffer.
This matches the GTK cache convention: one plus the number of newline
characters, so an empty buffer still has one logical line."
  (let ((p (nelisp-ec-point-min))
        (pmax (nelisp-ec-point-max))
        (count 1))
    (while (< p pmax)
      (when (eq (emacs-edit-char-at p) ?\n)
        (setq count (1+ count)))
      (setq p (1+ p)))
    count))

(defun emacs-edit-line-start-position-for-number (line)
  "Return the beginning position for 1-based LINE, clamped to the buffer."
  (let* ((total (emacs-edit-buffer-line-count))
         (target (max 1 (min line total)))
         (p (nelisp-ec-point-min))
         (pmax (nelisp-ec-point-max))
         (cur 1))
    (while (and (< p pmax) (< cur target))
      (when (eq (emacs-edit-char-at p) ?\n)
        (setq cur (1+ cur)))
      (setq p (1+ p)))
    (list :line target
          :total-lines total
          :point p
          :status 'found)))

(defun emacs-edit-goto-line-direct (line)
  "Move point to 1-based LINE's beginning and return a movement plist.
LINE is clamped to the buffer's logical line range.  Non-positive LINE
does not move point and returns `:status' `bad-number'."
  (cond
   ((<= line 0)
    (list :line line
          :total-lines (emacs-edit-buffer-line-count)
          :point (nelisp-ec-point)
          :status 'bad-number))
   (t
    (let ((target (emacs-edit-line-start-position-for-number line)))
      (nelisp-ec-goto-char (plist-get target :point))
      (plist-put target :status 'moved)))))

(defun emacs-edit-buffer-row-at-point (&optional pos)
  "Return the zero-based buffer row containing POS.
POS defaults to the current point.  Rows count newline characters before
POS, matching GTK's scroll-offset coordinate system."
  (let* ((target (max (nelisp-ec-point-min)
                      (min (or pos (nelisp-ec-point))
                           (nelisp-ec-point-max))))
         (p (nelisp-ec-point-min))
         (row 0))
    (while (< p target)
      (when (eq (emacs-edit-char-at p) ?\n)
        (setq row (1+ row)))
      (setq p (1+ p)))
    row))

(defun emacs-edit-buffer-row-start-position (row)
  "Return the point at the beginning of zero-based buffer ROW.
ROW is clamped at the top; rows past the end return `point-max'."
  (let ((target (max 0 row))
        (p (nelisp-ec-point-min))
        (pmax (nelisp-ec-point-max))
        (cur 0))
    (while (and (< p pmax) (< cur target))
      (when (eq (emacs-edit-char-at p) ?\n)
        (setq cur (1+ cur)))
      (setq p (1+ p)))
    p))

(defun emacs-edit-move-to-buffer-row-direct (row)
  "Move point to the beginning of zero-based buffer ROW."
  (let ((point (emacs-edit-buffer-row-start-position row)))
    (nelisp-ec-goto-char point)
    (list :row (max 0 row)
          :point point
          :status 'moved)))

(defun emacs-edit-window-line-target-row (scroll rows state)
  "Return target-row metadata for `move-to-window-line-top-bottom'.
SCROLL is the zero-based first visible buffer row, ROWS is viewport
height, and STATE is the 0/1/2 top-middle-bottom cycle state."
  (let* ((label (cond
                 ((= state 0) "top")
                 ((= state 1) "middle")
                 (t "bottom")))
         (row (cond
               ((= state 0) scroll)
               ((= state 1) (+ scroll (/ rows 2)))
               (t (+ scroll (max 0 (- rows 1)))))))
    (list :row row
          :label label
          :next-state (mod (1+ state) 3)
          :status 'target)))

(defun emacs-edit-recenter-scroll-offset (row height)
  "Return a non-negative scroll offset centering ROW in HEIGHT."
  (max 0 (- row (/ height 2))))

(defun emacs-edit-word-bounds-at (pos)
  "Return `(BEG . END)' for the word containing POS, or nil.
Word constituents use `emacs-edit-word-char-p'."
  (cond
   ((not (emacs-edit-word-char-p (emacs-edit-char-at pos))) nil)
   (t
    (let ((beg pos)
          (end pos)
          (pmin (nelisp-ec-point-min))
          (pmax (nelisp-ec-point-max)))
      (while (and (> beg pmin)
                  (emacs-edit-word-char-p (emacs-edit-char-at (1- beg))))
        (setq beg (1- beg)))
      (while (and (< end pmax)
                  (emacs-edit-word-char-p (emacs-edit-char-at end)))
        (setq end (1+ end)))
      (cons beg end)))))

(defun emacs-edit-select-word-at-direct (pos)
  "Select the word at POS by moving point to word end.
Return a mark plist with `:beg', `:end', `:point', and `:status'.  When
POS is not on a word constituent, do not move point and return
`:status' `not-word'."
  (let ((bounds (emacs-edit-word-bounds-at pos)))
    (cond
     ((null bounds)
      (list :beg nil
            :end nil
            :point (nelisp-ec-point)
            :status 'not-word))
     (t
      (nelisp-ec-goto-char (cdr bounds))
      (list :beg (car bounds)
            :end (cdr bounds)
            :point (cdr bounds)
            :status 'selected)))))

(defun emacs-edit-run-select-word-at-command (pos &optional buffer-name)
  "Run mouse word selection at POS and return frontend mark state.
BUFFER-NAME, when non-nil, is copied to `:buffer'."
  (let ((mark (emacs-edit-select-word-at-direct pos)))
    (cond
     ((eq (plist-get mark :status) 'selected)
      (append mark
              (list :mark (plist-get mark :beg)
                    :buffer buffer-name
                    :shift-region nil
                    :message (format "Selected word (%d chars)"
                                     (- (plist-get mark :end)
                                        (plist-get mark :beg))))))
     (t
      (append mark
              (list :message "double-click: no word at point"))))))

(defun emacs-edit-select-line-at-direct (pos)
  "Select the line containing POS by moving point to line end.
Return a mark plist with `:beg', `:end', `:point', and `:status'."
  (let ((bounds (emacs-edit-line-bounds-at pos)))
    (nelisp-ec-goto-char (cdr bounds))
    (list :beg (car bounds)
          :end (cdr bounds)
          :point (cdr bounds)
          :status 'selected)))

(defun emacs-edit-run-select-line-at-command (pos &optional buffer-name)
  "Run mouse line selection at POS and return frontend mark state.
BUFFER-NAME, when non-nil, is copied to `:buffer'."
  (let ((mark (emacs-edit-select-line-at-direct pos)))
    (append mark
            (list :mark (plist-get mark :beg)
                  :buffer buffer-name
                  :shift-region nil
                  :message (format "Selected line (%d chars)"
                                   (- (plist-get mark :end)
                                      (plist-get mark :beg)))))))

(defun emacs-edit-forward-word-position (pos &optional arg)
  "Return the point reached by moving from POS across ARG ASCII words.
ARG defaults to 1.  This does not move point and uses the same ASCII
word predicate as the `forward-word' polyfill."
  (let* ((count (or arg 1))
         (sign (if (>= count 0) 1 -1))
         (n (abs count))
         (p pos))
    (cond
     ((= sign 1)
      (while (> n 0)
        (let ((em (nelisp-ec-point-max)))
          (while (and (< p em)
                      (not (emacs-edit--word-char-p
                            (emacs-edit--char-at p))))
            (setq p (1+ p)))
          (while (and (< p em)
                      (emacs-edit--word-char-p
                       (emacs-edit--char-at p)))
            (setq p (1+ p))))
        (setq n (1- n))))
     (t
      (while (> n 0)
        (let ((bm (nelisp-ec-point-min)))
          (while (and (> p bm)
                      (not (emacs-edit--word-char-p
                            (emacs-edit--char-at (1- p)))))
            (setq p (1- p)))
          (while (and (> p bm)
                      (emacs-edit--word-char-p
                       (emacs-edit--char-at (1- p))))
            (setq p (1- p))))
        (setq n (1- n)))))
    p))

(defun emacs-edit-kill-word-direct (&optional arg)
  "Kill ARG words from point and return an edit plist.
ARG defaults to 1.  Positive ARG kills forward; negative ARG kills
backward.  A zero-width movement returns a no-op plist."
  (let* ((start (nelisp-ec-point))
         (end (emacs-edit-forward-word-position start (or arg 1)))
         (beg (min start end))
         (finish (max start end)))
    (cond
     ((= beg finish)
      (list :beg nil :end nil :text nil :deleted-newline nil))
     (t
      (nelisp-ec-goto-char beg)
      (emacs-edit-kill-region-direct beg finish)))))

(defun emacs-edit-sexp-symbol-char-p (ch)
  "Return non-nil when CH is part of a Lisp-style symbol token."
  (and ch
       (or (and (>= ch ?a) (<= ch ?z))
           (and (>= ch ?A) (<= ch ?Z))
           (and (>= ch ?0) (<= ch ?9))
           (memq ch '(?- ?_ ?: ?+ ?* ?/ ?< ?> ?= ?? ?! ?& ?~ ?@ ?. ?$ ?%)))))

(defun emacs-edit-sexp-skip-forward-ws (pmax)
  "Advance point past whitespace and `;'-line-comments up to PMAX.
Return the new point."
  (let ((p (nelisp-ec-point)))
    (catch 'done
      (while (< p pmax)
        (let ((ch (emacs-edit--char-at p)))
          (cond
           ((memq ch '(?\s ?\t ?\n)) (setq p (1+ p)))
           ((eq ch ?\;)
            (while (and (< p pmax)
                        (not (eq (emacs-edit--char-at p) ?\n)))
              (setq p (1+ p))))
           (t (throw 'done nil))))))
    (nelisp-ec-goto-char (min p pmax))
    (nelisp-ec-point)))

(defun emacs-edit-sexp-skip-backward-ws (pmin)
  "Step point backward over plain whitespace down to PMIN.
Comments are not skipped on the reverse pass."
  (let ((p (nelisp-ec-point)))
    (while (and (> p pmin)
                (memq (emacs-edit--char-at (1- p)) '(?\s ?\t ?\n)))
      (setq p (1- p)))
    (nelisp-ec-goto-char (max p pmin))
    (nelisp-ec-point)))

(defun emacs-edit-scan-sexp-forward (pmax)
  "Parse one balanced sexp forward from point up to PMAX.
Move point to the parsed end and return it.  Return nil and leave point
unchanged on unmatched delimiter or unterminated string."
  (let* ((start (nelisp-ec-point))
         (ch (and (< start pmax) (emacs-edit--char-at start))))
    (cond
     ((null ch) nil)
     ((memq ch '(?\( ?\[ ?\{))
      (let* ((close (cdr (assq ch '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\})))))
             (depth 1)
             (p (1+ start))
             found)
        (catch 'done
          (while (< p pmax)
            (let ((c (emacs-edit--char-at p)))
              (cond
               ((eq c ch) (setq depth (1+ depth)))
               ((eq c close)
                (setq depth (1- depth))
                (when (zerop depth)
                  (setq found (1+ p))
                  (throw 'done nil)))
               ((eq c ?\")
                (setq p (1+ p))
                (while (and (< p pmax)
                            (not (eq (emacs-edit--char-at p) ?\")))
                  (when (eq (emacs-edit--char-at p) ?\\)
                    (setq p (1+ p)))
                  (setq p (1+ p))))
               ((eq c ?\;)
                (while (and (< p pmax)
                            (not (eq (emacs-edit--char-at p) ?\n)))
                  (setq p (1+ p))))))
            (setq p (1+ p))))
        (when found
          (nelisp-ec-goto-char found)
          found)))
     ((eq ch ?\")
      (let ((p (1+ start))
            found)
        (catch 'done
          (while (< p pmax)
            (let ((c (emacs-edit--char-at p)))
              (cond
               ((eq c ?\\) (setq p (+ p 2)))
               ((eq c ?\") (setq found (1+ p)) (throw 'done nil))
               (t (setq p (1+ p)))))))
        (when found
          (nelisp-ec-goto-char found)
          found)))
     ((emacs-edit-sexp-symbol-char-p ch)
      (let ((p start))
        (while (and (< p pmax)
                    (emacs-edit-sexp-symbol-char-p
                     (emacs-edit--char-at p)))
          (setq p (1+ p)))
        (nelisp-ec-goto-char p)
        p))
     (t
      (nelisp-ec-goto-char (1+ start))
      (1+ start)))))

(defun emacs-edit-scan-sexp-backward (pmin)
  "Parse one balanced sexp backward from point down to PMIN.
Move point to the parsed start and return it.  Return nil on unmatched
delimiter scan failure."
  (let* ((end (nelisp-ec-point))
         (ch (and (> end pmin) (emacs-edit--char-at (1- end)))))
    (cond
     ((null ch) nil)
     ((memq ch '(?\) ?\] ?\}))
      (let* ((open (cdr (assq ch '((?\) . ?\() (?\] . ?\[) (?\} . ?\{)))))
             (depth 1)
             (p (1- end))
             found)
        (catch 'done
          (while (> p pmin)
            (setq p (1- p))
            (let ((c (emacs-edit--char-at p)))
              (cond
               ((eq c ch) (setq depth (1+ depth)))
               ((eq c open)
                (setq depth (1- depth))
                (when (zerop depth)
                  (setq found p)
                  (throw 'done nil)))))))
        (when found
          (nelisp-ec-goto-char found)
          found)))
     ((eq ch ?\")
      (let ((p (- end 2))
            found)
        (catch 'done
          (while (>= p pmin)
            (let ((c (emacs-edit--char-at p)))
              (cond
               ((eq c ?\") (setq found p) (throw 'done nil))
               (t (setq p (1- p)))))))
        (when found
          (nelisp-ec-goto-char found)
          found)))
     ((emacs-edit-sexp-symbol-char-p ch)
      (let ((p (1- end)))
        (while (and (> p pmin)
                    (emacs-edit-sexp-symbol-char-p
                     (emacs-edit--char-at (1- p))))
          (setq p (1- p)))
        (nelisp-ec-goto-char p)
        p))
     (t
      (nelisp-ec-goto-char (1- end))
      (1- end)))))

(defun emacs-edit-matching-paren-position-direct ()
  "Return matching paren position near point without changing point.
When point is on an opener, return the matching closer position.  When
point is just after a closer, return the matching opener position.  Return
nil when no matching paren applies."
  (let* ((saved (nelisp-ec-point))
         (pmax (nelisp-ec-point-max))
         (pmin (nelisp-ec-point-min))
         (ch-after (and (< saved pmax) (emacs-edit-char-at saved)))
         (ch-before (and (> saved pmin) (emacs-edit-char-at (1- saved))))
         match)
    (unwind-protect
        (setq match
              (cond
               ((memq ch-after '(?\( ?\[ ?\{))
                (let ((res (emacs-edit-scan-sexp-forward pmax)))
                  (and res (1- res))))
               ((memq ch-before '(?\) ?\] ?\}))
                (emacs-edit-scan-sexp-backward pmin))
               (t nil)))
      (nelisp-ec-goto-char saved))
    match))

(defun emacs-edit-kill-sexp-direct ()
  "Kill the sexp following point and return an edit plist.
Leading whitespace and `;'-line-comments are skipped.  On scan failure,
restore point and return a no-op plist with `:status' set to
`scan-error'."
  (let* ((pmax (nelisp-ec-point-max))
         (start (nelisp-ec-point)))
    (emacs-edit-sexp-skip-forward-ws pmax)
    (let* ((scan-start (nelisp-ec-point))
           (end (emacs-edit-scan-sexp-forward pmax)))
      (cond
       ((null end)
        (nelisp-ec-goto-char start)
        (list :beg nil :end nil :text nil :status 'scan-error
              :deleted-newline nil))
       (t
        (nelisp-ec-goto-char scan-start)
        (append (emacs-edit-kill-region-direct scan-start end)
                (list :status 'killed)))))))

(defun emacs-edit-forward-sexp-direct (&optional arg)
  "Move forward across ARG sexps and return a motion plist.
ARG defaults to 1.  The result contains `:point' and `:status'.  On scan
failure, point remains after the leading whitespace/comment skip and
`:status' is `scan-error'."
  (let ((n (or arg 1))
        (point (nelisp-ec-point))
        (status 'moved))
    (cond
     ((< n 0)
      (emacs-edit-backward-sexp-direct (- n)))
     (t
      (while (and (> n 0) (eq status 'moved))
        (emacs-edit-sexp-skip-forward-ws (nelisp-ec-point-max))
        (let ((res (emacs-edit-scan-sexp-forward (nelisp-ec-point-max))))
          (cond
           (res (setq point res
                      n (1- n)))
           (t
            (setq point (nelisp-ec-point)
                  status 'scan-error)))))
      (list :point point :status status)))))

(defun emacs-edit-backward-sexp-direct (&optional arg)
  "Move backward across ARG sexps and return a motion plist.
ARG defaults to 1.  The result contains `:point' and `:status'.  On scan
failure, point remains after the trailing whitespace skip and `:status'
is `scan-error'."
  (let ((n (or arg 1))
        (point (nelisp-ec-point))
        (status 'moved))
    (cond
     ((< n 0)
      (emacs-edit-forward-sexp-direct (- n)))
     (t
      (while (and (> n 0) (eq status 'moved))
        (emacs-edit-sexp-skip-backward-ws (nelisp-ec-point-min))
        (let ((res (emacs-edit-scan-sexp-backward (nelisp-ec-point-min))))
          (cond
           (res (setq point res
                      n (1- n)))
           (t
            (setq point (nelisp-ec-point)
                  status 'scan-error)))))
      (list :point point :status status)))))

(defun emacs-edit-sentence-end-char-p (ch)
  "Return non-nil when CH is a sentence-ending punctuation char."
  (memq ch '(?. ?! ??)))

(defun emacs-edit-forward-sentence-position (pos)
  "Return the position after the sentence ending at or after POS.
When no sentence terminator is found, return `point-max'."
  (let ((p pos)
        (pmax (nelisp-ec-point-max))
        found)
    (catch 'done
      (while (< p pmax)
        (let ((ch (emacs-edit--char-at p)))
          (when (emacs-edit-sentence-end-char-p ch)
            (setq p (1+ p))
            (while (and (< p pmax)
                        (memq (emacs-edit--char-at p)
                              '(?\" ?\) ?\] ?\} ?\')))
              (setq p (1+ p)))
            (setq found p)
            (throw 'done nil)))
        (setq p (1+ p))))
    (or found pmax)))

(defun emacs-edit--forward-sentence-motion-target (pos)
  "Return `(TARGET . FOUND)' for sentence motion from POS.
TARGET skips trailing closing delimiters and whitespace when a sentence
terminator is found.  FOUND is nil only when scanning reached
`point-max' without finding a sentence terminator."
  (let ((p pos)
        (pmax (nelisp-ec-point-max))
        found)
    (catch 'done
      (while (< p pmax)
        (let ((ch (emacs-edit--char-at p)))
          (when (emacs-edit-sentence-end-char-p ch)
            (setq p (1+ p))
            (while (and (< p pmax)
                        (memq (emacs-edit--char-at p)
                              '(?\" ?\) ?\] ?\} ?\')))
              (setq p (1+ p)))
            (while (and (< p pmax)
                        (memq (emacs-edit--char-at p)
                              '(?\s ?\t ?\n)))
              (setq p (1+ p)))
            (setq found p)
            (throw 'done nil)))
        (setq p (1+ p))))
    (cons (or found pmax) (and found t))))

(defun emacs-edit-forward-sentence-motion-position (pos)
  "Return the frontend motion target after the sentence from POS.
Unlike `emacs-edit-forward-sentence-position', this skips the whitespace
after the terminator so motion lands at the beginning of the next
sentence.  When no terminator is found, return `point-max'."
  (car (emacs-edit--forward-sentence-motion-target pos)))

(defun emacs-edit-backward-sentence-position (pos)
  "Return the start position of the sentence ending before POS.
This mirrors the legacy GTK scanner: trailing whitespace before POS is
skipped, then the previous sentence terminator plus following whitespace
and closing delimiters forms the boundary.  If none is found, return
`point-min'."
  (let ((end pos)
        (p pos)
        (pmin (nelisp-ec-point-min))
        found)
    (when (and (> p pmin)
               (memq (emacs-edit--char-at (1- p)) '(?\s ?\t ?\n)))
      (while (and (> p pmin)
                  (memq (emacs-edit--char-at (1- p)) '(?\s ?\t ?\n)))
        (setq p (1- p))))
    (catch 'done
      (while (> p pmin)
        (setq p (1- p))
        (when (emacs-edit-sentence-end-char-p (emacs-edit--char-at p))
          (setq found (1+ p))
          (while (and (< found end)
                      (memq (emacs-edit--char-at found)
                            '(?\s ?\t ?\n ?\" ?\) ?\] ?\} ?\')))
            (setq found (1+ found)))
          (throw 'done nil))))
    (or found pmin)))

(defun emacs-edit-forward-sentence-direct (&optional arg)
  "Move forward across ARG sentences and return a motion plist.
The result contains `:old-point', `:point', and `:status'.  `:status'
is `moved' when a sentence boundary was crossed, or `eob' when motion
lands at `point-max' without finding another sentence terminator."
  (let ((n (or arg 1))
        (status 'moved)
        (old (nelisp-ec-point))
        point)
    (cond
     ((< n 0)
      (emacs-edit-backward-sentence-direct (- n)))
     (t
      (while (> n 0)
        (let* ((start (nelisp-ec-point))
               (target-state
                (emacs-edit--forward-sentence-motion-target start))
               (target (car target-state)))
          (setq point target)
          (when (not (cdr target-state))
            (setq status 'eob))
          (nelisp-ec-goto-char target)
          (setq n (1- n))))
      (list :old-point old :point (or point old) :status status)))))

(defun emacs-edit-backward-sentence-direct (&optional arg)
  "Move backward across ARG sentences and return a motion plist.
The result contains `:old-point', `:point', and `:status'.  `:status'
is `moved' when a sentence boundary was crossed, or `bob' when motion
lands at `point-min' without finding an earlier sentence boundary."
  (let ((n (or arg 1))
        (status 'moved)
        (old (nelisp-ec-point))
        point)
    (cond
     ((< n 0)
      (emacs-edit-forward-sentence-direct (- n)))
     (t
      (while (> n 0)
        (let* ((start (nelisp-ec-point))
               (target (emacs-edit-backward-sentence-position start)))
          (setq point target)
          (when (= target (nelisp-ec-point-min))
            (setq status 'bob))
          (nelisp-ec-goto-char target)
          (setq n (1- n))))
      (list :old-point old :point (or point old) :status status)))))

(defun emacs-edit-kill-sentence-direct ()
  "Kill from point to the end of the current sentence.
Return an edit plist.  A zero-width range returns a no-op plist with
`:status' set to `empty'."
  (let* ((start (nelisp-ec-point))
         (end (emacs-edit-forward-sentence-position start)))
    (cond
     ((= end start)
      (list :beg nil :end nil :text nil :status 'empty
            :deleted-newline nil))
     (t
      (append (emacs-edit-kill-region-direct start end)
              (list :status 'killed))))))

(defun emacs-edit-backward-kill-sentence-direct ()
  "Kill from the start of the current sentence to point.
Return an edit plist.  A zero-width range returns a no-op plist with
`:status' set to `empty'."
  (let* ((end (nelisp-ec-point))
         (start (emacs-edit-backward-sentence-position end)))
    (cond
     ((= start end)
      (list :beg nil :end nil :text nil :status 'empty
            :deleted-newline nil))
     (t
      (nelisp-ec-goto-char start)
      (append (emacs-edit-kill-region-direct start end)
              (list :status 'killed))))))

(unless (boundp 'words-include-escapes)
  (defvar words-include-escapes nil
    "Non-nil means escape and character-quote syntax belongs to words."))

(unless (boundp 'open-paren-in-column-0-is-defun-start)
  ;; syntax.c DEFVAR_BOOL; GNU lisp.el and lisp-mode.el read it.
  (defvar open-paren-in-column-0-is-defun-start t
    "Non-nil means an open paren in column 0 denotes the start of a defun."))

(defvar emacs-edit--word-pending nil
  "First position of the current word scan which still needs propertizing.")

(defun emacs-edit--word-constituent-p (position &optional char)
  "Return whether POSITION has word syntax, reusing CHAR when supplied."
  (when (and emacs-edit--word-pending (>= position emacs-edit--word-pending))
    (setq emacs-edit--word-pending (nelisp--syntax-propertize-step position)))
  (let* ((entry (and (fboundp 'syntax-after)
                     ;; Without syntax-table text properties the entry is the
                     ;; table's, which `char-syntax' reads more cheaply.
                     (or (not (boundp 'parse-sexp-lookup-properties))
                         parse-sexp-lookup-properties)
                     (syntax-after position)))
         (syntax (if (consp entry)
                     (aref " .w_()'\"$\\/<>@!|" (logand (car entry) 255))
                   (char-syntax (or char (char-after position))))))
    (or (eq syntax ?w)
        (and (boundp 'words-include-escapes) words-include-escapes
             (memq syntax '(?\\ ?/))))))

(defvar word-combining-categories
  '((nil . ?^) (?^) (?C . ?H) (?C . ?K))
  "List of pairs of categories that should not be broken into words.
GNU default, set by characters.el.")

(defvar word-separating-categories '((?H . ?K))
  "List of pairs of categories that should be broken into words.
GNU default, set by characters.el.")

(defun emacs-edit--word-data-code (char)
  "Return the generated script/category code of CHAR, or nil without data.
The data (emacs-word-boundary-data.el) is generated from GNU's own
`char-script-table' and category tables; see scripts/gen-word-boundary-data.el."
  (when (boundp 'emacs-word-boundary-data-starts)
    (if (> char #x10ffff) 0
      (let* ((starts emacs-word-boundary-data-starts)
             (lo 0) (hi (1- (length starts))))
        (while (< lo hi)
          (let ((mid (/ (+ lo hi 1) 2)))
            (if (<= (aref starts mid) char) (setq lo mid) (setq hi (1- mid)))))
        (aref emacs-word-boundary-data-codes lo)))))

(defun emacs-edit--word-has-category-p (code set category)
  "Return non-nil when a character is in CATEGORY.
CODE is its generated script/category code (categories ^, C, H and K), or
nil, in which case SET is its category set."
  (if code
      (let ((bit (cdr (assq category '((?^ . 1) (?C . 2) (?H . 4) (?K . 8))))))
        (and bit (/= (logand code bit) 0)))
    (aref set category)))

(defun emacs-edit--word-category-match-p (left right pairs)
  "Return whether LEFT and RIGHT match a category pair in PAIRS."
  (let ((left-code (emacs-edit--word-data-code left))
        (right-code (emacs-edit--word-data-code right))
        matched)
    (when (or (and left-code right-code)
              (and (fboundp 'char-category-set)
                   (not (get 'char-category-set 'emacs-stub-bulk))))
      (let ((left-set (and (not left-code) (char-category-set left)))
            (right-set (and (not right-code) (char-category-set right))))
        (while (and pairs (not matched))
          (let ((a (caar pairs)) (b (cdar pairs)))
            (setq matched
                  (and (or (null a)
                           (emacs-edit--word-has-category-p left-code left-set a))
                       (or (null b)
                           (emacs-edit--word-has-category-p right-code right-set b))
                       (or (null b)
                           (not (emacs-edit--word-has-category-p left-code left-set b)))
                       (or (null a)
                           (not (emacs-edit--word-has-category-p
                                 right-code right-set a))))))
          (setq pairs (cdr pairs)))))
    matched))

(defsubst emacs-edit--word-boundary-between-p (left right)
  "Return whether the adjacent word characters LEFT and RIGHT separate.
Word-separating categories apply within scripts and word-combining
categories apply across scripts."
  ;; ASCII is one script with neither of the default separating categories.
  (unless (and (< left 128) (< right 128)
               (equal word-separating-categories '((?H . ?K))))
    (let ((lcode (emacs-edit--word-data-code left))
          (rcode (emacs-edit--word-data-code right)))
      (cond
       ;; Generated GNU data: script identity and categories are exact.
       ((and lcode rcode)
        (if (= (ash lcode -4) (ash rcode -4))
            (emacs-edit--word-category-match-p left right word-separating-categories)
          (not (emacs-edit--word-category-match-p left right word-combining-categories))))
       ;; No data: use the runtime tables when they are populated.
       ((and (boundp 'char-script-table) (char-table-p char-script-table)
             (fboundp 'char-category-set)
             (not (get 'char-category-set 'emacs-stub-bulk))
             (aref char-script-table left))
        (if (eq (aref char-script-table left) (aref char-script-table right))
            (emacs-edit--word-category-match-p left right word-separating-categories)
          (not (emacs-edit--word-category-match-p left right word-combining-categories))))))))

(defun emacs-edit--word-no-fields-p ()
  "Return non-nil when the current buffer cannot have fields.
A buffer whose property sidecar holds neither text properties nor overlays
has no `field' property, so field constraints leave motion unchanged."
  (and (boundp 'emacs-buffer--state) (hash-table-p emacs-buffer--state)
       (fboundp 'emacs-buffer--ext-text-props)
       (fboundp 'emacs-buffer--ext-overlays)
       (let ((ext (gethash (current-buffer) emacs-buffer--state)))
         (or (null ext)
             (and (null (emacs-buffer--ext-text-props ext))
                  (null (emacs-buffer--ext-overlays ext)))))
       (or (not (and (fboundp 'nelisp-buffer-p)
                     (nelisp-buffer-p nelisp--current-buffer)
                     (fboundp 'nelisp-buffer-text-properties)))
           (null (nelisp-buffer-text-properties nelisp--current-buffer)))
       ;; Standalone NeLisp keeps overlays only in the buffer record, so the
       ;; sidecar test above alone reported no fields in a buffer whose only
       ;; field is an overlay (F426).
       (or (not (fboundp 'nelisp-buffer-overlays))
           (null (nelisp-buffer-overlays nelisp--current-buffer)))))

(defun emacs-edit--word-field-at (position overlays)
  "Return the field at POSITION, checking OVERLAYS when needed."
  (if overlays
      (get-char-property position 'field)
    (get-text-property position 'field)))

(defun emacs-edit--word-field-position (position start)
  "Constrain POSITION to the field containing START."
  (if (and (boundp 'inhibit-field-text-motion) inhibit-field-text-motion)
      position
    (let* ((low (point-min))
           (overlays (and (fboundp 'get-char-property)
                          (not (get 'get-char-property 'emacs-stub-bulk))
                          (or (not (fboundp 'nelisp--repr))
                              (nelisp-buffer-overlays nelisp--current-buffer))))
           (at (emacs-edit--word-field-at start overlays))
           (before (and (> start low)
                        (emacs-edit--word-field-at (1- start) overlays))))
      ;; Equal properties at both endpoints need no field search.
      (if (and (eq at before)
               (eq at (emacs-edit--word-field-at position overlays))
               (eq at (and (> position low)
                           (emacs-edit--word-field-at (1- position) overlays))))
          position
        (constrain-to-field position start)))))

;; The prelude's native-first `forward-word' ignores fields,
;; `words-include-escapes' and syntax-table text properties; GNU's scan_words
;; honours them, and this definition follows it, so standalone NeLisp
;; (which has `nelisp--repr') takes ownership of the name.
(progn
  (defun emacs-edit--forward-word-lisp (&optional arg)
    "Move point forward ARG words, or backward if ARG is negative.
ARG defaults to one.  Word boundaries follow the current syntax table,
script categories, and `find-word-boundary-function-table'.  Return t
if all requested words were traversed, nil at a buffer or field edge."
    (let ((count (or arg 1))
          pending)
      (unless (fixnump count)
        (signal 'wrong-type-argument (list 'fixnump count)))
      (if (and (bound-and-true-p parse-sexp-lookup-properties)
               (< syntax-propertize--done (point-max))
               (not emacs-edit--word-pending)
               (fboundp 'nelisp--syntax-pending-propertize)
               (setq pending (nelisp--syntax-pending-propertize)))
          ;; Bind only for a pending scan, then scan under the binding.
          (let ((emacs-edit--word-pending pending))
            (emacs-edit--forward-word-lisp count))
      (let* ((start (point))
             (position start)
             (low (point-min))
             (high (point-max))
             (forward (>= count 0))
             (remaining (abs count))
             (complete t))
        ;; Scan without changing point: boundary callbacks see the original
        ;; point, and an error from a callback leaves point untouched.
        (while (and (> remaining 0) complete)
          (while (and (if forward (< position high) (> position low))
                      (not (emacs-edit--word-constituent-p
                            (if forward position (1- position)))))
            (setq position (+ position (if forward 1 -1))))
          (if (if forward (>= position high) (<= position low))
              (setq complete nil)
            (let* ((first (if forward position (1- position)))
                   (function
                    ;; GNU treats a `t' entry as no function (syntax.c).
                   (let ((entry (and (boundp 'find-word-boundary-function-table)
                                     (char-table-p find-word-boundary-function-table)
                                     (aref find-word-boundary-function-table
                                           (char-after first)))))
                     (and (not (eq entry t)) entry))))
              (if function
                  (progn
                    (unless (symbolp function)
                      (signal 'wrong-type-argument (list 'symbolp function)))
                    (let ((end (funcall function first (if forward high low))))
                      (setq position
                            (if (and (fixnump end)
                                     (if forward (and (> end first) (<= end high))
                                       (and (>= end low) (<= end first))))
                                end
                              (if forward (1+ first) first)))))
                (let ((previous (char-after first))
                      (step (if forward 1 -1)) char)
                  (setq position (+ position step))
                  (while
                      (and (if forward (< position high) (> position low))
                           (let ((at (if forward position (1- position))))
                             (setq char (char-after at))
                             (and (emacs-edit--word-constituent-p at char)
                                  (not (if forward
                                           (emacs-edit--word-boundary-between-p previous char)
                                         (emacs-edit--word-boundary-between-p char previous))))))
                    (setq previous char position (+ position step)))))
              (setq remaining (1- remaining)))))
        (let ((constrained (if (emacs-edit--word-no-fields-p)
                               position
                             (emacs-edit--word-field-position position start))))
          (goto-char constrained)
          (and complete (= constrained position))))))))

(defvar emacs-edit--forward-word-native)
(defvar emacs-buffer--char-props-seen)
(defvar inhibit-field-text-motion)
(defvar emacs-edit--word-retrying-native nil
  "Non-nil while retrying an ASCII word scan with fields handled in Lisp.")

(defun emacs-edit--forward-word-reference (&optional arg)
  "Scan ARG words, retrying native ASCII motion when only fields need Lisp."
  (let* ((buffer nelisp--current-buffer)
         (ext (and buffer (gethash buffer emacs-buffer--state))))
    (if (and (bound-and-true-p emacs-edit--forward-word-native)
             (not emacs-edit--word-retrying-native)
             (bound-and-true-p emacs-buffer--char-props-seen)
             buffer
             (or (null ext) (null (emacs-buffer--ext-text-props ext)))
             (null (nelisp-buffer-overlays buffer))
             (not words-include-escapes)
             (not parse-sexp-lookup-properties)
             (not (bound-and-true-p find-word-boundary-function-table))
             (not (nelisp-buffer-unibyte buffer))
             (= (nelisp-buffer-zbyte buffer) (nelisp-buffer-len buffer)))
        ;; Syntax properties and callbacks are absent. Scan independently
        ;; of fields, then constrain the result once from the original point.
        (let* ((start (nelisp-point buffer))
               (complete
                (let ((emacs-edit--word-retrying-native t)
                      (emacs-buffer--char-props-seen nil)
                      (inhibit-field-text-motion t))
                  (funcall emacs-edit--forward-word-native arg)))
               (end (nelisp-point buffer)))
          (if (or (= start end) (bound-and-true-p inhibit-field-text-motion))
              complete
            (nelisp-goto-char start buffer)
            (let ((position (emacs-edit--word-field-position end start)))
              (nelisp-goto-char position buffer)
              (and complete (= position end)))))
      (emacs-edit--forward-word-lisp arg))))

;; Standalone NeLisp answers `forward-word' natively (explicit user instruction;
;; GNU implements it in C, syntax.c Fforward_word/scan_words) and declines to
;; `nelisp--forward-word-reference'.  Make that reference this GNU-exact
;; scan.  Without a native `forward-word' (the cell is still the prelude
;; reference), take over the name as before.
(let ((prelude-owned
       (and (fboundp 'nelisp--forward-word-reference)
            (fboundp 'forward-word)
            (eq (symbol-function 'forward-word)
                (symbol-function 'nelisp--forward-word-reference)))))
  (when (fboundp 'nelisp--forward-word-reference)
    (fset 'nelisp--forward-word-reference #'emacs-edit--forward-word-reference))
  (when (or prelude-owned
            (and (not (fboundp 'nelisp--forward-word-reference))
                 (or (emacs-edit-builtins--install-function-p 'forward-word)
                     (fboundp 'nelisp--repr))))
    (fset 'forward-word #'emacs-edit--forward-word-lisp)))
;; F426: the native `forward-word' declines to the Lisp scan whenever the
;; global, monotone `emacs-buffer--char-props-seen' is set, and image boot
;; sets it, so every call paid the Lisp scan.  Fields come only from text
;; properties and overlays, so a buffer whose sidecar holds neither can run
;; the native leaf with the flag bound to nil.  The test is O(1), the same
;; one the `buffer-substring' fast path uses.  Every other decline reason
;; of the native leaf (non-ASCII, `words-include-escapes', ...) is unchanged.
;; Limitation: the native scan may decline to the Lisp scan with the flag
;; bound to nil; a boundary callback that creates the first property
;; interval of the session would have its global flag write undone on exit
;; (the per-buffer test still sees the sidecar, so only a direct caller of
;; the private native subr is affected).
(defvar emacs-buffer--char-props-seen)
(defvar emacs-edit--forward-word-wrapper nil
  "The installed per-buffer `forward-word' wrapper object, or nil.")
(defvar emacs-edit--forward-word-native nil
  "The native `forward-word' subr kept under a private name (F426).")

(defun emacs-edit--forward-word-perbuf (&optional arg)
  "Move point forward ARG words; like `forward-word'.
Runs the native scan with the global property flag cleared when the current
buffer has no text-property intervals and no overlays.  Overlays live only in
the buffer record (`nelisp-buffer-overlays', an interval tree or nil), not in
the emacs-buffer sidecar; text properties are checked in both stores."
  (let ((ext (gethash (current-buffer) emacs-buffer--state)))
    ;; Bind only when the global flag is set: binding an already-nil flag would
    ;; drop a first-property write made during the call at unbind.
    (if (and emacs-buffer--char-props-seen
             (or (null ext) (null (emacs-buffer--ext-text-props ext)))
             (null (nelisp-buffer-overlays nelisp--current-buffer))
             (null (nelisp-buffer-text-properties nelisp--current-buffer)))
        (let ((emacs-buffer--char-props-seen nil))
          (funcall emacs-edit--forward-word-native arg))
      (funcall emacs-edit--forward-word-native arg))))

(let ((cur (and (fboundp 'forward-word) (symbol-function 'forward-word))))
  (cond
   ;; Reloaded: the cell holds the previous wrapper; keep the native subr.
   ((and emacs-edit--forward-word-wrapper
         (eq cur emacs-edit--forward-word-wrapper))
    (fset 'forward-word
          (setq emacs-edit--forward-word-wrapper
                (symbol-function 'emacs-edit--forward-word-perbuf))))
   ;; A native `forward-word' (it declines to the reference scan): wrap it.
   ((and cur
         (fboundp 'nelisp--forward-word-reference)
         (boundp 'emacs-buffer--char-props-seen)
         (boundp 'emacs-buffer--state)
         (fboundp 'nelisp-buffer-overlays)
         (fboundp 'nelisp-buffer-text-properties)
         (not (eq cur (symbol-function 'emacs-edit--forward-word-lisp)))
         (not (eq cur (symbol-function 'nelisp--forward-word-reference))))
    (setq emacs-edit--forward-word-native cur)
    (fset 'forward-word
          (setq emacs-edit--forward-word-wrapper
                (symbol-function 'emacs-edit--forward-word-perbuf))))))
;; The `forward-word' opcode calls its own frozen provider, which was taken
;; before the wrapper existed.  Without the wrapper the native scan declines
;; as soon as any buffer has had a property, and every byte-compiled caller
;; ran the Lisp scan.
(when (and emacs-edit--forward-word-wrapper
           (fboundp 'nelisp--bytecode-forward-word))
  (fset 'nelisp--bytecode-forward-word emacs-edit--forward-word-wrapper))

(when (emacs-edit-builtins--install-function-p 'backward-word)
  (defun backward-word (&optional arg)
    "Phase E polyfill: equivalent to `(forward-word (- ARG))'."
    (forward-word (- (or arg 1)))))

(when (emacs-edit-builtins--install-function-p 'kill-word)
  (defun kill-word (&optional arg)
    "MVP polyfill: kill ARG ASCII words forward from point."
    (interactive "p")
    (emacs-edit-kill-word-direct arg)
    nil))

(when (emacs-edit-builtins--install-function-p 'backward-kill-word)
  (defun backward-kill-word (&optional arg)
    "MVP polyfill: kill ARG ASCII words backward from point."
    (interactive "p")
    (emacs-edit-kill-word-direct (- (or arg 1)))
    nil))

(when (emacs-edit-builtins--install-function-p 'kill-sentence)
  (defun kill-sentence (&optional arg)
    "MVP polyfill: kill ARG sentences forward from point."
    (interactive "p")
    (let ((n (or arg 1)))
      (while (> n 0)
        (emacs-edit-kill-sentence-direct)
        (setq n (1- n))))
    nil))

(when (emacs-edit-builtins--install-function-p 'backward-kill-sentence)
  (defun backward-kill-sentence (&optional arg)
    "MVP polyfill: kill ARG sentences backward from point."
    (interactive "p")
    (let ((n (or arg 1)))
      (while (> n 0)
        (emacs-edit-backward-kill-sentence-direct)
        (setq n (1- n))))
    nil))

(when (emacs-edit-builtins--install-function-p 'forward-sentence)
  (defun forward-sentence (&optional arg)
    "MVP polyfill: move forward across ARG sentences."
    (interactive "p")
    (plist-get (emacs-edit-forward-sentence-direct arg) :point)))

(when (emacs-edit-builtins--install-function-p 'backward-sentence)
  (defun backward-sentence (&optional arg)
    "MVP polyfill: move backward across ARG sentences."
    (interactive "p")
    (plist-get (emacs-edit-backward-sentence-direct arg) :point)))

(when (emacs-edit-builtins--install-function-p 'forward-sexp)
  (defun forward-sexp (&optional arg)
    "Move forward across ARG sexps, signalling on unbalanced syntax."
    (interactive "p")
    (save-match-data
      (let ((edit (emacs-edit-forward-sexp-direct arg)))
	(when (eq (plist-get edit :status) (quote scan-error))
          (signal (quote scan-error) (list "Unbalanced parentheses")))
	(plist-get edit :point)))))

(when (emacs-edit-builtins--install-function-p 'backward-sexp)
  (defun backward-sexp (&optional arg)
    "Move backward across ARG sexps, signalling on unbalanced syntax."
    (interactive "p")
    (save-match-data
      (let ((edit (emacs-edit-backward-sexp-direct arg)))
	(when (eq (plist-get edit :status) (quote scan-error))
          (signal (quote scan-error) (list "Unbalanced parentheses")))
	(plist-get edit :point)))))

(defun emacs-edit--scan-property-list-forward (from)
  "Return the end of the property-delimited list at FROM, or nil.
This covers `syntax-table' character properties used by CC Mode for
template brackets while the general sexp scanner remains syntax-table-light."
  (let ((pos from)
        (limit (point-max))
        (depth 0)
        started
        done)
    (while (and (< pos limit) (not done))
      (let* ((property (get-char-property pos 'syntax-table))
             (code (and (consp property) (car property)))
             (char (char-after pos)))
        (cond
         ((or (eq code 4) (memq char '(?\( ?\[ ?\{)))
          (setq depth (1+ depth)
                started t))
         ((or (eq code 5) (memq char '(?\) ?\] ?\})))
          (setq depth (1- depth))
          (when (and started (= depth 0))
            (setq done (1+ pos))))))
      (setq pos (1+ pos)))
    done))

(when (emacs-edit-builtins--install-function-p 'scan-sexps)
  (defun scan-sexps (from count)
    "Return the position COUNT balanced expressions away from FROM.
Signal `scan-error' when the requested motion cannot be completed."
    (save-excursion
      (goto-char from)
      (if (< count 0)
          (backward-sexp (- count))
        (while (> count 0)
          (let ((property-end
                 (and (get-char-property (point) 'syntax-table)
                      (emacs-edit--scan-property-list-forward (point)))))
            (if property-end
                (goto-char property-end)
              (forward-sexp 1)))
          (setq count (1- count))))
      (point))))

(when (emacs-edit-builtins--install-function-p 'kill-sexp)
  (defun kill-sexp (&optional arg interactive)
  "Kill the sexp following point.
With ARG, kill that many sexps.  Negative ARG kills backward.
INTERACTIVE controls whether scan errors are reported as user errors."
  (interactive "p\nd")
  (if interactive
      (condition-case _
          (kill-sexp arg nil)
        (scan-error
         (user-error (if (> (or arg 1) 0)
                         "No next sexp"
                       "No previous sexp"))))
    (save-match-data
      (let ((n (or arg 1)))
        (cond
         ((< n 0)
          (let ((opoint (point)))
            (forward-sexp n)
            (kill-region opoint (point))))
         (t
          (while (> n 0)
            (let ((edit (emacs-edit-kill-sexp-direct)))
              (when (eq (plist-get edit 'status) 'scan-error)
                (signal 'scan-error (list "Unbalanced parentheses"))))
            (setq n (1- n))))))
      nil))))

;;;; --- kill ring: the standard accessors and customization -----------
;;
;; The ring itself, `kill-new', `kill-region', `copy-region-as-kill',
;; `yank' and `yank-pop' were already here.  What was not is the rest of
;; the surface callers reach for: the accessor that rotates the yank
;; pointer, the appending kill, `kill-ring-save', and the variables other
;; modes read before deciding what to do.  `make nemacs-feature-coverage'
;; named them on 2026-09-12.
;;
;; Defaults follow `vendor/emacs-lisp/simple.el' where this substrate can
;; honour them.  Where it cannot, the value says so rather than naming a
;; function that is not here -- a variable holding a void function is worse
;; than an honest nil, because the caller finds out at the call.

(unless (boundp 'kill-whole-line)
  (defvar kill-whole-line nil
    "If non-nil, `kill-line' with no arg at start of line kills the whole line."))

(unless (boundp 'kill-do-not-save-duplicates)
  (defvar kill-do-not-save-duplicates nil
    "If non-nil, don't add a string to `kill-ring' if it duplicates the last one."))

(unless (boundp 'kill-read-only-ok)
  (defvar kill-read-only-ok nil
    "Non-nil means don't signal an error for killing read-only text."))

(unless (boundp 'kill-transform-function)
  (defvar kill-transform-function nil
    "Function to call to transform a string before it is put on the kill ring.
Called with one argument (the string) and should return a string, or nil to
skip the kill entirely."))

(unless (boundp 'kill-append-merge-undo)
  (defvar kill-append-merge-undo nil
    "If non-nil, remove the last undo boundary after an appending kill."))

(unless (boundp 'yank-excluded-properties)
  (defvar yank-excluded-properties
    '(category field follow-link fontified font-lock-face help-echo
	       intangible invisible keymap local-map mouse-face read-only
	       yank-handler)
    "Text properties to discard when yanking, or t to discard all of them."))

(unless (boundp 'yank-handled-properties)
  (defvar yank-handled-properties
    '((font-lock-face . yank-handle-font-lock-face-property)
      (category . yank-handle-category-property))
    "Alist of (PROPERTY . FUNCTION) run over yanked text."))

(unless (boundp 'yank-undo-function)
  (defvar yank-undo-function nil
    "If non-nil, function used by `yank-pop' to delete the last yank.
Called with two arguments, the start and end of the region."))

(unless (boundp 'yank-window-start)
  (defvar yank-window-start nil
    "Window start position recorded by `yank', for `yank-pop' to restore."))

(unless (boundp 'yank-pop-change-selection)
  (defvar yank-pop-change-selection nil
    "Whether rotating the kill ring changes the window system selection."))

(unless (boundp 'copy-region-blink-delay)
  (defvar copy-region-blink-delay 1
    "Time in seconds to delay after showing the other end of the region."))

(unless (boundp 'copy-region-blink-predicate)
  ;; GNU Emacs defaults this to `region-indistinguishable-p', which is not
  ;; ported here (checked: not `fboundp' in the bundle).  nil means "never
  ;; blink", which is what a substrate with no redisplay blink does anyway.
  (defvar copy-region-blink-predicate nil
    "Predicate deciding whether `kill-ring-save' blinks the other end.
nil here: `region-indistinguishable-p' is not ported."))

(unless (fboundp 'kill-forward-chars)
  (defun kill-forward-chars (arg)
    "Kill ARG characters forward from point."
    (when (listp arg) (setq arg (car arg)))
    (when (eq arg '-) (setq arg -1))
    (kill-region (point) (+ (point) arg))))

(unless (fboundp 'kill-backward-chars)
  (defun kill-backward-chars (arg)
    "Kill ARG characters backward from point."
    (when (listp arg) (setq arg (car arg)))
    (when (eq arg '-) (setq arg -1))
    (kill-region (point) (- (point) arg))))

;;;; --- buffer motion and transposition -------------------------------

(unless (fboundp 'forward-to-indentation)
  (defun forward-to-indentation (&optional arg)
    "Move forward ARG lines and position at the first nonblank character."
    (forward-line (or arg 1))
    (skip-chars-forward " \t")))

(unless (fboundp 'backward-to-indentation)
  (defun backward-to-indentation (&optional arg)
    "Move backward ARG lines and position at the first nonblank character."
    (forward-line (- (or arg 1)))
    (skip-chars-forward " \t")))

(unless (fboundp 'transpose-subr-1)
  (defun transpose-subr-1 (pos1 pos2)
    "Transpose the regions POS1 and POS2, each a cons of buffer positions."
    (save-match-data
      (unless (and pos1 pos2)
        (error "Don't have two things to transpose"))
      (when (> (car pos1) (cdr pos1)) (setq pos1 (cons (cdr pos1) (car pos1))))
      (when (> (car pos2) (cdr pos2)) (setq pos2 (cons (cdr pos2) (car pos2))))
      (when (> (car pos1) (car pos2))
        (let ((swap pos1)) (setq pos1 pos2 pos2 swap)))
      (when (> (cdr pos1) (car pos2))
        (error "Don't have two things to transpose"))
      ;; GNU Emacs wraps the mutation below in `atomic-change-group', which is
      ;; not ported here.  What that buys is a single undo unit and a rollback
      ;; if the body signals.  Every check that can signal in this function runs
      ;; ABOVE this point, before anything is mutated, so the rollback case is
      ;; not reachable from here; the undo grouping is genuinely lost and this
      ;; says so rather than implying otherwise.
      (let* ((word (buffer-substring (car pos2) (cdr pos2)))
             (len1 (- (cdr pos1) (car pos1)))
             (len2 (length word))
             (boundary (make-marker)))
        (set-marker boundary (car pos2))
        (goto-char (cdr pos1))
        (insert-before-markers word)
        (setq word (delete-and-extract-region (car pos1) (+ (car pos1) len1)))
        (goto-char (marker-position boundary))
        (insert word)
        ;; GNU Emacs writes `(+ boundary len1)': there a marker satisfies
        ;; `number-or-marker-p' and arithmetic reads its position.  Here a
        ;; marker is a record and `+' rejects it, so the position is taken
        ;; explicitly.  Same value -- marker-position is read after insert.
        (goto-char (+ (marker-position boundary) len1))
        (delete-region (point) (+ (point) len2))
        (set-marker boundary nil))
      nil)))

(unless (fboundp 'transpose-subr)
  (defun transpose-subr (mover arg &optional special)
    "Transpose the objects MOVER moves over, ARG of them.
With ARG zero, exchange the object at point with the one at the mark."
    (save-match-data
      (let ((aux (if special mover
                   (lambda (x)
                     (cons (progn (funcall mover x) (point))
                           (progn (funcall mover (- x)) (point))))))
            pos1 pos2)
	(cond
	 ((= arg 0)
          (save-excursion
            (setq pos1 (funcall aux 1))
            (goto-char (or (mark) (error "No mark set in this buffer")))
            (setq pos2 (funcall aux 1))
            (transpose-subr-1 pos1 pos2))
          (exchange-point-and-mark))
	 ((> arg 0)
          (setq pos1 (funcall aux -1))
          (setq pos2 (funcall aux arg))
          (transpose-subr-1 pos1 pos2)
          (goto-char (car pos2)))
	 (t
          (setq pos1 (funcall aux -1))
          (goto-char (car pos1))
          (setq pos2 (funcall aux arg))
          (transpose-subr-1 pos1 pos2)
          (goto-char (+ (car pos2) (- (cdr pos1) (car pos1))))))
	nil))))

(defvar emacs-edit--line-goal-column nil
  "Display column retained across consecutive vertical motion commands.")

(declare-function emacs-redisplay--ovly-prop "emacs-redisplay" (overlay prop))
(declare-function emacs-redisplay-move-point-vertically
  "emacs-redisplay" (column count))

(defun emacs-edit--visible-display-decoration-p ()
  "Whether the selected GUI window contains display or string overlays."
  (let* ((window (and (fboundp 'emacs-window-selected-window)
                      (emacs-window-selected-window)))
         (start (and window (fboundp 'emacs-window-window-start)
                     (emacs-window-window-start window)))
         (end (and window (fboundp 'emacs-window-window-end)
                   (emacs-window-window-end window nil)))
         (buffer (current-buffer)))
    (and (integerp start) (integerp end) (> end start)
         (or (and (fboundp 'emacs-redisplay--trace-display-property-p)
                  (emacs-redisplay--trace-display-property-p buffer start end))
             (let ((overlays (and (fboundp 'overlays-in)
                                  (overlays-in start end)))
                   found)
               (while (and overlays (not found))
                 (let ((overlay (car overlays)))
                   (when (or (emacs-redisplay--ovly-prop overlay 'display)
                             (emacs-redisplay--ovly-prop overlay 'before-string)
                             (emacs-redisplay--ovly-prop overlay 'after-string))
                     (setq found t)))
                 (setq overlays (cdr overlays)))
               found)))))

(defun emacs-edit-next-line (&optional n)
  "Move N display lines while preserving the current or explicit goal column.
The standalone `vertical-motion' primitive owns display-line traversal."
  (let* ((n (or n 1))
         (continuing (memq last-command '(next-line previous-line
                                          emacs-edit-next-line emacs-edit-previous-line)))
         (column (or goal-column
                     (and continuing emacs-edit--line-goal-column)
                     (current-column)))
         ;; GUI standard buffers use the same display-matrix vertical motion
         ;; as GNU, including visual-line and image overlay rows.  The Lisp
         ;; visibility walker remains for NeLisp's legacy buffer substrate.
         (invisible-motion-p
          (and (not noninteractive)
               (fboundp 'emacs-redisplay--move-by-visible-lines)
               (or (and (boundp 'line-move-ignore-invisible)
                        line-move-ignore-invisible)
                   (and (boundp 'selective-display)
                        (integerp selective-display)))))
         (matrix-display-motion-p
          (and (fboundp 'nelisp-gui-frontend--paint)
               (fboundp 'emacs-redisplay-move-point-vertically)
               (fboundp 'emacs-redisplay--standard-buffer-p)
               (emacs-redisplay--standard-buffer-p (current-buffer))
               (or (not invisible-motion-p)
                   (emacs-edit--visible-display-decoration-p))))
         (matrix-moved
          (and matrix-display-motion-p
               (emacs-redisplay-move-point-vertically column n)))
         (display-motion-p
          ;; The logical-line walker handles folded standard buffers only
          ;; when the painted matrix has no target row, and legacy buffers
          ;; that do not use the GUI matrix at all.
          (and invisible-motion-p
               (fboundp 'nelisp-gui-frontend--paint)
               (fboundp 'emacs-redisplay--move-by-visible-lines)
               (not matrix-moved)))
         (moved
          (cond
           (matrix-moved matrix-moved)
           (display-motion-p
            (let* ((buffer (current-buffer))
                   (old-point (point))
                   ;; The visible-line walker counts newline boundaries.  A
                   ;; backward move must begin at this logical line's start,
                   ;; or a nonzero goal column makes it select this same line.
                   (origin (if (< n 0)
                               (save-excursion (line-beginning-position))
                             old-point))
                   (target (emacs-redisplay--move-by-visible-lines
                            buffer origin n))
                   (target-hidden
                    (and (integerp target) (< n 0)
                         (fboundp 'emacs-redisplay--point-hidden-p)
                         (emacs-redisplay--point-hidden-p buffer target)))
                   (hidden-eob-newline
                    (and (integerp target) (< n 0)
                         (= old-point (point-max))
                         (fboundp 'emacs-redisplay--point-hidden-p)
                         (emacs-redisplay--point-hidden-p buffer old-point)
                         (> target (point-min))
                         (= (char-before target) ?\n)
                         (fboundp 'emacs-redisplay--position-at-line-start-p)
                         (emacs-redisplay--position-at-line-start-p buffer target))))
              (if (integerp target)
                  (progn
                    ;; A newline boundary may be the first hidden position.
                    ;; At hidden EOB GNU also keeps point on the newline just
                    ;; before the final visible line; otherwise the next insert
                    ;; lands one character too far and forces a full recenter.
                    (goto-char
                     (cond
                      (hidden-eob-newline (1- target))
                      (target-hidden
                       (save-excursion
                         (goto-char (max (point-min) (1- target)))
                         (line-beginning-position)))
                      (t target)))
                    (unless hidden-eob-newline (move-to-column column))
                    n)
                (let ((left (forward-line n)))
                  (move-to-column column) (- n left)))))
           ((or matrix-display-motion-p (not noninteractive))
            (vertical-motion (cons column n)))
           (t
            (let ((left (forward-line n)))
              (move-to-column column) (- n left))))))
    (setq emacs-edit--line-goal-column column)
    (unless (= moved n)
      (signal (if (< n 0) 'beginning-of-buffer 'end-of-buffer) nil)))
  nil)

(defun emacs-edit-previous-line (&optional n)
  "Move N display lines backward, retaining the vertical goal column."
  (emacs-edit-next-line (- (or n 1))))

(defun emacs-edit-native-kill-line (&optional arg)
  "Kill from point through the line end, or ARG buffer lines.
The newline is included when point starts at the line end."
  (let* ((beg (point))
         (end (if arg
                  (save-excursion (forward-line (prefix-numeric-value arg)) (point))
                (let ((eol (line-end-position)))
                  (if (= beg eol) (min (point-max) (1+ eol)) eol))))
         (text (buffer-substring beg end))
         (append-p (and (memq last-command '(kill-line kill-region)) kill-ring)))
    (emacs-edit--kill-new
     (if append-p (if (< end beg) (concat text (car kill-ring))
                    (concat (car kill-ring) text)) text) append-p)
    (delete-region beg end)
    (setq this-command 'kill-line))
  nil)

(defvar nelisp--command-implementation-specs)

(defun emacs-edit-install-native-command-shims ()
  "Install native-buffer editing commands explicitly for standalone consumers.
Host Emacs keeps its own commands.  Editor semantics remain in this module."
  (when (fboundp 'nelisp-buffer-p)
    ;; GNU's own commands move by screen lines and keep the goal column in
    ;; `temporary-goal-column'.  These stand in only without simple.el.
    (unless (fboundp 'line-move)
      (defun next-line (&optional n)
	"Move N display lines forward, retaining the current goal column."
	(interactive "p")
	(save-match-data
	  (emacs-edit-next-line n)))
      (defun previous-line (&optional n)
	"Move N display lines backward, retaining the vertical goal column."
	(interactive "p")
	(save-match-data
	  (emacs-edit-previous-line n))))
    (defalias 'kill-line #'emacs-edit-native-kill-line)
    (unless nelisp--command-implementation-specs
      (setq nelisp--command-implementation-specs (make-hash-table :test 'eq)))
    (puthash (symbol-function 'emacs-edit-native-kill-line)
             (vector '((kill-line interactive "P")) '(emacs-edit-native-kill-line))
             nelisp--command-implementation-specs)))

(provide 'emacs-edit-builtins)

;;; emacs-edit-builtins.el ends here
(defun center-line (&optional nlines)
  "Center the current line within the width specified by `fill-column'."
  (interactive "P")
  (when nlines (setq nlines (prefix-numeric-value nlines)))
  (while (not (eq nlines 0))
    (save-match-data
      (save-excursion
        (let* ((line-start (save-excursion
                             (beginning-of-line)
                             (back-to-indentation)
                             (point)))
               (lm (max 0 (+ left-margin
                             (or (get-text-property line-start 'left-margin) 0))))
               space)
          (beginning-of-line)
          (delete-horizontal-space)
          (end-of-line)
          (delete-horizontal-space)
          (setq space (- fill-column lm (current-column)))
          (when (> space 0)
            (beginning-of-line)
            (indent-to (+ lm (/ space 2))))))
    (cond ((null nlines) (setq nlines 0))
          ((> nlines 0) (setq nlines (1- nlines)) (forward-line 1))
          ((< nlines 0) (setq nlines (1+ nlines)) (forward-line -1)))))
)
(defvar subword-forward-function 'subword-forward-internal)
(defvar subword-backward-function 'subword-backward-internal)
(defvar subword-forward-regexp
  "\\W*\\(\\([[:upper:]]*\\(\\W\\)?\\)[[:lower:][:digit:]]*\\)")
(defvar subword-backward-regexp
  "\\(\\(\\W\\|[[:lower:][:digit:]]\\)\\([[:upper:]]+\\W*\\)\\|\\W\\w+\\)")
(defvar subword-mode nil)
(defvar superword-mode nil)
(make-variable-buffer-local 'subword-mode)
(make-variable-buffer-local 'superword-mode)
(defvar subword-empty-char-table (make-char-table nil))
(defvar subword-find-word-boundary-function-table
  (let ((table (make-char-table nil)))
    (set-char-table-range table t #'subword-find-word-boundary)
    table))
(defun subword-setup-buffer ()
  (setq-local find-word-boundary-function-table
              (if (or subword-mode superword-mode)
                  subword-find-word-boundary-function-table
                subword-empty-char-table)))
(defun subword-find-word-boundary (pos limit)
  (let ((find-word-boundary-function-table subword-empty-char-table))
    (save-match-data
      (save-excursion
        (save-restriction
          (if (< pos limit)
              (progn
                (goto-char pos)
                (narrow-to-region (point-min) limit)
                (funcall subword-forward-function))
            (goto-char (1+ pos))
            (narrow-to-region limit (point-max))
            (funcall subword-backward-function))
          (point))))))
(defun subword-forward-internal ()
  (if superword-mode
      (forward-symbol 1)
    (if (and (save-excursion
               (let ((case-fold-search nil))
                 (re-search-forward subword-forward-regexp nil t)))
             (> (match-end 0) (point)))
        (goto-char
         (if (and (< 1 (- (match-end 2) (match-beginning 2)))
                  (not (and (null (match-beginning 3))
                            (eq (match-end 2) (match-end 1)))))
             (1- (match-end 2))
           (match-end 0)))
      (forward-word 1))))
(defun subword-backward-internal ()
  (if superword-mode
      (forward-symbol -1)
    (if (save-excursion
          (let ((case-fold-search nil))
            (re-search-backward subword-backward-regexp nil t)))
        (goto-char
         (if (and (match-end 3)
                  (< 1 (- (match-end 3) (match-beginning 3)))
                  (not (eq (point) (match-end 3))))
             (1- (match-end 3))
           (1+ (match-beginning 0))))
      (backward-word 1))))
(defun subword-mode (&optional arg)
  "Toggle subword movement for mixed-case identifiers."
  (interactive "P")
  (setq subword-mode
        (if (null arg) (not subword-mode)
          (if (eq arg 'toggle) (not subword-mode)
            (> (prefix-numeric-value arg) 0))))
  (when (and subword-mode superword-mode)
    (superword-mode -1))
  (subword-setup-buffer)
  (run-hooks 'subword-mode-hook)
  (when (null arg)
    (message "Subword mode %s in current buffer"
             (if subword-mode "enabled" "disabled")))
  subword-mode)
(defun superword-mode (&optional arg)
  "Toggle treating symbol characters as word constituents."
  (interactive "P")
  (setq superword-mode
        (if (null arg) (not superword-mode)
          (if (eq arg 'toggle) (not superword-mode)
            (> (prefix-numeric-value arg) 0))))
  (when (and superword-mode subword-mode)
    (subword-mode -1))
  (subword-setup-buffer)
  (run-hooks 'superword-mode-hook)
  (when (null arg)
    (message "Superword mode %s in current buffer"
             (if superword-mode "enabled" "disabled")))
  superword-mode)
(defalias 'capitalized-words-mode #'subword-mode)
(defvar global-subword-mode nil)
(defun global-subword-mode--enable-in-buffer ()
  (when global-subword-mode
    (subword-mode 1)))
(defun global-subword-mode (&optional arg)
  "Toggle Subword mode in all buffers."
  (interactive "P")
  (save-match-data
    (setq global-subword-mode
          (if (null arg) (not global-subword-mode)
            (if (eq arg 'toggle) (not global-subword-mode)
              (> (prefix-numeric-value arg) 0))))
    (if global-subword-mode
        (progn
          (add-hook 'after-change-major-mode-hook
                    #'global-subword-mode--enable-in-buffer)
          (dolist (buffer (buffer-list))
            (with-current-buffer buffer (subword-mode 1)))
          (message "Global Subword mode enabled"))
      (remove-hook 'after-change-major-mode-hook
                   #'global-subword-mode--enable-in-buffer)
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer (subword-mode -1)))
      (message "Global Subword mode disabled"))
    global-subword-mode))
(defvar global-superword-mode nil)
(defun global-superword-mode--enable-in-buffer ()
  (when global-superword-mode
    (superword-mode 1)))
(defun global-superword-mode (&optional arg)
  "Toggle Superword mode in all buffers."
  (interactive "P")
  (save-match-data
    (setq global-superword-mode
          (if (null arg) (not global-superword-mode)
            (if (eq arg 'toggle) (not global-superword-mode)
              (> (prefix-numeric-value arg) 0))))
    (if global-superword-mode
        (progn
          (add-hook 'after-change-major-mode-hook
                    #'global-superword-mode--enable-in-buffer)
          (dolist (buffer (buffer-list))
            (with-current-buffer buffer (superword-mode 1)))
          (message "Global Superword mode enabled"))
      (remove-hook 'after-change-major-mode-hook
                   #'global-superword-mode--enable-in-buffer)
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer (superword-mode -1)))
      (message "Global Superword mode disabled"))
    global-superword-mode))
(defvar emacs-edit--forward-button-original nil)
(defvar emacs-edit--backward-button-original nil)
(when (and (fboundp 'forward-button)
           (null emacs-edit--forward-button-original))
  (setq emacs-edit--forward-button-original (symbol-function 'forward-button))
  (defalias 'forward-button
    (lambda (&optional n wrap display-message no-error)
      "Move to the Nth next button."
      (interactive "p\nd\nd")
      (save-match-data
        (funcall emacs-edit--forward-button-original n wrap display-message no-error)))))
(when (and (fboundp 'backward-button)
           (null emacs-edit--backward-button-original))
  (setq emacs-edit--backward-button-original (symbol-function 'backward-button))
  (defalias 'backward-button
    (lambda (&optional n wrap display-message no-error)
      "Move to the Nth previous button."
      (interactive "p\nd\nd")
      (save-match-data
        (funcall emacs-edit--backward-button-original n wrap display-message no-error)))))
(defvar emacs-edit--clear-rectangle-original nil)
(when (and (fboundp 'clear-rectangle)
           (null emacs-edit--clear-rectangle-original))
  (setq emacs-edit--clear-rectangle-original (symbol-function 'clear-rectangle))
  (defalias 'clear-rectangle
    (lambda (start end &optional fill)
      "Blank out the region-rectangle."
      (interactive "*r\nP")
      (save-match-data
        (funcall emacs-edit--clear-rectangle-original start end fill)))))
(defvar emacs-edit--close-rectangle-original nil)
(when (and (fboundp 'close-rectangle)
           (null emacs-edit--close-rectangle-original))
  (setq emacs-edit--close-rectangle-original (symbol-function 'close-rectangle))
  (defalias 'close-rectangle
    (lambda (start end &optional fill)
      "Delete whitespace in the region-rectangle."
      (interactive "*r\nP")
      (save-match-data
        (funcall emacs-edit--close-rectangle-original start end fill)))))
(defvar emacs-edit--column-number-mode-original nil)
(when (and (fboundp 'column-number-mode)
           (null emacs-edit--column-number-mode-original))
  (setq emacs-edit--column-number-mode-original (symbol-function 'column-number-mode))
  (defalias 'column-number-mode
    (lambda (&optional arg)
      "Toggle column number display."
      (interactive "P")
      (save-match-data
        (let ((interactivep
             (or (called-interactively-p 'interactive)
                 (and (boundp 'emacs-command-loop--called-interactively)
                      (eq emacs-command-loop--called-interactively
                          'column-number-mode)))))
        (save-match-data
          (funcall emacs-edit--column-number-mode-original arg)
          (when interactivep
            (message "Column-Number mode %sabled"
                     (if column-number-mode "en" "dis")))))))))
(defvar emacs-edit--size-indication-mode-original nil)
(when (and (fboundp 'size-indication-mode)
           (null emacs-edit--size-indication-mode-original))
  (setq emacs-edit--size-indication-mode-original (symbol-function 'size-indication-mode))
  (defalias 'size-indication-mode
    (lambda (&optional arg)
      "Toggle buffer size display."
      (interactive "P")
      (save-match-data
        (funcall emacs-edit--size-indication-mode-original arg)))))

(defun cua-selection-mode (arg)
  "Enable CUA selection mode without the C-z/C-x/C-c/C-v bindings."
  (interactive "P")
  (setq-default cua-enable-cua-keys nil)
  (if (not (called-interactively-p 'any))
      (cua-mode arg)
    (let ((old-message (current-message)))
      (call-interactively 'cua-mode)
      (unless (and (current-message)
                   (not (equal old-message (current-message))))
        (message "Cua mode %sabled" (if cua-mode "en" "dis"))))
    (customize-mark-as-set 'cua-enable-cua-keys)))
