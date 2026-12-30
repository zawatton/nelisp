;;; files-standalone-buffer.el --- fallback buffer substrate for files.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Standalone NeLisp can expose file syscalls before the full
;; nelisp-emacs buffer bridge is loaded.  This tiny current-buffer model
;; keeps the first `find-file' / `insert' / `save-buffer' cycle useful
;; without forcing the heavier bootstrap path.

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- fallback buffer model for files.el before the ec-buffer bridge loads.
;;; Code:

(require 'files-runtime)

(declare-function nelisp--display-table-glyphs "ext:nelisp-runtime" (table char))

(defvar file-name-handler-alist nil)

(defvar files--buffer-string ""
  "Fallback current-buffer contents for the lightweight files shim.")

(defvar files--buffer-strings nil
  "Alist of (BUFFER . STRING) for lightweight fallback buffers.")

(defvar files--point 1
  "Fallback point for `files--buffer-string'.")

(defvar files--buffer-points nil
  "Alist of (BUFFER . POINT) for lightweight fallback buffers.")

(defvar files--buffer-modified-p nil
  "Fallback modified flag for `files--buffer-string'.")

(defvar files--buffer-modified-flags nil
  "Alist of (BUFFER . MODIFIED-P) for lightweight fallback buffers.")

(defvar files--buffer-save-ticks nil
  "Alist of (BUFFER . SAVE-TICK) for tick-based fallback modified state.")

(defvar files--buffer-initial-tick nil
  "Cached modification tick measured from a fresh temporary buffer.")

(defvar files--current-file-name nil
  "Fallback visited file name for the lightweight files shim.")

(defvar files--buffer-file-names nil
  "Alist of (BUFFER . FILENAME) for lightweight file-visiting buffers.")

(defvar files--standalone-runtime-p (files-standalone-runtime-p)
  "Non-nil when this fallback is loaded in standalone NeLisp.")

(defvar files--native-write-region
  (and (fboundp 'write-region) (symbol-function 'write-region))
  "Native `write-region' captured before this fallback overrides it.")

(defvar files--native-insert-file-contents
  (and (fboundp 'insert-file-contents)
       (symbol-function 'insert-file-contents))
  "Native `insert-file-contents' captured before this fallback overrides it.")

(defvar files--native-file-exists-p
  (and (fboundp 'file-exists-p) (symbol-function 'file-exists-p))
  "Native `file-exists-p' captured before this fallback overrides it.")

(defvar files--native-file-readable-p
  (and (fboundp 'file-readable-p) (symbol-function 'file-readable-p))
  "Native `file-readable-p' captured before this fallback overrides it.")

(defvar files--native-file-writable-p
  (and (fboundp 'file-writable-p) (symbol-function 'file-writable-p))
  "Native `file-writable-p' captured before this fallback overrides it.")

(defvar files--native-file-executable-p
  (and (fboundp 'file-executable-p) (symbol-function 'file-executable-p))
  "Native `file-executable-p' captured before this fallback overrides it.")

(defvar files--native-delete-file
  (and (fboundp 'delete-file) (symbol-function 'delete-file))
  "Native `delete-file' captured before this fallback overrides it.")

(defvar files--native-file-directory-p
  (and (fboundp 'file-directory-p) (symbol-function 'file-directory-p))
  "Native `file-directory-p' captured before this fallback overrides it.")

(defvar files--native-delete-directory
  (and (fboundp 'delete-directory) (symbol-function 'delete-directory))
  "Native `delete-directory' captured before this fallback overrides it.")

(defvar files--native-file-symlink-p
  (and (fboundp 'file-symlink-p) (symbol-function 'file-symlink-p))
  "Native `file-symlink-p' captured before this fallback overrides it.")

(defvar files--native-file-attributes
  (and (fboundp 'file-attributes) (symbol-function 'file-attributes))
  "Native `file-attributes' captured before this fallback overrides it.")

(defvar files--native-file-truename
  (and (fboundp 'file-truename) (symbol-function 'file-truename))
  "Native `file-truename' captured before this fallback overrides it.")

(defvar files--native-buffer-string
  (and (fboundp 'buffer-string) (symbol-function 'buffer-string))
  "Native `buffer-string' captured before this fallback overrides it.")

(defvar files--native-erase-buffer
  (and (fboundp 'erase-buffer) (symbol-function 'erase-buffer))
  "Native `erase-buffer' captured before this fallback overrides it.")

(defvar files--native-insert
  (and (fboundp 'insert) (symbol-function 'insert))
  "Native `insert' captured before this fallback overrides it.")

(defvar files--native-point-min
  (and (fboundp 'point-min) (symbol-function 'point-min))
  "Native `point-min' captured before this fallback overrides it.")

(defvar files--native-point-max
  (and (fboundp 'point-max) (symbol-function 'point-max))
  "Native `point-max' captured before this fallback overrides it.")

(defvar files--native-point
  (and (fboundp 'point) (symbol-function 'point))
  "Native `point' captured before this fallback overrides it.")

(defvar files--native-goto-char
  (and (fboundp 'goto-char) (symbol-function 'goto-char))
  "Native `goto-char' captured before this fallback overrides it.")

(defvar files--native-buffer-modified-p
  (and (fboundp 'buffer-modified-p)
       (not (get 'buffer-modified-p 'emacs-stub-bulk))
       (symbol-function 'buffer-modified-p))
  "Native `buffer-modified-p' captured before this fallback overrides it.
Excludes `emacs-stub-bulk's always-nil placeholder (installed whenever
`buffer-modified-p' is not genuinely native, same as every other bulk
name -- see `emacs-buffer-builtins--install-function-p's `(get symbol
'emacs-stub-bulk)' clause): capturing that stub as \"native\" made every
caller that defers to it on a real edit (see `erase-buffer' / `insert'
above) believe a working native `buffer-modified-p' existed to read the
flag back, when the stub always answers nil regardless of any edit.
`save-buffer' then reported \"(No changes need to be saved)\" and skipped
writing a genuinely modified buffer (caught via the S6.4 usable-progress
smoke).")

(defvar files--native-set-buffer-modified-p
  (and (fboundp 'set-buffer-modified-p)
       (not (get 'set-buffer-modified-p 'emacs-stub-bulk))
       (symbol-function 'set-buffer-modified-p))
  "Native `set-buffer-modified-p' captured before this fallback overrides it.
See `files--native-buffer-modified-p' for why the `emacs-stub-bulk'
placeholder must not be captured as \"native\" here either.")

;; gnu562: the hot natives also get a function name.  Calling a function
;; value through `funcall' took about 0.7 us against 0.15 us for a call by
;; name; the variables stay the switch that says whether the native exists.
(dolist (entry '((files--native-point . files--native-point-fn)
                 (files--native-goto-char . files--native-goto-char-fn)
                 (files--native-point-min . files--native-point-min-fn)
                 (files--native-point-max . files--native-point-max-fn)))
  (when (symbol-value (car entry))
    (defalias (cdr entry) (symbol-value (car entry)))))

(defun files--file-name-handler-alist-active-p (&optional operation)
  "Return non-nil when a file name handler could apply to OPERATION."
  (and (boundp 'file-name-handler-alist)
       file-name-handler-alist
       (or (null operation)
           (not (fboundp 'nelisp--file-name-handler-possible-p))
           (nelisp--file-name-handler-possible-p operation))))

(defun files--handler (operation filename)
  "Return the file name handler for OPERATION on FILENAME, or nil."
  (and (files--file-name-handler-alist-active-p operation)
       (fboundp 'find-file-name-handler)
       (find-file-name-handler (files--expand-file-name filename) operation)))

(defun files--expand-file-name (filename)
  "Expand FILENAME with the runtime's file name expander."
  (if (fboundp 'nelisp--expand-file-name-internal)
      (nelisp--expand-file-name-internal filename nil)
    (expand-file-name filename)))

(defun files--expanded-directory-file-name (filename)
  "Expand FILENAME and convert directory syntax as in GNU fileio.c."
  (let* ((path (files--expand-file-name filename))
         (end (1- (length path))))
    (if (and (> end 0) (eq (aref path end) ?/))
        (directory-file-name path)
      path)))

(defvar nlre--last-buffer)
(defvar nlre--last-caps)

(defun files--last-extension-dot (name)
  "Return the final extension dot in the versionless basename NAME."
  (let ((native (and (stringp name) (fboundp 'nelisp--string-search-chars)))
        (start 0) dot last)
    (while (setq dot
                 (if native
                     (let ((found (nelisp--string-search-chars "." name start)))
                       (if (eq found t) (string-search "." name start) found))
                   (string-search "." name start)))
      (setq last dot start (1+ dot)))
    (and last (> last 0) last)))

(defun files--file-name-extension-1 (filename period)
  (let* ((name (file-name-sans-versions (file-name-nondirectory filename)))
         (dot (files--last-extension-dot name)))
    (if dot
        (substring name (if period dot (1+ dot)))
      (and period ""))))

(defun files--file-name-extension (filename &optional period)
  "Return the final extension of FILENAME after stripping backup versions.
Include the dot when PERIOD is non-nil.  Without an extension, return
nil by default or the empty string when PERIOD is non-nil."
  ;; Bind the engine's registers for string matches. Copy a capture vector
  ;; before exposing it to the operations invoked by a filename handler.
  ;; Buffer matches need marker-backed restoration if a handler edits text.
  (if (null nlre--last-buffer)
      (let ((nlre--last-buffer nil)
            (nlre--last-caps (if (vectorp nlre--last-caps)
                                 (copy-sequence nlre--last-caps)
                               nlre--last-caps)))
        (files--file-name-extension-1 filename period))
    (save-match-data (files--file-name-extension-1 filename period))))

(defun files--buffer-key (&optional buffer)
  "Return BUFFER or the current buffer when buffer primitives exist."
  (or buffer
      (and (fboundp 'current-buffer)
           (current-buffer))))

(defun files--buffer-file-cell (&optional buffer)
  "Return the visited-file alist cell for BUFFER."
  (let ((key (files--buffer-key buffer)))
    (and key (assq key files--buffer-file-names))))

(defun files--buffer-state-cell (alist &optional buffer)
  "Return BUFFER's cell in ALIST."
  (let ((key (files--buffer-key buffer)))
    (and key (assq key (symbol-value alist)))))

;; gnu562: the hot point wrappers expand the test in place; the call
;; cost about 0.33 us of a 0.74 us `point-min'.
(defmacro files--host-buffer-available ()
  "Non-nil when captured host buffer primitives can be used."
  '(and files--native-buffer-string
        (fboundp 'current-buffer)
        (current-buffer)))

(defun files--host-buffer-available-p ()
  "Return non-nil when captured host buffer primitives can be used."
  (files--host-buffer-available))

(defun files--with-host-buffer (buffer thunk)
  "Call THUNK with BUFFER current when host buffer primitives exist."
  (if (and buffer (fboundp 'set-buffer))
      (let ((old (and (fboundp 'current-buffer) (current-buffer))))
        (unwind-protect
            (progn
              (set-buffer buffer)
              (funcall thunk))
          (when old
            (set-buffer old))))
    (funcall thunk)))

(defun files--buffer-live-or-unknown-p (buffer)
  "Return non-nil when BUFFER is live or liveness cannot be checked."
  (or (not buffer)
      (not (fboundp 'buffer-live-p))
      (buffer-live-p buffer)))

(defun files--live-buffer-cells (cells)
  "Return CELLS without entries whose buffer key is known dead."
  (let ((live nil))
    (dolist (cell cells)
      (when (files--buffer-live-or-unknown-p (car cell))
        (setq live (cons cell live))))
    (nreverse live)))

(defun files--prune-dead-buffer-state ()
  "Drop fallback state for buffers that are known dead."
  (setq files--buffer-file-names
        (files--live-buffer-cells files--buffer-file-names))
  (setq files--buffer-strings
        (files--live-buffer-cells files--buffer-strings))
  (setq files--buffer-points
        (files--live-buffer-cells files--buffer-points))
  (setq files--buffer-modified-flags
        (files--live-buffer-cells files--buffer-modified-flags))
  (setq files--buffer-save-ticks
        (files--live-buffer-cells files--buffer-save-ticks)))

(defun files--forget-buffer-state (buffer)
  "Remove BUFFER's file and editing state after the buffer dies."
  (setq files--buffer-file-names (assq-delete-all buffer files--buffer-file-names)
        files--buffer-strings (assq-delete-all buffer files--buffer-strings)
        files--buffer-points (assq-delete-all buffer files--buffer-points)
        files--buffer-modified-flags (assq-delete-all buffer files--buffer-modified-flags)
        files--buffer-save-ticks (assq-delete-all buffer files--buffer-save-ticks)))

(defun files--set-buffer-state-cell (alist value &optional buffer)
  "Set BUFFER's ALIST cell to VALUE when buffer primitives exist."
  (let* ((key (files--buffer-key buffer))
         (cell (and key (assq key (symbol-value alist)))))
    (if cell
        (setcdr cell value)
      (when key
        (set alist (cons (cons key value) (symbol-value alist)))))))


(defun files--buffer-string-value (&optional buffer)
  "Return BUFFER's fallback text."
  (if (and files--native-buffer-string (files--host-buffer-available-p))
      ;; gnu562: without BUFFER, call the native directly; the thunk was a
      ;; fresh closure built through `eval' on every call (`point' 15 us).
      (if buffer
          (files--with-host-buffer
           buffer
           (lambda ()
             (funcall files--native-buffer-string)))
        (funcall files--native-buffer-string))
    (let ((cell (files--buffer-state-cell 'files--buffer-strings buffer)))
      (if cell (cdr cell) files--buffer-string))))

(defun files--set-buffer-string-value (string &optional buffer)
  "Set BUFFER's fallback text to STRING."
  (setq files--buffer-string string)
  (files--set-buffer-state-cell 'files--buffer-strings string buffer))

(defun files--buffer-point-value (&optional buffer)
  "Return BUFFER's fallback point."
  (if (and files--native-point (files--host-buffer-available))
      ;; gnu562: without BUFFER, call the native directly; the thunk was a
      ;; fresh closure built through `eval' on every call (`point' 15 us).
      (if buffer
          (files--with-host-buffer
           buffer
           (lambda ()
             (funcall files--native-point)))
        (files--native-point-fn))
    (let ((cell (files--buffer-state-cell 'files--buffer-points buffer)))
      (if cell (cdr cell) files--point))))

(defun files--set-buffer-point-value (point &optional buffer)
  "Set BUFFER's fallback point to POINT."
  (if (and files--native-goto-char (files--host-buffer-available))
      ;; gnu562: without BUFFER, call the native directly; the thunk was a
      ;; fresh closure built through `eval' on every call (`point' 15 us).
      (if buffer
          (files--with-host-buffer
           buffer
           (lambda ()
             (funcall files--native-goto-char point)))
        (files--native-goto-char-fn point))
    (setq files--point point)
    (files--set-buffer-state-cell 'files--buffer-points point buffer)))

(defun files--buffer-tick-mode-p (&optional buffer)
  "Return non-nil when BUFFER's fallback modified state uses native ticks."
  (and (not files--native-buffer-modified-p)
       (fboundp 'buffer-modified-tick)
       (files--buffer-key buffer)))

(defun files--buffer-initial-tick-value ()
  "Return the cached modification tick of a newly created buffer."
  (or files--buffer-initial-tick
      (setq files--buffer-initial-tick
            (with-temp-buffer (buffer-modified-tick)))))

(defun files--buffer-save-tick (&optional buffer)
  "Return BUFFER's saved modification tick, or nil outside tick mode."
  (when (files--buffer-tick-mode-p buffer)
    (let ((cell (files--buffer-state-cell 'files--buffer-save-ticks buffer)))
      (if cell (cdr cell) (files--buffer-initial-tick-value)))))

(defmacro files--current-native-buffer-modified-p ()
  "Return whether the current standalone buffer is newer than its save tick."
  ;; Use the public tick bridge for property-only edits and indirect buffers.
  `(let ((buffer nelisp--current-buffer))
     (< (or (cdr (assq buffer files--buffer-save-ticks))
            files--buffer-initial-tick
            (files--buffer-initial-tick-value))
        (buffer-modified-tick buffer))))

(defun files--buffer-modified-value (&optional buffer)
  "Return BUFFER's fallback modified flag."
  (if (and files--native-buffer-modified-p (files--host-buffer-available-p))
      ;; gnu562: without BUFFER, call the native directly; the thunk was a
      ;; fresh closure built through `eval' on every call (`point' 15 us).
      (if buffer
          (files--with-host-buffer
           buffer
           (lambda ()
             (funcall files--native-buffer-modified-p)))
        (funcall files--native-buffer-modified-p))
    (let ((key (files--buffer-key buffer)))
      (if (and key (not files--native-buffer-modified-p)
               (fboundp 'buffer-modified-tick))
          (let ((saved (assq key files--buffer-save-ticks))
                (tick (buffer-modified-tick key)))
            (and (< (if saved (cdr saved) (files--buffer-initial-tick-value))
                    tick)
                 (if files--auto-save-recorded (files--modified-kind key tick) t)))
        (let ((cell (and key (assq key files--buffer-modified-flags))))
          (if cell (cdr cell) files--buffer-modified-p))))))

(defvar emacs-cc-fileio-2--auto-saved-tick)

;; `buffer-modified-p' is one comparison in GNU: look for the tick of an
;; auto-save only after some buffer has recorded one.
(defvar files--auto-save-recorded nil
  "Non-nil once some buffer has recorded the tick of an auto-save.")

(defun files--modified-kind (buffer tick)
  "Return what `buffer-modified-p' answers for the modified BUFFER at TICK.
That is `autosaved' if TICK is the one of its last auto-save."
  (if (eql (buffer-local-value 'emacs-cc-fileio-2--auto-saved-tick buffer) tick)
      'autosaved
    t))

(defun files--set-buffer-modified-value (flag &optional buffer)
  "Set BUFFER's fallback modified flag to FLAG."
  (if (and files--native-set-buffer-modified-p (files--host-buffer-available-p))
      ;; gnu562: without BUFFER, call the native directly; the thunk was a
      ;; fresh closure built through `eval' on every call (`point' 15 us).
      (if buffer
          (files--with-host-buffer
           buffer
           (lambda ()
             (funcall files--native-set-buffer-modified-p flag)))
        (funcall files--native-set-buffer-modified-p flag))
    (let ((key (files--buffer-key buffer)))
      (when (and key (not files--native-buffer-modified-p)
                 (fboundp 'buffer-modified-tick))
        (let* ((tick (buffer-modified-tick key))
               (cell (assq key files--buffer-save-ticks))
               (saved (if cell (cdr cell) (files--buffer-initial-tick-value))))
          (if (not flag)
              (if cell
                  (unless (= saved tick) (setcdr cell tick))
                (push (cons key tick) files--buffer-save-ticks))
            ;; GNU buffer.c increments MODIFF to mark an unmodified buffer.
            (when (>= saved tick)
              (internal--set-buffer-modified-tick (1+ tick) key)
              (setq saved tick tick (buffer-modified-tick key))
              ;; Without a tick that can be set, move the save tick instead.
              (when (>= saved tick) (setq saved (1- tick)))
              (if cell
                  (setcdr cell saved)
                (push (cons key saved) files--buffer-save-ticks)))
            (when (eq flag 'autosaved)
              (with-current-buffer key
                (setq emacs-cc-fileio-2--auto-saved-tick tick
                      files--auto-save-recorded t))))))
      (setq files--buffer-modified-p flag)
      (when key
        (let ((cell (assq key files--buffer-modified-flags)))
          (if cell
              (setcdr cell flag)
            (push (cons key flag) files--buffer-modified-flags)))))))

(defun files--buffer-file-name (&optional buffer)
  "Return BUFFER's fallback visited file name."
  (files--prune-dead-buffer-state)
  (let ((target (or buffer (and (fboundp 'current-buffer) (current-buffer)))))
    (when (and target (fboundp 'bufferp) (bufferp target)
               (fboundp 'nelisp--buffer-multibyte-p))
      (require 'emacs-fileio-builtins))
    (cond
   ((and target (fboundp 'emacs-fileio-native-public-buffer-p)
         (emacs-fileio-native-public-buffer-p target))
    (emacs-fileio--direct-buffer-file-name target))
   ((and buffer (not (files--buffer-live-or-unknown-p buffer)))
    nil)
   (buffer
    (let ((cell (files--buffer-file-cell buffer)))
      (and cell (cdr cell))))
   (t
    (let ((key (files--buffer-key nil)))
      (if key
          (let ((cell (files--buffer-file-cell key)))
            (and cell (cdr cell)))
        files--current-file-name))))))

(defun files--set-buffer-file-name (buffer filename)
  "Record FILENAME as BUFFER's fallback visited file name."
  (let ((cell (files--buffer-file-cell buffer)))
    (if cell
        (setcdr cell filename)
      (let ((key (files--buffer-key buffer)))
        (when key
          (setq files--buffer-file-names
                (cons (cons key filename) files--buffer-file-names)))))))

(defun files--set-visited-file-name (filename &optional _no-query _along)
  "Set the current fallback buffer's visited file name to FILENAME."
  (let ((buffer (and (fboundp 'current-buffer) (current-buffer))))
    (if (and buffer (fboundp 'bufferp) (bufferp buffer)
             (fboundp 'nelisp--buffer-multibyte-p))
        (progn
          (require 'emacs-fileio-builtins)
          (emacs-fileio-set-visited-file-name-direct filename))
      (setq files--current-file-name filename)
      (files--set-buffer-file-name nil filename)
      filename)))

(defun files--file-name-equal-p (left right)
  "Return non-nil when LEFT and RIGHT name the same expanded file."
  (equal (files--expand-file-name left)
         (files--expand-file-name right)))

(defun files--visited-buffer-for-file (filename)
  "Return a live fallback buffer already visiting FILENAME."
  (files--prune-dead-buffer-state)
  (let ((found nil))
    (if (and (fboundp 'current-buffer) (fboundp 'bufferp)
             (bufferp (current-buffer))
             (fboundp 'nelisp--buffer-multibyte-p))
        (progn
          (require 'emacs-fileio-builtins)
          (when (fboundp 'buffer-list)
            (catch 'found
              (dolist (buffer (buffer-list))
                (let ((visited (emacs-fileio--direct-buffer-file-name buffer)))
                  (when (and (stringp visited)
                             (files--file-name-equal-p visited filename))
                    (setq found buffer)
                    (throw 'found buffer))))))
          found)
      (dolist (cell files--buffer-file-names found)
        (when (and (not found)
                   (cdr cell)
                   (files--file-name-equal-p (cdr cell) filename))
          (setq found (car cell)))))))

(defun files--file-buffer-name (filename)
  "Return the preferred buffer name for FILENAME."
  (if (fboundp 'file-name-nondirectory)
      (file-name-nondirectory filename)
    filename))

(defun files--create-buffer-for-file (filename)
  "Create a fresh buffer for FILENAME when buffer primitives exist."
  (let ((name (files--file-buffer-name filename)))
    (cond
     ((fboundp 'generate-new-buffer)
      (generate-new-buffer name))
     ((fboundp 'get-buffer-create)
      (get-buffer-create name))
     (t nil))))

(defun files--buffer-for-file (filename)
  "Return or create a buffer for FILENAME when buffer primitives exist."
  (or (files--visited-buffer-for-file filename)
      (let ((name (files--file-buffer-name filename)))
        (cond
         ((and (fboundp 'get-buffer)
               (get-buffer name))
          (files--create-buffer-for-file filename))
         ((fboundp 'get-buffer-create)
          (get-buffer-create name))
         (t
          (files--create-buffer-for-file filename))))))

(defun files--string-length (string)
  "Return STRING length, treating nil as the empty string."
  (if string (length string) 0))

(defun files--concat-strings (strings)
  "Return STRINGS concatenated in order."
  (let ((text ""))
    (dolist (string strings)
      (setq text (concat text string)))
    text))

(defun files--clip-point (pos &optional buffer)
  "Clip POS to the fallback buffer's valid point range."
  (let ((min 1)
        (max (1+ (files--string-length
                  (files--buffer-string-value buffer)))))
    (cond
     ((< pos min) min)
     ((> pos max) max)
     (t pos))))

(defun files--position-value (pos)
  "Resolve POS to a plain integer, following a marker if needed."
  (if (and (fboundp 'markerp) (markerp pos))
      (marker-position pos)
    pos))

(defun files--buffer-substring (start end)
  "Return fallback buffer text from START to END using Emacs positions.
START and END may be integers or markers and are order-independent."
  (let* ((from (1- (files--clip-point (files--position-value start))))
         (to (1- (files--clip-point (files--position-value end))))
         (text (files--buffer-string-value)))
    (substring text (min from to) (max from to))))

(defconst files--native-buffer-read-functions
  '(point point-min point-max goto-char char-before char-after
    following-char preceding-char)
  "Buffer read primitives the standalone runtime implements natively.
GNU implements these in C (editfns.c, buffer.c); NeLisp runs them as native
subrs on the current buffer.  A Lisp fallback layered on top only adds call
overhead, so the fallback is skipped while the native subr is in place.")

(defun files--native-buffer-read-subr-p (symbol)
  "Return non-nil when SYMBOL is a native buffer read primitive in place."
  (and files--standalone-runtime-p
       (memq symbol files--native-buffer-read-functions)
       (fboundp symbol)
       (subrp (symbol-function symbol))))

(defun files--install-fallback-function-p (symbol)
  "Return non-nil when fallback SYMBOL should be installed."
  (and (or files--standalone-runtime-p
           (not (fboundp symbol)))
       (not (files--native-buffer-read-subr-p symbol))))

(when (files--install-fallback-function-p 'point-min)
  (defun point-min ()
    "Return the first valid fallback buffer position."
    (if (and files--native-point-min (files--host-buffer-available))
        (files--native-point-min-fn)
      1)))

(when (files--install-fallback-function-p 'point-max)
  (defun point-max ()
    "Return one past the last fallback buffer position."
    (if (and files--native-point-max (files--host-buffer-available))
        (files--native-point-max-fn)
      (1+ (files--string-length (files--buffer-string-value))))))

(when (files--install-fallback-function-p 'point)
  (defun point ()
    "Return fallback point."
    (files--buffer-point-value)))

(when (files--install-fallback-function-p 'goto-char)
  (defun goto-char (position)
    "Set fallback point to POSITION, clipped to the current buffer."
    (files--set-buffer-point-value
     (files--clip-point
      (if (and (fboundp 'markerp) (markerp position))
          (marker-position position)
        position)))))

(when (files--install-fallback-function-p 'buffer-string)
  (defun buffer-string ()
  "Return the accessible current buffer contents, with properties."
  (let* ((buffer (and (fboundp 'emacs-buffer--property-current-buffer)
                      (emacs-buffer--property-current-buffer)))
         (start (point-min))
         (end (point-max))
         (result (if (fboundp 'emacs-buffer--native-buffer-substring)
                     (emacs-buffer--native-buffer-substring start end)
                   (buffer-substring start end))))
    (when (and buffer
               (fboundp 'emacs-buffer--copy-buffer-properties-to-string)
               (stringp result))
      (emacs-buffer--copy-buffer-properties-to-string buffer start end result))
    result)))

(when (files--install-fallback-function-p 'erase-buffer)
  (defun erase-buffer ()
    "Erase the fallback current buffer."
    (let* ((native-edit (and files--native-erase-buffer
                             (files--host-buffer-available-p)))
           (tick-mode (and native-edit (files--buffer-tick-mode-p)))
           (non-empty (and tick-mode (> (buffer-size) 0))))
      (if native-edit
          (funcall files--native-erase-buffer)
        (files--set-buffer-string-value "")
        (files--set-buffer-point-value 1))
      (unless files--native-buffer-modified-p
        (if tick-mode
            ;; Native erase does not advance the tick; record only real erases.
            (when non-empty
              (files--set-buffer-modified-value t))
          ;; Without ticks or a native reader, delegated edits need this
          ;; tracker too. Otherwise `save-buffer' reports "(No changes need
          ;; to be saved)" after real edits (S6.4 usable-progress regression).
          (files--set-buffer-modified-value t))))
    ;; buffer.c: the next text is unrelated, so auto-save must not take it
    ;; for a shrunk buffer.
    (when (boundp 'buffer-saved-size)
      (setq buffer-saved-size 0))
    nil))

(defun files--fallback-insert-strings (strings)
  "Insert STRINGS into the fallback text model."
  (let ((text (files--concat-strings strings)))
    (let* ((buffer-text (files--buffer-string-value))
           (point (files--buffer-point-value))
           (pos (1- (files--clip-point point)))
           (before (substring buffer-text 0 pos))
           (after (substring buffer-text pos)))
      (files--set-buffer-string-value (concat before text after))
      (files--set-buffer-point-value (+ point (length text)))
      (files--set-buffer-modified-value t))))

(defun files--insert-strings (strings)
  "Insert STRINGS using the retained primitive or fallback text model."
  (if (and files--native-insert (files--host-buffer-available-p))
      (progn
        (apply files--native-insert strings)
        (unless (or files--native-buffer-modified-p
                    (files--buffer-tick-mode-p))
          (files--set-buffer-modified-value t)))
    (files--fallback-insert-strings strings)))

(defvar undo-auto--undoably-changed-buffers)
(defvar undo-auto-current-boundary-timer nil)
(defvar undo-auto--last-boundary-cause nil)
(defvar undo-auto--this-command-amalgamating nil)

(defvar files--undo-auto-change-definition nil)
(defvar files--undo-auto-timer-definition nil)
(defvar files--undo-auto-amalgamate-definition nil)

(with-eval-after-load 'simple
  ;; Capture the original functions.  Reloads, aliases and advice must
  ;; continue to run through the public function cells.
  (unless files--undo-auto-change-definition
    (setq files--undo-auto-change-definition
          (symbol-function 'undo-auto--undoable-change)
          files--undo-auto-timer-definition
          (symbol-function 'undo-auto--boundary-ensure-timer)
          files--undo-auto-amalgamate-definition
          (symbol-function 'undo-auto-amalgamate))))

(defun files--note-undoable-change ()
  "insdel.c run_undoable_change: tell simple.el this buffer changed.
Skip the stock handler once the buffer and boundary timer are registered."
  (let ((implementation (symbol-function 'undo-auto--undoable-change)))
    (when (and implementation
               (boundp 'undo-auto--undoably-changed-buffers)
               (or (not (eq implementation files--undo-auto-change-definition))
                   (not (bound-and-true-p undo-auto-current-boundary-timer))
                   (not (memq (current-buffer) undo-auto--undoably-changed-buffers))
                   (not (eq (symbol-function 'undo-auto--boundary-ensure-timer)
                            files--undo-auto-timer-definition))))
      (condition-case nil (undo-auto--undoable-change) (error nil)))))

(defvar files--undo-boundary-point nil
  "Buffer and point at the last `undo-boundary' outside a command.")

;; With values: a bare declaration would join the lexical environment of every
;; later closure in this file, and preparing each of them walks that list.
(defvar undo-inhibit-record-point nil)
(defvar emacs-command-loop--undo-point nil)
(defsubst files--undo-point-context ()
  "Buffer and point that undo.c record_point would record, or nil.
That is the start of the current command, or the last `undo-boundary'."
  (and (not undo-inhibit-record-point)
       (or emacs-command-loop--undo-point files--undo-boundary-point)))

(defun files--record-edit (beg end deleted point-before unmodified markers)
  "Record the successful edit of BEG..END in the current undo list.
DELETED is the captured text and MARKERS its undo adjustments for deletion.
When DELETED is nil, extend an adjacent insertion or record a new one."
  (when (and (< beg end) (not (eq buffer-undo-list t)))
    (files--note-undoable-change)
    ;; Do not let one buffer's history become another buffer's default.
    (let ((redirect (and (bound-and-true-p nelisp--native-variable-aliases)
                         (nelisp--env-globals-op 'variable-entry-slot 'buffer-undo-list 5))))
      (unless (if (vectorp redirect)
                  ;; This is the same cell map as `local-variable-p' reads.
                  ;; Write through the special below so dynamic bindings still
                  ;; select their own cell.
                  (assq (current-buffer) (aref redirect 1))
                (local-variable-p 'buffer-undo-list))
        (make-local-variable 'buffer-undo-list)))
    (let* ((boundary (or (not (consp buffer-undo-list))
                         (null (car buffer-undo-list))))
           (context (and boundary (files--undo-point-context))))
      (when unmodified
        (setq buffer-undo-list
              (cons (cons t (if (fboundp 'visited-file-modtime)
                                (visited-file-modtime)
                              0))
                    buffer-undo-list)))
      (when (and boundary context (eq (car context) (current-buffer))
                 (/= (cdr context) beg))
        (push (cdr context) buffer-undo-list)))
    (if deleted
        (progn
          (dolist (marker markers) (push marker buffer-undo-list))
          (push (cons deleted (if (= point-before end) (- beg) beg))
                buffer-undo-list))
      (let ((head (and (consp buffer-undo-list) (car buffer-undo-list))))
        (if (and (consp head) (integerp (car head))
                 (integerp (cdr head)) (= (cdr head) beg))
            (setcdr head end)
          (push (cons beg end) buffer-undo-list))))))

(defun files--record-insert (beg end unmodified)
  "Record insertion from BEG to END, preserving UNMODIFIED state for undo."
  (when (and (< beg end) (not (eq buffer-undo-list t)))
    (files--record-edit beg end nil nil unmodified nil)))

;; undo.c record_delete.  Callers capture STRING (with properties), the
;; point and the modified state before the deletion and call this after it
;; succeeded: GNU records inside del_range only once the read-only checks and
;; `before-change-functions' have passed, so a refused deletion records
;; nothing.
(defun files--deletion-marker-adjustments (from to)
  "Return GNU's (MARKER . ADJUSTMENT) records for markers in FROM..TO."
  (when (fboundp 'nelisp-buffer--deletion-marker-adjustments)
    (let ((buffer (nelisp-buffer--ambient nil)))
      (when buffer
        (nelisp-buffer--deletion-marker-adjustments buffer from to)))))

(defun files--record-delete (beg string point-before unmodified markers)
  "Record deletion of STRING from BEG, as undo.c record_delete does.
POINT-BEFORE is point before the deletion; MARKERS are the marker
adjustment records captured before it."
  (let ((count (length string)))
    (when (and (> count 0) (not (eq buffer-undo-list t)))
      (files--record-edit beg (+ beg count) string point-before
                          unmodified markers))))

(defun files--insert-recorded-string (string)
  "Insert STRING and record it when the undo record is one cons.
That takes a modified buffer and a local list whose head is not a boundary.
Return nil, with nothing done, when another case applies."
  (when (and (eq files--native-insert 'emacs-buffer-builtins--insert-wrapper)
             (car-safe buffer-undo-list)
             (emacs-buffer-builtins--quiet-edit-p)
             (null (gethash string nelisp--tp-string-properties))
             (files--buffer-modified-value)
             (local-variable-p 'buffer-undo-list))
    (unless (= (length string) 0)
      (let ((beg (point))
            (end nil)
            (head nil))
        (emacs-buffer--native-insert string)
        (setq end (point))
        (files--note-undoable-change)
        ;; As `files--record-insert': extend an adjacent insertion.
        (setq head (car buffer-undo-list))
        (if (and (consp head) (integerp (car head))
                 (integerp (cdr head)) (= (cdr head) beg))
            (setcdr head end)
          (setq buffer-undo-list
                (cons (cons beg end) buffer-undo-list)))))
    t))

(defun files--insert-checked (strings)
  "`insert' of STRINGS when the plain native insertion does not apply.
Apart from `insert', so that its variables do not enlarge the frame that
every plain insertion sets up."
  (let ((first (car strings)))
    (cond
     ;; Change hooks, undo or intervals, and nothing unusual: the short path.
     ((and (null (cdr strings)) (stringp first)
           (eq files--native-insert 'emacs-buffer-builtins--insert-wrapper)
           (emacs-buffer-builtins--short-insert first))
      nil)
     ((and (null (cdr strings)) (stringp first) (consp buffer-undo-list)
           (files--insert-recorded-string first))
      nil)
     ((or (not (boundp 'buffer-undo-list)) (eq buffer-undo-list t))
      (files--insert-strings strings))
     (t
      (let ((beg (point))
            (unmodified (not (files--buffer-modified-value)))
            (cleared (and (null (cdr strings)) (stringp first)
                          (not nelisp--tp-inherit)
                          (null (gethash first nelisp--tp-string-properties))
                          (fboundp 'emacs-buffer-builtins--insert-cleared)
                          (emacs-buffer-builtins--insert-cleared (point)))))
        ;; Earlier arguments can be inserted before a later one signals.
        (unwind-protect
            (files--insert-strings strings)
          (files--record-insert beg (point) unmodified)
          (when (and cleared (> (point) beg))
            (emacs-buffer-builtins--record-cleared cleared beg (point)))))))))

(when (files--install-fallback-function-p 'insert)
  (defun insert (&rest strings)
    "Insert any number of strings and characters at point."
    (let ((first (car strings)))
      (cond
       ;; insdel.c insert_from_string: nothing to insert, nothing happens.
       ((and (null (cdr strings)) (equal first "")) nil)
       ((and (null (cdr strings)) (stringp first)
             (eq files--native-insert 'emacs-buffer-builtins--insert-wrapper)
             (null (gethash first nelisp--tp-string-properties))
             (emacs-buffer-builtins--edit nil nil first))
        nil)
       ((and (null (cdr strings)) (stringp first)
               (eq files--native-insert 'emacs-buffer-builtins--insert-wrapper)
               (emacs-buffer-builtins--plain-edit-p)
               (null (gethash first nelisp--tp-string-properties)))
          ;; The native buffer maintains its own tick and modified state.
        (unless (= (length first) 0)
          (emacs-buffer--native-insert first)))
       (t (files--insert-checked strings))))
      nil))

(when (files--install-fallback-function-p 'buffer-modified-p)
  (defun buffer-modified-p (&rest arguments)
    "Return BUFFER's fallback modified flag, defaulting to the current buffer."
    (when (> (length arguments) 1)
      (signal 'wrong-number-of-arguments
              (list 'buffer-modified-p (length arguments))))
    (let* ((buffer (car arguments))
           (current (and (not buffer) files--buffer-initial-tick
                         (not files--native-buffer-modified-p)
                         (eq (symbol-function 'buffer-modified-tick)
                             'emacs-buffer-builtins-bridge-buffer-modified-tick)
                         emacs-buffer-builtins--native-buffer-modified-tick
                         (current-buffer))))
      (if (not (and current (nelisp-buffer-p current)))
          (files--buffer-modified-value buffer)
        ;; Slot 7 of the sidecar record is its base buffer, slot 9 the tick
        ;; delta of property changes; the struct accessors cost over 1 us.
        (let ((ext (gethash current emacs-buffer--state)))
          (if (and ext (aref ext 7))
              (files--buffer-modified-value buffer)
            (let ((tick (+ 1 (nelisp-buffer-tick current)
                           (if ext (aref ext 9) 0))))
              (and (< (or (cdr (assq current files--buffer-save-ticks))
                          files--buffer-initial-tick)
                      tick)
                   (if files--auto-save-recorded
                       (files--modified-kind current tick)
                     t)))))))))

(defun files--lock-for-modified (flag)
  "Lock or unlock the visited file when the modified flag becomes FLAG.
This is GNU buffer.c's `restore_buffer_modified_p'."
  (when (and (not inhibit-modification-hooks)
             (bound-and-true-p buffer-file-truename)
             buffer-file-name
             (not (eq (and flag t) (and (buffer-modified-p) t))))
    (if flag
        (lock-file buffer-file-truename)
      (unlock-file buffer-file-truename))))

(when (files--install-fallback-function-p 'set-buffer-modified-p)
  (defun set-buffer-modified-p (flag)
    "Set the fallback modified flag to FLAG."
    (files--lock-for-modified flag)
    (files--set-buffer-modified-value flag)
    nil))

(when (files--install-fallback-function-p 'restore-buffer-modified-p)
  (defun restore-buffer-modified-p (&rest arguments)
    "Restore the fallback modified flag to FLAG without modification hooks."
    (unless (= (length arguments) 1)
      (signal 'wrong-number-of-arguments
              (list 'restore-buffer-modified-p (length arguments))))
    (let ((flag (car arguments)))
      (files--lock-for-modified flag)
      (files--set-buffer-modified-value flag)
      flag))
  (put 'restore-buffer-modified-p 'emacs-stub-bulk nil))

(defun files--read-range-linux (path from size)
  "Return up to SIZE bytes of PATH at offset FROM.
Return nil when PATH cannot be opened or no buffer can be had; a failed
read signals GNU's \"Read error\"."
  (let ((fd (nelisp--syscall-path-int 2 path #o2000000)) (buffer -1) (done 0) (got 1))
    (when (>= fd 0)
      (unwind-protect
          (when (> (setq buffer (syscall-direct 9 0 size 3 34 -1 0)) 0)
            (while (and (> got 0) (< done size))
              (setq got (syscall-direct 17 fd (+ buffer done) (- size done) (+ from done) 0 0))
              (cond ((> got 0) (setq done (+ done got)))
                    ((= got -4) (setq got 1)))) ; EINTR: read again
            (when (< got 0)
              (signal (if (= got -13) (quote permission-denied) (quote file-error))
                      (list "Read error"
                            (cond ((= got -13) "Permission denied")
                                  ((= got -21) "Is a directory")
                                  (t "Input/output error"))
                            path)))
            (ptr-read-bytes buffer done))
        (when (> buffer 0) (syscall-direct 11 buffer size 0 0 0 0))
        (syscall-direct 3 fd 0 0 0 0 0)))))

(defun files--read-whole-linux (path size)
  "Read PATH to EOF as unibyte bytes, using SIZE as an allocation estimate."
  (let ((fd (nelisp--syscall-path-int 2 path #o2000000))
        (capacity (if (or (< size 4096) (> size 17179869184)) 4096 (1+ size)))
        (buffer -1) (done 0) (got 1))
    (when (>= fd 0)
      (unwind-protect
          (progn
            (setq buffer (syscall-direct 9 0 (1+ capacity) 3 34 -1 0))
            (unless (> buffer 0) (signal 'memory-full nil))
            (while (> got 0)
              ;; Reserve a byte to distinguish EOF at capacity from a
              ;; growing file before growing its mapping.
              (setq got (syscall-direct 0 fd (+ buffer done) (max 1 (- capacity done)) 0 0 0))
              (cond ((> got 0)
                     (setq done (+ done got))
                     (when (> done capacity)
                       (let* ((next (* capacity 2))
                              (grown (syscall-direct 25 buffer (1+ capacity) (1+ next) 1 0 0)))
                         (when (< grown 0) (signal 'memory-full nil))
                         (setq buffer grown capacity next))))
                    ((= got -4) (setq got 1))))
            (when (< got 0)
              ;; Match the read-error mapping of the general RDF reader.
              (signal (if (= got -13) 'permission-denied 'file-error)
                      (list "Read error"
                            (or (cdr (assq got '((-1 . "Operation not permitted")
                                                 (-6 . "No such device or address")
                                                 (-9 . "Bad file descriptor")
                                                 (-11 . "Resource temporarily unavailable")
                                                 (-12 . "Cannot allocate memory")
                                                 (-13 . "Permission denied")
                                                 (-19 . "No such device")
                                                 (-21 . "Is a directory")
                                                 (-22 . "Invalid argument")
                                                 (-107 . "Transport endpoint is not connected")
                                                 (-116 . "Stale file handle"))))
                                "Input/output error")
                            path)))
            (ptr-read-bytes buffer done))
        (when (> buffer 0) (syscall-direct 11 buffer (1+ capacity) 0 0 0 0))
        (syscall-direct 3 fd 0 0 0 0 0)))))

(defun files--read-range-windows (path from size)
  "Return up to SIZE bytes of PATH at offset FROM, or nil on failure."
  (let* ((name (nelisp-native-windows-wide (string-replace "/" "\\" path)))
         ;; GENERIC_READ, share all, OPEN_EXISTING.
         (handle (unwind-protect
                     (nl-ffi-call "CreateFileW" name #x80000000 7 0 3 128 0)
                   (nelisp-native-windows-free name)))
         (buffer nil) (done 0) (got 1))
    (when (and (integerp handle) (> handle 0) (/= handle #xffffffff))
      (unwind-protect
          (progn
            (setq buffer (nelisp-native-windows-buffer (+ size 8)))
            (when (/= 0 (nl-ffi-call "SetFilePointerEx" handle from 0 0))
              (while (and (integerp got) (> got 0) (< done size))
                (setq got (and (/= 0 (nl-ffi-call "ReadFile" handle (+ buffer 8 done)
                                                  (- size done) buffer 0))
                               (ptr-read-u32 buffer 0)))
                (when got (setq done (+ done got))))
              (and got (ptr-read-bytes (+ buffer 8) done))))
        (when buffer (nelisp-native-windows-free buffer))
        (nl-ffi-call "CloseHandle" handle)))))

(defun files--read-file-range (filename from to)
  "Return the bytes of FILENAME from offset FROM to TO, nil for its end.
Read only that part where the system allows it: a part of a large file
must not cost as much as the file."
  (let* ((mode (files--stat-field filename files--stat-off-mode))
         ;; A device or a pipe has no size: with TO read only that much,
         ;; since /dev/zero has no end at all.
         (size (cond ((null mode) nil)
                     ((= (logand mode #o170000) #o100000)
                      (nelisp--syscall-stat-field filename files--stat-off-size))
                     ((/= (logand mode #o170000) #o040000) to)))
         (reader (cond ((not (and size (fboundp 'ptr-read-bytes))) nil)
                       ((eq system-type 'windows-nt)
                        (and (fboundp 'nelisp-native-windows-wide) #'files--read-range-windows))
                       ((and (eq system-type 'gnu/linux) (fboundp 'syscall-direct)
                             (string-prefix-p "x86_64" system-configuration))
                        #'files--read-range-linux)))
         (text nil))
    ;; Files of /proc have the size zero; read those as a whole.
    (when (and reader (> size 0))
      (let ((from (min from size)) (to (min (or to size) size)))
        (setq text (if (>= from to) ""
                     (funcall reader filename from (- to from))))))
    (or text
        (let ((all (files--read-file-text filename t)))
          (when all
            (let* ((size (length all)) (from (min from size)))
              (substring all from (max from (min (or to size) size)))))))))

(defun files--read-file-text (filename &optional raw)
  "Return FILENAME contents, or nil when no reader exists.
With RAW, return the on-disk bytes as a unibyte string."
  (cond
   ;; RDF counts UTF-8 characters before coercing its result to bytes.
   ;; Above the direct reader's measured setup crossover (8 KiB), read
   ;; raw contents into a canonical unibyte string in one pass.
   ((and raw (eq system-type 'gnu/linux)
         (string-prefix-p "x86_64" system-configuration)
         (fboundp 'syscall-direct)
         (fboundp 'ptr-read-bytes)
         (fboundp 'nelisp--syscall-stat-field)
         (let* ((expanded (files--expand-file-name filename))
                (size (nelisp--syscall-stat-field expanded files--stat-off-size)))
           (and (integerp size) (>= size 8192)
                (files--read-whole-linux expanded size)))))
   ((fboundp 'nelisp--syscall-read-file)
    (nelisp--syscall-read-file filename raw))
   ((and files--native-insert-file-contents files--native-buffer-string)
    (with-temp-buffer
      (funcall files--native-insert-file-contents filename)
      (funcall files--native-buffer-string)))
   (t nil)))

(defun files--unix-coding (coding)
  "Return CODING with LF line ends.
The file functions convert the line ends themselves."
  (if (eql (coding-system-eol-type coding) 0)
      coding
    (files--coding-with-eol (coding-system-base coding) 'unix)))

;; What `insert-file-contents' asks about the bytes of a file, found in one
;; pass: (FLAGS+64*(HIGH+1) . BAD).  FLAGS: 1 CR LF, 2 LF without a CR
;; before it, 4 CR, 8 NUL, 16 ESC, SO or SI, 32 an encoded surrogate.  HIGH is
;; the offset of the first byte >= 128, or -1; BAD that of the first byte
;; which is not UTF-8, or -1.
(defun files--scan-bytes (bytes)
  (or (and (fboundp 'nelisp--scan-file-bytes) (nelisp--scan-file-bytes bytes))
      (files--scan-bytes-by-search bytes)))

(defun files--scan-bytes-by-search (bytes)
  "Return the facts of `files--scan-bytes' about BYTES, one search each."
  (let ((high (string-match-p "[^[:ascii:]]" bytes)))
    (cons
     (+ (if (string-search "\r\n" bytes) 1 0)
        (if (string-match-p "\\(?:\\`\\|[^\r]\\)\n" bytes) 2 0)
        (if (string-search "\r" bytes) 4 0)
        (if (string-search "\0" bytes) 8 0)
        (if (or (string-search "\e" bytes) (string-search "\016" bytes)
                (string-search "\017" bytes))
            16 0)
        (if (and (string-search "\355" bytes)
                 (string-match-p "\355[\240-\277]" bytes))
            32 0)
        (* 64 (1+ (or high -1))))
     ;; The caller asks only whether the text without a cut last character is
     ;; valid, so BAD is no finer than that.
     (if (or (null high) (files--utf-8-p bytes)) -1
       (let ((whole (files--without-cut-character bytes)))
         (if (files--utf-8-p whole) (length whole) 0))))))

(defun files--facts-eol (facts)
  "Return what `files--detect-eol' says of the bytes FACTS describe."
  (let ((flags (car facts)))
    (cond ((/= (logand flags 2) 0) 'unix)
          ((/= (logand flags 1) 0) 'dos)
          ((/= (logand flags 4) 0) 'mac))))

(defun files--excerpt (text)
  "Return the first 1K and the last 3K of TEXT, where cookies may be."
  (if (<= (length text) 4096) text
    ;; A negative index costs a walk over the whole text and back.
    (concat (substring text 0 1024)
            (substring text (- (length text) 3072)))))

(defun files--auto-coding (filename text)
  "Return the coding system that a cookie or the name asks for, or nil."
  (when (bound-and-true-p set-auto-coding-function)
    (let* ((excerpt
            ;; A long text which says "coding" in neither its head nor its
            ;; tail has no cookie.  Multibyte text is searched whole first:
            ;; taking its end walks all of it.
            (if (<= (length text) 4096) text
              (and (or (not (multibyte-string-p text))
                       (string-search "coding" text))
                   (let ((ends (files--excerpt text)))
                     (and (string-search "coding" ends) ends)))))
           (coding
            (if (and (fboundp 'auto-coding-alist-lookup)
                     (not (and excerpt
                               (let ((lower (downcase excerpt)))
                                 (or (string-search "coding" lower)
                                     (string-search "charset" lower)
                                     (string-search "unibyte" lower)
                                     (string-prefix-p "babyl" lower)))))
                     (not (let ((tail (bound-and-true-p
                                       auto-coding-regexp-alist))
                                (found nil))
                            (while (and tail (not found))
                              (setq found (string-match-p (caar tail) text)
                                    tail (cdr tail)))
                            found)))
                ;; Nothing in the text names a coding system.  Opening an
                ;; ordinary file need not pay for a temporary buffer.
                (auto-coding-alist-lookup filename)
              (with-temp-buffer
                (insert excerpt)
                (goto-char (point-min))
                (funcall set-auto-coding-function
                         filename (buffer-size))))))
      (and coding (coding-system-p coding) coding))))

(defun files--file-read-coding (filename text)
  "Return the coding system FILENAME with contents TEXT asks for, or nil.
A coding cookie comes before `file-coding-system-alist', as in fileio.c."
  (or (files--auto-coding filename text)
      (let ((coding (and (fboundp 'find-operation-coding-system)
                         (car (find-operation-coding-system
                               'insert-file-contents filename)))))
        (and coding (coding-system-p coding) coding))))

(defconst files--utf-8-bom (unibyte-string #xef #xbb #xbf))

(defun files--utf-8-p (bytes)
  "Return non-nil if BYTES is valid UTF-8."
  (if (fboundp 'nelisp--load-external-utf8-p)
      (nelisp--load-external-utf8-p bytes)
    ;; A raw byte takes two bytes in the multibyte representation.
    (= (string-bytes (decode-coding-string bytes 'utf-8-unix))
       (length bytes))))

(defun files--utf-8-text (bytes)
  "Return the valid UTF-8 in BYTES, a string the caller alone holds, as text.
BYTES itself may become that text."
  (if (fboundp 'nelisp--string-multibyte-in-place)
      (nelisp--string-multibyte-in-place bytes)
    (decode-coding-string bytes 'utf-8-unix)))

(defun files--japanese-p ()
  "Return non-nil if legacy text is likely to be Japanese here."
  (or (equal (bound-and-true-p current-language-environment) "Japanese")
      (if (eq system-type 'windows-nt)
          (and (fboundp 'emacs-process-windows--call)
               (eql 932 (ignore-errors
                          (emacs-process-windows--call "GetACP"))))
        (let ((locale nil))
          (dolist (name '("LC_ALL" "LC_CTYPE" "LANG"))
            (let ((value (getenv name)))
              (unless (or locale (null value) (equal value ""))
                (setq locale value))))
          (and locale (string-prefix-p "ja" locale))))))

(defun files--euc-jp-kind (bytes)
  "Classify BYTES as EUC-JP: nil if invalid, `kana' with full-width kana."
  (let ((i 0) (n (length bytes)) (kind t))
    (while (and kind (< i n))
      (let* ((b (aref bytes i))
             (width (cond ((< b #x80) 1) ((= b #x8f) 3)
                          ((or (= b #x8e) (<= #xa1 b #xfe)) 2)))
             (k 1))
        (if (or (null width) (> (+ i width) n))
            (setq kind nil)
          (while (and kind (< k width))
            (unless (<= #xa1 (aref bytes (+ i k)) #xfe) (setq kind nil))
            (setq k (1+ k)))
          (when (and kind (memq b '(#xa4 #xa5))) (setq kind 'kana))
          (setq i (+ i width)))))
    kind))

(defun files--sjis-p (bytes)
  "Return non-nil if BYTES is well-formed Shift-JIS."
  (let ((i 0) (n (length bytes)) (ok t))
    (while (and ok (< i n))
      (let ((b (aref bytes i)))
        (cond
         ((or (< b #x80) (<= #xa1 b #xdf)) (setq i (1+ i)))
         ((and (or (<= #x81 b #x9f) (<= #xe0 b #xfc)) (< (1+ i) n)
               (let ((trail (aref bytes (1+ i))))
                 (and (<= #x40 trail #xfc) (/= trail #x7f))))
          (setq i (+ i 2)))
         (t (setq ok nil)))))
    ok))

(defun files--japanese-guess (bytes)
  "Return the Japanese coding system that BYTES look written in, or nil.
GNU sets the Japanese language environment from the locale when it starts,
which puts these coding systems first.  This is for a Japanese locale (or
Windows code page) where nothing has set the language environment."
  (and (not (equal (bound-and-true-p current-language-environment) "Japanese"))
       (files--japanese-p)
       (not (files--utf-8-p bytes))
       (not (string-search "\0" bytes))
       (let ((euc (files--euc-jp-kind bytes)))
         (cond
          ((and euc (or (eq euc 'kana) (not (files--sjis-p bytes))))
           'japanese-iso-8bit)
          ((files--sjis-p bytes) 'japanese-cp932)))))

(defun files--detect-coding (bytes asked)
  "Return the coding system to decode BYTES read from a file with.
ASKED is the one that the caller, a cookie or the name of the file asks for,
or nil.  This does what coding.c `detect_coding' does for ASKED, or for
`undecided'; the text may go on after BYTES."
  (or (and (or (null asked) (eq (coding-system-type asked) 'undecided))
           (let ((guess (files--japanese-guess bytes)))
             (and guess
                  (files--coding-with-eol guess (files--coding-eol asked)))))
      (emacs-cc-coding-6--detect-for-decoding bytes (or asked 'undecided) t)))

(defun files--without-cut-character (bytes)
  "Return BYTES without an incomplete UTF-8 sequence at their end."
  (let* ((size (length bytes)) (index (1- size)))
    (while (and (> index 0) (> index (- size 4)) (= (logand (aref bytes index) #xc0) #x80))
      (setq index (1- index)))
    (if (and (>= index 0)
             (< (- size index) (let ((lead (aref bytes index)))
                                 (cond ((< lead #xc2) 1) ((< lead #xe0) 2)
                                       ((< lead #xf0) 3) ((< lead #xf5) 4) (t 1)))))
        (substring bytes 0 index)
      bytes)))

(defun files--utf-8-first-p ()
  "Return non-nil if detection takes valid UTF-8 for UTF-8.
That is so when no other coding system for bytes above 127 comes before it in
`coding-system-priority-list'."
  (let ((tail emacs-cc-coding--priorities))
    ;; Neither 7-bit ISO-2022 nor UTF-8 with a signature is found in it.
    (while (memq (car tail) '(0 1 4 8)) (setq tail (cdr tail)))
    (memq (car tail) '(6 7))))

(defvar emacs-cc-coding-5--more)

(defun files--encode-file-text (text coding &optional force)
  "Encode TEXT for a file with CODING, except line ends.
FORCE means the caller named CODING (`coding-system-for-write'): characters it
lacks are replaced; otherwise `files--resolve-write-coding' chose one that fits.
Raw-byte characters (the eight-bit chars an invalid UTF-8 byte decodes to)
must be written back as the single byte they stand for; `string-as-unibyte'
does that, and the test first avoids the copy for text without any."
  (let ((base (coding-system-base coding))
        (emacs-cc-coding-5--more t))
    (cond
     ;; Not even a signature is written for no text.
     ((equal text "") text)
     ;; Emacs's internal form is what the writer stores for a multibyte string.
     ((memq base '(utf-8-emacs emacs-internal))
      (if (files--needs-unibyte-p text) (string-as-unibyte text) text))
     ((memq base '(utf-8-with-signature utf-8-auto))
      (if (multibyte-string-p text)
          ;; U+FEFF encodes as the three BOM bytes.
          (let ((signed (concat (string #xfeff) text)))
            (if (files--needs-unibyte-p signed) (string-as-unibyte signed) signed))
        (concat files--utf-8-bom text)))
     ((memq base '(raw-text no-conversion))
      (if (multibyte-string-p text) (string-as-unibyte text) text))
     ((or (memq base '(utf-8 undecided prefer-utf-8))
          (and (eq base 'us-ascii) (not force)))
      (if (files--needs-unibyte-p text) (string-as-unibyte text) text))
     ;; Bytes in a unibyte string are written as they are.
     ((and (not force) (not (multibyte-string-p text))
           (string-match-p "[^[:ascii:]]" text))
      text)
     (t
      (encode-coding-string text (files--unix-coding coding))))))

(defun files--read-eol (text coding filename &optional nul-checked facts)
  "Return the end-of-line type for decoding TEXT read from FILENAME.
The value is `unix', `dos', `mac', or nil when TEXT has no line end.
CODING is the coding system that decides, or nil.  GNU coding.c: a coding
system with a line-end suffix fixes the type; a binary file (NUL byte) and
`inhibit-eol-conversion' keep the line ends; otherwise they are detected.
A bare LF as the first line end (the usual case) settles it at once.
NUL-CHECKED non-nil says the caller has looked for a NUL byte already.
FACTS, if given, are those of `files--scan-bytes' about TEXT."
  (cond
   ((bound-and-true-p inhibit-eol-conversion) nil)
   ((and coding (symbolp coding) (files--coding-eol coding)))
   (t
    (let ((detected (if facts (files--facts-eol facts)
                      (files--detect-eol text))))
      (if (not (memq detected '(dos mac)))
          detected
        ;; A CR is there: a cookie or `file-coding-system-alist' may fix the
        ;; type, and a binary file keeps its CRs.
        (let* ((asked (or coding (files--file-read-coding filename text)))
               (fixed (and asked (symbolp asked) (files--coding-eol asked))))
          (cond
           (fixed)
           ((and (or (not asked)
                     (memq (coding-system-base asked) '(undecided prefer-utf-8)))
                 (not nul-checked)
                 (not (bound-and-true-p inhibit-null-byte-detection))
                 (if facts (/= (logand (car facts) 8) 0)
                   (string-search "\0" text)))
            'unix)
           (t detected))))))))

(defun files--note-saved-size ()
  "Record the size of the text just read from or written to the visited file."
  (when (boundp 'buffer-saved-size)
    (setq buffer-saved-size (save-restriction (widen) (buffer-size)))))

(defun files--visit-file-direct (filename)
  "Make the current buffer visit FILENAME as fileio.c's VISIT argument does.
GNU's `insert-file-contents' only records the file name and modification
time here; it does not run the Lisp `set-visited-file-name' (buffer
renaming, local-variable resets and hooks), which callers such as
`find-file-noselect-1' already arrange themselves."
  (if (fboundp 'emacs-fileio-set-visited-file-name-direct)
      (progn
        (emacs-fileio-set-visited-file-name-direct filename)
        (when (fboundp 'set-visited-file-modtime)
          (ignore-errors (set-visited-file-modtime))))
    (set-visited-file-name filename)))

;;; End-of-line detection and conversion (GNU coding.c detect_eol, decode_eol).

(defun files--detect-eol (text)
  "Return the line-end type of TEXT as GNU's `detect_eol' sees it.
The value is `dos', `mac', `unix' (LF seen, or LF mixed with other kinds)
or nil when TEXT has no line end at all.  When the first LF is a bare one,
the normal case, only the first line is read.  Otherwise scan later LF
positions directly, avoiding a regexp scan of all-CRLF files."
  (let ((lf (string-search "\n" text)))
    (cond
     ((and lf (or (= lf 0) (/= (aref text (1- lf)) ?\r))) 'unix)
     ((and (null lf) (not (string-search "\r" text))) nil)
     ((and lf
           (let ((pos (string-search "\n" text (1+ lf)))
                 bare)
             (while (and pos (not bare))
               (unless (= (aref text (1- pos)) ?\r)
                 (setq bare t))
               (unless bare
                 (setq pos (string-search "\n" text (1+ pos)))))
             bare))
      'unix)
     (lf 'dos)
     (t 'mac))))

;; For the coding functions, which see the same line ends.
(defalias 'files-detect-eol #'files--detect-eol)

(defun files--replace-literal (from to text)
  "Replace every FROM in TEXT with TO.
`string-replace' is the fast path.  A string holding raw-byte characters
can make its char offsets disagree with `substring'; the regexp replacer
copes with those, so it takes over instead of failing the whole file."
  (condition-case nil
      (string-replace from to text)
    (args-out-of-range
     (replace-regexp-in-string (regexp-quote from) to text t t))))

(defun files--eol-decode (text eol)
  "Convert the EOL line ends of TEXT to LF the way a decoder does."
  (cond ((eq eol 'dos) (if (string-search "\r\n" text)
                           (files--replace-literal "\r\n" "\n" text)
                         text))
        ((eq eol 'mac) (files--replace-literal "\r" "\n" text))
        (t text)))

(defun files--eol-encode (text eol)
  "Convert the LF line ends of TEXT to EOL the way an encoder does."
  (cond ((not (memq eol '(dos mac))) text)
        ((not (string-search "\n" text)) text)
        (t (files--replace-literal "\n" (if (eq eol 'dos) "\r\n" "\r") text))))

(defun files--coding-eol (coding)
  "Return `unix', `dos' or `mac' when CODING fixes its line-end type, else nil."
  (let ((type (and coding (symbolp coding) (coding-system-eol-type coding))))
    (and (integerp type) (aref [unix dos mac] type))))

(defun files--coding-with-eol (coding eol)
  "Return CODING with the suffix for EOL (a symbol, or nil for none).
A CODING that already has a suffix, or a nil EOL, is returned unchanged."
  (let ((type (and eol (symbolp coding) (coding-system-eol-type coding))))
    (if (vectorp type)
        (aref type (pcase eol ('dos 1) ('mac 2) (_ 0)))
      coding)))


;;; REPLACE support (GNU fileio.c keeps the unchanged head and tail).

(defun files--common-prefix-length (a b)
  "Return the number of leading characters the strings A and B share."
  (let ((r (compare-strings a nil nil b nil nil)))
    (if (eq r t) (length a) (1- (abs r)))))

(defun files--common-suffix-length (a b limit)
  "Return how many trailing characters of A and B agree, at most LIMIT.
A bisection: each step compares one half of what is left as a block of
memory and goes on in the half that holds the last difference, so the
whole search reads the text about twice."
  (cond
   ;; Nothing is left open (the texts are equal): no `substring', which counts characters.
   ((= limit 0) 0)
   ((not (eq (multibyte-string-p a) (multibyte-string-p b)))
      (let ((la (length a)) (lb (length b)) (lo 0))
        (while (< lo limit)
          (let ((mid (/ (+ lo limit 1) 2)))
            (if (eq t (compare-strings a (- la mid) (- la lo)
                                       b (- lb mid) (- lb lo)))
                (setq lo mid)
              (setq limit (1- mid)))))
        lo))
   (t
    (setq a (substring a (- (length a) limit))
          b (substring b (- (length b) limit)))
    ;; A and B are the parts still open, both LIMIT characters long.
    (let ((found 0))
      (while (> limit 0)
        (if (string= a b)
            (setq found (+ found limit) limit 0)
          (let* ((half (/ limit 2))
                 (ta (substring a (- limit half)))
                 (tb (substring b (- limit half))))
            (cond ((= half 0) (setq limit 0))
                  ((string= ta tb)
                   (setq found (+ found half) limit (- limit half)
                         a (substring a 0 limit) b (substring b 0 limit)))
                  (t (setq a ta b tb limit half))))))
      found))))

;; Raw-byte characters (the eight-bit chars an invalid UTF-8 byte decodes to)
;; must be written back as the single byte they stand for.  `string-as-unibyte'
;; does that; on text without such characters it is a native scan and a copy.
(defun files--needs-unibyte-p (text)
  "Return non-nil when TEXT must go through `string-as-unibyte' to be written."
  (and (multibyte-string-p text)
       (/= (string-bytes text) (length text))))

(defun files--inserted-chars (value)
  "Return VALUE, a count of characters after point, or signal as fileio.c does."
  (unless (and (integerp value) (<= 0 value) (<= value (- (point-max) (point))))
    (signal 'wrong-type-argument (list 'inserted-chars value)))
  value)

(defun files--decode-inserted (start length visit replace)
  "Run the file format decoding and `after-insert-file-functions' (fileio.c).
START is the position of the LENGTH characters just inserted.  With REPLACE
the whole accessible buffer is decoded.  Return the new count."
  (if (not (or (and (fboundp 'format-decode) (bound-and-true-p format-alist))
               (bound-and-true-p after-insert-file-functions)))
      length
    (let ((opoint (point))
          (tick (buffer-chars-modified-tick)))
      (goto-char (if replace (point-min) start))
      (when (fboundp 'format-decode)
        (let ((inhibit-modification-hooks t)
              (inhibit-point-motion-hooks t)
              (undo buffer-undo-list))
          (setq buffer-undo-list t)
          (unwind-protect
              (setq length (files--inserted-chars
                            (format-decode nil length visit)))
            (setq buffer-undo-list undo))))
      (dolist (function (bound-and-true-p after-insert-file-functions))
        (let ((value (funcall function length)))
          (when value
            (setq length (files--inserted-chars value)))))
      (when (and replace (= tick (buffer-chars-modified-tick)))
        (goto-char opoint))
      length)))

(defun files--read-non-regular (filename visit beg end replace)
  "The bytes of FILENAME, a device or pipe, up to END (fileio.c).
Such a file has no size, so reading it whole would not end."
  (when (or visit (and replace (not (eq replace 'if-regular))))
    (signal 'file-error (list "not a regular file" filename)))
  (when beg
    (signal 'file-error
            (list "can use a start position only in a regular file" filename)))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion)
          (default-directory "/"))
      (if end
          (call-process "head" nil t nil "-c"
                        (number-to-string (truncate end)) filename)
        (call-process "cat" nil t nil filename)))
    (buffer-string)))

(defun files--insert-file-contents-1 (filename visit beg end replace)
  "Insert FILENAME for `insert-file-contents' when no handler applies."
  ;; insert-fileio.c: readability, the offsets, and a start position in
  ;; something other than a regular file.  A visit keeps its own order.
  (when (and (not visit) (fboundp 'nelisp--insert-file-contents-check))
    (nelisp--insert-file-contents-check filename beg end))
  (dolist (offset (list beg end))
    (when (and offset
               (not (and (numberp offset) (>= offset 0)
                         (= offset (truncate offset)))))
      (signal 'wrong-type-argument (list 'file-offset offset))))
  (when (and visit (or beg end))
    (error "Attempt to visit less than an entire file"))
  ;; fileio.c: visiting needs an empty buffer unless REPLACE is given.
  (when (and visit (not replace) (> (buffer-size) 0))
    (error "Cannot do file visiting in a non-empty buffer"))
  (setq filename (files--expand-file-name filename))
  (when (file-directory-p filename)
    (signal 'file-error (list "Read error" "Is a directory" filename)))
  (let* ((irregular (and (file-exists-p filename)
                         (not (file-regular-p filename))))
         (coding (and (boundp 'coding-system-for-read) coding-system-for-read))
         ;; fileio.c: `auto-save-coding' is not a coding system; it asks
         ;; for the format auto-save files are written in.
         (coding (if (eq coding 'auto-save-coding) 'utf-8-emacs-unix coding))
         ;; `undecided' and `prefer-utf-8' detect the coding like no coding
         ;; system at all; their line-end suffix is still honoured.
         (undecided (or (null coding)
                        (memq (coding-system-type coding) '(undecided utf-8))))
         ;; fileio.c `empty_undo_list_p': visiting into an empty buffer with
         ;; no undo history leaves no undo record for the inserted contents.
         (empty-undo (and visit
                          (null (and (boundp 'buffer-undo-list) buffer-undo-list))
                          (= (point-min) (point-max))
                          (= (buffer-size) 0)))
         (text (cond
                (irregular (files--read-non-regular filename visit beg end replace))
                ((or beg end)
                 (files--read-file-range filename (truncate (or beg 0))
                                         (and end (truncate end))))
                (t (files--read-file-text filename t))))
         (pos (point))
         (eol nil)
         (used nil))
    (unless text
      (when visit
        (files--visit-file-direct filename)
        ;; fileio.c leaves a visit of a missing file unmodified.
        (set-buffer-modified-p nil))
      (signal 'file-missing
              (list "Opening input file" "No such file or directory" filename)))
    (cond
     ;; A unibyte buffer reads `raw-text': the line ends are detected even in
     ;; a file with a NUL byte.
     ((not enable-multibyte-characters)
      (if coding (setq used coding)
        (let ((asked (files--file-read-coding filename text)))
          (setq eol (and (not (bound-and-true-p inhibit-eol-conversion))
                         (or (files--coding-eol asked)
                             (files--facts-eol (files--scan-bytes text))))
                text (files--eol-decode text eol)
                used (files--coding-with-eol
                      (if (and asked (eq (coding-system-type asked) 'raw-text))
                          asked
                        'raw-text)
                      eol)))))
     (t
      (let* ((asked (or coding (files--file-read-coding filename text)))
             (type (and asked (coding-system-type asked)))
             (facts (files--scan-bytes text))
             (flags (car facts))
             (odd (and (>= flags 64) (1- (/ flags 64))))
             (bad (cdr facts)))
        ;; Visiting a file in raw text makes the buffer unibyte.
        ;; `no-conversion-multibyte' (archives) keeps it multibyte.
        (when (and visit (not replace) (eq type 'raw-text)
                   (not (eq (coding-system-base asked) 'no-conversion-multibyte)))
          (set-buffer-multibyte nil))
        (cond
         ;; Plain text in ASCII or UTF-8 needs no detector: the only question
         ;; is whether all of it is valid.
         ((and undecided
               (or (eq type 'utf-8)
                   (and (memq type '(nil undecided))
                        ;; No NUL, ESC, SO or SI.
                        (= (logand flags 24) 0)))
               (or (null odd)
                   (and (if (eq type 'utf-8)
                            (memq (coding-system-base asked) '(utf-8 utf-8-auto))
                          (files--utf-8-first-p))
                        ;; Not a signature, and not surrogates.
                        (not (string-prefix-p files--utf-8-bom text))
                        (< bad 0)
                        (= (logand flags 32) 0))))
          (when odd
            ;; The native scan has counted the characters of valid UTF-8.
            (setq text (if (< bad -1)
                           (nelisp--string-multibyte-in-place text (- -2 bad))
                         (files--utf-8-text text))))
          ;; Having found `utf-8-auto' to be valid UTF-8, coding.c takes the
          ;; text as it is: only its ASCII head says which line ends it has.
          (setq eol (if (and odd (eq (coding-system-base asked) 'utf-8-auto))
                        (files--read-eol (substring text 0 odd)
                                         asked filename t)
                      (files--read-eol text asked filename t facts))
                text (files--eol-decode text eol)
                used (files--coding-with-eol
                      (cond ;; There is no signature.
                       ((and asked
                             (eq (coding-system-base asked) 'utf-8-auto)
                             (not (equal text "")))
                        (files--coding-with-eol
                         'utf-8 (files--coding-eol asked)))
                       ((or (eq type 'utf-8) (null odd))
                        (or asked 'undecided))
                       (t 'utf-8))
                      eol)))
         ;; Everything else goes through the detectors and decoders.
         (t
          ;; A part of a file may end inside a character.  coding.c detects
          ;; it without CODING_MODE_LAST_BLOCK, so the cut sequence is UTF-8.
          (let* ((complete (and (or beg end)
                                (files--without-cut-character text)))
                 (cut (and complete (not (equal complete text))
                           (or (< bad 0) (>= bad (length complete))))))
            (setq text (decode-coding-string
                        text (if (and cut (memq type '(nil undecided))
                                      (= (logand flags 24) 0))
                                 (files--coding-with-eol 'utf-8 (files--coding-eol asked))
                               (files--detect-coding (if cut complete text) asked)))
                  used last-coding-system-used))
          ;; `decode-coding-string' leaves alone what needs no conversion;
          ;; decode_coding_object always says which line ends it found.
          (when (string-match-p "\n" text)
            (setq used (files--coding-with-eol
                        used (if (bound-and-true-p inhibit-eol-conversion) nil
                               'unix)))))))))
    (setq last-coding-system-used used)
    (let ((start (point)) (new-pos pos))
      (when replace
        ;; GNU fileio.c keeps the head and tail the buffer shares with the
        ;; file, replaces only what differs, and maps point proportionally
        ;; across the replaced part.
        (let* ((old (buffer-substring-no-properties (point-min) (point-max)))
               (p (files--common-prefix-length old text))
               (s (files--common-suffix-length
                   old text (- (min (length old) (length text)) p)))
               (lo (+ (point-min) p))
               (hi (- (point-max) s))
               (newlen (- (length text) p s)))
          (setq new-pos (cond ((<= pos lo) pos)
                              ((>= pos hi) (+ lo newlen (- pos hi)))
                              (t (+ lo (/ (* (- pos lo) newlen)
                                          (- hi lo))))))
          ;; fileio.c: re-reading the visited file neither locks it nor asks
          ;; whether it changed on disk.
          (let ((buffer-file-truename (and (not visit) buffer-file-truename)))
            (delete-region lo hi))
          (goto-char lo)
          (setq text (if (= newlen 0) "" (substring text p (- (length text) s))))))
      (setq start (point))
      (let ((buffer-file-truename (and (not visit) buffer-file-truename)))
        (insert text))
      (let ((length (- (point) start)))
        (goto-char (min new-pos (point-max)))
        (when visit
          (when empty-undo (setq buffer-undo-list nil))
          (let ((used last-coding-system-used))
            (files--visit-file-direct filename)
            (setq last-coding-system-used used)
            (when (and coding (not (fboundp 'after-insert-file-set-coding)))
              (setq buffer-file-coding-system used)))
          (set-buffer-modified-p nil))
        ;; GNU fileio.c `insert-file-contents' always lets mule.el record the
        ;; detected coding as the buffer's file coding system.
        (when (fboundp 'after-insert-file-set-coding)
          ;; fileio.c runs the format hooks with point at the start of the
          ;; inserted text; a non-nil result must be a count of characters
          ;; between there and the end of the accessible text.  POS above
          ;; may have moved point (REPLACE keeps the old point).
          ;; fileio.c does not restore point afterwards and checks the
          ;; count against the text after the point the callback left.
          (let* ((saved (point))
                 (inserted (progn (goto-char start)
                                  (after-insert-file-set-coding length visit))))
            (when inserted
              (unless (and (integerp inserted) (<= 0 inserted)
                           (<= inserted (- (point-max) (point))))
                (signal 'wrong-type-argument (list 'inserted-chars inserted)))
              (setq length inserted))
            ;; An unmoved callback keeps the caller's point (REPLACE).
            (when (= (point) start)
              (goto-char saved))))
        (when (> length 0)
          (setq length (files--decode-inserted start length visit replace)))
        (list filename length)))))

(when (files--install-fallback-function-p 'insert-file-contents)
  (defun insert-file-contents (filename &optional visit beg end replace)
    "Insert FILENAME at point, optionally selecting byte offsets BEG to END.
Return the absolute file name and the number of characters inserted.
REPLACE replaces the accessible contents; VISIT records the visited file."
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    ;; GNU fileio.c: expand FILENAME, then let a `file-name-handler-alist'
    ;; handler for `insert-file-contents' (jka-compr, Tramp, ...) do the
    ;; whole operation and return its value.
    (let ((handler (and (files--file-name-handler-alist-active-p
                         'insert-file-contents)
                        (fboundp 'find-file-name-handler)
                        (find-file-name-handler
                         (setq filename (files--expand-file-name filename))
                         'insert-file-contents))))
      (if (not handler)
          (let ((value (files--insert-file-contents-1
                        filename visit beg end replace)))
            (when visit (files--note-saved-size))
            value)
        ;; fileio.c still marks the buffer unmodified when a handler
        ;; visited the file.
        (let ((no-undo (null buffer-undo-list))
              (value (funcall handler 'insert-file-contents
                              filename visit beg end replace)))
          (when visit
            (when no-undo (setq buffer-undo-list nil))
            (set-buffer-modified-p nil)
            (files--note-saved-size))
          value)))))


(defun files--region-text (start end)
  "Return the fallback text selected by START and END."
  (if (stringp start)
      start
    (files--buffer-substring (or start (point-min))
                             (or end (point-max)))))

(defun files--signal-output-open-error (filename &optional errno)
  "Signal GNU's `write_region' open failure for FILENAME.
ERRNO, when the writer reported one, decides the condition as in GNU's
report_file_errno: ENOENT `file-missing', EACCES/EPERM
`permission-denied', anything else a plain `file-error'.  Without it the
path is resolved component by component the way open(2) does."
  (let* ((full (files--expand-file-name filename))
         (fail (lambda (condition message)
                 (signal condition (list "Opening output file" message full)))))
    ;; An errno from the writer is authoritative.  fileio.c
    ;; get_file_errno_data: EEXIST, ENOENT and EACCES have their own
    ;; conditions; everything else (EPERM too) is `file-error' with the
    ;; strerror text (glibc).
    (when (and (integerp errno) (> errno 0))
      (pcase errno
        (2 (funcall fail 'file-missing "No such file or directory"))
        (13 (funcall fail 'permission-denied "Permission denied"))
        (17 (funcall fail 'file-already-exists "File exists"))
        (_ (funcall fail 'file-error
                    (pcase errno
                      (1 "Operation not permitted")
                      (5 "Input/output error")
                      (20 "Not a directory")
                      (21 "Is a directory")
                      (24 "Too many open files")
                      (28 "No space left on device")
                      (30 "Read-only file system")
                      (36 "File name too long")
                      (40 "Too many levels of symbolic links")
                      (122 "Disk quota exceeded")
                      (_ (format "Unknown error %d" errno)))))))
    ;; No errno: walk the directories of the (symlink-resolved) target.
    (let* ((target (if (file-symlink-p full) (file-truename full) full))
           ;; A Windows drive path starts at its drive root, not at "/".
           (drive (and (eq system-type 'windows-nt)
                       (string-match-p "\\`[A-Za-z]:" target)
                       (substring target 0 2)))
           (parts (split-string (directory-file-name
                                 (or (file-name-directory target) "/"))
                                "/" t))
           (parts (if drive (cdr parts) parts))
           (dir (if drive (concat drive "/") "/")))
      (dolist (part parts)
        (unless (file-executable-p dir)
          (funcall fail 'permission-denied "Permission denied"))
        (setq dir (concat (file-name-as-directory dir) part))
        (cond
         ((not (file-exists-p dir))
          ;; Missing component -- unless the parent hides it from stat.
          (funcall fail 'file-missing "No such file or directory"))
         ((not (file-directory-p dir))
          (funcall fail 'file-error "Not a directory"))))
      (cond
       ((not (file-executable-p dir))
        (funcall fail 'permission-denied "Permission denied"))
       ((file-directory-p target)
        (funcall fail 'file-error "Is a directory"))
       ((if (file-exists-p target)
            (not (file-writable-p target))
          (not (file-writable-p dir)))
        (funcall fail 'permission-denied "Permission denied"))
       (t (funcall fail 'file-error "Input/output error"))))))

(defun files--splice-at-offset (filename offset text)
  "Return the bytes of FILENAME with TEXT written over them at OFFSET."
  (when (< offset 0)
    (signal 'wrong-type-argument (list 'file-offset offset)))
  (let ((old (if (file-exists-p filename)
                 (with-temp-buffer
                   (set-buffer-multibyte nil)
                   (insert-file-contents-literally filename)
                   (buffer-string))
               ""))
        (new (if (multibyte-string-p text) (string-as-unibyte text) text)))
    (concat (substring old 0 (min offset (length old)))
            (make-string (max 0 (- offset (length old))) 0)
            new
            (substring old (min (length old) (+ offset (length new)))))))

(defun files--write-file-text (filename text append visit lockname mustbenew)
  "Write TEXT to FILENAME through the best available backend."
  ;; GNU fileio.c `barf_or_query_if_file_exists': MUSTBENEW `excl' refuses an
  ;; existing file, any other non-nil value asks first.
  (when (and mustbenew (file-exists-p filename)
             (or (eq mustbenew 'excl)
                 (not (y-or-n-p
                       (format "File %s already exists; overwrite anyway? "
                               filename)))))
    (signal 'file-already-exists (list "File already exists" filename)))
  ;; A numeric APPEND is a byte offset to seek to (fileio.c): overwrite from
  ;; there, keeping the rest and filling any gap with NULs.
  (when (integerp append)
    (setq text (files--splice-at-offset filename append text)
          append nil))
  (cond
   ((fboundp 'nl-syscall-write-file)
    (nl-syscall-write-file filename text (if append 1 0)))
   ((and (fboundp 'nl-write-file) (not append))
    ;; `nl-write-file' answers nil when the file cannot be opened.  GNU
    ;; fileio.c `write_region' reports that as a file error instead of
    ;; returning; a silent nil would let callers believe the text was saved.
    (or (nl-write-file filename text)
        (files--signal-output-open-error filename)))
   (files--native-write-region
    ;; The native writer reports an open failure as a plain `error' carrying
    ;; the raw -errno ("wrf returned -2 ..."); give it GNU's file condition.
    (condition-case err
        (funcall files--native-write-region text nil filename append visit
                 lockname mustbenew)
      (error
       (if (and (eq (car err) 'error) (stringp (cadr err))
                (string-match-p "returned -[0-9]+" (cadr err)))
           (files--signal-output-open-error
            filename
            (string-to-number
             (replace-regexp-in-string "\\`.*returned -\\([0-9]+\\).*\\'" "\\1"
                                       (cadr err))))
         (signal (car err) (cdr err))))))
   (t
    (signal 'file-error (list "Cannot write file" filename)))))

(defun files--safe-coding-p (coding text)
  "Non-nil if `select-safe-coding-system' would take CODING for TEXT unchanged.
The answer nil means only that the function has to be asked."
  (and (eq select-safe-coding-system-function 'select-safe-coding-system)
       (let ((odd (string-match-p "[^[:ascii:]]" text)))
         (if (eq (coding-system-base coding) 'utf-8)
             ;; Raw bytes and surrogates are not UTF-8.
             (or (not odd) (and (multibyte-string-p text)
                                (nelisp--load-external-utf8-p
                                 (string-as-unibyte text))))
           (and (not odd)
                (memq (coding-system-base coding) '(undecided prefer-utf-8)))))
       ;; A coding cookie decides instead.  "unibyte" is one too.
       (not (string-search "coding" text))
       (not (string-search "unibyte" text))))

(defun files--resolve-write-coding (text start end filename append visit lockname)
  "Return the coding system `write-region' encodes TEXT with.
This is fileio.c `choose_write_coding_system'; START and the other arguments
are those of `write-region'."
  (let ((explicit (bound-and-true-p coding-system-for-write))
        (safe (and (fboundp select-safe-coding-system-function)
                   select-safe-coding-system-function))
        (from (or start (point-min)))
        (to (if start end (point-max)))
        (coding nil))
    (if explicit
        (setq coding (if (and coding-system-require-warning safe)
                         (funcall safe from to (list t explicit) nil filename)
                       explicit))
      (let ((default nil) (raw nil))
        (setq coding (and (local-variable-p 'buffer-file-coding-system)
                          buffer-file-coding-system))
        (unless coding
          (setq raw (not enable-multibyte-characters))
          (let ((found (find-operation-coding-system
                        'write-region from to filename append visit lockname)))
            (setq coding (and (consp found) (cdr found)))))
        (unless coding
          (setq coding buffer-file-coding-system default t))
        (when (and coding (not raw))
          (check-coding-system coding)
          (setq raw (eq (coding-system-type coding) 'raw-text)))
        (when (and (not raw) safe)
          (if (and coding (files--safe-coding-p coding text))
              ;; The function takes missing line ends from these.
              (dolist (other (list buffer-file-coding-system
                                   (default-value 'buffer-file-coding-system)))
                (setq coding (files--coding-with-eol
                              coding (files--coding-eol other))))
            (setq coding (save-restriction
                           (unless start (widen))
                           (if (fboundp 'emacs-cc-coding-6-select-safe)
                               (emacs-cc-coding-6-select-safe
                                safe from to coding filename)
                             (funcall safe from to coding nil filename)))))
          (when coding (check-coding-system coding)))
        (unless default
          (setq coding (files--coding-with-eol
                        coding (files--coding-eol
                                (default-value 'buffer-file-coding-system)))))
        (when raw
          (setq coding (cond ((null coding) 'no-conversion)
                             ((eq (coding-system-type coding) 'raw-text) coding)
                             (t (files--coding-with-eol
                                 'raw-text (files--coding-eol coding))))))))
    (files--coding-with-eol
     coding (if (eq system-type 'windows-nt) 'dos 'unix))))

(defun files--encode-write-text (text coding)
  "Encode TEXT for CODING: convert the line ends, then the characters."
  (files--encode-file-text
   (files--eol-encode text (and (not (bound-and-true-p inhibit-eol-conversion))
                                (files--coding-eol coding)))
   coding (bound-and-true-p coding-system-for-write)))

(defun files--create-exclusively (filename)
  "Create FILENAME as an empty file, or signal an error if it exists.
One system call does both, so two processes cannot create the same file."
  (let ((exists (list "File exists" filename))
        (rc (and (eq system-type 'gnu/linux)
                 (string-prefix-p "x86_64" system-configuration)
                 (fboundp 'nelisp--syscall-path-int)
                 ;; mknod(2) of a regular file acts like O_CREAT|O_EXCL.
                 (nelisp--syscall-path-int 133 filename #o100666))))
    (cond
     ((eql rc 0))
     ((eql rc -17) (signal 'file-already-exists exists))
     ((and (eq system-type 'windows-nt)
           (fboundp 'emacs-process-windows-create-new-file))
      (unless (emacs-process-windows-create-new-file filename)
        (if (file-exists-p filename)
            (signal 'file-already-exists exists)
          (files--signal-output-open-error filename))))
     ;; No exclusive creation here, or not on this file system.
     ((or (file-exists-p filename) (file-symlink-p filename))
      (signal 'file-already-exists exists)))))

(defun files--annotate-region (start end)
  "Return the text of START..END as `write-region' writes it (fileio.c).
Each of `write-region-annotate-functions' may return (POSITION . STRING)
pairs to splice in; one that switches buffers replaces the whole text with
that buffer's.  A nil START, the whole buffer, reaches them as nil:
`tar-write-region-annotate' tells a save from a region write by it."
  (let ((annotations nil)
        (functions write-region-annotate-functions)
        (used-global nil))
    (while (consp functions)
      (let ((function (car functions))
            (buffer (current-buffer)))
        (if (and (eq function t) (not used-global))
            ;; A buffer-local hook ending in t runs the global value too.
            (setq used-global t
                  functions (append (default-value
                                      'write-region-annotate-functions)
                                    (cdr functions)))
          (let ((result (funcall function start end)))
            (unless (eq buffer (current-buffer))
              (setq start (point-min) end (point-max) annotations nil))
            (setq annotations (append annotations result)))
          (setq functions (cdr functions)))))
    (let ((formats (bound-and-true-p buffer-file-format))
          (original (current-buffer))
          (count 0))
      (when formats
        (unless start
          (save-restriction
            (widen)
            (setq start (point-min) end (point-max)))))
      (dolist (format formats)
        (let ((buffer (current-buffer))
              (write-region-annotations-so-far annotations))
          (let ((result (format-annotate-function format start end
                                                  original count)))
            (setq count (1+ count))
            (unless (eq buffer (current-buffer))
              (setq start (point-min) end (point-max) annotations nil))
            (when (consp result)
              (setq annotations (append annotations result)))))))
    (unless start
      (save-restriction
        (widen)
        (setq start (point-min) end (point-max))))
    (when (markerp start) (setq start (marker-position start)))
    (when (markerp end) (setq end (marker-position end)))
    (when (> start end) (setq start (prog1 end (setq end start))))
    (setq annotations
          (sort (copy-sequence annotations)
                (lambda (a b) (< (car a) (car b)))))
    (let ((pos start) (pieces nil))
      (save-restriction
        (widen)
        (dolist (note annotations)
          (when (and (>= (car note) start) (<= (car note) end))
            (push (buffer-substring pos (car note)) pieces)
            (push (cdr note) pieces)
            (setq pos (car note))))
        (push (buffer-substring pos end) pieces))
      (apply #'concat (nreverse pieces)))))

(defun files--write-region-1
    (start end filename append visit lockname mustbenew)
  "Write text between START and END to FILENAME when no handler applies."
  (let* ((original (current-buffer))
         (used original)
         (text (cond
                ((stringp start) start)
                ((or (bound-and-true-p write-region-annotate-functions)
                     (bound-and-true-p buffer-file-format))
                 (save-current-buffer
                   (prog1 (files--annotate-region start end)
                     (setq used (current-buffer)))))
                ;; GNU: a nil START means the entire buffer, narrowed or not.
                ((null start) (save-restriction (widen) (buffer-string)))
                (t (buffer-substring start end)))))
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (when (and lockname (not (stringp lockname)))
      (signal 'wrong-type-argument (list 'stringp lockname)))
    ;; fileio.c: `excl' is checked when the file is opened, any other value
    ;; asks first.
    (when (and mustbenew (not (eq mustbenew 'excl)) (file-exists-p filename)
               (not (y-or-n-p (format "File %s already exists; overwrite anyway? "
                                      filename))))
      (signal 'file-already-exists (list "File already exists" filename)))
    (let ((coding (files--resolve-write-coding text start end filename append
                                               visit lockname)))
      (setq text (files--encode-write-text text coding))
      (setq last-coding-system-used coding))
    (when (eq mustbenew 'excl)
      (setq filename (files--expand-file-name filename))
      (files--create-exclusively filename))
    (progn
      (files--write-file-text filename text append visit lockname nil)
      ;; GNU fileio.c `write_region': a VISIT of t or a file name makes
      ;; the buffer visit that file and marks it unmodified, recording
      ;; the file's modification time.
      (when (or (eq visit t) (stringp visit))
        (setq buffer-file-name
              (files--expand-file-name (if (stringp visit) visit filename)))
        (when (fboundp 'set-visited-file-modtime)
          ;; The time is the written file's, also when VISIT names another.
          (if (stringp visit)
              (set-visited-file-modtime
               (file-attribute-modification-time (file-attributes filename)))
            (set-visited-file-modtime)))
        (set-buffer-modified-p nil)
        (files--note-saved-size)
        ;; fileio.c `write_region' reports the write.
        (unless noninteractive
          (message "Wrote %s" buffer-file-name)))
      (when (bound-and-true-p write-region-post-annotation-function)
        (with-current-buffer (if (buffer-live-p used) used original)
          (funcall write-region-post-annotation-function)))
      ;; GNU `write-region' returns nil.
      nil)))

(defun files--append-region-1
    (start end filename append visit-file visit lockname)
  "Append the encoded region to FILENAME using the raw append writer."
  (let* ((text (cond ((stringp start) start)
                     ((null start) (save-restriction (widen) (buffer-string)))
                     (t (buffer-substring-no-properties start end))))
         (coding (files--resolve-write-coding text start end filename append
                                              visit lockname))
         (bytes (let ((encoded (files--encode-write-text text coding)))
                  (if (multibyte-string-p encoded)
                      (string-as-unibyte encoded)
                    encoded))))
    (setq last-coding-system-used coding)
    (let ((lock-handler (and (not (equal lockname filename))
                             (find-file-name-handler lockname 'lock-file))))
      (when lock-handler
        (funcall lock-handler 'lock-file lockname))
      (unwind-protect
          (let ((written (wrf filename bytes t)))
            (unless (= written (string-bytes bytes))
              (files--signal-output-open-error filename (- written))))
        (when lock-handler
          (let ((unlock-handler (find-file-name-handler lockname 'unlock-file)))
            (when unlock-handler
              (funcall unlock-handler 'unlock-file lockname))))))
    (when (or (eq visit t) (stringp visit))
      (setq buffer-file-name visit-file)
      (if (stringp visit)
          (set-visited-file-modtime
           (file-attribute-modification-time (file-attributes filename)))
        (set-visited-file-modtime))
      (set-buffer-modified-p nil))
    nil))

(defun files--append-write-region (start end filename append visit lockname)
  "Resolve file handlers before appending to a local file."
  (let* ((filename (files--expand-file-name filename))
         (visit-file (if (stringp visit) (files--expand-file-name visit) filename))
         (lockname (or lockname visit-file))
         (handler (and (files--file-name-handler-alist-active-p 'write-region)
                       (or (find-file-name-handler filename 'write-region)
                           (and (stringp visit)
                                (find-file-name-handler visit 'write-region))))))
    (if handler
        (prog1 (funcall handler 'write-region
                        start end filename append visit lockname nil)
          (when (or (eq visit t) (stringp visit))
            (setq buffer-file-name visit-file)
            (set-buffer-modified-p nil)))
      (unless (stringp lockname)
        (signal 'wrong-type-argument (list 'stringp lockname)))
      (files--append-region-1
       start end filename append visit-file visit lockname))))

(when (files--install-fallback-function-p 'write-region)
  (defun write-region
      (start end filename &optional append visit lockname mustbenew)
    "Write text between START and END to FILENAME."
    ;; GNU fileio.c `write_region': expand FILENAME, then let a
    ;; `file-name-handler-alist' handler for `write-region' (jka-compr,
    ;; Tramp, ...) do the whole operation; a string VISIT is checked too.
    (if (and append (not (numberp append)) (null mustbenew) (fboundp 'wrf))
        (files--append-write-region start end filename append visit lockname)
      (let ((handler
             (and (stringp filename)
                  (files--file-name-handler-alist-active-p 'write-region)
                  (fboundp 'find-file-name-handler)
                  (or (find-file-name-handler
                       (setq filename (files--expand-file-name filename))
                       'write-region)
                      (and (stringp visit)
                           (find-file-name-handler
                            (files--expand-file-name visit) 'write-region))))))
        (if handler
            (funcall handler 'write-region
                     start end filename append visit lockname mustbenew)
          (if (and files--native-write-region
                   (null start)
                   (null end)
                   (null visit)
                   (not (integerp append))
                   ;; The native writer converts nothing: UTF-8 with LF only.
                   (memq (or coding-system-for-write buffer-file-coding-system)
                         '(nil utf-8 utf-8-unix prefer-utf-8 prefer-utf-8-unix))
                   (not (and (boundp 'write-region-annotate-functions)
                             write-region-annotate-functions))
                   (not (and (boundp 'write-region-post-annotation-function)
                             write-region-post-annotation-function)))
              (funcall files--native-write-region
                       start end filename append visit lockname mustbenew)
            (files--write-region-1 start end filename append visit lockname
                                   mustbenew)))))))


(defun files--current-buffer-if-available ()
  "Return the current buffer when buffer primitives exist."
  (and (fboundp 'current-buffer) (current-buffer)))

(defun files--set-buffer-if-available (buffer)
  "Select BUFFER when `set-buffer' is available."
  (when (and buffer (fboundp 'set-buffer))
    (set-buffer buffer)))

(defun files--file-readable-or-unknown-p (filename)
  "Return non-nil if FILENAME exists, or no existence predicate exists."
  (or (not (fboundp 'file-exists-p))
      (file-exists-p filename)))

(defun files--insert-file-if-readable (filename)
  "Insert FILENAME when it exists or existence cannot be checked."
  (when (files--file-readable-or-unknown-p filename)
    (insert-file-contents filename)))

(defun files--load-file-into-buffer (filename buffer)
  "Load FILENAME into BUFFER or into the fallback current buffer."
  (if buffer
      (progn
        (files--set-buffer-if-available buffer)
        (erase-buffer)
        (files--insert-file-if-readable filename))
    (erase-buffer)
    (files--insert-file-if-readable filename)))

(defun files-standalone-find-file-noselect
    (filename &optional nowarn rawfile wildcards)
  "Return a buffer visiting FILENAME, or the fallback current file name."
  (ignore nowarn rawfile wildcards)
  (files--prune-dead-buffer-state)
  (let* ((abs (files--expand-file-name filename))
         (existing-buffer (files--visited-buffer-for-file abs))
         (buffer (or existing-buffer (files--buffer-for-file abs)))
         (old-buffer (files--current-buffer-if-available)))
    (unless existing-buffer
      (if (and old-buffer (fboundp 'bufferp) (bufferp old-buffer)
               (fboundp 'nelisp--buffer-multibyte-p))
          (unwind-protect
              (progn
                (files--load-file-into-buffer abs buffer)
                (files--set-visited-file-name abs)
                (set-buffer-modified-p nil))
            (files--set-buffer-if-available old-buffer))
        (files--load-file-into-buffer abs buffer)
        (files--set-visited-file-name abs)
        (set-buffer-modified-p nil)
        (files--set-buffer-if-available old-buffer)))
    (or buffer abs)))

(defun files-standalone-find-file (filename)
  "Visit FILENAME and return its buffer when one can be created."
  (let ((buffer (files-standalone-find-file-noselect filename)))
    (when (and buffer (not (stringp buffer)) (fboundp 'set-buffer))
      (set-buffer buffer))
    buffer))

(defun files-standalone-save-buffer ()
  "Write the fallback current buffer to its visited file when possible."
  (if (and (fboundp 'current-buffer)
           (fboundp 'nelisp--buffer-multibyte-p)
           (fboundp 'bufferp)
           (bufferp (current-buffer)))
      (progn
        (require 'emacs-fileio-builtins)
        (when (buffer-modified-p (current-buffer))
          (emacs-fileio-save-buffer-direct :buffer (current-buffer)))
        nil)
    (let ((filename (and (fboundp 'buffer-file-name)
                       (buffer-file-name))))
    (if filename
        (progn
          ;; Save the explicit fallback buffer state directly.  In host ERT
          ;; simulations the native buffer primitives may still be bound, but
          ;; `save-some-buffers' is intentionally exercising the standalone
          ;; per-buffer model.
          (files--write-file-text filename (files--buffer-string-value)
                                  nil nil nil nil)
          (set-buffer-modified-p nil)
          filename)
      nil))))

(defun files--save-current-buffer-if-needed ()
  "Save the current fallback buffer when it visits a modified file."
  (let ((filename (and (fboundp 'buffer-file-name)
                       (buffer-file-name))))
    (if (and filename
             (or (not (fboundp 'buffer-modified-p))
                 (buffer-modified-p)))
        (progn
          (files-standalone-save-buffer)
          t)
      nil)))

(defun files--buffer-modified-for-save-p (buffer)
  "Return non-nil when BUFFER should be saved."
  (or (files--buffer-modified-value buffer)
      (and buffer
           (fboundp 'buffer-modified-p)
           (buffer-modified-p buffer))))

(defun files--save-buffer-entry-if-needed (entry)
  "Save file-visiting fallback buffer ENTRY when it is modified."
  (let ((buffer (car entry)))
    (when (and (cdr entry)
               (files--buffer-modified-for-save-p buffer))
      (files--set-buffer-if-available buffer)
      (files-standalone-save-buffer)
      t)))

(defun files--save-buffer-entries-if-needed ()
  "Save all modified file-visiting fallback buffer entries."
  (files--prune-dead-buffer-state)
  (let ((saved nil)
        (old-buffer (files--current-buffer-if-available)))
    (unwind-protect
        (dolist (entry files--buffer-file-names saved)
          (when (files--save-buffer-entry-if-needed entry)
            (setq saved t)))
      (files--set-buffer-if-available old-buffer))))

(defun files-standalone-write-file (filename)
  "Write the fallback current buffer to FILENAME and visit it."
  (set-visited-file-name (files--expand-file-name filename))
  (files-standalone-save-buffer))

(defun files-standalone-find-file-read-only (filename &optional _wildcards)
  "Visit FILENAME and mark the selected fallback buffer read-only."
  (let ((buffer (files-standalone-find-file filename)))
    (setq buffer-read-only t)
    buffer))

(defun files-standalone-find-alternate-file (filename &optional _wildcards)
  "Visit FILENAME in place of the current fallback buffer."
  (files-standalone-find-file filename))

(defun files-standalone-save-some-buffers ()
  "Save modified fallback file-visiting buffers."
  (if files--buffer-file-names
      (files--save-buffer-entries-if-needed)
    (files--save-current-buffer-if-needed)))

(defun files-standalone-insert-file (filename)
  "Insert the contents of FILENAME at fallback point."
  (insert-file-contents filename)
  filename)

(defun files-standalone-list-directory (dirname)
  "Return the names in DIRNAME."
  (cond
   ;; Reader builtin: newline-joined names ("." / ".." included).  Prefer
   ;; this over `nelisp--syscall-readdir', which resolves to the standalone
   ;; combiner's deferred-apply stash and aborts the caller.
   ((fboundp 'nelisp--syscall-readdir-names)
    (let ((text (nelisp--syscall-readdir-names dirname)))
      (and text (split-string text "\n" t))))
   ((fboundp 'nelisp--syscall-readdir)
    (cdr (nelisp--syscall-readdir dirname)))
   ((fboundp 'nelisp-ec-directory-files)
    (nelisp-ec-directory-files dirname))
   ((fboundp 'directory-files)
    (directory-files dirname))
   (t nil)))

;; --- file-system predicates -------------------------------------------------
;; The reader exposes `nelisp--syscall-stat' (path -> absent/file/directory)
;; and access(2) via `nelisp--syscall-path-int'; these predicates use them when
;; present and fall back to a read-based approximation otherwise.
(defconst files--syscall-access 21 "Linux x86_64 access(2) syscall number.")
(defconst files--ok-exist 0 "access(2) F_OK: test for existence.")
(defconst files--ok-exec 1 "access(2) X_OK: test for execute/search permission.")
(defconst files--ok-write 2 "access(2) W_OK: test for write permission.")
(defconst files--ok-read 4 "access(2) R_OK: test for read permission.")

(defun files--rdf-nonempty-p (filename)
  "Fallback existence check: a non-empty `rdf' read counts as existing."
  (let ((s (condition-case nil
               (and (fboundp 'rdf) (rdf (files--expand-file-name filename)))
             (error nil))))
    (and (stringp s) (> (length s) 0))))

(defun files--native-access-ok-p (filename mode)
  "Return non-nil when a captured host predicate accepts FILENAME."
  (cond
   ((and (= mode files--ok-exist) files--native-file-exists-p)
    (funcall files--native-file-exists-p filename))
   ((and (= mode files--ok-read) files--native-file-readable-p)
    (funcall files--native-file-readable-p filename))
   ((and (= mode files--ok-write) files--native-file-writable-p)
    (funcall files--native-file-writable-p filename))
   ((and (= mode files--ok-exec) files--native-file-executable-p)
    (funcall files--native-file-executable-p filename))))

(defun files--windows-write-permitted-p (filename mode)
  "Return nil when Windows FILENAME is a read-only file and MODE is W_OK.
The native access(2) emulation ignores the read-only attribute, which GNU
reports as no write access (file modes lack the owner write bit)."
  (or (not (eq system-type 'windows-nt))
      (/= mode files--ok-write)
      (let* ((path (files--expand-file-name filename))
             (modes (ignore-errors (file-modes path))))
        (or (null modes)
            (file-directory-p path)
            (/= 0 (logand modes #o200))))))

(defun files--access-ok-p (filename mode)
  "Return non-nil when access(2) on FILENAME with MODE succeeds (rc 0).
Falls back to a read-based existence check when the reader exposes no
`nelisp--syscall-path-int'."
  (if (fboundp 'nelisp--syscall-path-int)
      (and (= 0 (nelisp--syscall-path-int files--syscall-access
                                          (files--expand-file-name filename)
                                          mode))
           (files--windows-write-permitted-p filename mode))
    (or (files--native-access-ok-p filename mode)
        (files--rdf-nonempty-p filename))))

;;;###autoload
(defun files-access-ok-p (filename mode)
  "Return non-nil when access(2) on FILENAME with MODE succeeds."
  (files--access-ok-p filename mode))

(defun files--file-name-handler (operation &rest names)
  "Return the handler for OPERATION of the first of NAMES that has one."
  (let ((handler nil))
    (while (and names (not handler) file-name-handler-alist)
      (setq handler (find-file-name-handler (car names) operation)
            names (cdr names)))
    handler))

(defun files--file-access-p (filename operation mode)
  (let* ((path (files--expand-file-name filename))
         (handler (and file-name-handler-alist
                       (find-file-name-handler path operation))))
    (if handler (funcall handler operation path)
      (if (fboundp 'nelisp--syscall-path-int)
          (= 0 (nelisp--syscall-path-int files--syscall-access path mode))
        (or (files--native-access-ok-p path mode)
            (files--rdf-nonempty-p path))))))

(when (files--install-fallback-function-p 'file-exists-p)
  (defun file-exists-p (&rest arguments)
  "Return non-nil if FILENAME exists, via access(2) F_OK when available."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'file-exists-p (length arguments))))
  (let ((filename (car arguments)))
    (let ((local (if (and (eq system-type 'gnu/linux)
                         (fboundp 'nelisp--local-file-test)
                         (or (null file-name-handler-alist)
                             (and (fboundp 'nelisp--local-file-name-operation-p)
                                  (nelisp--local-file-name-operation-p
                                   filename default-directory 'file-exists-p))))
                    (nelisp--local-file-test filename default-directory nil)
                  1)))
      (if (eq local 1)
          (files--file-access-p filename 'file-exists-p files--ok-exist)
        local)))))
(when (files--install-fallback-function-p 'file-readable-p)
  (defun file-readable-p (&rest arguments)
  "Return non-nil if FILENAME is readable, via access(2) R_OK."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'file-readable-p (length arguments))))
  (files--file-access-p (car arguments) 'file-readable-p files--ok-read)))
(when (files--install-fallback-function-p 'file-writable-p)
  (defun file-writable-p (filename)
    "Return non-nil if FILENAME is writable, via access(2) W_OK.
As GNU fileio.c does, a FILENAME that does not exist is writable when
its directory exists and is writable, so a new file can be created."
    (let ((handler (files--handler 'file-writable-p filename)))
      (if handler (funcall handler 'file-writable-p (files--expand-file-name filename))
        (or (files--access-ok-p filename files--ok-write)
            (and (not (files--access-ok-p filename files--ok-exist))
                 ;; Keep DIR's slash: access(2) then fails on a non-directory
                 ;; parent (ENOTDIR), where GNU answers nil.
                 (let ((dir (file-name-directory
                             (files--expand-file-name filename))))
                   (and dir
                        (files--access-ok-p dir files--ok-write)))))))))
(when (files--install-fallback-function-p 'file-executable-p)
  (defun file-executable-p (filename)
    "Return non-nil if FILENAME is executable/searchable, via access(2) X_OK."
    (files--file-access-p filename 'file-executable-p files--ok-exec)))
(when (files--install-fallback-function-p 'file-accessible-directory-p)
  (defun file-accessible-directory-p (filename)
    "Return non-nil if FILENAME is a directory that can be searched."
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (let ((handler (files--handler 'file-accessible-directory-p filename)))
      (if handler
          (funcall handler 'file-accessible-directory-p (files--expand-file-name filename))
        (and (file-directory-p filename) (file-executable-p filename))))))
(when (files--install-fallback-function-p 'file-regular-p)
  (defun file-regular-p (filename)
    "Return non-nil if FILENAME names a regular file, following symlinks."
    (let* ((path (files--expanded-directory-file-name filename))
           (handler (and file-name-handler-alist
                         (find-file-name-handler path 'file-regular-p))))
      (if handler (funcall handler 'file-regular-p path)
        (if (fboundp 'nelisp--syscall-stat-field)
            (= (logand (nelisp--syscall-stat-field path 24) #o170000)
               #o100000)
          (and (file-exists-p path) (not (file-directory-p path))))))))

;; --- stat(2) metadata: file-modes / file-attributes -------------------------
;; Built on the reader's generic stat primitives (stat(2) + read struct stat
;; fields).  Linux x86_64 struct stat byte offsets:
;; `ptr-read-u64' is a NeLisp standalone-reader primitive (absent from host
;; Emacs); declared so byte-compilation stays warning-free.
(declare-function ptr-read-u64 "ext:nelisp-reader")
(defconst files--stat-off-dev 0 "struct stat st_dev offset.")
(defconst files--stat-off-ino 8 "struct stat st_ino offset.")
(defconst files--stat-off-nlink 16 "struct stat st_nlink offset.")
(defconst files--stat-off-mode 24 "struct stat st_mode offset.")
(defconst files--stat-off-uid 28 "struct stat st_uid offset.")
(defconst files--stat-off-gid 32 "struct stat st_gid offset.")
(defconst files--stat-off-size 48 "struct stat st_size offset.")
(defconst files--stat-off-atime 72 "struct stat st_atim.tv_sec offset.")
(defconst files--stat-off-atime-nsec 80 "struct stat st_atim.tv_nsec offset.")
(defconst files--stat-off-mtime 88 "struct stat st_mtim.tv_sec offset.")
(defconst files--stat-off-mtime-nsec 96 "struct stat st_mtim.tv_nsec offset.")
(defconst files--stat-off-ctime 104 "struct stat st_ctim.tv_sec offset.")
(defconst files--stat-off-ctime-nsec 112 "struct stat st_ctim.tv_nsec offset.")
(defconst files--nsec-per-sec 1000000000 "Nanoseconds per second (timestamp HZ).")

(defun files--stat-field (filename offset)
  "Return the struct stat u64 at OFFSET for FILENAME, or nil when stat fails
or the reader provides no `nelisp--syscall-stat-field'."
  (when (fboundp 'nelisp--syscall-stat-field)
    (let ((v (nelisp--syscall-stat-field (files--expand-file-name filename)
                                         offset)))
      (and (>= v 0) v))))

(defun files--stat-buf (filename)
  "stat(2) FILENAME into a fresh struct stat buffer and return its pointer,
or nil when stat fails or the reader provides no `nelisp--syscall-stat-buf'.
Read individual fields from the pointer with `ptr-read-u64' -- one stat for
the whole struct."
  (when (fboundp 'nelisp--syscall-stat-buf)
    (let ((p (nelisp--syscall-stat-buf (files--expand-file-name filename))))
      (and (> p 0) p))))

(defun files--lstat-buf (filename)
  "lstat(2) FILENAME (without following symlinks) into a struct stat buffer and
return its pointer, or nil on failure / when the reader provides no
`nelisp--syscall-lstat-buf'."
  (when (fboundp 'nelisp--syscall-lstat-buf)
    (let ((p (nelisp--syscall-lstat-buf (files--expand-file-name filename))))
      (and (> p 0) p))))

(defun files--lstat-field (filename offset)
  "Return the lstat(2) struct stat u64 at OFFSET for FILENAME (without
following a symbolic link), or nil on failure."
  (let ((buf (files--lstat-buf filename)))
    (and buf (ptr-read-u64 buf offset))))

(defun files--stat-time (buf sec-offset nsec-offset)
  "Return a (TICKS . HZ) Lisp timestamp from the struct stat at BUF, reading
seconds at SEC-OFFSET and nanoseconds at NSEC-OFFSET (HZ = 1e9)."
  (let ((sec (ptr-read-u64 buf sec-offset))
        (nsec (logand (ptr-read-u64 buf nsec-offset) #xFFFFFFFF)))
    (cons (+ (* sec files--nsec-per-sec) nsec) files--nsec-per-sec)))

;; struct statx (statx(2)) offsets / flags for birth time.
(defconst files--statx-flag-nofollow 256 "AT_SYMLINK_NOFOLLOW (statx flags).")
(defconst files--statx-mask-btime 2048 "STATX_BTIME bit in struct statx stx_mask.")
(defconst files--statx-off-mask 0 "struct statx stx_mask offset.")
(defconst files--statx-off-btime-sec 80 "struct statx stx_btime.tv_sec offset.")
(defconst files--statx-off-btime-nsec 88 "struct statx stx_btime.tv_nsec offset.")

(defun files--statx-btime (filename)
  "Return the birth (creation) time of FILENAME as a (TICKS . HZ) timestamp via
statx(2), or nil when statx or birth time is unavailable (some filesystems do
not record it)."
  (when (fboundp 'nelisp--syscall-statx-buf)
    (let ((buf (nelisp--syscall-statx-buf (files--expand-file-name filename)
                                          files--statx-flag-nofollow)))
      (when (and (integerp buf) (> buf 0)
                 (> (logand (ptr-read-u64 buf files--statx-off-mask)
                            files--statx-mask-btime)
                    0))
        (files--stat-time buf files--statx-off-btime-sec
                          files--statx-off-btime-nsec)))))

(defun files--readlink (filename)
  "Return the symbolic-link target of FILENAME as a string, or nil when it is
not a symlink / on error / when the reader provides no
`nelisp--syscall-readlink'."
  (and (fboundp 'nelisp--syscall-readlink)
       (nelisp--syscall-readlink (files--expand-file-name filename))))

(when (files--install-fallback-function-p 'file-symlink-p)
  (defun file-symlink-p (filename)
    "Return the target of symbolic link FILENAME as a string, or nil."
    (if (and files--native-file-symlink-p
             (not files--standalone-runtime-p))
        (funcall files--native-file-symlink-p filename)
      (let* ((path (files--expand-file-name filename))
             (handler (and file-name-handler-alist
                           (find-file-name-handler path 'file-symlink-p))))
        (if handler
            (funcall handler 'file-symlink-p path)
          (and (fboundp 'nelisp--syscall-readlink)
               (nelisp--syscall-readlink path)))))))

(defvar files--truename-prefix-cache nil
  "Dynamically bound cache for resolved absolute truename prefixes.")

(defun files--truename-walk (path depth)
  "Resolve symbolic links in absolute PATH component by component.
DEPTH guards against symlink loops; relative link targets resolve against
the directory built so far."
  (if (> depth 100)
      path
    (let ((true ""))
      (dolist (comp (split-string path "/" t))
        (let* ((cand (concat true "/" comp))
               (cached (and files--truename-prefix-cache
                            (gethash cand files--truename-prefix-cache))))
          (setq true
                (if cached
                    cached
                  (let* ((link (files--readlink cand))
                         (resolved
                          (if link
                              (files--truename-walk
                               (files--expand-file-name
                                (if (and (> (length link) 0)
                                         (eq (aref link 0) ?/))
                                    link
                                  (concat true "/" link)))
                               (1+ depth))
                            cand)))
                    (when files--truename-prefix-cache
                      (puthash cand resolved files--truename-prefix-cache))
                    resolved)))))
      (if (= (length true) 0) "/" true))))

;; Public entry point for other ownership groups (IO uses it).
(defalias 'files-standalone-truename-walk #'files--truename-walk
  "Resolve symbolic links in absolute PATH component by component.
Public name for `files--truename-walk'.")

(when (files--install-fallback-function-p 'file-truename)
  (defun file-truename (filename &optional counter prev-dirs)
    "Return the canonical name of FILENAME, resolving all symbolic links via
readlink(2), component by component (interior links included).  COUNTER and
PREV-DIRS are accepted for call compatibility and ignored.  `..' is only
collapsed as far as the reader's `expand-file-name' does."
    (if (and files--native-file-truename
             (not files--standalone-runtime-p))
        (funcall files--native-file-truename filename counter prev-dirs)
      (files--truename-walk (files--expand-file-name filename) 0))))

(defvar files--truename-handler-snapshot nil
  "Last validated handler snapshot and its first-component proof.")

(defvar files--truename-tramp-completion nil
  "The completion handler installed by Tramp itself.")

(defun files--truename-prefix-handlers-local-p ()
  "Check whether the validated handlers leave a local first component alone."
  (unless (eq (car files--truename-handler-snapshot)
              nelisp--remote-file-name-handlers)
    (let ((entries nelisp--remote-file-name-handlers)
          (safe t)
          completion)
      (while (and safe entries)
        (let* ((entry (pop entries))
               (regexp (car entry))
               (handler (cdr entry)))
          (setq safe
                (or (equal regexp "\\`/:")
                    (equal regexp "\\`/[^/:]+:[^/:]*:")
                    (equal regexp "\\`/\\(?:-\\|[^/:|]\\{2,\\}\\):")
                    (string-suffix-p "\\(?::\\)\\([^\n\r]*\\'\\)" regexp)
                    (and (eq handler 'jka-compr-handler)
                         (equal regexp nelisp--remote-file-name-compression))
                    (and (eq handler 'epa-file-handler)
                         (equal regexp "\\.gpg\\(~\\|\\.~[0-9]+~\\)?\\'"))
                    (and (eq handler 'tramp-completion-file-name-handler)
                         (setq completion t))))))
      (setq files--truename-handler-snapshot
            (cons nelisp--remote-file-name-handlers
                  (and safe (if completion 'completion t))))))
  (let ((proof (cdr files--truename-handler-snapshot)))
    (and proof
         (or (eq proof t)
             (and (not (bound-and-true-p minibuffer-completing-file-name))
                  files--truename-tramp-completion
                  (eq files--truename-tramp-completion
                      (symbol-function 'tramp-completion-file-name-handler)))))))

(defun files--truename-tilde-local (filename)
  "Try the verified path after substituting HOME or a named home directory."
  (let ((tilde-file (nelisp--file-name-tilde-p filename))
        (tilde-directory (nelisp--file-name-tilde-p default-directory)))
    (when (and (or tilde-file tilde-directory)
               (stringp filename)
               (not search-spaces-regexp)
               (or (null file-name-handler-alist)
                   (and (nelisp--local-path-misses-remote-handlers-p
                         filename 'file-truename 'file-symlink-p 'expand-file-name)
                        (files--truename-prefix-handlers-local-p))))
      (let ((default-directory (if tilde-directory
                                   (nelisp--expand-local-tilde default-directory)
                                 default-directory)))
        (files--truename-existing-local
         #'ignore
         (if tilde-file (nelisp--expand-local-tilde filename) filename))))))

(defun files--truename-existing-local (fallback filename &optional counter prev-dirs)
  "Use the kernel's verified spelling of a plain, existing local FILENAME."
  (or (and (null counter) (null prev-dirs)
           ;; The short path also bounds the recursive depth of the GNU walk.
           (stringp filename)
           (or (< 2 (length filename) 198)
               ;; Anchor a bare dot before GNU's walk: a damaged relative
               ;; default-directory would otherwise recurse into itself.
               ;; Use the existing short-name rejection so ordinary callers
               ;; and recursive calls pay no extra predicate call.
               (and (equal filename ".")
                    (setq filename (expand-file-name filename))
                    (< 2 (length filename) 198)))
           (eq (aref filename 0) ?/)
           (not (eq (aref filename 1) ?/))
           (not (eq (aref filename (1- (length filename))) ?/))
           (nelisp--file-name-ascii-p filename)
           (not (nelisp--string-search "\0" filename 0))
           (not (nelisp--file-name-needs-normalization-p filename))
           (stringp default-directory)
           (nelisp--file-name-absolute-posix-p default-directory)
           (not (nelisp--string-search "\0" default-directory 0))
           (not search-spaces-regexp)
           (or (null file-name-handler-alist)
               (and (nelisp--local-path-misses-remote-handlers-p
                     filename 'file-truename 'file-symlink-p 'expand-file-name)
                    (nelisp--non-remote-file-name-p default-directory)
                    (or (null nelisp--remote-file-name-encryption)
                        (equal (get 'epa-file-handler 'operations)
                               '(write-region insert-file-contents)))
                    (files--truename-prefix-handlers-local-p)))
           ;; O_PATH | O_CLOEXEC obtains a descriptor without opening the
           ;; file for I/O.  Keep GNU's walk for links and unavailable paths.
           (let ((fd (nelisp--syscall-path-int 2 filename #o12000000)))
             (when (>= fd 0)
               (let ((resolved
                      (unwind-protect
                          (nelisp--syscall-readlink (format "/proc/self/fd/%d" fd))
                        (syscall-direct 3 fd 0 0 0 0 0))))
                 (when (equal resolved filename)
                   (if (multibyte-string-p filename)
                       (string-to-multibyte resolved)
                     (string-as-unibyte resolved)))))))
      (funcall fallback filename counter prev-dirs)))

(defvar files--truename-dispatcher nil
  "Byte-compiled entry point installed around the GNU truename walk.")

(defun files--install-truename-dispatcher ()
  "Install the local fast path with the GNU calling convention."
  (let ((original (symbol-function 'file-truename)))
    (when (and (byte-code-function-p original)
               (not (eq original files--truename-dispatcher)))
      (let* ((fallback
              (byte-compile
               `(lambda (filename counter prev-dirs)
                  (or (and (null counter) (null prev-dirs)
                           (files--truename-tilde-local filename))
                      (funcall ',original filename counter prev-dirs)))))
             (dispatcher
              (byte-compile
               `(lambda (filename &optional counter prev-dirs)
                  ,(documentation original t)
                  (files--truename-existing-local
                   ',fallback filename counter prev-dirs)))))
        (when (byte-code-function-p dispatcher)
          (setq files--truename-dispatcher dispatcher)
          (fset 'file-truename dispatcher))))))

(defun files--toggle-case (str)
  "Return STR with the case of each ASCII letter toggled.
Built with `concat'/`char-to-string' since reader strings are immutable."
  (let ((out "") (i 0) (n (length str)))
    (while (< i n)
      (let ((c (aref str i)))
        (setq out (concat out (char-to-string
                               (cond ((and (>= c ?a) (<= c ?z)) (- c 32))
                                     ((and (>= c ?A) (<= c ?Z)) (+ c 32))
                                     (t c))))))
      (setq i (1+ i)))
    out))

(defun files--has-letter-p (str)
  "Return non-nil if STR contains an ASCII letter."
  (let ((i 0) (n (length str)) (found nil))
    (while (and (< i n) (not found))
      (let ((c (aref str i)))
        (when (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z)))
          (setq found t)))
      (setq i (1+ i)))
    found))

(defun files--probe-case-insensitivity (path)
  "Probe case sensitivity at PATH or its nearest existing ancestor."
  (let ((path (directory-file-name path))
        (depth 0))
    (catch 'done
      (while (and (stringp path) (> (length path) 1) (< depth 64))
        (let ((base (file-name-nondirectory path)))
          (when (and (files--has-letter-p base) (file-exists-p path))
            (let* ((dir (file-name-directory path))
                   (toggled (concat dir (files--toggle-case base)))
                   (ino1 (files--stat-field path files--stat-off-ino))
                   (ino2 (and (file-exists-p toggled)
                              (files--stat-field toggled files--stat-off-ino))))
              (throw 'done (and ino1 ino2 (= ino1 ino2))))))
        (setq path (directory-file-name (file-name-directory path))
              depth (1+ depth)))
      nil)))

(when (files--install-fallback-function-p 'file-name-case-insensitive-p)
  (defun file-name-case-insensitive-p (filename)
    "Return non-nil if FILENAME is on a case-insensitive filesystem."
    (if (and (eq system-type 'gnu/linux)
             (null file-name-handler-alist)
             (stringp filename)
             (not (nelisp--string-search "\0" filename 0))
             (stringp default-directory)
             (nelisp--file-name-absolute-posix-p default-directory)
             (not (nelisp--string-search "\0" default-directory 0)))
        nil
      (let* ((path (files--expand-file-name filename))
             (handler (and file-name-handler-alist
                           (find-file-name-handler
                            path 'file-name-case-insensitive-p))))
        (cond
         (handler (funcall handler 'file-name-case-insensitive-p path))
         ;; GNU has no case-sensitivity pathconf selector on Linux.
         ((eq system-type 'gnu/linux) nil)
         (t (files--probe-case-insensitivity path)))))))

(defun files--mode-rwx (bits)
  "Return the 3-char rwx string for the low 3 BITS."
  (concat (if (= (logand bits 4) 0) "-" "r")
          (if (= (logand bits 2) 0) "-" "w")
          (if (= (logand bits 1) 0) "-" "x")))

(defun files--mode-string (mode)
  "Return the 10-char ls-style mode string for integer MODE (st_mode).
Omits the setuid/setgid/sticky special display."
  (let ((ifmt (logand mode #o170000)))
    (concat (cond ((= ifmt #o040000) "d")
                  ((= ifmt #o120000) "l")
                  ((= ifmt #o020000) "c")
                  ((= ifmt #o060000) "b")
                  ((= ifmt #o010000) "p")
                  ((= ifmt #o140000) "s")
                  (t "-"))
            (files--mode-rwx (logand (ash mode -6) 7))
            (files--mode-rwx (logand (ash mode -3) 7))
            (files--mode-rwx (logand mode 7)))))

(when (files--install-fallback-function-p 'file-modes)
  (defun file-modes (filename &optional flag)
    "Return the permission bits of FILENAME (st_mode masked to #o7777), or nil.
With FLAG `nofollow', use lstat(2) -- the symbolic link's own mode -- instead
of following the link."
    ;; GNU fileio.c expand_and_dir_to_file drops a trailing slash, and the
    ;; handler gets that absolute name.
    (let* ((filename (files--expanded-directory-file-name filename))
           (handler (files--handler 'file-modes filename)))
      (if handler (funcall handler 'file-modes filename flag)
        (let ((m (if (eq flag 'nofollow)
                     (files--lstat-field filename files--stat-off-mode)
                   (files--stat-field filename files--stat-off-mode))))
          (and m (logand m #o7777)))))))

(unless (or (and (fboundp 'nelisp--file-attributes-reference)
                 files--native-file-attributes)
            (not (files--install-fallback-function-p 'file-attributes)))
  (defun file-attributes (filename &optional _id-format)
    "Return the stat(2) attribute list of FILENAME.
Return nil when it is absent or cannot be expanded.
Order matches Emacs: (TYPE NLINK UID GID ATIME MTIME CTIME SIZE MODES
GID-CHANGE INODE DEVICE).  TYPE is the link target string for a symbolic
link, t for a directory, nil otherwise.  Uses lstat(2) (the link itself) with
a single stat via `nelisp--syscall-lstat-buf' + `ptr-read-u64'.  Times are
(TICKS . HZ) nanosecond timestamps.  A non-standard 13th element holds the
birth (creation) time as a (TICKS . HZ) timestamp via statx(2), or nil when
unavailable.  Degraded: the MODES string omits setuid/setgid/sticky display.
ID-FORMAT is ignored."
    ;; GNU dired.c suppresses conditions from expansion alone.
    (setq filename (condition-case nil
                       (files--expand-file-name filename)
                     (t nil)))
    (when (stringp filename)
      (let ((handler (and file-name-handler-alist
                          (find-file-name-handler filename 'file-attributes))))
        (cond
         (handler (funcall handler 'file-attributes filename _id-format))
         (files--native-file-attributes
          (funcall files--native-file-attributes filename _id-format))
         (t
          (let ((buf (or (files--lstat-buf filename) (files--stat-buf filename))))
            (when buf
              (let* ((mode (ptr-read-u64 buf files--stat-off-mode))
                     (ifmt (logand mode #o170000)))
                (list
                 (cond ((= ifmt #o120000) (or (files--readlink filename) t))
                       ((= ifmt #o040000) t)
                       (t nil))
                 (ptr-read-u64 buf files--stat-off-nlink)
                 (logand (ptr-read-u64 buf files--stat-off-uid) #xFFFFFFFF)
                 (logand (ptr-read-u64 buf files--stat-off-gid) #xFFFFFFFF)
                 (files--stat-time buf files--stat-off-atime files--stat-off-atime-nsec)
                 (files--stat-time buf files--stat-off-mtime files--stat-off-mtime-nsec)
                 (files--stat-time buf files--stat-off-ctime files--stat-off-ctime-nsec)
                 (ptr-read-u64 buf files--stat-off-size)
                 (files--mode-string (logand mode #xFFFF))
                 nil
                 (ptr-read-u64 buf files--stat-off-ino)
                 (ptr-read-u64 buf files--stat-off-dev)
                 (files--statx-btime filename)))))))))))

(defun files--time-to-seconds (time)
  "Convert a Lisp TIME value to integer seconds since the epoch.
nil means now (via `nl-current-unix-time'); an integer is used as-is; a float
is truncated; a (TICKS . HZ) timestamp folds to TICKS/HZ; a (HIGH LOW . _)
timestamp folds to HIGH*65536+LOW."
  (cond
   ((null time) (if (fboundp 'nl-current-unix-time) (nl-current-unix-time) 0))
   ((integerp time) time)
   ((floatp time) (truncate time))
   ((consp time)
    (let ((d (cdr time)))
      (if (consp d)
          (+ (* (car time) 65536) (car d))
        (/ (car time) d))))
   (t 0)))

(declare-function nl-ffi-memory-allocate "nl-ffi-memory" (byte-count))
(declare-function nl-ffi-memory-address "nl-ffi-memory" (owner))
(declare-function nl-ffi-memory-release "nl-ffi-memory" (owner))
(declare-function ptr-write-bytes "ext:nelisp-reader" (pointer bytes))
(declare-function ptr-write-u64 "ext:nelisp-reader" (pointer offset value))
(declare-function ptr-write-u8 "ext:nelisp-reader" (pointer offset value))
(declare-function syscall-direct "ext:nelisp-reader" (number a0 a1 a2 a3 a4 a5))

(defun files--set-file-times-nanoseconds (syscall filename time flag)
  "Set FILENAME's timestamps with the Linux utimensat SYSCALL."
  (require 'nl-ffi-memory)
  (let* ((ticks (and time (car (time-convert time files--nsec-per-sec))))
         (seconds (if time (floor ticks files--nsec-per-sec) 0))
         ;; Linux UTIME_NOW asks the kernel to obtain the time.
         (nanoseconds (if time (mod ticks files--nsec-per-sec) #x3FFFFFFF))
         (bytes (string-as-unibyte filename))
         (size (length bytes))
         (memory (nl-ffi-memory-allocate (+ 33 size))))
    (unwind-protect
        (let* ((times (nl-ffi-memory-address memory))
               (path (+ times 32)))
          (ptr-write-u64 times 0 seconds)
          (ptr-write-u64 times 8 nanoseconds)
          (ptr-write-u64 times 16 seconds)
          (ptr-write-u64 times 24 nanoseconds)
          (ptr-write-bytes path bytes)
          (ptr-write-u8 path size 0)
          (syscall-direct syscall -100 path times
                          (if (eq flag 'nofollow) #x100 0) 0 0))
      (nl-ffi-memory-release memory))))

(when (files--install-fallback-function-p 'set-file-times)
  (defun set-file-times (filename &optional time flag)
    "Set FILENAME's access and modification times to TIME.
TIME defaults to the current time.  FLAG of `nofollow' sets the times
on a symbolic link itself.  Return t on success."
    (let* ((path (files--expand-file-name filename))
           (handler (find-file-name-handler path 'set-file-times))
           ;; Linux uses different raw syscall numbers on the two targets.
           (syscall (and (memq system-type '(gnu/linux darwin))
                         (fboundp 'syscall-direct)
                         (cond ((eq system-type 'darwin) 280)
                               ((string-prefix-p "x86_64" system-configuration) 280)
                               ((string-prefix-p "aarch64" system-configuration) 88)))))
      (if handler
          (funcall handler 'set-file-times path time flag)
        (let ((rc (cond
                   (syscall (files--set-file-times-nanoseconds syscall path time flag))
                   ((fboundp 'nelisp--syscall-utimes)
                    (let ((seconds (files--time-to-seconds time)))
                      (nelisp--syscall-utimes path seconds seconds)))
                   (t (signal 'file-error
                              (list "set-file-times unavailable" filename))))))
          (when (< rc 0)
            (nelisp--signal-file-errno "Setting file times" rc (list path)))
          t)))))

(when (files--install-fallback-function-p 'char-before)
  (defun char-before (&optional pos)
  "Character before POS (or point) in the fallback current buffer, or nil."
  (unless (or (null pos) (integer-or-marker-p pos))
    (signal 'wrong-type-argument (list 'integer-or-marker-p pos)))
  (let* ((p (or pos (files--buffer-point-value)))
         (content (files--buffer-string-value))
         (idx (- p (point-min) 1)))
    (if (and (> p (point-min)) (<= p (point-max))
             (>= idx 0) (< idx (files--string-length content)))
        (aref content idx) nil))))
(when (files--install-fallback-function-p 'char-after)
  (defun char-after (&optional pos)
    "Character at POS (or point) in the fallback current buffer, or nil."
    (let* ((p (or pos (files--buffer-point-value)))
           (content (files--buffer-string-value))
           (idx (- p 1)))
      (if (and (>= idx 0) (< idx (files--string-length content)))
          (aref content idx) nil))))
(when (files--install-fallback-function-p 'following-char)
  (defun following-char ()
    "Character after point as a number, or 0 at end of the fallback buffer."
    (or (char-after) 0)))
(when (files--install-fallback-function-p 'preceding-char)
  (defun preceding-char ()
    "Character before point as a number, or 0 at start of the fallback buffer."
    (or (char-before) 0)))

;; --- column / line geometry on the fallback buffer (vendor-coverage batch3) --
;; Self-contained on the buffer content string + point (no dependency on the
;; other line-builtins layers), honouring tab stops.

(defun files--tab-width ()
  "Effective tab width for column math (default 8)."
  (if (and (boundp 'tab-width) (integerp tab-width) (> tab-width 0))
      tab-width
    8))

(defun files--bol-position (&optional pos)
  "Return the 1-indexed beginning-of-line position for POS (or point)."
  (let* ((content (files--buffer-string-value))
         (p (files--clip-point (or pos (files--buffer-point-value))))
         (i (1- p)))                    ; 0-indexed char at/after point
    (while (and (> i 0) (not (eq (aref content (1- i)) ?\n)))
      (setq i (1- i)))
    (1+ i)))

(defun files--native-buffer-p ()
  "Non-nil when the current buffer is native.
gnu562: such a buffer is read in place with `char-after' and `pos-bol',
which honour narrowing, instead of copying its text
(`files--buffer-string-value', `files--bol-position').  The copying
path indexes the accessible text from 1, so it must not be used for a
narrowed native buffer: `move-to-column' landed at `point-min' there,
which broke `fill-region-as-paragraph' under narrowing."
  (and (fboundp 'pos-bol)
       (files--host-buffer-available-p)))

(defun files--column-at (pos)
  "Return the zero-based display column of POS honouring tab stops."
  (if (files--native-buffer-p)
      (let* ((beg (point-min))
             (end (max beg (min pos (point-max))))
             (bol (if (eq end (point)) (pos-bol)
                    (let ((b end))
                      (while (and (> b beg) (not (eq (char-after (1- b)) ?\n)))
                        (setq b (1- b)))
                      b)))
             (tw (files--tab-width))
             (col 0))
        (while (< bol end)
          (let ((c (char-after bol)))
            (setq col (if (eq c ?\t)
                          (* (1+ (/ col tw)) tw)
                        (+ col (if (or (and (<= #x2e80 c #xa4cf))
                                        (and (<= #xac00 c #xd7a3))
                                        (and (<= #xf900 c #xfaff))
                                        (and (<= #xff01 c #xff60))
                                        (and (<= #xffe0 c #xffe6)))
                                   2
                                 (if (and (or (<= #x3fff80 c #x3fffff)
                                            (and (not enable-multibyte-characters)
                                                 (<= 128 c 255)))
                                        (not (vectorp (nelisp--display-table-glyphs
                                                       (nelisp--active-display-table) c))))
                                   4
                                   (char-width c)))))
                  bol (1+ bol))))
        col)
  (let* ((content (files--buffer-string-value))
         (bol (1- (files--bol-position pos)))   ; 0-indexed BOL
         (end (1- (files--clip-point pos)))     ; 0-indexed target
         (tw (files--tab-width))
         (col 0)
         (i bol))
    (while (< i end)
      (setq col (if (eq (aref content i) ?\t)
                    (* (1+ (/ col tw)) tw)
                  (+ col (char-width (aref content i)))))
      (setq i (1+ i)))
    col)))

;; Snapshot the line prefix once. `string-width' accounts for display
;; widths within each tab-delimited span, and tabs advance to the next stop.
;; indent.c scan_for_column over text with `invisible' or `display'
;; properties.  Static compositions and images count as their characters.
(defun files--column-scan-needed-p (from to)
  "Return non-nil when a property may change the columns of FROM..TO."
  (and (or (nelisp-buffer-overlays nelisp--current-buffer)
           (nelisp-buffer-text-properties nelisp--current-buffer)
           default-text-properties)
       (let ((found nil))
         (dolist (prop '(invisible display composition) found)
           (let ((pos from))
             (while (and (not found) (< pos to))
               (if (get-char-property pos prop) (setq found t)
                 (setq pos (next-single-char-property-change pos prop nil to)))))))))

(defun files--column-display-width (pos col)
  "Return (WIDTH . END) of the `display' property at POS in column COL, or nil.
This is indent.c check_display_width."
  (let* ((entry (get-char-property-and-overlay pos 'display))
         (val (car entry)) (width nil) (relative nil))
    (cond
     ((eq (car-safe val) 'space)
      (let* ((plist (cdr val)) (prop (plist-get plist :width))
             (small (lambda (n) (and (integerp n) (<= 0 n 2147483647)))))
        (setq relative (plist-get plist :relative-width))
        (cond
         ((funcall small prop) (setq width prop))
         ((funcall small relative) (setq width relative))
         ((and (floatp relative) (<= 0 relative 2147483647))
          (setq width (truncate (+ relative 0.5))))
         (t (setq prop (plist-get plist :align-to))
            (if (and (numberp prop) (<= col prop (+ col 2147483647)))
                (setq width (- (if (integerp prop) prop (truncate (+ prop 0.5)))
                               col)))))))
     ((stringp val) (setq width (string-width val)))
     ;; A terminal shows no image: GNU measures the character under it and
     ;; still skips the whole property.
     ((and (or (memq (car-safe val) '(image slice))
               (eq (car-safe (car-safe val)) 'slice))
           (not (and (fboundp 'display-graphic-p) (display-graphic-p))))
      (setq width (files--column-char-width (char-after pos)))))
    (if width
        (progn
          (when (and relative enable-multibyte-characters)
            (setq width (* width (files--column-char-width (char-after pos)))))
          (cons width
                (if (overlayp (cdr entry)) (overlay-end (cdr entry))
                  (or (next-single-property-change pos 'display) (point-max)))))
      ;; A whole static composition is as wide as `string-width' says; one
      ;; whose length no longer matches counts as its characters.
      (let ((header (car-safe (get-char-property pos 'composition))))
        (when (consp header)
          (let ((end (next-single-property-change pos 'composition nil (point-max))))
            (when (eql (car header) (- end pos))
              (cons (string-width (buffer-substring pos end)) end))))))))

(defun files--column-char-width (char)
  "Return the columns of CHAR, neither a tab nor a newline."
  (let ((glyphs (nelisp--display-table-glyphs (nelisp--active-display-table) char)))
    (cond ((vectorp glyphs) (length glyphs))
          ((or (< char 32) (= char 127)) (if ctl-arrow 2 4))
          ((< char 127) 1)
          ((or (not enable-multibyte-characters) (>= char #x3fff80)) 4)
          (t (char-width char)))))

(defun files--column-scan (goal end)
  "Scan the line of point to column GOAL or position END, whichever is first.
Return (COLUMN POSITION PREVIOUS-COLUMN), point unmoved."
  (let* ((width (files--tab-width)) (pos (pos-bol)) (next pos)
         (col 0) (previous 0) (last nil) (table (nelisp--active-display-table))
         (stop nil) shown)
    (while (and (not stop) (< pos end))
      (while (and (not stop) (= pos next))
        (setq next (next-single-char-property-change pos 'invisible nil end))
        ;; Text shown as an ellipsis still counts.
        (when (eq (invisible-p pos) t) (setq pos next))
        (when (>= pos end) (setq stop t)))
      (cond
       (stop)
       ((>= col goal) (setq stop t))
       (t
        (setq previous col
              last pos
              shown (files--column-display-width pos col))
        (when shown (setq col (+ col (car shown))))
        (if (and shown (> (cdr shown) pos))
            ;; As in GNU, a boundary jumped over is not looked at again.
            (setq pos (cdr shown))
          (let* ((char (char-after pos))
                 (glyphs (nelisp--display-table-glyphs table char)))
            (cond
             ((and (vectorp glyphs) (< char 128))
              ;; A glyph for a newline or a tab acts as that character.
              (let ((i 0))
                (while (and (not stop) (< i (length glyphs)))
                  (let* ((glyph (aref glyphs i))
                         (c (cond ((integerp glyph) (logand glyph #x3fffff))
                                  ((integerp (car-safe glyph)) (car glyph))
                                  (t ?\s))))
                    (cond ((or (= c ?\n) (and (= c ?\r) (eq selective-display t)))
                           (setq stop t))
                          ((= c ?\t) (setq col (* (1+ (/ col width)) width)))
                          (t (setq col (1+ col)))))
                  (setq i (1+ i)))))
             ((or (= char ?\n) (and (= char ?\r) (eq selective-display t)))
              (setq stop t))
             ((= char ?\t) (setq col (* (1+ (/ col width)) width)))
             (t (setq col (+ col (files--column-char-width char)))))
            (unless stop (setq pos (1+ pos))))))))
    (list col pos previous last)))

(defun files--current-column ()
  "Return point's column as GNU's `current-column' computes it."
  (if (files--column-scan-needed-p (pos-bol) (point))
      (car (files--column-scan most-positive-fixnum (point)))
    (files--plain-current-column)))

(defun files--plain-current-column ()
  "Return point's column when no property changes the width of the line."
  (let* ((end (point))
         (start (pos-bol))
         (text (buffer-substring-no-properties start end))
         (tab nil))
    ;; A byte from 128 on of a unibyte buffer shows as an octal escape, which
    ;; `string-width' counts only for the raw bytes of a multibyte string.
    (unless enable-multibyte-characters (setq text (string-to-multibyte text)))
    (setq tab (string-search "\t" text))
    (if (null tab)
        (string-width text)
      (let ((col 0) (from 0) (width (files--tab-width)))
        (while tab
          (setq col (+ col (string-width text from tab))
                col (* width (1+ (/ col width)))
                from (1+ tab)
                tab (string-search "\t" text from)))
        (+ col (string-width text from))))))

;; Standalone only: on host Emacs, which compiles this package, `current-column'
;; is a subr too and must stay.
(when (and files--standalone-runtime-p
           (fboundp 'current-column) (subrp (symbol-function 'current-column))
           (fboundp 'files--native-buffer-p))
  (fset 'current-column #'files--current-column)
  ;; The byte-code current-column opcode calls the captured provider.
  (let ((cell (and (boundp 'nelisp--bytecode-lisp-providers)
                   (assq 'current-column nelisp--bytecode-lisp-providers))))
    (when cell
      (setcdr cell #'files--current-column)
      (fset 'nelisp--bytecode-current-column #'files--current-column))))

(when (files--install-fallback-function-p 'current-indentation)
  (defun current-indentation ()
    "Return the indentation column of the current line (leading whitespace)."
    ;; gnu562: a native buffer (narrowed or not) is scanned in place from
    ;; `pos-bol'; the general path below copies the whole buffer twice
    ;; (the text, then again to find the line start: about 80 us).
    (if (files--native-buffer-p)
        (or (and (boundp 'nelisp--current-buffer)
                 (nelisp--gb-motion nelisp--current-buffer 5 (files--tab-width) nil))
        (let ((tw (files--tab-width)) (p (pos-bol)) (col 0) ch)
          (while (and (setq ch (char-after p)) (or (eq ch ?\s) (eq ch ?\t)))
            (setq col (if (eq ch ?\t) (* (1+ (/ col tw)) tw) (1+ col))
                  p (1+ p)))
          col))
    (let* ((content (files--buffer-string-value))
           (len (files--string-length content))
           (tw (files--tab-width))
           (i (1- (files--bol-position)))       ; 0-indexed BOL
           (col 0))
      (while (and (< i len)
                  (let ((ch (aref content i))) (or (eq ch ?\s) (eq ch ?\t))))
        (setq col (if (eq (aref content i) ?\t)
                      (* (1+ (/ col tw)) tw)
                    (1+ col)))
        (setq i (1+ i)))
      col))))

(when (files--install-fallback-function-p 'move-to-column)
  (defun move-to-column (column &optional force)
    "Move point to COLUMN on the current line; return the column reached.
With FORCE t, pad a too-short line with spaces to reach COLUMN."
    (unless (and (integerp column) (>= column 0))
      (signal 'wrong-type-argument (list 'wholenump column)))
    (if (files--native-buffer-p)
        (let* ((tw (files--tab-width)) (p (pos-bol)) (col 0) (prev nil) ch
               ;; Properties can hide text or show something else.
               (scanned
                (and (files--column-scan-needed-p p (pos-eol))
                     (files--column-scan column (point-max))))
               ;; The native scan moves point itself, or answers nil when a
               ;; character or setting is one only the loop below handles.
               (native
                (and (not scanned) (fboundp 'nelisp--gb-move-column)
                     (not (and (boundp 'selective-display) selective-display))
                     (nelisp--gb-move-column
                      nelisp--current-buffer column
                      (if (and (boundp 'ctl-arrow) (not ctl-arrow)) (- tw) tw)
                      (or (and (boundp 'buffer-display-table) buffer-display-table)
                          (and (boundp 'standard-display-table)
                               standard-display-table))
                      (and (boundp 'cjk-char-width-table-list)
                           char-width-table))))
               ;; Without display-table glyphs for ASCII, every printable character
               ;; is one column wide, so runs of them can be skipped with
               ;; the native `skip-chars-forward' instead of per-character
               ;; `char-width' calls.
               (ascii-runs
                (and (not native) (not scanned) (> column 0)
                     (if (fboundp 'nelisp--display-table-ascii-plain-p)
                         (let ((table (nelisp--active-display-table)))
                           (or (null table)
                               (nelisp--display-table-ascii-plain-p table)))
                       (not (or (and (boundp 'buffer-display-table)
                                     buffer-display-table)
                                (and (boundp 'standard-display-table)
                                     standard-display-table)))))))
          (cond
           (scanned
            (setq col (car scanned) p (nth 1 scanned) prev (nth 2 scanned))
            (goto-char p))
           (native
            (setq col native
                  p (point)))
           (t
            (setq prev 0)
            (while (and (< col column)
                        (setq ch (char-after p))
                        (not (eq ch ?\n)))
              (if (and ascii-runs (<= 32 ch 126))
                  (let* ((remaining (- column col))
                         (run
                          (cond
                           ((eq remaining 1) remaining)
                           ((eq remaining 2)
                            ;; CH already accounts for the first column.
                            (let ((next (char-after (1+ p))))
                              (if (and next (<= 32 next 126)) remaining 1)))
                           (t
                            (save-excursion
                              (goto-char p)
                              (skip-chars-forward
                               " -~" (min (point-max) (+ p remaining))))))))
                    (setq prev (+ col run -1)
                          col (+ col run)
                          p (+ p run)))
                (setq prev col
                      col (if (eq ch ?\t) (* (1+ (/ col tw)) tw) (+ col (if (and (>= ch 128) (not enable-multibyte-characters))
                                                                            4 (char-width ch))))
                      p (1+ p))))
            (files--native-goto-char-fn p)))
          ;; indent.c Fmove_to_column: with FORCE, a tab that overshoots
          ;; COLUMN becomes spaces up to COLUMN followed by indentation to
          ;; the tab's old end, and point stays at COLUMN.
          ;; The last character scanned: invisible text may follow it.
          (when (and force (> col column)
                     (eq (char-after (if scanned (nth 3 scanned) (1- p))) ?\t))
            (goto-char (if scanned (nth 3 scanned) (1- p)))
            ;; The column before the tab, below COLUMN since the scan went on.
            (unless prev (setq prev (current-column)))
            (insert-char ?\s (- column prev) t)
            (delete-char 1)
            (let ((goal (point)))
              (indent-to col)
              (goto-char goal))
            (setq col column))
          ;; A line that ends before COLUMN is extended with `indent-to',
          ;; which uses tabs when `indent-tabs-mode' allows.
          (when (and (eq force t) (< col column))
            (indent-to column)
            (setq col column))
          col)
      (let* ((content (files--buffer-string-value))
             (len (files--string-length content))
             (tw (files--tab-width))
             (pos (1- (files--bol-position)))      ; 0-indexed scan cursor
             (col 0))
        (while (and (< pos len)
                    (< col column)
                    (not (eq (aref content pos) ?\n)))
          (setq col (if (eq (aref content pos) ?\t)
                        (* (1+ (/ col tw)) tw)
                      (1+ col)))
          (setq pos (1+ pos)))
        (files--set-buffer-point-value (1+ pos))
        (when (and (eq force t) (< col column))
          (let ((n (- column col)))
            (when (> n 0)
              (insert-char ?\s n t)
              (setq col column))))
        col))))

(when (files--install-fallback-function-p 'indent-to)
  (defun indent-to (column &optional minimum)
    "Indent from point to COLUMN, at least MINIMUM (default 0) columns.
Use tabs before spaces when `indent-tabs-mode' is non-nil, like GNU
`indent-to'.  Return the column reached."
    (unless (fixnump column) (signal 'wrong-type-argument (list 'fixnump column)))
    (unless (or (null minimum) (fixnump minimum))
      (signal 'wrong-type-argument (list 'fixnump minimum)))
    (let* ((cur (if (files--native-buffer-p) (files--current-column)
                  (files--column-at (files--buffer-point-value))))
           ;; A negative MINIMUM can answer less than the current column.
           (target (max column (+ cur (or minimum 0))))
           (tw (if (and (boundp 'tab-width) (integerp tab-width)
                        (> tab-width 0))
                   tab-width 8)))
      (when (> (- target cur) 67108864)
        (nelisp--memory-full))
      (when (and (/= target cur) (boundp 'indent-tabs-mode) indent-tabs-mode)
        (let ((tabs (- (/ target tw) (/ cur tw))))
          (when (/= tabs 0)
            ;; indent.c Findent_to: Finsert_char (..., Qt) inherits the
            ;; sticky properties of the neighbouring text.
            (when (> tabs 0) (insert-char ?\t tabs t))
            (setq cur (* (/ target tw) tw)))))
      (when (> target cur)
        (insert-char ?\s (- target cur) t))
      target)))

(when (files--install-fallback-function-p 'count-lines)
  (defun count-lines (start end)
    "Return the number of lines between START and END (Emacs semantics)."
    (let* ((content (files--buffer-string-value))
           (len (files--string-length content))
           (lo (max 0 (1- (min start end))))     ; 0-indexed first char
           (hi (min len (1- (max start end))))   ; 0-indexed end (exclusive)
           (n 0)
           (i lo))
      (while (< i hi)
        (when (eq (aref content i) ?\n) (setq n (1+ n)))
        (setq i (1+ i)))
      (if (and (/= start end) (> hi lo) (not (eq (aref content (1- hi)) ?\n)))
          (1+ n)
        n))))

(when (files--install-fallback-function-p 'file-directory-p)
  (defun file-directory-p (&rest arguments)
  "Return non-nil if FILENAME names a directory, following symlinks."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'file-directory-p (length arguments))))
  (let ((filename (car arguments)))
    (let ((local (if (and (eq system-type 'gnu/linux)
                         (fboundp 'nelisp--local-file-test)
                         (or (null file-name-handler-alist)
                             (and (fboundp 'nelisp--local-file-name-operation-p)
                                  (nelisp--local-file-name-operation-p
                                   filename default-directory 'file-directory-p
                                   'directory-file-name))))
                    (nelisp--local-file-test filename default-directory t)
                  1)))
      (if (eq local 1)
           (let* ((stat-field (and (eq system-type 'gnu/linux)
                                   (fboundp 'nelisp--syscall-stat-field)))
                  (path (if (and stat-field (null file-name-handler-alist))
                            (files--expand-file-name filename)
                          (files--expanded-directory-file-name filename)))
                  (handler (and file-name-handler-alist
                                (find-file-name-handler path 'file-directory-p))))
             (cond
              (handler (funcall handler 'file-directory-p path))
              (stat-field
               (= (logand (nelisp--syscall-stat-field path 24) #o170000) #o040000))
              (files--native-file-directory-p
               (funcall files--native-file-directory-p path))
              ((fboundp 'nelisp--syscall-path-int)
               (= 0 (nelisp--syscall-path-int files--syscall-access
                                              (concat path "/.") files--ok-exist)))
              (t (let ((length (length filename)))
                   (and (> length 0) (eq (aref filename (1- length)) ?/))))))
         local)))))
;; Only fill when the runtime has no `make-directory': current NeLisp ships a
;; real one, and the old no-op broke `make-directory' with PARENTS and
;; `make-temp-file' DIR-FLAG (audit 2026-09-29).
(unless (fboundp 'make-directory)
  (defun make-directory (_dir &optional _parents)
    "No-op: the runtime has no mkdir; the parent directory is assumed to exist."
    nil))

;; --- file / directory removal via the reader's `nelisp--syscall-path' -------
;; Linux x86_64 syscall numbers (the standalone reader's only target).
(defconst files--syscall-unlink 87 "Linux x86_64 unlink(2) syscall number.")
(defconst files--syscall-rmdir 84 "Linux x86_64 rmdir(2) syscall number.")
(defconst files--syscall-rename 82 "Linux x86_64 rename(2) syscall number.")
(defconst files--syscall-link 86 "Linux x86_64 link(2) syscall number.")
(defconst files--syscall-symlink 88 "Linux x86_64 symlink(2) syscall number.")
(defconst files--syscall-chmod 90 "Linux x86_64 chmod(2) syscall number.")

(when (files--install-fallback-function-p 'delete-file)
  (defun delete-file (filename &optional _trash)
    "Delete FILENAME via the reader's `nelisp--syscall-path' unlink(2).
Signals `file-error' on kernel failure (rc < 0).  TRASH is ignored."
    (cond
     (files--native-delete-file
      (funcall files--native-delete-file filename))
     ((fboundp 'nelisp--syscall-path)
        (let ((rc (nelisp--syscall-path files--syscall-unlink
                                        (files--expand-file-name filename))))
          (when (< rc 0)
          (signal 'file-error (list "Removing old name" filename rc)))))
     (t
      (signal 'file-error
              (list "delete-file unavailable (no nelisp--syscall-path)" filename))))
    nil))

(when (files--install-fallback-function-p 'delete-directory)
  (defun delete-directory (directory &optional recursive trash)
    "Delete DIRECTORY.
When the native `delete-directory' is available (host runtime) it is used and
honours RECURSIVE/TRASH.  On the standalone reader only an empty directory can
be removed via `nelisp--syscall-path' rmdir(2); RECURSIVE and TRASH are then
ignored.  Signals `file-error' on kernel failure (rc < 0)."
    (cond
     (files--native-delete-directory
      (funcall files--native-delete-directory directory recursive trash))
     ((fboundp 'nelisp--syscall-path)
      (let ((rc (nelisp--syscall-path files--syscall-rmdir
                                      (files--expand-file-name directory))))
        (when (< rc 0)
          (files--signal-file-error "Removing directory" rc
                                    (list (files--expand-file-name directory))))))
     (t
      (signal 'file-error
              (list "delete-directory unavailable (no nelisp--syscall-path)"
                    directory))))
    nil))

(when (files--install-fallback-function-p 'rename-file)
  (defun rename-file (file newname &optional ok-if-already-exists)
    "Rename FILE to NEWNAME via the reader's `nelisp--syscall-path2' rename(2).
A NEWNAME that is a directory name names a directory to move into.
Without OK-IF-ALREADY-EXISTS an existing NEWNAME signals
`file-already-exists'; an integer asks first, as GNU does."
    (let* ((source (files--expand-file-name file))
           (target (files--expand-file-name
                    (if (directory-name-p newname)
                        (concat newname
                                (file-name-nondirectory
                                 (directory-file-name file)))
                      newname)))
           (handler (or (files--handler 'rename-file source)
                        (files--handler 'rename-file target))))
      (cond
       (handler (funcall handler 'rename-file source target ok-if-already-exists))
       ((fboundp 'nelisp--syscall-path2)
        (when (and (or (not ok-if-already-exists)
                       (integerp ok-if-already-exists))
                   (files--access-ok-p target files--ok-exist)
                   (not (and ok-if-already-exists
                             (yes-or-no-p
                              (format "File %s already exists; rename to it anyway? "
                                      target)))))
          (signal 'file-already-exists
                  (list "File already exists" target)))
        (let ((rc (nelisp--syscall-path2 files--syscall-rename source target)))
          (when (< rc 0)
            (files--signal-file-error "Renaming" rc (list source target))))
        nil)
       (t (signal 'file-error
                  (list "rename-file unavailable (no nelisp--syscall-path2)" file)))))))

(declare-function nelisp--signal-file-errno "nelisp-stdlib-prelude" (operation status paths))

(defun files--signal-file-error (operation rc names)
  "Signal a file error for OPERATION, negative errno RC, and NAMES."
  (nelisp--signal-file-errno operation rc names))

(defun files--create-link (syscall target name overwrite operation action)
  "Create a link using SYSCALL, replacing NAME only when OVERWRITE permits.
TARGET is passed unchanged.  OPERATION and ACTION describe errors and prompts."
  (let ((rc (nelisp--syscall-path2 syscall target name)))
    (when (= rc -17)
      (unless (and overwrite
                   (or (not (integerp overwrite))
                       (yes-or-no-p
                        (format "File %s already exists; %s anyway? " name action))))
        (signal 'file-already-exists (list "File already exists" name)))
      (let ((removed (nelisp--syscall-path files--syscall-unlink name)))
        (when (< removed 0)
          (files--signal-file-error "Removing old name" removed (list name))))
      (setq rc (nelisp--syscall-path2 syscall target name)))
    (when (< rc 0)
      (files--signal-file-error operation rc (list target name)))))

(when (files--install-fallback-function-p 'add-name-to-file)
  (defun add-name-to-file (oldname newname &optional ok-if-already-exists)
    "Make a hard link NEWNAME to OLDNAME via the reader's `nelisp--syscall-path2'
link(2).  OK-IF-ALREADY-EXISTS permits replacing an existing NEWNAME."
    (unless (stringp oldname)
      (signal 'wrong-type-argument (list 'stringp oldname)))
    (unless (stringp newname)
      (signal 'wrong-type-argument (list 'stringp newname)))
    (setq oldname (files--expand-file-name oldname)
          newname (files--expand-file-name newname))
    (when (eq (aref newname (1- (length newname))) ?/)
      (setq newname (concat newname (file-name-nondirectory oldname))))
    (let ((handler (files--file-name-handler 'add-name-to-file oldname newname)))
      (if handler
          (funcall handler 'add-name-to-file oldname newname
                   ok-if-already-exists)
        (if (fboundp 'nelisp--syscall-path2)
            (files--create-link files--syscall-link oldname newname
                                ok-if-already-exists "Adding new name"
                                "make it a new name")
          (signal 'file-error
                  (list "add-name-to-file unavailable (no nelisp--syscall-path2)"
                        oldname)))
        nil))))

(when (files--install-fallback-function-p 'make-symbolic-link)
  (defun make-symbolic-link (target linkname &optional ok-if-already-exists)
    "Make a symbolic link LINKNAME pointing at TARGET via the reader's
`nelisp--syscall-path2' symlink(2).  TARGET is stored verbatim (not
expanded -- a symlink target may legitimately be relative); LINKNAME is
the path where the link is created.  Signals `file-error' on kernel
failure (rc < 0).  OK-IF-ALREADY-EXISTS permits replacing an existing link."
    (unless (stringp target)
      (signal 'wrong-type-argument (list 'stringp target)))
    (unless (stringp linkname)
      (signal 'wrong-type-argument (list 'stringp linkname)))
    (when (integerp ok-if-already-exists)
      (cond
       ((and (> (length target) 0) (eq (aref target 0) ?~))
        (setq target (files--expand-file-name target)))
       ((and (> (length target) 1) (equal (substring target 0 2) "/:"))
        (setq target (substring target 2)))))
    (setq linkname (files--expand-file-name linkname))
    ;; fileio.c: a directory name takes TARGET's last component, and
    ;; loses its slash when that is empty.
    (when (eq (aref linkname (1- (length linkname))) ?/)
      (let ((base (file-name-nondirectory target)))
        (setq linkname (if (equal base "")
                           (directory-file-name linkname)
                         (concat linkname base)))))
    (let ((handler (files--file-name-handler 'make-symbolic-link
                                             target linkname)))
      (if handler
          (funcall handler 'make-symbolic-link target linkname
                   ok-if-already-exists)
        (if (fboundp 'nelisp--syscall-path2)
            (files--create-link files--syscall-symlink target linkname
                                ok-if-already-exists "Making symbolic link"
                                "make it a link")
          (signal 'file-error
                  (list "make-symbolic-link unavailable (no nelisp--syscall-path2)"
                        linkname)))
        nil))))

(when (files--install-fallback-function-p 'set-file-modes)
  (defun set-file-modes (filename mode &optional flag)
    "Set the permission bits of FILENAME to MODE via the reader's
`nelisp--syscall-path-int' chmod(2).  MODE is the integer permission bits
\(e.g. #o644).  Signals a file error on kernel failure.  Only a file name
handler uses FLAG."
    ;; GNU fileio.c Fset_file_modes checks MODE, then FILENAME.
    (unless (fixnump mode)
      (signal 'wrong-type-argument (list 'fixnump mode)))
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (let ((handler (files--handler 'set-file-modes filename))
          (path (files--expand-file-name filename)))
      (cond
       (handler (funcall handler 'set-file-modes path mode flag))
       ((fboundp 'nelisp--syscall-path-int)
        (let ((rc (nelisp--syscall-path-int files--syscall-chmod path mode)))
          (when (< rc 0) (files--signal-file-error "Doing chmod" rc (list path)))))
       (t (signal 'file-error
                  (list "set-file-modes unavailable (no nelisp--syscall-path-int)"
                        filename)))))))

;; Bridge the file reader to the standalone reader's `rdf' primitive (the only
;; file-read entry point baked into target/nelisp).  files--read-file-text
;; prefers `nelisp--syscall-read-file'; provide it on top of `rdf'.  `rdf'
;; returns "" for a missing OR empty file, so an empty result on its own
;; cannot tell "missing" from "exists but is empty" apart.
;;
;; Mapping every empty `rdf' result straight to nil (pre-2026-09-28) picked
;; "missing" unconditionally, which is wrong for a genuinely empty existing
;; file -- e.g. a freshly `make-temp-file'd path, before anything has been
;; written to it.  `insert-file-contents' then signalled `file-error'
;; ("Cannot read file") for a file that was actually there and readable,
;; just empty (caught via the S6.4 usable-progress smoke: `find-file-
;; noselect' on a brand-new temp file failed here before any edit/save).
;; Disambiguate with an independent existence check instead of guessing:
;; `file-exists-p' does not depend on reading any bytes, so it still tells
;; the two cases apart when `rdf' cannot.
(when (and (fboundp 'rdf) (fboundp 'nelisp--write-stderr-line))
  ;; Keep path expansion and empty-file compatibility on top of rdf.
  ;; RAW preserves literal file bytes at the native boundary.  The
  ;; standalone marker leaves the host Emacs reader untouched.
  (defun nelisp--syscall-read-file (filename &optional raw)
    (let* ((expanded (files--expand-file-name filename))
           (s (if raw (rdf expanded raw) (rdf expanded))))
      (cond
       ((and (stringp s) (> (length s) 0)) s)
       ((file-exists-p expanded) "")
       (t nil)))))

;; Fixed GNU bytecode buffer opcodes call frozen Lisp providers.  Refresh
;; editing providers after this file has installed the public fallback
;; functions; emacs-buffer-builtins may have captured the earlier native
;; insert primitive before this module loaded.  Bind `indent-to' too because
;; its prelude adapter captured that earlier insert function.
(when (and (boundp 'nelisp--bytecode-lisp-providers)
           (fboundp 'nelisp--bytecode-insert))
  (let ((public-delete-region (symbol-function 'delete-region)))
    (defun files--bytecode-delete-region (start end)
      "Run public DELETE-REGION for fixed bytecode opcodes.
The public function records the deletion (undo.c record_delete)."
      (funcall public-delete-region start end))
    (dolist (name '(insert delete-region indent-to))
      (when (fboundp name)
        (let ((entry (assq name nelisp--bytecode-lisp-providers)))
          (when entry
            ;; The public `insert' already records undo, including partial
            ;; insertions that signal.  Use the same owner for bytecode.
            (setcdr entry (if (eq name 'delete-region) #'files--bytecode-delete-region
                            (symbol-function name)))
            (fset (intern (concat "nelisp--bytecode-" (symbol-name name)))
                  (cdr entry))))))))

(provide 'files-standalone-buffer)

;;; files-standalone-buffer.el ends here
