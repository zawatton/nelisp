;;; emacs-cc-search-1.el --- POSIX search primitives -*- lexical-binding: t; -*-

;;; Code:

(defvar nelisp--command-implementation-specs)

(defun emacs-cc-search-1--string-match (regexp string start inhibit)
  (let ((m (nelisp-rx-string-match regexp string (or start 0))))
    (when m
      (unless inhibit
        (nelisp-ec-rx-match-data-to-ec 0 m))
      (plist-get m :start))))

(defvar cache-long-scans t)
(defvar emacs-cc-search-1--newline-cache nil
  "Buffer-local newline cache: t before its first diagnostic snapshot.
A snapshot contains the modification tick, accessible bounds and positions.")
(make-variable-buffer-local 'cache-long-scans)
(make-variable-buffer-local 'emacs-cc-search-1--newline-cache)
(put 'emacs-cc-search-1--newline-cache 'permanent-local t)

(defun emacs-cc-search-1--cache-buffer ()
  "Return the base buffer that owns the current buffer's newline cache."
  (or (buffer-base-buffer) (current-buffer)))

(defun emacs-cc-search-1--start-newline-scan (&rest _args)
  "Record newline cache creation or removal after successful line motion."
  (let ((enabled cache-long-scans)
        (indirect (buffer-base-buffer)))
    (if (not indirect)
        ;; gnu562: a base buffer owns its cache (`--cache-buffer' is the
        ;; current buffer), so update it without the buffer switch, which
        ;; cost every line motion about 4 us.
        (if enabled
            (unless emacs-cc-search-1--newline-cache
              (setq emacs-cc-search-1--newline-cache t))
          (setq emacs-cc-search-1--newline-cache nil))
      (with-current-buffer (emacs-cc-search-1--cache-buffer)
        ;; An indirect buffer cannot toggle a cache against its base policy.
        (when (or (not indirect) (eq (not enabled) (not cache-long-scans)))
          (if enabled
              (unless emacs-cc-search-1--newline-cache
                (setq emacs-cc-search-1--newline-cache t))
            (setq emacs-cc-search-1--newline-cache nil)))))))

(defun emacs-cc-search-1--newline-positions ()
  "Scan accessible text for newline character positions without line motion."
  (let* ((start (point-min))
         (text (buffer-substring-no-properties start (point-max)))
         (index 0) (positions nil))
    (while (< index (length text))
      (when (= (aref text index) 10)
        (push (+ start index) positions))
      (setq index (1+ index)))
    (vconcat (nreverse positions))))

(defsubst emacs-cc-search-1--note-line-motion ()
  "Record newline-cache state after line motion; cheap when nothing changes."
  (if (or emacs-buffer-builtins--indirect-made
          (> (hash-table-count emacs-buffer--indirect-base-by-name) 0))
      (emacs-cc-search-1--start-newline-scan)
    ;; The buffer-local cache belongs to this buffer. No lookup or buffer
    ;; switch is needed in the absence of indirect buffers.
    (if cache-long-scans
        (unless emacs-cc-search-1--newline-cache
          (setq emacs-cc-search-1--newline-cache t))
      (when emacs-cc-search-1--newline-cache
        (setq emacs-cc-search-1--newline-cache nil)))))

(defmacro emacs-cc-search-1--with-line-cache (&rest body)
  "Evaluate BODY, marking a successful scan when the cache needs it."
  `(prog1 (progn ,@body)
     (when (or emacs-buffer-builtins--indirect-made
               (not (eq (not emacs-cc-search-1--newline-cache)
                        (not cache-long-scans))))
       (emacs-cc-search-1--note-line-motion))))

(defun emacs-cc-search-1--text-fields-p (root)
  "Return non-nil when fields can affect the current buffer.
The legacy tp-tail slot holds the buffer's lazy presence flag: nil means
unexamined, plain means no fields, and fields is a conservative positive.
Relevant mutations invalidate it; position queries never revalidate it.
Categories and exposed interval plists remain conservative positives."
  (let* ((buffer nelisp--current-buffer)
         (state (nelisp-buffer-tp-tail buffer)))
    (cond
     ((or (assq 'field char-property-alias-alist)
          (plist-get default-text-properties 'field)) t)
     ((eq state 'plain) nil)
     ((eq state 'fields) t)
     (t
      (let ((tree (nelisp-buffer-overlays buffer))
            (found (and nelisp--syntax-exposed-buffers
                        (gethash (or (buffer-base-buffer) buffer)
                                 nelisp--syntax-exposed-buffers))))
        (when (and root (not found))
          (let ((low 0) (high (aref root 4)))
            (nelisp--tp-do-span (node start root low high stop)
                                (let ((plist (aref node 3)))
                                  (when (or (plist-get plist 'field) (plist-get plist 'category))
                                    (setq found t stop t))))))
        (when (and (not found) tree
                   (not (= 0 (logand (aref tree 3) 8))))
          ;; Tree flags are monotone. After a removal, inspect the surviving
          ;; plists once so ordinary face overlays can regain a negative.
          (let ((iterator (nelisp-itree--iter-start tree -1 most-positive-fixnum 3))
                node)
            (while (and (not found) (setq node (nelisp-itree--iter-next iterator)))
              (let ((plist (nelisp-ov--plist (aref node 0))))
                (when (or (plist-get plist 'field) (plist-get plist 'category))
                  (setq found t))))))
        (setf (nelisp-buffer-tp-tail buffer) (if found 'fields 'plain))
        found)))))

(defmacro emacs-cc-search-1--line-position (scan n escape)
  "Run SCAN with N, consulting fields only when they can affect motion."
  `(let ((position (,scan ,n)))
     (if (and (not inhibit-field-text-motion)
              (or (not (eq (nelisp-buffer-tp-tail nelisp--current-buffer) 'plain))
                  (and char-property-alias-alist
                       (assq 'field char-property-alias-alist))
                  (and default-text-properties
                       (plist-get default-text-properties 'field)))
              (emacs-cc-search-1--text-fields-p
               (nelisp-buffer-text-properties nelisp--current-buffer)))
         (constrain-to-field position (point) ,escape t)
       position)))

(defvar emacs-cc-search-1--original-forward-line-function nil)
(defvar emacs-cc-search-1--original-beginning-of-line-function nil)
(defvar emacs-cc-search-1--original-end-of-line-function nil)

(defun emacs-cc-search-1--scope-motion-providers ()
  "Restore captured primitive entries before hiding private command aliases.
The command installer copies their declarations without changing primitive
identity or introducing a call wrapper."
  (unless nelisp--command-implementation-specs
    (setq nelisp--command-implementation-specs (make-hash-table :test 'eq)))
  (dolist (entry '((forward-line emacs-cc-search-1--original-forward-line-function
                    emacs-cc-search-1--original-forward-line
                    emacs-cc-search-1--forward-line-scan)
                   (beginning-of-line emacs-cc-search-1--original-beginning-of-line-function
                    emacs-cc-search-1--original-beginning-of-line
                    emacs-cc-search-1--beginning-of-line-scan)
                   (end-of-line emacs-cc-search-1--original-end-of-line-function
                    emacs-cc-search-1--original-end-of-line
                    emacs-cc-search-1--end-of-line-scan)))
    (let ((implementation (symbol-value (cadr entry))))
      (when implementation
        (dolist (provider (cddr entry)) (fset provider implementation))
        ;; Raw builtins have no Lisp declaration to copy; their public
        ;; command metadata can be scoped directly to the imported name.
        (unless (nelisp--lisp-primitive-p implementation)
          (puthash implementation
                   (vector (list (cons (car entry) '(interactive "^p"))) (cddr entry))
                   nelisp--command-implementation-specs))))))

(when (fboundp 'nelisp--repr)
  (unless (fboundp 'emacs-cc-search-1--forward-line-scan)
    (defalias 'emacs-cc-search-1--forward-line-scan
      (symbol-function 'forward-line))
    (defalias 'emacs-cc-search-1--line-beginning-position-scan
      (symbol-function 'line-beginning-position))
    (defalias 'emacs-cc-search-1--line-end-position-scan
      (symbol-function 'line-end-position))
    (defalias 'emacs-cc-search-1--beginning-of-line-scan (symbol-function 'beginning-of-line))
    (defalias 'emacs-cc-search-1--end-of-line-scan (symbol-function 'end-of-line))
    (defalias 'emacs-cc-search-1--original-line-beginning-position
      (symbol-function 'emacs-cc-search-1--line-beginning-position-scan))
    ;; Preserve the old private captures without another wrapper or call.
    (defalias 'emacs-cc-search-1--original-line-end-position
      (symbol-function 'emacs-cc-search-1--line-end-position-scan)))
  (unless emacs-cc-search-1--original-forward-line-function
    (setq emacs-cc-search-1--original-forward-line-function
          (symbol-function 'emacs-cc-search-1--forward-line-scan)))
  (unless emacs-cc-search-1--original-beginning-of-line-function
    (setq emacs-cc-search-1--original-beginning-of-line-function
          (symbol-function 'emacs-cc-search-1--beginning-of-line-scan)))
  (unless emacs-cc-search-1--original-end-of-line-function
    (setq emacs-cc-search-1--original-end-of-line-function
          (symbol-function 'emacs-cc-search-1--end-of-line-scan)))
  (emacs-cc-search-1--scope-motion-providers)
  ;; Public names must share the canonical pinned closures. Separate public
  ;; definitions leave the native rows attached only to unused internal names.
  (defun emacs-cc-search-1--line-beginning-position (&optional n)
    "Return the start of the Nth line from point, respecting fields."
    (emacs-cc-search-1--with-line-cache
     (emacs-cc-search-1--line-position
      emacs-cc-search-1--line-beginning-position-scan n (not (= (or n 1) 1)))))
  (defun emacs-cc-search-1--line-end-position (&optional n)
    "Return the end of the Nth line from point, respecting fields."
    (emacs-cc-search-1--with-line-cache
     (emacs-cc-search-1--line-position
      emacs-cc-search-1--line-end-position-scan n nil)))
  (defun emacs-cc-search-1--forward-line (&optional n)
    "Move forward N lines (default 1), returning the number left to move."
    (emacs-cc-search-1--with-line-cache
     (emacs-cc-search-1--forward-line-scan n)))
  (defun emacs-cc-search-1--beginning-of-line (&optional n)
    "Move to the beginning of the Nth line, counting from the current one."
    (emacs-cc-search-1--with-line-cache
     (if (nelisp--gb-motion nelisp--current-buffer 3 n nil)
      nil
    ;; The native motion declines anything but a fixnum.
    (when (and n (not (fixnump n)))
      (signal 'wrong-type-argument (list 'fixnump n)))
    (emacs-cc-search-1--beginning-of-line-scan n))))
  (defun emacs-cc-search-1--end-of-line (&optional n)
    "Move to the end of the Nth line, counting from the current one."
    (emacs-cc-search-1--with-line-cache
     (if (nelisp--gb-motion nelisp--current-buffer 4 n nil)
      nil
    ;; The native motion declines anything but a fixnum.
    (when (and n (not (fixnump n)))
      (signal 'wrong-type-argument (list 'fixnump n)))
    (emacs-cc-search-1--end-of-line-scan n))))
  (dolist (entry '((forward-line . emacs-cc-search-1--forward-line)
                   (line-beginning-position . emacs-cc-search-1--line-beginning-position)
                   (line-end-position . emacs-cc-search-1--line-end-position)
                   (beginning-of-line . emacs-cc-search-1--beginning-of-line)
                   (end-of-line . emacs-cc-search-1--end-of-line)))
    (fset (car entry) (symbol-function (cdr entry))))
  ;; Command specs belong to the public callable, excluding private providers.
  (unless nelisp--command-implementation-specs
    (setq nelisp--command-implementation-specs (make-hash-table :test 'eq)))
  (dolist (entry '((beginning-of-line emacs-cc-search-1--beginning-of-line)
                   (end-of-line emacs-cc-search-1--end-of-line)))
    (puthash (symbol-function (car entry))
             (vector (list (cons (car entry) '(interactive "^p"))) (cdr entry))
             nelisp--command-implementation-specs)))


(unless (fboundp 'newline-cache-check)
  (defun newline-cache-check (&optional buffer)
    "Return cached and scanned newline position vectors for BUFFER.

BUFFER defaults to the current buffer.  Return nil if no cache exists
or `cache-long-scans' is nil.  Line motion creates the cache lazily."
    (unless (or (null buffer) (bufferp buffer))
      (signal 'wrong-type-argument (list 'bufferp buffer)))
    (when (buffer-live-p (or buffer (current-buffer)))
      (with-current-buffer (or buffer (current-buffer))
        (with-current-buffer (emacs-cc-search-1--cache-buffer)
          (when (and cache-long-scans emacs-cc-search-1--newline-cache)
            (let* ((tick (buffer-chars-modified-tick))
                   (start (point-min)) (end (point-max))
                   (cache emacs-cc-search-1--newline-cache))
              (unless (and (consp cache) (equal (car cache) tick)
                           (= (nth 1 cache) start) (= (nth 2 cache) end))
                (setq cache (list tick start end
                                  (emacs-cc-search-1--newline-positions))
                      emacs-cc-search-1--newline-cache cache))
              (vector (copy-sequence (nth 3 cache))
                      (emacs-cc-search-1--newline-positions)))))))))

(unless (fboundp 'posix-looking-at)
  (defun posix-looking-at (regexp &optional inhibit-modify)
    "Return t if text after point matches REGEXP according to Posix rules."
    (unless (stringp regexp)
      (signal 'wrong-type-argument (list 'stringp regexp)))
    (if inhibit-modify
        (save-match-data (and (looking-at regexp) t))
      (and (looking-at regexp) t))))

(unless (fboundp 'posix-search-backward)
  (defun posix-search-backward (&rest args)
  "Search backward from point for match for REGEXP according to Posix rules."
  (unless (<= 1 (length args) 4)
    (signal 'wrong-number-of-arguments
            (list 'posix-search-backward (length args))))
  (let ((regexp (nth 0 args))
        (bound (nth 1 args))
        (noerror (nth 2 args))
        (count (nth 3 args)))
    (let ((n (or count 1)) (result nil))
      (if (< n 0)
          (posix-search-forward regexp bound noerror (- n))
        (while (> n 0)
          (setq result (re-search-backward regexp bound noerror))
          (unless result (setq n 0))
          (when result (setq n (1- n))))
        result)))))

(unless (fboundp 'posix-search-forward)
  (defun posix-search-forward (regexp &optional bound noerror count)
    "Search forward from point for match for REGEXP according to Posix rules."
    (let ((n (or count 1)) (result nil))
      (if (< n 0)
          (posix-search-backward regexp bound noerror (- n))
        (while (> n 0)
          (setq result (re-search-forward regexp bound noerror))
          (unless result (setq n 0))
          (when result (setq n (1- n))))
        result))))

(unless (fboundp 'posix-string-match)
  (defun posix-string-match (regexp string &optional start inhibit-modify)
    "Return index of start of first match for Posix REGEXP in STRING, or nil."
    (unless (stringp regexp) (signal 'wrong-type-argument (list 'stringp regexp)))
    (unless (stringp string) (signal 'wrong-type-argument (list 'stringp string)))
    ;; GNU's compiled pattern buffer is 64K.
    (when (> (length regexp) 65536)
      (signal 'invalid-regexp (list "Regular expression too big")))
    (emacs-cc-search-1--string-match regexp string start inhibit-modify)))

(unless (fboundp 're--describe-compiled)
  (defun re--describe-compiled (regexp &optional raw)
    "Return a string describing the compiled form of REGEXP."
    (unless (stringp regexp) (signal 'wrong-type-argument (list 'stringp regexp)))
    (if raw
        ;; Expose a stable textual representation when the runtime has no
        ;; GNU regexp bytecode object.
        (format "%S" (nelisp-rx-compile regexp))
      (signal 'error (list "Not available: rebuild with --enable-checking")))))

(provide 'emacs-cc-search-1)
;;; emacs-cc-search-1.el ends here
