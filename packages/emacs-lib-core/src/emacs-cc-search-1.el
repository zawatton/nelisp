;;; emacs-cc-search-1.el --- POSIX search primitives -*- lexical-binding: t; -*-

;;; Code:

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

(defun emacs-cc-search-1--forward-line (&optional n)
  (prog1 (emacs-cc-search-1--original-forward-line n)
    (emacs-cc-search-1--note-line-motion)))

(defun emacs-cc-search-1--line-beginning-position (&optional n)
  (prog1 (emacs-cc-search-1--original-line-beginning-position n)
    (emacs-cc-search-1--note-line-motion)))

(defun emacs-cc-search-1--line-end-position (&optional n)
  (prog1 (emacs-cc-search-1--original-line-end-position n)
    (emacs-cc-search-1--note-line-motion)))

(defun emacs-cc-search-1--beginning-of-line (&optional n)
  (prog1 (emacs-cc-search-1--original-beginning-of-line n)
    (emacs-cc-search-1--note-line-motion)))

(defun emacs-cc-search-1--end-of-line (&optional n)
  (prog1 (emacs-cc-search-1--original-end-of-line n)
    (emacs-cc-search-1--note-line-motion)))

(defvar emacs-cc-search-1--original-forward-line-function nil)
(defvar emacs-cc-search-1--original-beginning-of-line-function nil)
(defvar emacs-cc-search-1--original-end-of-line-function nil)

(defun emacs-cc-search-1--original-forward-line (&optional n)
  (funcall emacs-cc-search-1--original-forward-line-function n))

(defun emacs-cc-search-1--original-beginning-of-line (&optional n)
  (funcall emacs-cc-search-1--original-beginning-of-line-function n))

(defun emacs-cc-search-1--original-end-of-line (&optional n)
  (funcall emacs-cc-search-1--original-end-of-line-function n))

;; The host keeps its C cache.  Standalone line primitives can be prebound,
;; so capture their entries after the buffer shims load.  Keep each facade
;; a named closure without lexical captures so it can install an FXIR row.
(defun emacs-cc-search-1--install-newline-line-motion-wrappers ()
  "Install the standalone newline-cache wrappers around line motion."
  (unless (get 'forward-line 'emacs-cc-search-1--newline-wrapped)
  (dolist (entry '((forward-line emacs-cc-search-1--original-forward-line
                    emacs-cc-search-1--original-forward-line-function
                    emacs-cc-search-1--forward-line)
                   (line-beginning-position emacs-cc-search-1--original-line-beginning-position)
                   (line-end-position emacs-cc-search-1--original-line-end-position)
                   (beginning-of-line emacs-cc-search-1--original-beginning-of-line
                    emacs-cc-search-1--original-beginning-of-line-function
                    emacs-cc-search-1--beginning-of-line)
                   (end-of-line emacs-cc-search-1--original-end-of-line
                    emacs-cc-search-1--original-end-of-line-function
                    emacs-cc-search-1--end-of-line)))
    (let ((function (car entry)))
      (if (= (length entry) 2)
          ;; These position functions are not commands.  Preserve the old
          ;; direct function-cell copy and avoid a wrapper on this hot path.
          (fset (cadr entry) (symbol-function function))
        (set (nth 2 entry) (symbol-function function))
        (fset function (symbol-function (nth 3 entry))))))
    ;; Public motion commands need their own interactive function objects:
    ;; function-cell copies preserve command status, while an interactive-form
    ;; symbol property does not.  Keep the bodies inline with the private
    ;; helpers so motion does not pay for another funcall layer.
    (fset 'beginning-of-line
          (lambda (&optional n)
            (interactive "^p")
            (prog1 (emacs-cc-search-1--original-beginning-of-line n)
              (emacs-cc-search-1--note-line-motion))))
    (fset 'end-of-line
          (lambda (&optional n)
            (interactive "^p")
            (prog1 (emacs-cc-search-1--original-end-of-line n)
              (emacs-cc-search-1--note-line-motion))))
    (put 'forward-line 'emacs-cc-search-1--newline-wrapped t)))

(when (and (fboundp 'nelisp--repr)
           (not (get 'forward-line 'emacs-cc-search-1--newline-wrapped)))
  (emacs-cc-search-1--install-newline-line-motion-wrappers))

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
  (defun posix-search-backward (regexp &optional bound noerror count)
    "Search backward from point for match for REGEXP according to Posix rules."
    (let ((n (or count 1)) (result nil))
      (if (< n 0)
          (posix-search-forward regexp bound noerror (- n))
        (while (> n 0)
          (setq result (re-search-backward regexp bound noerror))
          (unless result (setq n 0))
          (when result (setq n (1- n))))
        result))))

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
