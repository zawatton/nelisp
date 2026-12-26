;;; emacs-cc-minibuf-1.el --- GNU minibuf.c primitives -*- lexical-binding: t; -*-

;;; Code:

(defun emacs-cc-minibuf-1--buffer-names ()
  "Return the names of live buffers in buffer-list order."
  (let (names)
    (dolist (buffer (buffer-list))
      (when (buffer-live-p buffer)
        (let ((name (buffer-name buffer)))
          (when name (push name names)))))
    (nreverse names)))

(defun emacs-cc-minibuf-1--flex-byte-subsequence-p (pat str plen slen)
  "Check GNU's case-sensitive byte prefilter using character bounds."
  (let ((pat (with-suppressed-warnings ((obsolete string-as-unibyte))
               (string-as-unibyte pat)))
        (str (with-suppressed-warnings ((obsolete string-as-unibyte))
               (string-as-unibyte str)))
        (p 0)
        (s 0))
    (while (and (< p plen) (< s slen))
      (when (= (aref pat p) (aref str s))
        (setq p (1+ p)))
      (setq s (1+ s)))
    (= p plen)))

(defun emacs-cc-minibuf-1--flex-columns (pat index str start slen fold bytewise)
  "Return matching columns of STR, starting at START, for PAT's INDEX."
  (let (columns)
    (if (and bytewise (not fold))
        (let ((needle (substring-no-properties pat index (1+ index)))
              column)
          (while (setq column (string-search needle str start))
            (push column columns)
            (setq start (1+ column))))
      (let* ((char (aref pat index))
             (target (if fold (downcase char) char)))
        (while (< start slen)
          (let ((candidate (aref str start)))
            (when (= target (if fold (downcase candidate) candidate))
              (push start columns)))
          (setq start (1+ start)))))
    (nreverse columns)))

(defun emacs-cc-minibuf-1--flex-match (pat str)
  "Return GNU Gotoh cost and character positions for PAT in STR."
  (unless (stringp pat) (signal 'wrong-type-argument (list 'stringp pat)))
  (unless (stringp str) (signal 'wrong-type-argument (list 'stringp str)))
  (let* ((plen (length pat))
         (slen (length str))
         (fold completion-ignore-case)
         (bytewise (and (= plen (string-bytes pat))
                        (= slen (string-bytes str)))))
    (when (and (> plen 0) (<= plen slen)
               (<= (* (1+ plen) (1+ slen)) 65536)
               (or fold bytewise
                   (emacs-cc-minibuf-1--flex-byte-subsequence-p pat str plen slen)))
      (let ((infinity 655360)
            (index 0) previous backtrack best-column best-cost)
        (while (and (< index plen) (or (= index 0) previous))
          (let ((columns (emacs-cc-minibuf-1--flex-columns
                          pat index str (if previous (1+ (caar previous)) 0)
                          slen fold bytewise))
                (gap-base infinity)
                (row-base infinity)
                current recoverable)
            (setq best-cost infinity)
            (dolist (column columns)
              (let ((diagonal (1- column)))
                ;; Only matching cells have a finite M.  Across previous
                ;; columns before the diagonal, min(M[k] - k) suffices to
                ;; price a gap from any one of them: 10 + (column - k - 2).
                (while (and previous (< (caar previous) diagonal))
                  (setq gap-base (min gap-base (- (cdar previous) (caar previous))))
                  (setq previous (cdr previous)))
                (let ((cost (if (= index 0)
                                (if (= column 0) 0 5)
                              (min (+ gap-base column 8)
                                   (if (and previous (= (caar previous) diagonal))
                                       (cdar previous)
                                     infinity)))))
                  (when (< cost infinity)
                    (push (cons column cost) current)
                    ;; GNU backtracks through cells where M < D.  Here D is
                    ;; the best earlier M plus 10 to open and 1 per extra gap.
                    (let ((offset (- cost column)))
                      (when (< offset (+ row-base 9))
                        (push column recoverable))
                      (setq row-base (min row-base offset)))
                    (when (< cost best-cost)
                      (setq best-column column best-cost cost))))))
            (push recoverable backtrack)
            (setq previous (nreverse current))
            (setq index (1+ index))))
        (when (and (= index plen) previous)
          (let ((column best-column)
                (matches (list best-column)))
            (dolist (row (cdr backtrack))
              (while (and row (>= (car row) column))
                (setq row (cdr row)))
              (setq column (if (< column 0) (1- column) (or (car row) -1)))
              (push column matches))
            (cons best-cost matches)))))))

;; minibuf.c DEFVAR_LISP: GNU `read-passwd' (auth-source.el) binds it.
(unless (boundp 'read-hide-char)
  (defvar read-hide-char nil
    "Whether to hide input characters in noninteractive mode."))

(unless (fboundp 'abort-minibuffers)
  (defun abort-minibuffers ()
    "Abort the current minibuffer."
    (if (and (fboundp 'minibufferp) (minibufferp))
        (abort-recursive-edit)
      (error "Not in a minibuffer"))))

(unless (fboundp 'completion--flex-cost-gotoh)
  (defun completion--flex-cost-gotoh (pat str)
    "Compute cost of PAT matching STR using modified Gotoh algorithm."
    (emacs-cc-minibuf-1--flex-match pat str)))

(defun emacs-cc-minibuf-1--innermost-p (buffer)
  "Return t if BUFFER (default current) is the most nested active minibuffer.
This is minibuf.c's notion: the minibuffer stack lives in
`emacs-minibuffer--buffers', innermost first."
  (let ((target (or buffer (current-buffer))))
    (and (bufferp target)
         (boundp 'emacs-minibuffer--buffers)
         (eq target (car emacs-minibuffer--buffers))
         t)))

(unless (fboundp 'innermost-minibuffer-p)
  (defun innermost-minibuffer-p (&optional buffer)
    "Return t if BUFFER is the most nested active minibuffer."
    (emacs-cc-minibuf-1--innermost-p buffer)))

(unless (fboundp 'internal-complete-buffer)
  (defun internal-complete-buffer (string predicate flag)
    "Perform completion on buffer names."
    (cond ((null flag) (try-completion string (emacs-cc-minibuf-1--buffer-names) predicate))
          ;; minibuf.c: empty input does not offer the internal buffers,
          ;; whose names start with a space.
          ((eq flag t)
           (let ((names (all-completions string (emacs-cc-minibuf-1--buffer-names) predicate)))
             (if (> (length string) 0)
                 names
               (let (shown)
                 (dolist (name names (nreverse shown))
                   (unless (and (> (length name) 0) (eq (aref name 0) ?\s))
                     (push name shown)))))))
          ((eq flag 'lambda) (test-completion string (emacs-cc-minibuf-1--buffer-names) predicate))
          ((eq flag 'metadata) '(metadata (category . buffer) (cycle-sort-function . identity)))
          (t nil))))

(unless (fboundp 'minibuffer-contents-no-properties)
  (defun minibuffer-contents-no-properties ()
    "Return user input in a minibuffer, without text-properties."
    (buffer-substring-no-properties (minibuffer-prompt-end) (point-max))))

(unless (fboundp 'minibuffer-innermost-command-loop-p)
  (defun minibuffer-innermost-command-loop-p (&optional buffer)
    "Return t if BUFFER is a minibuffer at the current command loop level.
Minibuffers here never start a nested command loop, so this is the
innermost-minibuffer test."
    (emacs-cc-minibuf-1--innermost-p buffer)))

(unless (fboundp 'read-variable)
  (defun read-variable (prompt &optional default-value)
    "Read the name of a user option and return it as a symbol."
    (unless (stringp prompt) (signal 'wrong-type-argument (list 'stringp prompt)))
    (let* ((default (if (consp default-value) (car default-value) default-value))
           (answer (condition-case err
                       (completing-read prompt obarray
                                        (lambda (symbol)
                                          (and (custom-variable-p symbol)
                                               (stringp symbol)))
                                        t nil nil default)
                     (emacs-minibuffer-no-input
                      (signal 'end-of-file (list "Error reading from stdin"))))))
      (intern answer))))

(unless (fboundp 'set-minibuffer-window)
  (defun set-minibuffer-window (window)
    "Specify which minibuffer window to use for the minibuffer."
    (unless (windowp window) (signal 'wrong-type-argument (list 'windowp window)))
    (unless (window-minibuffer-p window)
      (signal 'error (list "Window is not a minibuffer window")))
    (setq minibuffer-window window)))

;; Variables GNU defines in minibuf.c (DEFVAR_*), read by the genuine GNU
;; minibuffer.el.  Defaults match GNU Emacs 31.1.
(defvar minibuffer-completing-file-name nil
  "Non-nil means completing file names.")
(defvar minibuffer-allow-text-properties nil
  "Non-nil means `read-from-minibuffer' should not discard text properties.")
(defvar minibuffer-help-form nil
  "Value that `help-form' takes on inside the minibuffer.")
(defvar history-add-new-input t
  "Non-nil means to add new elements in history.")
(defvar read-buffer-function nil
  "If this is non-nil, `read-buffer' does its work by calling this function.")
(defvar read-buffer-completion-ignore-case nil
  "Non-nil means completion ignores case when reading a buffer name.")
(defvar read-expression-history nil
  "A history list for arguments that are Lisp expressions to evaluate.")
(defvar minibuffer-follows-selected-frame t
  "t means the active minibuffer always displays on the selected frame.")
(defvar read-minibuffer-restore-windows t
  "Non-nil means restore window configurations on exit from minibuffer.")

;; keyboard.c DEFVARs read by `minibuffer-setup-on-screen-keyboard'.
(defvar last-event-frame nil
  "The frame on which the last input event was received.")
(defvar last-event-device nil
  "The name of the input device that generated the last event.")

(provide 'emacs-cc-minibuf-1)
;;; emacs-cc-minibuf-1.el ends here
