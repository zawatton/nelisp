;;; emacs-cc-editfns-2.el --- editfns C primitives -*- lexical-binding: t; -*-

(unless (fboundp 'insert-before-markers-and-inherit)
  (defun insert-before-markers-and-inherit (&rest args)
    "Insert text at point, relocating markers and inheriting properties."
    (dolist (arg args)
      (unless (or (stringp arg) (characterp arg))
        (signal 'wrong-type-argument (list 'char-or-string-p arg))))
    (let ((text (apply #'concat args)))
      (insert-before-markers text)
      (when (> (length text) 0)
        (let ((props (text-properties-at (1- (point)))))
          (when props (add-text-properties (- (point) (length text)) (point) props)))))))

(unless (fboundp 'insert-byte)
  (defun insert-byte (byte count &optional inherit)
    "Insert COUNT copies of BYTE (0..255), optionally inheriting properties."
    (unless (fixnump byte) (signal 'wrong-type-argument (list 'fixnump byte)))
    (unless (<= 0 byte 255)
      (signal 'args-out-of-range (list byte 0 255)))
    (insert-char (if (and (>= byte 128) enable-multibyte-characters)
                     (+ #x3FFF00 byte)
                   byte)
                 count inherit)))

(defun emacs-cc-editfns-2--message-or-box (format-string args)
  "Format FORMAT-STRING with ARGS, echo it, and return the text.
GNU Emacs 31.1 in batch mode shows no dialog and writes only an empty
message line to stderr, whatever the text is."
  (let ((text (and format-string
                   (apply #'format-message format-string args))))
    (if noninteractive (message "")
      (if text (message "%s" text) (message nil)))
    text))

(unless (fboundp 'message-box)
  (defun message-box (format-string &rest args)
    "Display a message in a dialog box if possible, otherwise in the echo area."
    (emacs-cc-editfns-2--message-or-box format-string args)))

(unless (fboundp 'message-or-box)
  (defun message-or-box (format-string &rest args)
    "Display a message in a dialog box or in the echo area."
    (emacs-cc-editfns-2--message-or-box format-string args)))

(unless (fboundp 'position-bytes)
  (defun position-bytes (position)
    "Return the byte position for character position POSITION, or nil out of range."
    (let* ((buffer (current-buffer))
           (pos (if (markerp position)
                    (or (marker-position position)
                        (error "Marker does not point anywhere"))
                  position)))
      (unless (integerp pos)
        (signal 'wrong-type-argument (list 'integer-or-marker-p position)))
      (when (<= 1 pos (1+ (nelisp-buffer-len buffer)))
        (1+ (nelisp--gb-c2b buffer (1- pos)))))))

(unless (fboundp 'replace-region-contents)
  (defun replace-region-contents (beg end source &optional max-secs _max-costs inherit)
    "Replace BEG..END with SOURCE, returning non-nil on a comparison replacement."
    (let ((start-check (if (markerp beg) (marker-position beg) beg))
          (end-check (if (markerp end) (marker-position end) end)))
      (unless (and (integerp start-check) (integerp end-check)
                   (<= (point-min) start-check end-check) (<= end-check (point-max)))
        (signal 'args-out-of-range (list (current-buffer) start-check end-check))))
    ;; GNU calls a function SOURCE with the buffer narrowed to the region
    ;; and replaces with what it returns.
    (when (and (functionp source) (not (stringp source)))
      (setq source (save-excursion
                     (save-restriction
                       (narrow-to-region beg end)
                       (goto-char (point-min))
                       (funcall source)))))
    (let* ((text (cond ((stringp source) source)
                       ((bufferp source) (with-current-buffer source (buffer-substring (point-min) (point-max))))
                       ((and (vectorp source) (= (length source) 3) (bufferp (aref source 0)))
                        (with-current-buffer (aref source 0)
                          (buffer-substring (aref source 1) (aref source 2))))
                       (t (signal 'wrong-type-argument (list '(or string buffer vector) source)))))
           (finish (if (markerp end) (marker-position end) end))
           (start (if (markerp beg) (marker-position beg) beg))
           (opoint (point))
           (saved-mark (and (mark t) (mark t))))
      ;; Unless MAX-SECS is 0, GNU diffs the old and new text and touches
      ;; only what changed, so point, markers and properties in the
      ;; unchanged parts survive.  Trimming the common prefix and suffix
      ;; gives the same result for a single contiguous change.
      (unless (and (numberp max-secs) (<= max-secs 0))
        (let* ((old (buffer-substring-no-properties start finish))
               (olen (length old)) (nlen (length text))
               (pre 0) (suf 0))
          (while (and (< pre olen) (< pre nlen)
                      (eq (aref old pre) (aref text pre)))
            (setq pre (1+ pre)))
          (while (and (< suf (- olen pre)) (< suf (- nlen pre))
                      (eq (aref old (- olen suf 1)) (aref text (- nlen suf 1))))
            (setq suf (1+ suf)))
          (setq text (substring text pre (- nlen suf))
                start (+ start pre)
                finish (- finish suf))))
      (goto-char start)
      (delete-region start finish)
      (goto-char start)
      (if inherit (insert-before-markers-and-inherit text) (insert text))
      ;; Point as GNU leaves it: unchanged before the region, at the end
      ;; of the new text inside it, shifted by the size change after it.
      (goto-char (cond ((<= opoint start) opoint)
                       ((<= opoint finish) (+ start (length text)))
                       (t (+ opoint (- (length text) (- finish start))))))
      (when saved-mark
        (set-marker (mark-marker)
                    (cond ((<= finish saved-mark)
                           (+ saved-mark (- (length text) (- finish start))))
                          ((> saved-mark start)
                           (+ start (min (- saved-mark start) (length text))))
                          (t saved-mark))))
      t)))

(unless (fboundp 'translate-region-internal)
  (defun translate-region-internal (start end table)
    "Translate characters between START and END according to TABLE; return count changed."
    ;; editfns.c validate_region accepts integer and marker bounds in either order.
    (when (markerp start) (setq start (marker-position start)))
    (when (markerp end) (setq end (marker-position end)))
    (when (and (integerp start) (integerp end) (> start end))
      (setq start (prog1 end (setq end start))))
    (unless (and (integerp start) (integerp end)
                 (<= (point-min) start end) (<= end (point-max)))
      (signal 'args-out-of-range (list (current-buffer) start end)))
    (unless (or (stringp table) (char-table-p table))
      (signal 'args-out-of-range (list (current-buffer) start end)))
    ;; editfns.c Ftranslate_region_internal: modify_text (START, END)
    ;; checks the region once, before any change; each
    ;; character is then replaced in place, keeping its properties and
    ;; point.
    ;; Point is an integer here: a marker would slide back over the
    ;; delete-then-insert that stands for GNU's in-place replacement.
    (when (fboundp 'emacs-buffer-builtins--barf-if-buffer-read-only)
      (emacs-buffer-builtins--barf-if-buffer-read-only
       start (if (= start end) nil end)))
    ;; ... and runs before-change-functions for START..END once, then one
    ;; after-change call per replaced character (signal_after_change).
    (when (fboundp 'emacs-buffer-builtins--run-change-hook)
      (emacs-buffer-builtins--run-change-hook 'before-change-functions start end))
    (let ((count 0) (pos start) (checked t) (saved (point))
          (saved-mark (and (mark t) (mark t))))
      (unwind-protect
          (while (< pos end)
            (let* ((old (char-after pos))
                   (new (if (stringp table) (and (< old (length table)) (aref table old)) (aref table old))))
              ;; A char-table value is a character or a vector of characters
              ;; that replaces this one; any other value changes nothing.
              (when (or (vectorp new) (and (characterp new) (/= old new)))
                (unless checked
                  (when (fboundp 'emacs-buffer-builtins--barf-if-buffer-read-only)
                    (emacs-buffer-builtins--barf-if-buffer-read-only pos end))
                  (setq checked t))
                (let ((props (text-properties-at pos)) (inhibit-read-only t)
                      (inhibit-modification-hooks t))
                  (goto-char pos) (delete-char 1)
                  (if (vectorp new)
                      (let ((added (1- (length new))))
                        (insert (concat new))
                        (set-text-properties pos (point) props)
                        (when (> saved pos) (setq saved (+ saved added)))
                        (when (and saved-mark (> saved-mark pos))
                          (setq saved-mark (+ saved-mark added)))
                        ;; The count is of the characters put in.
                        (setq end (+ end added) pos (+ pos added)
                              count (+ count added)))
                    (insert new)
                    (set-text-properties pos (1+ pos) props)))
                (when (fboundp 'emacs-buffer-builtins--run-change-hook)
                  (emacs-buffer-builtins--run-change-hook
                   'after-change-functions pos (1+ pos) 1))
                (setq count (1+ count)))
              (setq pos (1+ pos))))
        (goto-char saved)
        (when saved-mark
          (set-marker (mark-marker) saved-mark)))
      count)))

(unless (fboundp 'transpose-regions)
  (defun transpose-regions (startr1 endr1 startr2 endr2 &optional leave-markers)
    "Transpose two nonoverlapping regions without changing buffer size."
    (let* ((a (min startr1 endr1)) (b (max startr1 endr1))
           (c (min startr2 endr2)) (d (max startr2 endr2)))
      ;; editfns.c Ftranspose_regions: the regions may come in either order.
      (when (< c a)
        (setq a (prog1 c (setq c a)) b (prog1 d (setq d b))))
      (unless (and (<= (point-min) a b c d) (<= d (point-max)) (<= b c))
        (signal 'args-out-of-range (list (current-buffer) a b)))
      ;; editfns.c Ftranspose_regions: modify_text (START1, END2) checks the
      ;; whole span before anything changes, so a read-only part leaves
      ;; the buffer untouched.
      (when (and (< a d) (fboundp 'emacs-buffer-builtins--barf-if-buffer-read-only))
        (emacs-buffer-builtins--barf-if-buffer-read-only a d))
      (let* ((x (buffer-substring a b)) (y (buffer-substring c d))
             (inhibit-read-only t)
             (pt (point))
             ;; editfns.c transpose_markers: a position inside either region
             ;; or between them moves with its text; LEAVE-MARKERS keeps
             ;; every marker (and point) where it was.
             (map (lambda (p)
                    (cond (leave-markers p)
                          ((and (<= a p) (< p b)) (+ (- p a) (- d (- b a))))
                          ((and (<= b p) (< p c)) (+ p (- (- d c) (- b a))))
                          ((and (<= c p) (< p d)) (+ (- p c) a))
                          (t p))))
             (table (and (fboundp 'nelisp-buffer--marker-table)
                         (fboundp 'nelisp-buffer--ambient)
                         (condition-case nil
                             (nelisp-buffer--marker-table (nelisp-buffer--ambient nil))
                           (error nil))))
             (markers nil))
        (when (hash-table-p table)
          (maphash (lambda (m _)
                     (let ((p (and (markerp m) (marker-position m))))
                       (when (and p (<= a p) (<= p d))
                         (push (cons m p) markers))))
                   table))
        ;; transpose_regions notifies once for START1..END2.
        (when (fboundp 'emacs-buffer-builtins--run-change-hook)
          (emacs-buffer-builtins--run-change-hook 'before-change-functions a d))
        ;; Undo records are whole replacements, not the deletions and
        ;; insertions used to make them: two for regions of one length,
        ;; else one for START1..END2 (record_change).
        (let* ((record (and (boundp 'buffer-undo-list)
                            (not (eq buffer-undo-list t))
                            (fboundp 'files--record-delete)
                            (< a d)))
               (unmodified (and record (not (buffer-modified-p))))
               (two (and record (= (- b a) (- d c)) (< b c)))
               (old (and record (not two) (buffer-substring a d)))
               (list nil))
          (when record
            (unless (local-variable-p 'buffer-undo-list)
              (make-local-variable 'buffer-undo-list))
            (setq list buffer-undo-list)
            (setq buffer-undo-list t))
          (unwind-protect
              (let ((inhibit-modification-hooks t))
                (delete-region c d) (goto-char c) (insert x)
                (delete-region a b) (goto-char a) (insert y))
            (when record
              (setq buffer-undo-list list)))
          (when record
            (cond
             (two
              (files--record-delete a x pt unmodified nil)
              (files--record-insert a b nil)
              (files--record-delete c y pt nil nil)
              (files--record-insert c d nil))
             (t
              (files--record-delete a old pt unmodified nil)
              (files--record-insert a d nil)))))
        (when (fboundp 'emacs-buffer-builtins--run-change-hook)
          (emacs-buffer-builtins--run-change-hook 'after-change-functions a d (- d a)))
        (dolist (entry markers)
          (set-marker (car entry) (funcall map (cdr entry))))
        (goto-char (funcall map pt)))
      nil)))

(provide 'emacs-cc-editfns-2)
;;; emacs-cc-editfns-2.el ends here
