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

(progn
  (defun replace-region-contents (&rest arguments)
  "Replace BEG..END with SOURCE, returning non-nil on a comparison replacement."
  (unless (<= 3 (length arguments) 6)
    (signal 'wrong-number-of-arguments
            (list 'replace-region-contents (length arguments))))
  (apply #'emacs-cc-editfns-2--replace-region-contents arguments))

  (defun emacs-cc-editfns-2--replace-region-contents
    (beg end source &optional max-secs _max-costs inherit)
  "Implementation for `replace-region-contents'."
  (let ((start-check (if (markerp beg) (marker-position beg) beg))
        (end-check (if (markerp end) (marker-position end) end)))
    (unless (and (integerp start-check) (integerp end-check)
                 (<= (point-min) start-check end-check) (<= end-check (point-max)))
      (signal 'args-out-of-range (list (current-buffer) start-check end-check))))
  (when (and (functionp source) (not (stringp source)))
    (setq source (save-excursion
                   (save-restriction
                     (narrow-to-region beg end)
                     (goto-char (point-min))
                     (funcall source)))))
  (let* ((text (cond ((stringp source) source)
                     ((bufferp source)
                      (with-current-buffer source
                        (buffer-substring (point-min) (point-max))))
                     ((and (vectorp source) (= (length source) 3)
                           (bufferp (aref source 0)))
                      (with-current-buffer (aref source 0)
                        (buffer-substring (aref source 1) (aref source 2))))
                     (t (signal 'wrong-type-argument
                                (list '(or string buffer vector) source)))))
         (finish (if (markerp end) (marker-position end) end))
         (start (if (markerp beg) (marker-position beg) beg))
         (opoint (point)))
    (unless (and (numberp max-secs) (<= max-secs 0))
      (let* ((old (buffer-substring-no-properties start finish))
             (olen (length old)) (nlen (length text)) (pre 0) (suf 0))
        (while (and (< pre olen) (< pre nlen) (eq (aref old pre) (aref text pre)))
          (setq pre (1+ pre)))
        (while (and (< suf (- olen pre)) (< suf (- nlen pre))
                    (eq (aref old (- olen suf 1)) (aref text (- nlen suf 1))))
          (setq suf (1+ suf)))
        (setq text (substring text pre (- nlen suf))
              start (+ start pre)
              finish (- finish suf))))
    (goto-char start)
    ;; insdel.c replace_range: a marker inside the replaced text goes to
    ;; its start, one at its end stays after the new text.
    (let ((moves (and (not inherit) (fboundp 'nelisp--markers-over)
                      (nelisp--markers-over start finish))))
      (delete-region start finish)
      (goto-char start)
      (if inherit (insert-before-markers-and-inherit text) (insert text))
      (when moves (nelisp--markers-place moves start (+ start (length text)))))
    (goto-char (cond ((<= opoint start) opoint)
                     ((<= opoint finish) (+ start (length text)))
                     (t (+ opoint (- (length text) (- finish start))))))
    t)))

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
           (opoint (point)))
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
      ;; insdel.c replace_range: a marker at START stays there and one at
      ;; the end of the region ends up after the new text.
      (if (= start finish)
          (progn (goto-char start)
                 (if inherit (insert-and-inherit text) (insert text)))
        (goto-char finish)
        (if inherit
            (insert-before-markers-and-inherit text)
          (insert-before-markers text))
        (delete-region start finish))
      ;; Point as GNU leaves it: unchanged before the region, at the end
      ;; of the new text inside it, shifted by the size change after it.
      (goto-char (cond ((<= opoint start) opoint)
                       ((<= opoint finish) (+ start (length text)))
                       (t (+ opoint (- (length text) (- finish start))))))
      t)))

(when (fboundp 'nelisp--write-stdout-bytes)
  (defun translate-region-internal (start end table)
    "Translate characters between START and END according to TABLE; return count changed."
    ;; editfns.c validate_region takes markers, and either order.
    (unless (integer-or-marker-p start)
      (signal 'wrong-type-argument (list 'integer-or-marker-p start)))
    (unless (integer-or-marker-p end)
      (signal 'wrong-type-argument (list 'integer-or-marker-p end)))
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
    (let ((count 0) (pos start) (checked t) (saved (point)))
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
                ;; Insert first, then delete, so that a marker after the
                ;; old character stays after the new one.
                (goto-char pos)
                (if (vectorp new)
                    (let ((added (1- (length new))))
                      (insert (concat new))
                      (delete-char 1)
                      (set-text-properties pos (point) props)
                      (when (> saved pos) (setq saved (+ saved added)))
                      ;; The count is of the characters put in.
                      (setq end (+ end added) pos (+ pos added)
                            count (+ count added)))
                  (insert new)
                  (delete-char 1)
                  (set-text-properties pos (1+ pos) props)))
              (when (fboundp 'emacs-buffer-builtins--run-change-hook)
                (emacs-buffer-builtins--run-change-hook
                 'after-change-functions pos (1+ pos) 1))
              (setq count (1+ count)))
            (setq pos (1+ pos))))
        (goto-char saved))
      count)))

(progn
  (defun transpose-regions (&rest arguments)
  "Transpose two nonoverlapping regions without changing buffer size."
  (unless (<= 4 (length arguments) 5)
    (signal 'wrong-number-of-arguments
            (list 'transpose-regions (length arguments))))
  (apply #'emacs-cc-editfns-2--transpose-regions arguments))

  (defun emacs-cc-editfns-2--transpose-regions
    (startr1 endr1 startr2 endr2 &optional leave-markers)
  "Implementation for `transpose-regions'."
  (let* ((a (min startr1 endr1)) (b (max startr1 endr1))
         (c (min startr2 endr2)) (d (max startr2 endr2)))
    (when (< c a)
      (setq a (prog1 c (setq c a)) b (prog1 d (setq d b))))
    (unless (and (<= (point-min) a b) (<= a c) (<= c d)
                   (<= d (point-max))
)
      (signal 'args-out-of-range (list (current-buffer) a b)))
    (when (> b c)
      (signal 'error '("Transposed regions overlap")))
    (when (and (< a d) (fboundp 'emacs-buffer-builtins--barf-if-buffer-read-only))
      (emacs-buffer-builtins--barf-if-buffer-read-only a d))
    (let* ((x (buffer-substring a b)) (y (buffer-substring c d))
           (inhibit-read-only t)
           (pt (point))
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
      (when (fboundp 'emacs-buffer-builtins--run-change-hook)
        (emacs-buffer-builtins--run-change-hook 'before-change-functions a d))
      (let* ((record (and (boundp 'buffer-undo-list)
                          (not (eq buffer-undo-list t))
                          (fboundp 'files--record-delete)
                          (< a d)))
             (unmodified (and record (not (buffer-modified-p))))
             (two (and record (= (- b a) (- d c)) (< b c)))
             (old (and record (not two) (buffer-substring a d)))
             (undo-list nil))
        (when record
          (unless (local-variable-p 'buffer-undo-list)
            (make-local-variable 'buffer-undo-list))
          (setq undo-list buffer-undo-list)
          (setq buffer-undo-list t))
        (unwind-protect
            (let ((inhibit-modification-hooks t))
              (delete-region c d) (goto-char c) (insert x)
              (delete-region a b) (goto-char a) (insert y))
          (when record (setq buffer-undo-list undo-list)))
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
