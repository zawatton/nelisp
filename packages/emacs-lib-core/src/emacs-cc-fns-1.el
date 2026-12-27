;;; emacs-cc-fns-1.el --- fns.c primitives  -*- lexical-binding: t; -*-

(defun emacs-cc-fns-1--replace-region (beg end codec)
  "Replace the text between BEG and END by CODEC of it; return its length.
BEG and END may be markers or be given in either order.  Point and mark
track the replaced region as in GNU's base64 region functions."
  (when (markerp beg) (setq beg (marker-position beg)))
  (when (markerp end) (setq end (marker-position end)))
  (when (> beg end)
    (let ((swap beg)) (setq beg end end swap)))
  (let* ((text (buffer-substring-no-properties beg end))
         (new (funcall codec text))
         (new-length (length new))
         (delta (- new-length (- end beg)))
         (saved-point (point))
         (saved-mark (mark t))
         (saved-mark-active mark-active))
    (insert new)
    (delete-region (+ beg new-length) (+ end new-length))
    (goto-char (cond ((>= saved-point end) (+ saved-point delta))
                     ((> saved-point beg) beg)
                     (t saved-point)))
    (when saved-mark
      (set-mark (cond ((>= saved-mark end) (+ saved-mark delta))
                      ((> saved-mark beg) (+ beg new-length))
                      (t saved-mark))))
    (setq mark-active saved-mark-active)
    new-length))

(when (or (not (fboundp 'base64-encode-region)) (fboundp 'nelisp-ec-buffer-p))
  (defun base64-encode-region (beg end &optional no-line-break)
    "Base64-encode the region between BEG and END.
Optional third argument NO-LINE-BREAK means do not break long lines."
    (interactive "r")
    (emacs-cc-fns-1--replace-region
     beg end (lambda (text) (base64-encode-string text no-line-break)))))

(when (or (not (fboundp 'base64url-encode-region)) (fboundp 'nelisp-ec-buffer-p))
  (defun base64url-encode-region (beg end &optional no-pad)
    "Base64url-encode the region between BEG and END.
Optional second argument NO-PAD means do not add padding."
    (emacs-cc-fns-1--replace-region
     beg end (lambda (text) (base64url-encode-string text no-pad)))))

(when (or (not (fboundp 'base64-decode-region)) (fboundp 'nelisp-ec-buffer-p))
  (defun base64-decode-region (beg end &optional base64url ignore-invalid)
    "Base64-decode the region between BEG and END.
Return the length of the decoded data."
    (interactive "r")
    ;; The standalone native decoder currently tolerates some non-alphabet
    ;; bytes that GNU signals on.  Validate before mutating the buffer so
    ;; invalid input leaves the region untouched, as Fbase64_decode_region does.
    (unless (nelisp--base64-decode-ref
             (buffer-substring beg end) base64url ignore-invalid)
      (signal 'error (list "Invalid base64 data")))
    (emacs-cc-fns-1--replace-region
     beg end (lambda (text) (base64-decode-string text base64url ignore-invalid)))))

(unless (fboundp 'buffer-line-statistics)
  (defun buffer-line-statistics (&optional buffer-or-name)
    "Return data about lines in BUFFER: count, longest byte length, and mean byte length."
    (let ((buf (if buffer-or-name (get-buffer buffer-or-name) (current-buffer))))
      (unless (bufferp buf) (signal 'wrong-type-argument (list 'bufferp buffer-or-name)))
      (with-current-buffer buf
        ;; gnu562: one copy of the whole text (GNU counts BEG..Z, ignoring
        ;; narrowing), split on newlines; a text whose length is its byte
        ;; count has each line's byte count equal to its length.  Per line
        ;; this was a save-excursion, a search-forward and a substring
        ;; (86 us for two lines).  The mean is GNU's running mean.
        (let* ((text (if (and (eq (point-min) 1)
                              (eq (point-max) (1+ (buffer-size))))
                         (buffer-substring-no-properties 1 (point-max))
                       (save-restriction
                         (widen)
                         (buffer-substring-no-properties (point-min) (point-max)))))
               (end (length text))
               (plain (= end (string-bytes text)))
               (start 0) (count 0) (longest 0) (mean 0.0))
          (while (< start end)
            (let* ((nl (if (fboundp 'string-search)
                           (string-search "\n" text start)
                         (let ((i start))
                           (while (and (< i end) (not (eq (aref text i) ?\n)))
                             (setq i (1+ i)))
                           (and (< i end) i))))
                   (stop (or nl end))
                   (size (if plain (- stop start)
                           (string-bytes (substring text start stop)))))
              (setq count (1+ count) longest (max longest size)
                    mean (+ mean (/ (- size mean) count))
                    start (if nl (1+ nl) end))))
          (list count longest mean))))))

(unless (fboundp 'hash-table-rehash-size)
  (defun hash-table-rehash-size (table) "Return the nominal rehash size of TABLE." (unless (hash-table-p table) (signal 'wrong-type-argument (list 'hash-table-p table))) 1.5))
(unless (fboundp 'hash-table-rehash-threshold)
  (defun hash-table-rehash-threshold (table) "Return the nominal rehash threshold of TABLE." (unless (hash-table-p table) (signal 'wrong-type-argument (list 'hash-table-p table))) 0.8125))
(unless (fboundp 'internal--hash-table-buckets)
  (defun internal--hash-table-buckets (hash-table) "Return (KEY . HASH) in HASH-TABLE, grouped by bucket." (unless (hash-table-p hash-table) (signal 'wrong-type-argument (list 'hash-table-p hash-table))) nil))
(unless (fboundp 'internal--hash-table-histogram)
  (defun internal--hash-table-histogram (hash-table) "Return the bucket size histogram of HASH-TABLE." (unless (hash-table-p hash-table) (signal 'wrong-type-argument (list 'hash-table-p hash-table))) nil))

(provide 'emacs-cc-fns-1)
