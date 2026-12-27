;;; emacs-cc-editfns-1.el --- editfns.c Lisp primitives -*- lexical-binding: t; -*-

;;; Code:

(unless (fboundp 'byte-to-position)
  (defun byte-to-position (bytepos)
    "Return the character position for byte position BYTEPOS, or nil.
Narrowing does not matter; a byte inside a character belongs to it."
    (unless (fixnump bytepos) (signal 'wrong-type-argument (list 'fixnump bytepos)))
    (let* ((buffer (current-buffer))
           (len (nelisp-buffer-len buffer))
           ;; Slot 18 of the buffer record: the size of its text in bytes.
           (bytes (aref buffer 18))
           (byte (1- bytepos)))
      (cond
       ((or (< byte 0) (> byte bytes)) nil)
       ((= len bytes) bytepos)
       (t
        ;; The last character that starts at or before BYTE.  Only
        ;; (- BYTES LEN) bytes are not the first of a character.
        (let ((lo (max 0 (- byte (- bytes len)))) (hi (min byte len)) mid)
          (while (< lo hi)
            (setq mid (ash (+ lo hi 1) -1))
            (if (<= (nelisp--gb-c2b buffer mid) byte)
                (setq lo mid)
              (setq hi (1- mid))))
          (1+ lo)))))))

(unless (fboundp 'byte-to-string)
  (defun byte-to-string (byte)
    "Convert BYTE to a unibyte string containing that byte."
    (unless (integerp byte) (signal 'wrong-type-argument (list 'integerp byte)))
    (unless (<= 0 byte 255) (signal 'error (list "Invalid byte")))
    (unibyte-string byte)))

(when (or (not (fboundp 'compare-buffer-substrings)) (fboundp 'nelisp--repr))
  (defun compare-buffer-substrings (buffer1 start1 end1 buffer2 start2 end2)
  "Compare the designated buffer substrings and return a signed difference position."
  (let* ((a (condition-case nil
                (if buffer1
                    (with-current-buffer buffer1
                      (buffer-substring-no-properties (or start1 (point-min))
                                                      (or end1 (point-max))))
                  (buffer-substring-no-properties (or start1 (point-min))
                                                  (or end1 (point-max))))
              (args-out-of-range (signal 'args-out-of-range (list start1 end1)))))
         (b (condition-case nil
                (if buffer2
                    (with-current-buffer buffer2
                      (buffer-substring-no-properties (or start2 (point-min))
                                                      (or end2 (point-max))))
                  (buffer-substring-no-properties (or start2 (point-min))
                                                  (or end2 (point-max))))
              (args-out-of-range (signal 'args-out-of-range (list start2 end2))))))
    (let ((result (compare-strings a nil nil b nil nil case-fold-search)))
      (if (eq result t) 0 result)))))
(defun emacs-cc-editfns-1--checked-arity (native &rest args)
  "Call NATIVE and report GNU's symbol-based arity error."
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments
             (list 'compare-buffer-substrings (length args))))))
(fset 'compare-buffer-substrings
      (apply-partially #'emacs-cc-editfns-1--checked-arity
                       (symbol-function 'compare-buffer-substrings)))


(defun emacs-cc-editfns-1--field-bounds (pos)
  "Return (BEG . END) of the field at POS, as GNU `find_field' does.
`field-beginning' and `field-end' carry the edge and stickiness rules."
  (unless (or (integerp pos) (and (fboundp 'markerp) (markerp pos)))
    (signal 'wrong-type-argument (list 'integer-or-marker-p pos)))
  (cons (field-beginning pos) (field-end pos)))

(unless (fboundp 'constrain-to-field)
  (defun constrain-to-field (new-pos old-pos &optional escape-from-edge only-in-line inhibit-capture-property)
    "Return the position closest to NEW-POS that is in the same field as OLD-POS.
A transcription of GNU editfns.c `Fconstrain_to_field'.  With NEW-POS
nil, use point and move point to the result."
    (let ((orig-point (and (null new-pos) (point))))
      (when orig-point (setq new-pos orig-point))
      (dolist (arg (list new-pos old-pos))
        (unless (or (integerp arg) (and (fboundp 'markerp) (markerp arg)))
          (signal 'wrong-type-argument (list 'integer-or-marker-p arg))))
      (when (markerp new-pos) (setq new-pos (marker-position new-pos)))
      (when (markerp old-pos) (setq old-pos (marker-position old-pos)))
      (let ((fwd (> new-pos old-pos))
            (lo (point-min)))
        ;; GNU reads the field property at both positions, which signals
        ;; for a position outside the accessible part.
        (when (and (not (and (boundp (quote inhibit-field-text-motion))
                             inhibit-field-text-motion))
                   (/= new-pos old-pos))
          (dolist (pos (list new-pos old-pos))
            (unless (<= lo pos (point-max))
              (signal (quote args-out-of-range) (list pos)))))
        (when (and (not (and (boundp 'inhibit-field-text-motion)
                             inhibit-field-text-motion))
                   (/= new-pos old-pos)
                   ;; A buffer with no overlays, intervals or default
                   ;; properties has no fields, so there is none to look up.
                   (or (nelisp-buffer-text-properties nelisp--current-buffer)
                       (nelisp-buffer-overlays nelisp--current-buffer)
                       default-text-properties)
                   (or (get-char-property new-pos 'field)
                       (get-char-property old-pos 'field)
                       (and (> new-pos lo)
                            (get-char-property (1- new-pos) 'field))
                       (and (> old-pos lo)
                            (get-char-property (1- old-pos) 'field)))
                   (or (null inhibit-capture-property)
                       (and (null (get-pos-property
                                   old-pos inhibit-capture-property))
                            (or (<= old-pos lo)
                                (null (get-char-property
                                       old-pos inhibit-capture-property))
                                (null (get-char-property
                                       (1- old-pos)
                                       inhibit-capture-property))))))
          (let ((bound (if fwd
                           (field-end old-pos escape-from-edge new-pos)
                         (field-beginning old-pos escape-from-edge new-pos))))
            (when (and (if (< bound new-pos) fwd (not fwd))
                       (or (null only-in-line)
                           (not (string-search
                                 "\n" (buffer-substring-no-properties
                                        (min bound new-pos)
                                        (max bound new-pos))))))
              (setq new-pos bound))
            (when (and orig-point (/= new-pos orig-point))
              (goto-char new-pos)))))
      new-pos)))

(unless (fboundp 'delete-field)
  (defun delete-field (&rest arguments)
  "Delete the field surrounding POS."
  (unless (<= (length arguments) 1)
    (signal 'wrong-number-of-arguments (list 'delete-field (length arguments))))
  (let* ((p (or (car arguments) (point)))
         (bounds (emacs-cc-editfns-1--field-bounds p)))
    (delete-region (car bounds) (cdr bounds)))))

(unless (fboundp 'field-string)
  (defun field-string (&optional pos)
    "Return the contents of the field surrounding POS."
    (let* ((p (or pos (point))) (bounds (emacs-cc-editfns-1--field-bounds p)))
      (buffer-substring (car bounds) (cdr bounds)))))

(unless (fboundp 'field-string-no-properties)
  (defun field-string-no-properties (&rest arguments)
  "Return the contents of the field surrounding POS without text properties."
  (unless (<= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'field-string-no-properties (length arguments))))
  (let* ((p (or (car arguments) (point)))
         (bounds (emacs-cc-editfns-1--field-bounds p)))
    (buffer-substring-no-properties (car bounds) (cdr bounds)))))

(unless (fboundp 'gap-position)
  (defun gap-position ()
    "Return the position of the gap in the current buffer."
    (point)))

(unless (fboundp 'gap-size)
  (defun gap-size ()
    "Return the size of the current buffer's gap."
    (max 0 (- (max (buffer-size) 20) (buffer-size)))))

(unless (fboundp 'get-pos-property)
  (defun get-pos-property (&rest args)
  "Return POSITION's property PROP, observing text-property stickiness."
  (unless (<= 2 (length args) 3)
    (signal 'wrong-number-of-arguments (list 'get-pos-property (length args))))
  (let ((position (nth 0 args))
        (prop (nth 1 args))
        (object (nth 2 args)))
    (unless (integerp position)
      (signal 'wrong-type-argument (list 'integer-or-marker-p position)))
    (if (bufferp object)
        (with-current-buffer object
          (if (> position (point-min)) (get-text-property (1- position) prop) nil))
      (if (> position (with-current-buffer (or object (current-buffer)) (point-min)))
          (get-text-property (1- position) prop object)
        nil)))))

(defun emacs-cc-editfns-1--group-line (text start end gid search)
  "Return the group name on TEXT's START..END line when its GID matches.
Compare the literal field spelling, retaining the seed's integral-float
and leading-zero behavior instead of numerically coercing database IDs."
  (let* ((first (funcall search ":" text start))
         (second (and first (< first end)
                      (funcall search ":" text (1+ first))))
         (third (and second (< second end)
                     (funcall search ":" text (1+ second)))))
    (when (and first (> first start) second third (< third end)
               (string= gid (substring text (1+ second) third)))
      (substring text start first))))

(defun emacs-cc-editfns-1--group-tail (text start gid search)
  "Find GID from START with bounded stack usage for a large database."
  (let (name)
    (while (and (not name) (< start (length text)))
      (let ((end (or (funcall search "\n" text start) (length text))))
        (setq name (emacs-cc-editfns-1--group-line text start end gid search)
              start (1+ end))))
    name))

(defun emacs-cc-editfns-1--group-small (text start gid search remaining)
  "Find GID in TEXT, using at most REMAINING recursive line frames.
Use native delimiter searches rather than the interpreted regexp engine's
per-character loops. Large databases fall back to a bounded-stack loop."
  (if (>= start (length text)) nil
    (if (= remaining 0)
        (emacs-cc-editfns-1--group-tail text start gid search)
      (let ((end (or (funcall search "\n" text start) (length text))))
        (or (emacs-cc-editfns-1--group-line text start end gid search)
            (emacs-cc-editfns-1--group-small
             text (1+ end) gid search (1- remaining)))))))

(unless (fboundp 'group-name)
  (defun group-name (gid)
    "Return the name of the group with numeric ID GID, or nil."
    (unless (numberp gid) (signal 'error (list "Invalid GID specification")))
    (let ((n (if (consp gid) (cdr gid) gid)))
      (when (and (numberp n) (= n (truncate n)))
        (when (< n 0) (signal 'error (list "Not an in-range integer, integral float, or cons of integers")))
        (let ((text (if (fboundp 'nl-syscall-read-file)
                        (nl-syscall-read-file "/etc/group")
                      (with-temp-buffer
                        (insert-file-contents "/etc/group")
                        (buffer-string)))))
          (emacs-cc-editfns-1--group-small
           text 0 (number-to-string n)
           (if (fboundp 'nelisp--string-search)
               #'nelisp--string-search #'string-search)
           100))))))

(unless (fboundp 'group-real-gid)
  (defun group-real-gid ()
    "Return the real group ID of Emacs."
    (if (fboundp 'user-real-gid) (user-real-gid) 0)))

(provide 'emacs-cc-editfns-1)
