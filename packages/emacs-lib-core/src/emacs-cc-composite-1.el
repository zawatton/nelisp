;;; emacs-cc-composite-1.el --- composite.c compatibility -*- lexical-binding: t; -*-
;;; Code:

(defun emacs-cc-composite-1--text (object)
  (cond ((null object) (buffer-string))
        ((stringp object) object)
        ((and (fboundp 'bufferp) (bufferp object))
         (with-current-buffer object (buffer-string)))
        (t (signal 'wrong-type-argument (list 'buffer-or-string-p object)))))

(defun emacs-cc-composite-1--validate-rules (rules)
  (unless (listp rules)
    (signal 'wrong-type-argument (list 'listp rules)))
  (dolist (rule rules)
    (unless (and (vectorp rule) (= (length rule) 3)
                 (or (null (aref rule 0)) (stringp (aref rule 0)))
                 (integerp (aref rule 1)) (symbolp (aref rule 2)))
      (error "Invalid composition rule in RULES argument"))))

(defvar emacs-cc-composite-1--cache (make-hash-table :test 'equal)
  "Cache used by composition support.")

(unless (fboundp 'clear-composition-cache)
  (defun clear-composition-cache ()
    "Internal use only.\nClear composition cache."
    (clrhash emacs-cc-composite-1--cache)
    nil))

(unless (fboundp 'compose-region-internal)
  (defun compose-region-internal (start end &optional components modification-func)
    "Internal use only.\n\nCompose text in the region between START and END.\nOptional 3rd and 4th arguments are COMPONENTS and MODIFICATION-FUNC\nfor the composition.  See `compose-region' for more details."
    (ignore modification-func)
    (unless (and (or (integerp start) (markerp start))
                 (or (integerp end) (markerp end)))
      (signal 'wrong-type-argument
              (list 'integer-or-marker-p
                    (if (not (or (integerp start) (markerp start))) start end))))
    (let ((lo (min start end)) (hi (max start end)))
      (unless (and (<= (point-min) lo) (<= hi (point-max)))
        (signal 'args-out-of-range (list (current-buffer) lo hi)))
      (unless (or (null components) (fixnump components) (consp components)
                  (stringp components) (vectorp components))
        (signal 'wrong-type-argument (list 'vectorp components)))
      (when (< lo hi)
        (put-text-property lo hi 'composition (cons (cons (- hi lo) components)
                                               modification-func)))
      nil)))

(unless (fboundp 'compose-string-internal)
  (defun compose-string-internal (string start end &optional components modification-func)
    "Internal use only.\n\nCompose text between indices START and END of STRING, where\nSTART and END are treated as in `substring'.  Optional 4th\nand 5th arguments are COMPONENTS and MODIFICATION-FUNC\nfor the composition.  See `compose-string' for more details."
    (unless (stringp string)
      (signal 'wrong-type-argument (list 'stringp string)))
    (let ((lo (if (integerp start) start (signal 'wrong-type-argument (list 'integerp start))))
          (hi (if (integerp end) end (signal 'wrong-type-argument (list 'integerp end)))))
      (setq lo (if (< lo 0) (+ (length string) lo) lo)
            hi (if (< hi 0) (+ (length string) hi) hi))
      (when (> lo hi) (signal 'args-out-of-range (list string lo hi)))
      (when (or (< lo 0) (> hi (length string)))
        (signal 'args-out-of-range (list string start end)))
      (when (< lo hi)
        (put-text-property lo hi 'composition (cons (cons (- hi lo) components)
                                               modification-func)
                           string))
      string)))

(unless (fboundp 'composition-get-gstring)
  (defun composition-get-gstring (from to font-object string)
    "Return a glyph-string for characters between FROM and TO."
    (ignore font-object)
    (let ((text (emacs-cc-composite-1--text string)))
      (unless (and (or (integerp from) (markerp from))
                   (or (integerp to) (markerp to)))
        (signal 'wrong-type-argument
                (list 'integer-or-marker-p
                      (if (not (or (integerp from) (markerp from))) from to))))
      (let* ((from (if (markerp from) (marker-position from) from))
             (to (if (markerp to) (marker-position to) to))
             (a (if (< from to) from to)) (b (if (< from to) to from)))
        (when (or (null a) (null b) (< a 0) (> b (length text)))
          (signal 'args-out-of-range (list (if string text (current-buffer)) a b)))
        (when (= a b) (error "Attempt to shape zero-length text"))
        (let* ((coding (or (and (fboundp 'terminal-coding-system) (terminal-coding-system))
                           'utf-8-unix))
               (header (vconcat (list coding) (string-to-list (substring text a b))))
               (glyphs (mapcar (lambda (i)
                                 (let ((c (aref text i)))
                                   (vector (- i a) (1+ (- i a)) c c 1 0 1 1 0 nil)))
                               (number-sequence a (1- b)))))
          (vconcat (vector header nil) glyphs (make-list (- 8 (length glyphs)) nil)))))))

(unless (fboundp 'composition-sort-rules)
  (defun composition-sort-rules (rules)
    "Sort composition RULES by their LOOKBACK parameter."
    (emacs-cc-composite-1--validate-rules rules)
    (if (null (cdr rules)) rules
      (sort (copy-sequence rules)
            (lambda (a b) (> (aref a 1) (aref b 1)))))))

;; composite.c find_composition and Ffind_composition_internal, for the
;; `composition' property; automatic compositions need a font and never
;; happen without one.
(defun emacs-cc-composite-1--at (pos string &optional broken)
  "The valid composition property covering POS of STRING or the buffer.
Return (START END VALUE), or nil."
  (let ((first (if string 0 (point-min)))
        (last (if string (length string) (point-max))))
    (when (and (>= pos first) (< pos last))
      (let ((value (get-text-property pos 'composition string)))
        (when (consp value)
          (let ((start (previous-single-property-change
                        (1+ pos) 'composition string first))
                (end (next-single-property-change
                      pos 'composition string last)))
            (cond ((and (consp (car value))
                        (= (- end start) (car (car value))))
                   (list start end value))
                  ;; composite.c: a broken one is still reported, invalid.
                  (broken (list start end nil)))))))))

(defun emacs-cc-composite-1--details (start end value string)
  "`find-composition-internal' detail for the composition of START..END."
  (let* ((components (cdr (car value)))
         (relative (or (null components) (stringp components)))
         (glyphs (cond ((null components)
                        (vconcat (if string
                                     (substring string start end)
                                   (buffer-substring start end))))
                       ((integerp components) (vector components))
                       (t (vconcat components))))
         (width 0))
    ;; A rule-based composition alternates characters and rules.
    (dotimes (i (length glyphs))
      (when (or relative (= (% i 2) 0))
        (setq width (max width (char-width (aref glyphs i))))))
    (list start end glyphs relative (cdr value) width)))

(unless (fboundp 'find-composition-internal)
  (defun emacs-cc-composite-1--mark-p (char)
    "Return non-nil if CHAR combines with the character before it."
    (and char (>= char #x300)
         (memq (get-char-code-property char 'general-category) '(Mn Mc Me))))

  (defun emacs-cc-composite-1--continues-p (position)
    "Return non-nil if the character at POSITION joins the one before it.
Combining marks, emoji modifiers, and both sides of a zero width joiner."
    (let ((char (char-after position)))
      (and char (> position (point-min))
           (or (emacs-cc-composite-1--mark-p char)
               (= char #x200d)
               (and (>= char #x1f3fb) (<= char #x1f3ff))
               (eq (char-before position) #x200d)))))

  (defun emacs-cc-composite-1--automatic (pos)
    "Return the automatic composition covering POS, or nil.
As in GNU, only in a buffer the selected window shows: a character and
what `emacs-cc-composite-1--continues-p' joins to it, with the glyph string of a text terminal."
    (when (and (bound-and-true-p auto-composition-mode)
               enable-multibyte-characters
               (< pos (point-max))
               (eq (window-buffer (selected-window)) (current-buffer)))
      (let ((from pos) (to (1+ pos)))
        (while (emacs-cc-composite-1--continues-p from)
          (setq from (1- from)))
        (while (emacs-cc-composite-1--continues-p to)
          (setq to (1+ to)))
        (when (and (> to (1+ from))
                   (>= (char-after from) 32)
                   (not (emacs-cc-composite-1--mark-p (char-after from))))
          (let ((chars (append (buffer-substring-no-properties from to) nil))
                (gstring (make-vector 10 nil))
                (i 0))
            (aset gstring 0 (vconcat (list buffer-file-coding-system) chars))
            (dolist (c chars)
              (let ((width (if (emacs-cc-composite-1--mark-p c) 0 (char-width c))))
                (aset gstring (+ i 2) (vector 0 1 c c width 0 width 1 0 nil))
                (setq i (1+ i))))
            (list from to gstring))))))

  (defun find-composition-internal (pos limit string detail-p)
    "Internal use only.\n\nReturn information about composition at or nearest to position POS.\nSee `find-composition' for more details."
    (emacs-cc-composite-1--text string)
    (unless (or (integerp pos) (markerp pos))
      (signal 'wrong-type-argument (list 'integer-or-marker-p pos)))
    (when (markerp pos) (setq pos (marker-position pos)))
    (let ((first (if string 0 (point-min)))
          (last (if string (length string) (point-max))))
      (unless (and (<= first pos) (<= pos last))
        (signal 'args-out-of-range
                (list (or string (current-buffer)) pos)))
      (let ((found (emacs-cc-composite-1--at pos string)))
        (when (and (not found) limit)
          (when (markerp limit) (setq limit (marker-position limit)))
          (setq limit (max first (min limit last)))
          (let ((at pos))
            (cond ((> limit pos)
                   (while (and (not found) (< at limit))
                     (setq at (next-single-property-change
                               at 'composition string limit))
                     (when (< at limit)
                       (setq found (emacs-cc-composite-1--at at string)))))
                  ((< limit pos)
                   (while (and (not found) (> at limit))
                     (setq found (emacs-cc-composite-1--at (1- at) string))
                     (setq at (previous-single-property-change
                               at 'composition string limit)))))))
        (if found
            (if detail-p
                (emacs-cc-composite-1--details (nth 0 found) (nth 1 found)
                                               (nth 2 found) string)
              (list (nth 0 found) (nth 1 found) t))
          (or (emacs-cc-composite-1--at pos string t)
              ;; No `composition' property: the automatic composition of a window.
              (and (not string) (emacs-cc-composite-1--automatic pos))))))))

(unless (fboundp 'decompose-region)
  ;; GNU lisp/composite.el (not vendored); org calls it for pretty entities.
  (defun decompose-region (start end)
    "Remove all compositions and glyphs from START to END."
    (let ((modified-p (buffer-modified-p))
          (inhibit-read-only t))
      (remove-text-properties start end '(composition nil))
      (restore-buffer-modified-p modified-p))))

(provide 'emacs-cc-composite-1)
;;; emacs-cc-composite-1.el ends here
