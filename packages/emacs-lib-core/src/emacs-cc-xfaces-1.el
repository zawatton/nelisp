;;; emacs-cc-xfaces-1.el --- xfaces C primitive replacements -*- lexical-binding: t; -*-


(defvar emacs-cc-xfaces-1-change-tick 0
  "Incremented whenever a Lisp face attribute changes (xfaces.c face_change).")

(defvar emacs-cc-xfaces-1--alternative-font-family-alist nil)
(defvar emacs-cc-xfaces-1--alternative-font-registry-alist nil)
(defvar emacs-cc-xfaces-1--font-selection-order '(:width :height :weight :slant))
(defvar emacs-cc-xfaces-1--suppress-bold-inverse-default-colors nil)
(defvar emacs-cc-xfaces-1--face-table (make-hash-table :test 'eq))
(defvar emacs-cc-xfaces-1--storing-default-color nil
  "Non-nil while a default face color is being stored as a frame parameter.")

(defun emacs-cc-xfaces-1--color (spec)
  (unless (stringp spec) (signal 'wrong-type-argument (list 'stringp spec)))
  (let ((parsed (color-values-from-color-spec spec))
        (known '(("black" 0 0 0) ("white" 65535 65535 65535)
                 ("red" 65535 0 0) ("green" 0 32896 0)
                 ("blue" 0 0 65535) ("yellow" 65535 65535 0)
                 ("cyan" 0 65535 65535) ("magenta" 65535 0 65535)
                 ("gray" 32896 32896 32896) ("grey" 32896 32896 32896))))
    (or parsed (cdr (assoc-string (downcase spec) known t))
        (and (string-match "\\`gray\\([0-9]+\\)\\'" (downcase spec))
             (let ((n (string-to-number (match-string 1 spec))))
               (when (<= 0 n 100) (let ((v (round (* 65535 (/ n 100.0))))) (list v v v)))))
        (signal 'error (if (stringp spec) (list "Invalid color" spec) (list "Invalid color"))))))

(unless (fboundp 'clear-face-cache)
  (defun clear-face-cache (&optional thoroughly)
    "Clear face caches on all frames. Optional THOROUGHLY non-nil means try to free unused fonts, too."
    (ignore thoroughly) nil))
(unless (fboundp 'color-distance)
  (defun color-distance (color1 color2 &optional frame metric)
    "Return an integer distance between COLOR1 and COLOR2 on FRAME."
    (ignore frame)
    (let* ((rgb1 (if (stringp color1) (emacs-cc-xfaces-1--color color1) color1))
           (rgb2 (if (stringp color2) (emacs-cc-xfaces-1--color color2) color2)))
      (unless (and (listp rgb1) (= (length rgb1) 3)
                   (listp rgb2) (= (length rgb2) 3)
                   (let ((valid t))
                     (dolist (component (append rgb1 rgb2))
                       (unless (and (integerp component)
                                    (<= 0 component 65535))
                         (setq valid nil)))
                     valid))
        (signal 'error (list "Invalid color")))
      (if metric (funcall metric rgb1 rgb2)
        (let* ((r (- (nth 0 rgb1) (nth 0 rgb2)))
               (g (- (nth 1 rgb1) (nth 1 rgb2)))
               (b (- (nth 2 rgb1) (nth 2 rgb2)))
               (r-mean (/ (+ (nth 0 rgb1) (nth 0 rgb2)) 2)))
          (ash (+ (ash (* (+ (* 2 65536) r-mean) r r) -16)
                  (* 4 g g)
                  (ash (* (+ (* 2 65536) 65535 (- r-mean)) b b) -16))
               -16))))))
(unless (fboundp 'color-gray-p)
  (defun color-gray-p (color &optional frame)
    "Return non-nil if COLOR is a shade of gray (or white or black)."
    (ignore frame) (let ((rgb (emacs-cc-xfaces-1--color color))) (= (car rgb) (cadr rgb) (caddr rgb)))))
(unless (fboundp 'color-supported-p)
  (defun color-supported-p (color &optional frame background-p)
    "Return non-nil if COLOR can be displayed on FRAME."
    (ignore frame background-p)
    (unless (stringp color) (signal 'wrong-type-argument (list 'stringp color)))
    (condition-case nil (progn (emacs-cc-xfaces-1--color color) t) (error nil))))
(when (fboundp 'nelisp--write-stdout-bytes)
  (defun color-values-from-color-spec (spec)
    "Parse color SPEC as a numeric color and return (RED GREEN BLUE)."
    (unless (stringp spec) (signal 'wrong-type-argument (list 'stringp spec)))
    ;; A primitive in GNU: the caller's match data stays as it was.
    (save-match-data
     (let ((case-fold-search nil))
      (cond
       ((and (string-match "\\`#[[:xdigit:]]+\\'" spec)
             (memq (length spec) '(4 7 10 13)))
	(let* ((width (/ (1- (length spec)) 3))
               (scale (1- (expt 16 width))))
          (mapcar (lambda (i)
                    (/ (* (string-to-number
                           (substring spec (+ 1 (* i width))
                                      (+ 1 (* (1+ i) width))) 16)
                          65535)
                       scale))
                  '(0 1 2))))
       ((string-match
	 "\\`rgb:\\([[:xdigit:]]+\\)/\\([[:xdigit:]]+\\)/\\([[:xdigit:]]+\\)\\'"
	 spec)
	(let ((parts (list (match-string 1 spec)
                           (match-string 2 spec)
                           (match-string 3 spec))))
          (when (and (<= (length (car parts)) 4)
                     (<= (length (cadr parts)) 4)
                     (<= (length (caddr parts)) 4))
            (mapcar (lambda (s)
                      (/ (* (string-to-number s 16) 65535)
			 (1- (expt 16 (length s)))))
                    parts))))
       ((string-match
	 "\\`rgbi:\\([-+0-9.eE]*\\)/\\([-+0-9.eE]*\\)/\\([-+0-9.eE]*\\)\\'"
	 spec)
	(let* ((parts (list (match-string 1 spec)
                            (match-string 2 spec)
                            (match-string 3 spec)))
               (valid-number-p
		(lambda (string)
                  (let ((length (length string)) (index 0)
			(before 0) (after 0) (exponent 0) valid)
                    (setq valid t)
                    (when (and (< index length)
                               (memq (aref string index) '(?+ ?-)))
                      (setq index (1+ index)))
                    (while (and (< index length)
				(<= ?0 (aref string index) ?9))
                      (setq before (1+ before) index (1+ index)))
                    (when (and (< index length) (= (aref string index) ?.))
                      (setq index (1+ index))
                      (while (and (< index length)
                                  (<= ?0 (aref string index) ?9))
			(setq after (1+ after) index (1+ index))))
                    ;; strtod reads an empty component as 0.
                    (when (and (> length 0) (= (+ before after) 0)) (setq valid nil))
                    (when (and valid (< index length)
                               (memq (aref string index) '(?e ?E)))
                      (setq index (1+ index))
                      (when (and (< index length)
				 (memq (aref string index) '(?+ ?-)))
			(setq index (1+ index)))
                      (while (and (< index length)
                                  (<= ?0 (aref string index) ?9))
			(setq exponent (1+ exponent) index (1+ index)))
                      (when (= exponent 0) (setq valid nil)))
                    (and valid (= index length))))))
          (when (and (funcall valid-number-p (car parts))
                     (funcall valid-number-p (cadr parts))
                     (funcall valid-number-p (caddr parts)))
            (let ((numbers (mapcar #'string-to-number parts)))
              (when (and (<= 0 (car numbers) 1)
			 (<= 0 (cadr numbers) 1)
			 (<= 0 (caddr numbers) 1))
		(mapcar (lambda (number) (round (* number 65535))) numbers)))))))))))
(unless (fboundp 'face-attributes-as-vector)
  (defun face-attributes-as-vector (plist)
    "Return a vector of face attributes corresponding to PLIST."
    (let ((v (make-vector 20 'unspecified)))
      (dolist (pair '((:family . 0) (:foundry . 1) (:width . 2) (:height . 3) (:weight . 5) (:slant . 6)
                      (:underline . 7) (:overline . 8) (:foreground . 9) (:background . 10) (:inverse-video . 11)
                      (:stipple . 12) (:strike-through . 13) (:box . 14) (:inherit . 16) (:extend . 19)))
        (let ((value (plist-get plist (car pair)))) (when value (aset v (cdr pair) value)))) v)))
(unless (fboundp 'frame--face-hash-table)
  (defun frame--face-hash-table (&optional frame)
    "Return a hash table of frame-local faces defined on FRAME."
    (when (and frame (not (frame-live-p frame))) (signal 'wrong-type-argument (list 'frame-live-p frame)))
    emacs-cc-xfaces-1--face-table))
(unless (fboundp 'internal-set-alternative-font-family-alist)
  (defun internal-set-alternative-font-family-alist (alist)
    "Define alternative font families to try in face font selection."
    (unless (listp alist) (signal 'wrong-type-argument (list 'listp alist)))
    (setq emacs-cc-xfaces-1--alternative-font-family-alist alist)
    (mapcar (lambda (entry) (cons (intern (car entry)) (mapcar #'intern (cdr entry)))) alist)))
(unless (fboundp 'internal-set-alternative-font-registry-alist)
  (defun internal-set-alternative-font-registry-alist (alist)
    "Define alternative font registries to try in face font selection."
    (unless (listp alist) (signal 'wrong-type-argument (list 'listp alist)))
    (setq emacs-cc-xfaces-1--alternative-font-registry-alist alist)
    (mapcar (lambda (entry) (cons (car entry) (cdr entry))) alist)))
(unless (fboundp 'internal-set-font-selection-order)
  (defun internal-set-font-selection-order (order)
    "Set font selection order for face font selection to ORDER."
    (unless (and (listp order) (= (length order) 4)
                 (equal (sort (copy-sequence order) (lambda (a b) (string< (symbol-name a) (symbol-name b))))
                        '(:height :slant :weight :width)))
      (signal 'error (list "Invalid font sort order")))
    (setq emacs-cc-xfaces-1--font-selection-order order)
    nil))
(unless (fboundp 'internal-set-lisp-face-attribute-from-resource)
  (defun internal-set-lisp-face-attribute-from-resource (face attr value &optional frame)
    "Set FACE attribute ATTR to VALUE from a resource."
    (unless (symbolp face) (signal 'wrong-type-argument (list 'symbolp face)))
    (unless (symbolp attr) (signal 'wrong-type-argument (list 'symbolp attr)))
    (unless (stringp value) (signal 'wrong-type-argument (list 'stringp value)))
    (ignore frame) nil))
(unless (fboundp 'tty-suppress-bold-inverse-default-colors)
  (defun tty-suppress-bold-inverse-default-colors (suppress)
    "Suppress/allow boldness of faces with inverse default colors."
    (setq emacs-cc-xfaces-1--suppress-bold-inverse-default-colors suppress)))

;; The standalone prelude predates live frames and uses the new-frame
;; defaults table for every face.  Keep its attribute validator, but give
;; each live frame independent vectors.  Host C primitives stay untouched.
(when (fboundp 'nelisp--lface-from-face-name)
  (defvar emacs-cc-xfaces-1--frame-stores (make-hash-table :test 'eq)
    "Frame to its table of face vectors.")
  (defvar emacs-cc-xfaces-1--stores-separated nil)

  (defun emacs-cc-xfaces-1--empty-vector ()
    "Return an unspecified Lisp face vector."
    (let ((attributes (make-vector 20 'unspecified)))
      (aset attributes 0 'face)
      attributes))

  (defun emacs-cc-xfaces-1--frame-twin (frame)
    "Return the other object for FRAME's GUI frame: its shared record or
the public frame of the selected shared record, or nil."
    (cond
     ((and (fboundp 'emacs-frame-p) (emacs-frame-p frame))
      (let ((public (selected-frame)))
        (and (not (eq public frame))
             (fboundp 'emacs-frame-builtins--public-shared-frame)
             (eq frame (emacs-frame-builtins--public-shared-frame public))
             public)))
     ((fboundp 'emacs-frame-builtins--public-shared-frame)
      (let ((record (emacs-frame-builtins--public-shared-frame frame)))
        (and record (not (eq record frame)) record)))))

  (defun emacs-cc-xfaces-1--share-twin-store (frame)
    "Give FRAME the face store of its twin, when the twin has one.
The XCB frame is one frame reached through a public object and a shared
record.  One store keeps theme and spec recalculation visible to the
painter.  The store was filled while the frame was provisional, so its
faces are realized again from the final parameters, as GNU realizes them
on the real frame.  Return the store, or nil."
    (let* ((twin (emacs-cc-xfaces-1--frame-twin frame))
           (store (and twin (gethash twin emacs-cc-xfaces-1--frame-stores))))
      (when store
        (puthash frame store emacs-cc-xfaces-1--frame-stores)
        (let ((public (if (and (fboundp 'emacs-frame-p) (emacs-frame-p frame))
                          twin frame)))
          ;; Only specs that test the display can have changed.
          (dolist (face (face-list))
            (when (emacs-cc-xfaces-1--display-conditioned-p face)
              (condition-case nil
                  (progn
                    (face-spec-recalc face public)
                    (internal-merge-in-global-face face public))
                (error nil)))))
        store)))

  (defun emacs-cc-xfaces-1--display-conditioned-p (face)
    "Return non-nil when FACE's defface or theme specs test the display."
    (let ((conditioned nil))
      (dolist (spec (cons (get face 'face-defface-spec)
                          (mapcar #'cdr (get face 'theme-face))))
        (when (listp spec)
          (dolist (clause spec)
            (when (and (consp clause) (consp (car clause)))
              (setq conditioned t)))))
      conditioned))

  (defun emacs-cc-xfaces-1--frame-store (frame)
    "Return FRAME's face table, initializing it from new-frame defaults."
    ;; Like decode_live_frame in xfaces.c, nil selects a live frame.
    (if frame
        ;; The runtime's alist frames have a boolean liveness check.
        ;; This is CHECK_LIVE_FRAME, so we do not need the backend lookup
        ;; that the public predicate performs for its return value.
        (unless (if (and (consp frame) (fboundp 'emacs-frame--runtime-live-p))
                    (emacs-frame--runtime-live-p frame)
                  (frame-live-p frame))
          (signal 'wrong-type-argument (list 'frame-live-p frame)))
      (setq frame (or (selected-frame)
                      (nelisp--check-live-frame nil))))
    (or (gethash frame emacs-cc-xfaces-1--frame-stores)
        (emacs-cc-xfaces-1--share-twin-store frame)
        (let ((store (make-hash-table :test 'eq)))
          (maphash (lambda (name entry)
                     (puthash name (copy-sequence (cdr entry)) store))
                   face--new-frame-defaults)
          ;; GNU's realize_default_face: a frame's default face has no
          ;; fontset on a terminal, not an unspecified one.
          (let ((default (gethash 'default store)))
            (when (and default (eq (aref default 17) 'unspecified))
              (aset default 17 nil)))
          ;; Publish before applying specs, whose setters reenter here.
          (puthash frame store emacs-cc-xfaces-1--frame-stores)
          (when (fboundp 'face-set-after-frame-default)
            (face-set-after-frame-default frame))
          store)))

  (defun emacs-cc-xfaces-1--lface (face frame signal-p)
    "Resolve FACE and look up its vector in FRAME's store."
    (let* ((store (unless (eq frame t) (emacs-cc-xfaces-1--frame-store frame)))
           (name (nelisp--resolve-face-name face signal-p))
           (attributes (if store (gethash name store)
                         (cdr (gethash name face--new-frame-defaults)))))
      (or attributes
          (when signal-p (signal 'error (list "Invalid face" name))))))

  ;; Attributes present at this point came from startup specs on the
  ;; selected frame. GNU keeps those specs out of the new-frame defaults.
  (unless emacs-cc-xfaces-1--stores-separated
    (let ((store (make-hash-table :test 'eq)))
      (maphash (lambda (name entry)
                 (puthash name (cdr entry) store)
                 (setcdr entry (emacs-cc-xfaces-1--empty-vector)))
               face--new-frame-defaults)
      (puthash (selected-frame) store emacs-cc-xfaces-1--frame-stores))
    (setq emacs-cc-xfaces-1--stores-separated t))

  (defun frame--face-hash-table (&optional frame)
    "Return the table of face vectors belonging to FRAME."
    (emacs-cc-xfaces-1--frame-store frame))

  (defun internal-lisp-face-p (face &optional frame)
    "Return FACE's global vector, or its frame-local vector on FRAME."
    (let ((name (nelisp--resolve-face-name face t)))
      (if frame
          (gethash name (emacs-cc-xfaces-1--frame-store frame))
        (cdr (gethash name face--new-frame-defaults)))))

  (defun internal-make-lisp-face (face &optional frame)
    "Create or reset FACE globally for nil FRAME, or locally on FRAME."
    (unless (symbolp face)
      (signal 'wrong-type-argument (list 'symbolp face)))
    (let* ((name (if (get face 'face-alias)
                     (nelisp--resolve-face-name face nil)
                   face))
           (global (cdr (gethash name face--new-frame-defaults)))
           (store (when frame (emacs-cc-xfaces-1--frame-store frame)))
           (attributes (if store (gethash name store) global)))
      (unless global
        (setq global (emacs-cc-xfaces-1--empty-vector))
        (puthash face (cons nelisp--face-next-id global) face--new-frame-defaults)
        (put face 'face nelisp--face-next-id)
        (setq nelisp--face-next-id (1+ nelisp--face-next-id)))
      (cond
       (attributes
        (let ((i 1))
          (while (< i (length attributes))
            (aset attributes i 'unspecified)
            (setq i (1+ i))))
        attributes)
       (store
        (setq attributes (emacs-cc-xfaces-1--empty-vector))
        (puthash face attributes store)
        attributes)
       (t global))))

  (defun internal-get-lisp-face-attribute (symbol keyword &optional frame)
    "Return SYMBOL's KEYWORD attribute on FRAME, or its defaults for t."
    (when (stringp symbol) (setq symbol (intern symbol)))
    (unless (symbolp symbol) (signal 'error (list "Invalid face" symbol)))
    (let* ((attributes (emacs-cc-xfaces-1--lface symbol frame t))
           (index (progn
                    (unless (symbolp keyword)
                      (signal 'wrong-type-argument (list 'symbolp keyword)))
                    (gethash keyword nelisp--lface-attr-indices))))
      (unless index
        (signal 'error (list "Invalid face attribute name" keyword)))
      (let ((value (aref attributes index)))
        (if (eq value :ignore-defface) 'unspecified value))))

  (defun emacs-cc-xfaces-1--set-attribute (face attr value &optional frame)
    "Set ATTR on one FRAME or the defaults for an already resolved FACE."
    (setq emacs-cc-xfaces-1-change-tick (1+ emacs-cc-xfaces-1-change-tick))
    (let* ((store (unless (eq frame t) (emacs-cc-xfaces-1--frame-store frame)))
           (lface (if store (gethash face store)
                    (cdr (gethash face face--new-frame-defaults)))))
      (unless lface
        (if store
            (setq lface (internal-make-lisp-face face (or frame (selected-frame))))
          (signal 'error (list "Invalid face" face))))
      (when (and (eq frame t) (eq value 'unspecified))
        (setq value :ignore-defface))
      (nelisp--set-lface-attribute face lface attr value store)))

  (defun emacs-cc-xfaces-1--store-default-color (face attr value frame)
    "Store the DEFAULT face's color VALUE for ATTR as FRAME's parameter.
GNU's xfaces.c does this for a live GUI frame; a new background color
then recomputes the frame's background mode."
    (when (and (eq face 'default) (memq attr '(:background :foreground))
               (stringp value) (framep frame) (frame-live-p frame)
               (not emacs-cc-xfaces-1--storing-default-color)
               (display-graphic-p frame))
      (let ((emacs-cc-xfaces-1--storing-default-color t)
            (param (if (eq attr :background) 'background-color 'foreground-color)))
        (unless (equal (frame-parameter frame param) value)
          (modify-frame-parameters frame (list (cons param value)))
          (when (and (eq attr :background) (fboundp 'frame-set-background-mode))
            (frame-set-background-mode frame))))))

  (defun internal-set-lisp-face-attribute (face attr value &optional frame)
    "Set FACE's ATTR on FRAME; t sets defaults, 0 sets defaults and frames."
    (unless (symbolp face)
      (signal 'wrong-type-argument (list 'symbolp face)))
    (unless (symbolp attr)
      (signal 'wrong-type-argument (list 'symbolp attr)))
    (when (get face 'face-alias)
      (setq face (nelisp--resolve-face-name face t)))
    (if (eq frame 0)
        (progn
          (setq emacs-cc-xfaces-1-change-tick (1+ emacs-cc-xfaces-1-change-tick))
          (emacs-cc-xfaces-1--set-attribute face attr value t)
          ;; GNU's xfaces.c walks the internal frame list directly.
          (dolist (target (if (fboundp 'emacs-frame--runtime-frame-list)
                              (emacs-frame--runtime-frame-list)
                            (frame-list)))
            (emacs-cc-xfaces-1--set-attribute face attr value target)
            ;; Only the default face's colors go to the frame; other
            ;; faces pay these two compares.
            (when (and (eq face 'default) (memq attr '(:background :foreground)))
              (emacs-cc-xfaces-1--store-default-color face attr value target)))
          face)
      (if (and (eq face 'default) (memq attr '(:background :foreground)))
          (prog1 (emacs-cc-xfaces-1--set-attribute face attr value frame)
            (emacs-cc-xfaces-1--store-default-color face attr value frame))
        (emacs-cc-xfaces-1--set-attribute face attr value frame))))

  (defun internal-copy-lisp-face (from to frame new-frame)
    "Copy FROM on FRAME into TO on NEW-FRAME, preserving independent stores."
    (setq emacs-cc-xfaces-1-change-tick (1+ emacs-cc-xfaces-1-change-tick))
    (unless (symbolp from)
      (signal 'wrong-type-argument (list 'symbolp from)))
    (unless (symbolp to)
      (signal 'wrong-type-argument (list 'symbolp to)))
    (unless (eq frame t) (nelisp--check-live-frame frame))
    ;; GNU ignores NEW-FRAME when copying global definitions (FRAME t).
    (when (and (not (eq frame t)) new-frame)
      (nelisp--check-live-frame new-frame))
    ;; GNU creates/resets the destination after obtaining the source
    ;; vector.  A same-face copy in the same store therefore resets it.
    (let* ((source (emacs-cc-xfaces-1--lface from frame t))
           (target (if (eq frame t) t (or new-frame frame)))
           (destination (internal-make-lisp-face to
                         (unless (eq target t) target)))
           (i 1))
      (while (< i (length source))
        (aset destination i (aref source i))
        (setq i (1+ i)))
      to))

  (defun internal-lisp-face-equal-p (face1 face2 &optional frame)
    "Compare FACE1 and FACE2's attributes in FRAME's store."
    (let ((left (emacs-cc-xfaces-1--lface face1 frame t))
          (right (emacs-cc-xfaces-1--lface face2 frame t))
          (i 1) (same t))
      (while (and same (< i (length left)))
        (setq same (equal (aref left i) (aref right i)) i (1+ i)))
      same))

  (defun internal-lisp-face-empty-p (face &optional frame)
    "Return t if FACE has only unspecified attributes in FRAME's store."
    (let ((attributes (emacs-cc-xfaces-1--lface face frame t))
          (i 1) (empty t))
      (while (and empty (< i (length attributes)))
        (unless (eq (aref attributes i) 'unspecified) (setq empty nil))
        (setq i (1+ i)))
      empty)))

(provide 'emacs-cc-xfaces-1)
