;;; emacs-cc-font-1.el --- Font C-core compatibility -*- lexical-binding: t; -*-

(defun emacs-cc-font-1--font-kind (object)
  (cond ((and (vectorp object) (eq (aref object 0) 'font-spec)) 'font-spec)
        ((and (consp object) (eq (car object) 'font-spec)) 'font-spec)
        ((and (consp object) (eq (car object) 'emacs-cc-font-2--font-spec))
         'font-spec)
        ((and (vectorp object) (eq (aref object 0) 'font-entity)) 'font-entity)
        ((and (vectorp object) (eq (aref object 0) 'font-object)) 'font-object)))

;; `font-spec' (emacs-cc-font-2.el) builds (emacs-cc-font-2--font-spec nil . PLIST);
;; older callers build (font-spec . PLIST).  Both are font-specs.
(defun emacs-cc-font-1--spec-plist (spec)
  "Return the property list of font-spec SPEC."
  (cond ((and (consp spec) (eq (car spec) 'emacs-cc-font-2--font-spec)) (cddr spec))
        ((consp spec) (cdr spec))))

(defun emacs-cc-font-1--gnu-value (key value)
  "Return VALUE for KEY as GNU's `font-get' does: name-like strings as symbols."
  (if (and (stringp value) (memq key '(:family :foundry :adstyle :registry)))
      (intern value)
    value))

(defvar emacs-cc-font-1--cache-generation 0)
(defvar emacs-cc-font-1--realized-font-cache nil
  "Realized GUI font objects owned by the font cache.")

(defun emacs-cc-font-1--font-object-for-char (character)
  "Realize CHARACTER through the active XCB font provider, or return nil."
  (when (and (not noninteractive)
             (fboundp 'selected-frame) (fboundp 'display-graphic-p)
             (display-graphic-p (selected-frame))
             (boundp 'nelisp-gui-pango-font)
             (stringp nelisp-gui-pango-font)
             (boundp 'nelisp-gui-pango-font-size)
             (numberp nelisp-gui-pango-font-size)
             (require 'emacs-font-ffi nil t)
             (fboundp 'emacs-font-ffi-fontconfig-match))
    (let* ((size (max 1 (round nelisp-gui-pango-font-size)))
           (base (emacs-font-ffi-fontconfig-match
                  nelisp-gui-pango-font nil ?a))
           (foundry (plist-get base :foundry))
           (match (emacs-font-ffi-fontconfig-match
                   nelisp-gui-pango-font foundry character))
           (key (and match (list (plist-get match :file)
                                 (plist-get match :index) size character)))
           (cached (and key (assoc key emacs-cc-font-1--realized-font-cache))))
      (or (cdr cached)
          (when match
            (let* ((acquired (emacs-font-ffi-acquire
                              (plist-get match :file) size (plist-get match :index)))
                   (native (cdr acquired))
                   (metrics (and native
                                 (emacs-font-ffi-char-metrics native character))))
              (if (and native metrics)
                  (let* ((data (append match metrics
                                       (list :charcode character :pixel-size size
                                             :advance (plist-get metrics :advance)
                                             :native-key (car acquired)
                                             :native native)))
                         (object (vector 'font-object data)))
                    (push (cons key object) emacs-cc-font-1--realized-font-cache)
                    object)
                (when acquired
                  (emacs-font-ffi-release (car acquired)))
                nil)))))))

(unless (fboundp 'clear-font-cache)
  (defun clear-font-cache () "Clear font cache of each frame."
    (when (fboundp 'emacs-font-ffi-release)
      (dolist (entry emacs-cc-font-1--realized-font-cache)
        (let ((data (aref (cdr entry) 1)))
          (let ((key (plist-get data :native-key)))
            (when key
              (plist-put data :closed t)
              (plist-put data :native-key nil)
              (plist-put data :native nil)
              (emacs-font-ffi-release key)))))
      (setq emacs-cc-font-1--realized-font-cache nil))
    (setq emacs-cc-font-1--cache-generation
          (1+ emacs-cc-font-1--cache-generation))
    nil))

(unless (fboundp 'close-font)
  (defun close-font (font-object &optional frame) "Close FONT-OBJECT."
    (ignore frame)
    (unless (eq (emacs-cc-font-1--font-kind font-object) 'font-object)
      (signal 'wrong-type-argument (list 'font-object font-object)))
    (let* ((data (and (= (length font-object) 2) (aref font-object 1)))
           (native-key (and (listp data) (plist-get data :native-key)))
           (closed (and (listp data) (plist-get data :closed))))
      (when (and native-key (not closed) (fboundp 'emacs-font-ffi-release))
        (let (remaining)
          (dolist (entry emacs-cc-font-1--realized-font-cache)
            (unless (eq (cdr entry) font-object)
              (push entry remaining)))
          (setq emacs-cc-font-1--realized-font-cache (nreverse remaining))
          (plist-put data :closed t)
          (plist-put data :native nil)
          (plist-put data :native-key nil)
          (emacs-font-ffi-release native-key))))))

(unless (fboundp 'find-font)
  (defun find-font (font-spec &optional frame)
    "Return a font-entity matching with FONT-SPEC on the current frame."
    (ignore frame)
    (unless (eq (emacs-cc-font-1--font-kind font-spec) 'font-spec)
      (signal 'wrong-type-argument (list 'font-spec font-spec)))
    nil))

(unless (fboundp 'font-at)
  (defun font-at (position &optional window string)
    "Return a font-object for displaying a character at POSITION."
    (when (and window (not (window-live-p window)))
      (signal 'wrong-type-argument (list 'window-live-p window)))
    (let (pos character)
      (if (not string)
          (let ((shown (window-buffer (or window (selected-window)))))
            (when (and (bufferp shown) (not (eq shown (current-buffer))))
              (error "Specified window is not displaying the current buffer"))
            (setq pos (cond ((markerp position) (marker-position position))
                            ((integerp position) position)
                            (t (signal 'wrong-type-argument
                                       (list 'integer-or-marker-p position)))))
            (unless (and (<= (point-min) pos) (< pos (point-max)))
              (signal 'args-out-of-range
                      (list position (point-min) (point-max))))
            (setq character (char-after pos)))
        (unless (fixnump position)
          (signal 'wrong-type-argument (list 'fixnump position)))
        (unless (stringp string)
          (signal 'wrong-type-argument (list 'stringp string)))
        (unless (and (<= 0 position) (< position (length string)))
          (signal 'args-out-of-range (list string position)))
        (setq character (aref string position)))
      (and character (emacs-cc-font-1--font-object-for-char character)))))

(unless (fboundp 'font-face-attributes)
  (defun font-face-attributes (font &optional frame)
    "Return a plist of face attributes generated by FONT."
    (ignore frame)
    (cond
     ((stringp font)
      (list :family font))
     ((eq (emacs-cc-font-1--font-kind font) 'font-spec)
      (let ((tail (emacs-cc-font-1--spec-plist font)) result)
        (while tail
          (let ((key (pop tail)) (value (pop tail)))
            (when (memq key '(:family :height :weight :slant :width))
              (setq result (append result (list key value))))))
        result))
     (t
      (signal 'error (list "Invalid font object"))))))

(unless (fboundp 'font-family-list)
  (defun font-family-list (&optional frame)
    "List available font families on the current frame."
    (when (and frame (not (and (fboundp 'frame-live-p) (frame-live-p frame))))
      (signal 'wrong-type-argument (list 'frame-live-p frame)))
    (let ((target
           (or frame
               (and (not noninteractive)
                    (boundp 'window-system) (eq window-system 'x)
                    (fboundp 'selected-frame) (selected-frame)))))
      (when (and target
                 (fboundp 'framep)
                 (eq (framep target) 'x)
                 (fboundp 'nelisp-gui-pango-font-family-list))
        (nelisp-gui-pango-font-family-list)))))

(unless (fboundp 'font-get)
  (defun font-get (font key)
    "Return the value of FONT's property KEY."
    (unless (emacs-cc-font-1--font-kind font)
      (signal 'wrong-type-argument (list 'font font)))
    ;; Font objects keep string families; redisplay compares them with strings.
    (cond ((consp font)
           (emacs-cc-font-1--gnu-value
            key (plist-get (emacs-cc-font-1--spec-plist font) key)))
          ((and (memq (emacs-cc-font-1--font-kind font) '(font-object font-entity))
                (= (length font) 2) (listp (aref font 1)))
           (plist-get (aref font 1) key))
          (t nil))))

(unless (fboundp 'font-get-glyphs)
  (defun font-get-glyphs (font-object from to &optional object)
    "Return a vector of FONT-OBJECT's glyphs for the specified characters."
    (ignore from to object)
    (unless (eq (emacs-cc-font-1--font-kind font-object) 'font-object)
      (signal 'wrong-type-argument (list 'font-object font-object)))
    []))

(unless (fboundp 'font-has-char-p)
  (defun font-has-char-p (font ch &optional frame)
    "Return non-nil if FONT on FRAME has a glyph for character CH."
    (ignore frame)
    (unless (memq (emacs-cc-font-1--font-kind font) '(font-entity font-object))
      (signal 'wrong-type-argument (list 'font font)))
    (unless (characterp ch) (signal 'wrong-type-argument (list 'characterp ch)))
    nil))

(unless (fboundp 'font-info)
  (defun font-info (name &optional frame)
    "Return information about a font named NAME on frame FRAME."
    (unless (stringp name) (signal 'wrong-type-argument (list 'stringp name)))
    (when (and frame (not (and (fboundp 'frame-live-p) (frame-live-p frame))))
      (signal 'wrong-type-argument (list 'frame-live-p frame)))
    (signal 'error (list "Window system frame should be used"))))

(unless (fboundp 'font-match-p)
  (defun font-match-p (spec font)
    "Return t if and only if font-spec SPEC matches with FONT."
    (unless (eq (emacs-cc-font-1--font-kind spec) 'font-spec)
      (signal 'wrong-type-argument (list 'font-spec spec)))
    (unless (emacs-cc-font-1--font-kind font)
      (signal 'wrong-type-argument (list 'font font)))
    (let ((props (emacs-cc-font-1--spec-plist spec)))
      (catch 'mismatch
        (while props
          (let* ((key (pop props))
                 (value (and (pop props) (font-get spec key))))
            (when (and value (font-get font key)
                       (not (equal value (font-get font key))))
              (throw 'mismatch nil))))
        t))))

(unless (fboundp 'fontp)
  (defun fontp (object &optional extra-type)
    "Return t if OBJECT is a font-spec, font-entity, or font-object."
    (when (and extra-type (not (memq extra-type '(font-spec font-entity font-object))))
      (signal 'wrong-type-argument (list 'font-extra-type extra-type)))
    (let ((kind (emacs-cc-font-1--font-kind object)))
      (and kind (or (null extra-type) (eq kind extra-type)) t))))

(provide 'emacs-cc-font-1)
