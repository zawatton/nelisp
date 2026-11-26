;;; emacs-cc-fontset-1.el -*- lexical-binding: t; -*-

;; Batch-mode compatibility for the fontset C primitives.

(defvar fontset-alias-alist
  '(("-*-*-*-*-*-*-*-*-*-*-*-*-fontset-default" . "fontset-default"))
  "Alist of fontset names and their aliases.")

(defconst emacs-cc-fontset-1--frame-parameter 'nelisp-fontset-font-rules)

(defun emacs-cc-fontset-1--gui-frame-p (frame)
  "Return non-nil only for a realized XCB GUI frame."
  (and (fboundp 'framep)
       (eq (framep frame) 'x)
       (fboundp 'display-graphic-p)
       (display-graphic-p frame)))

(defun emacs-cc-fontset-1--selector-p (selector)
  "Return non-nil when SELECTOR is a supported character selector."
  (or (characterp selector)
      (and (consp selector) (characterp (car selector))
           (characterp (cdr selector)) (<= (car selector) (cdr selector)))
      (and (symbolp selector) (fboundp 'charsetp) (charsetp selector)
           (eq selector 'japanese-jisx0208))))

(defun emacs-cc-fontset-1--selector-matches-p (selector character)
  (cond ((characterp selector) (= selector character))
        ((consp selector) (<= (car selector) character (cdr selector)))
        ((eq selector 'japanese-jisx0208)
         (and (fboundp 'encode-char)
              (encode-char character selector)))
        (t nil)))

(defun emacs-cc-fontset-1--frame-rules (&optional frame)
  "Return the stored charset rules on FRAME."
  (and (fboundp 'frame-parameter)
       (frame-parameter (or frame (selected-frame))
                        emacs-cc-fontset-1--frame-parameter)))

(defun emacs-cc-fontset-1--family-for-char-in-rules (character rules)
  (catch 'family
    (dolist (rule rules)
      (when (emacs-cc-fontset-1--selector-matches-p (car rule) character)
        (throw 'family (cdr rule))))))

(defun emacs-cc-fontset-1-family-for-char (character &optional frame)
  "Return the configured font family for CHARACTER on FRAME, if any."
  (unless (characterp character)
    (signal 'wrong-type-argument (list 'characterp character)))
  (emacs-cc-fontset-1--family-for-char-in-rules
   character (emacs-cc-fontset-1--frame-rules frame)))

(defun emacs-cc-fontset-1--font-family (font-spec)
  "Extract the family from the supported `font-spec' representation."
  (unless (and (consp font-spec)
               (eq (car font-spec) 'emacs-cc-font-2--font-spec)
               (listp (cddr font-spec)))
    (signal 'wrong-type-argument (list 'font-spec font-spec)))
  (let ((family (plist-get (cddr font-spec) :family)))
    (unless (and (stringp family) (> (length family) 0))
      (error "Font spec must have a non-empty :family"))
    family))

(defun emacs-cc-fontset-1--set-frame-rules (frame selector family)
  (let ((old (frame-parameter frame emacs-cc-fontset-1--frame-parameter))
        (rules nil))
    (dolist (rule old)
      (unless (equal selector (car rule))
        (push rule rules)))
    (setq rules (cons (cons selector family) (nreverse rules)))
    (set-frame-parameter frame emacs-cc-fontset-1--frame-parameter rules)
    (when (fboundp 'nelisp-gui-pango-fontset-changed)
      (nelisp-gui-pango-fontset-changed frame))))

(defun emacs-cc-fontset-1--legacy-set-fontset-font
    (fontset characters font-spec frame add)
  "Preserve the historical compatibility result for unsupported contexts."
  (ignore font-spec frame add)
  (cond ((and (stringp fontset)
              (not (equal fontset "-*-*-*-*-*-*-*-*-*-*-*-*-fontset-default")))
         (error "Fontset ‘%s’ does not exist" fontset))
        ((null fontset) (error "Can’t use fontsets in non-GUI frames"))
        ((null characters) nil)
        ((characterp characters)
         (if (< characters 128)
             (error "Can’t set a font for partial ASCII range") nil))
        ((consp characters)
         (if (and (characterp (car characters)) (<= (car characters) 127))
             (error "Can’t set a font for partial ASCII range") nil))
        ((symbolp characters)
         (error "Invalid script or charset name: %s" characters))
        (t (signal 'wrong-type-argument (list 'characterp characters)))))

(unless (fboundp 'fontset-font)
  (defun fontset-font (name ch &optional all)
    "Return a font name pattern for character CH in fontset NAME.
If NAME is t, find a pattern in the default fontset.
If NAME is nil, find a pattern in the fontset of the selected frame.

The value has the form (FAMILY . REGISTRY), where FAMILY is a font
family name and REGISTRY is a font registry name.  This is actually
the first font name pattern for CH in the fontset or in the default
fontset.

If the 2nd optional arg ALL is non-nil, return a list of all font name
patterns."
    (ignore all)
    (unless (characterp ch)
      (signal 'wrong-type-argument (list 'characterp ch)))
    (cond ((and (stringp name) (not (equal name "-*-*-*-*-*-*-*-*-*-*-*-*-fontset-default")))
           (error "Fontset ‘%s’ does not exist" name))
          ((null name) (error "Can’t use fontsets in non-GUI frames"))
          (t nil))))

(unless (fboundp 'fontset-info)
  (defun fontset-info (fontset &optional frame)
    "Return information about a fontset FONTSET on frame FRAME.

FONTSET is a fontset name string, nil for the fontset of FRAME, or t
for the default fontset.  FRAME nil means the selected frame."
    (ignore fontset frame)
    (error "Window system is not in use or not initialized")))

(unless (fboundp 'fontset-list)
  (defun fontset-list ()
    "Return a list of all defined fontset names."
    '("-*-*-*-*-*-*-*-*-*-*-*-*-fontset-default")))

(unless (fboundp 'new-fontset)
  (defun new-fontset (name fontlist)
    "Create a new fontset NAME from font information in FONTLIST."
    (unless (stringp name)
      (signal 'wrong-type-argument (list 'stringp name)))
    (ignore fontlist)
    (error "Fontset name must be in XLFD format")))

(unless (fboundp 'query-fontset)
  (defun query-fontset (pattern &optional regexpp)
    "Return the name of a fontset that matches PATTERN.
The value is nil if there is no matching fontset.
PATTERN can contain `*' or `?' as a wildcard
just as X font name matching algorithm allows.
If REGEXPP is non-nil, PATTERN is a regular expression."
    (ignore pattern regexpp)
    (error "Window system is not in use or not initialized")))

(unless (fboundp 'set-fontset-font)
  (defun set-fontset-font (fontset characters font-spec &optional frame add)
    "Set FONTSET's font family for supported CHARACTERS on FRAME."
    (let ((target (or frame (selected-frame))))
      (if (or fontset (not (emacs-cc-fontset-1--gui-frame-p target)))
          (emacs-cc-fontset-1--legacy-set-fontset-font
           fontset characters font-spec frame add)
        (cond (add (error "Appending fontset font preferences is unsupported"))
              ((null characters) nil)
              ((not (emacs-cc-fontset-1--selector-p characters))
               (if (and (symbolp characters) (fboundp 'charsetp)
                        (charsetp characters))
                   (error "Unsupported charset name: %s" characters)
                 (if (symbolp characters)
                     (error "Invalid script or charset name: %s" characters)
                   (signal 'wrong-type-argument (list 'characterp characters)))))
              ((and (characterp characters) (< characters 128))
               (error "Can’t set a font for partial ASCII range"))
              ((and (consp characters) (<= (car characters) 127))
               (error "Can’t set a font for partial ASCII range"))
              (t (emacs-cc-fontset-1--set-frame-rules
                  target characters
                  (emacs-cc-fontset-1--font-family font-spec))))))))

(provide 'emacs-cc-fontset-1)
