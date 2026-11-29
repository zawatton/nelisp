;;; emacs-cc-fontset-1.el -*- lexical-binding: t; -*-

;; Batch-mode compatibility for the fontset C primitives.

(defvar fontset-alias-alist
  '(("-*-*-*-*-*-*-*-*-*-*-*-*-fontset-default" . "fontset-default"))
  "Alist of fontset names and their aliases.")

(defconst emacs-cc-fontset-1--frame-parameter 'nelisp-fontset-font-rules)

(defvar emacs-cc-fontset-1--named-fontsets nil
  "Named fontsets retained from GNU `new-fontset' and `set-fontset-font'.")

(defun emacs-cc-fontset-1--fontset-name (name)
  (cond ((eq name t) "fontset-default")
        ((null name) "fontset-default")
        ((assoc name fontset-alias-alist)
         (cdr (assoc name fontset-alias-alist)))
        (t name)))

(defun emacs-cc-fontset-1--fontset-entry (name)
  (assoc (emacs-cc-fontset-1--fontset-name name)
         emacs-cc-fontset-1--named-fontsets))

(defun emacs-cc-fontset-1--remove-selector (selector rules)
  (let (result)
    (dolist (rule rules)
      (unless (equal selector (car rule)) (push rule result)))
    (nreverse result)))

(defun emacs-cc-fontset-1--put-fontset (name rules)
  (let ((entry (emacs-cc-fontset-1--fontset-entry name)))
    (if entry
        (setcdr entry rules)
      (push (cons (emacs-cc-fontset-1--fontset-name name) rules)
            emacs-cc-fontset-1--named-fontsets))))

(defun emacs-cc-fontset-1--selector-script-p (selector)
  (and (boundp 'script-representative-chars)
       (assq selector script-representative-chars)))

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
      (and (symbolp selector)
           (or (emacs-cc-fontset-1--selector-script-p selector)
               (and (fboundp 'charsetp) (charsetp selector))))))

(defun emacs-cc-fontset-1--selector-matches-p (selector character)
  (cond ((characterp selector) (= selector character))
        ((consp selector) (<= (car selector) character (cdr selector)))
        ((null selector) t)
        ((emacs-cc-fontset-1--selector-script-p selector)
         (and (boundp 'char-script-table)
              (eq (char-table-range char-script-table character) selector)))
        ((and (symbolp selector) (fboundp 'charsetp) (charsetp selector))
         (and (not (eq selector 'ascii))
              (fboundp 'encode-char) (encode-char character selector)))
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

(defun emacs-cc-fontset-1--rule-candidates (rules character)
  (let (candidates)
    (dolist (rule rules)
      (when (emacs-cc-fontset-1--selector-matches-p (car rule) character)
        (let ((value (cdr rule)))
          (cond
           ((null value) (setq candidates (append candidates (list nil))))
           ((and (listp value)
                   (not (and (fboundp 'emacs-cc-font-2--font-spec-p)
                             (emacs-cc-font-2--font-spec-p value)))
                   (not (and (consp value) (stringp (cdr value)))))
            (setq candidates (append candidates value)))
           (t (setq candidates (append candidates (list value))))))))
    candidates))

(defun emacs-cc-fontset-1--fontset-candidates (name character)
  "Return raw retained font specifications for CHARACTER in NAME.
This internal view is used by font selection code before platform
normalization; it is not the public `fontset-font' result."
  (let ((entry (emacs-cc-fontset-1--fontset-entry name)))
    (emacs-cc-fontset-1--rule-candidates (cdr entry) character)))

(defun emacs-cc-fontset-1--font-property (spec property)
  (cond
   ((and (fboundp 'emacs-cc-font-2--font-spec-p)
         (emacs-cc-font-2--font-spec-p spec))
    (plist-get (cddr spec) property))
   ((and (vectorp spec) (> (length spec) 4))
    (aref spec (pcase property (:family 2) (:registry 4) (_ -1))))
   ((and (consp spec) (or (stringp (cdr spec)) (null (cdr spec))))
    (pcase property (:family (car spec)) (:registry (cdr spec))))
   ((and (stringp spec) (fboundp 'x-decompose-font-name))
    (let ((fields (x-decompose-font-name spec)))
      (when fields
        (aref fields (pcase property
                       (:family xlfd-regexp-family-subnum)
                       (:registry xlfd-regexp-registry-subnum)
                       (_ -1))))))))

(defun emacs-cc-fontset-1--font-result (spec)
  (let* ((pair-spec (and (consp spec) (stringp (cdr spec))))
         (family (emacs-cc-fontset-1--font-property spec :family))
         (registry (emacs-cc-fontset-1--font-property spec :registry)))
    (when (and pair-spec (stringp family)
               (string-match "\\`[^-]+-\\(.+\\)\\'" family))
      (setq family (match-string 1 family)))
    (when (and pair-spec (stringp registry) (not (string-match-p "-" registry)))
      (setq registry
            (concat registry (if (string-suffix-p "*" registry) "-*" "*-*"))))
    (cons (cond ((symbolp family) (and family (symbol-name family)))
                ((stringp family) family)
                (t nil))
          (cond ((symbolp registry) (and registry (downcase (symbol-name registry))))
                ((stringp registry) (downcase registry))
                (t nil)))))

(defun emacs-cc-fontset-1--font-repertory-matches-p (spec character)
  (let* ((family (emacs-cc-fontset-1--font-property spec :family))
         (registry (emacs-cc-fontset-1--font-property spec :registry))
         (name (concat (if (stringp family) family
                         (if (symbolp family) (symbol-name family) ""))
                       "-"
                       (if (stringp registry) registry
                         (if (symbolp registry) (symbol-name registry) ""))))
         (case-fold-search t)
         (mapping
          (catch 'mapping
            (dolist (entry font-encoding-alist)
              (when (and (consp entry) (stringp (car entry))
                         (string-match-p (car entry) name))
                (throw 'mapping (cdr entry))))))
         (repertory (cond ((null mapping) 'ascii)
                          ((symbolp mapping) mapping)
                          ((consp mapping) (cdr mapping))
                          (t nil))))
    (cond ((null repertory) t)
          ((and (fboundp 'charsetp) (charsetp repertory))
           (and (fboundp 'encode-char) (encode-char character repertory)))
          ((char-table-p repertory) (char-table-range repertory character))
          (t t))))

(defun emacs-cc-fontset-1--query-candidates (rules character)
  (let (specific fallback)
    (dolist (rule rules)
      (when (emacs-cc-fontset-1--selector-matches-p (car rule) character)
        (if (null (car rule))
            (setq fallback
                  (append fallback
                          (emacs-cc-fontset-1--rule-candidates (list rule) character)))
          (setq specific
                (append specific
                        (emacs-cc-fontset-1--rule-candidates (list rule) character))))))
    (append specific fallback)))

(defun emacs-cc-fontset-1--validate-new-fontset-name (name)
  "Validate and normalize a name accepted by GNU `new-fontset'."
  (unless (stringp name)
    (signal 'wrong-type-argument (list 'stringp name)))
  (setq name (downcase name))
  (unless (or (rassoc name fontset-alias-alist)
              (assoc name fontset-alias-alist))
    (let* ((fields (and (fboundp 'x-decompose-font-name)
                        (x-decompose-font-name name)))
           (registry (and fields
                          (aref fields xlfd-regexp-registry-subnum))))
      (unless fields
        (error "Fontset name must be in XLFD format"))
      (unless (and (stringp registry)
                   (string-prefix-p "fontset-" registry)
                   (>= (length registry) 9))
        (error "Registry field of fontset name must be \"fontset-*\""))))
  name)

(unless (fboundp 'fontset-font)
  (defun fontset-font (name ch &optional all)
    "Return a font name pattern for character CH in fontset NAME.
Return GNU-style (FAMILY . REGISTRY) values from the stored fontset rules."
    (let* ((fontset-name (emacs-cc-fontset-1--fontset-name name))
           (entry (emacs-cc-fontset-1--fontset-entry fontset-name)))
      (when (and (stringp name) (null entry)
                 (not (equal name "-*-*-*-*-*-*-*-*-*-*-*-*-fontset-default")))
        (error "Fontset ‘%s’ does not exist" name))
      (when (and (null name) (not (emacs-cc-fontset-1--gui-frame-p
                                  (and (fboundp 'selected-frame) (selected-frame)))))
        (error "Can’t use fontsets in non-GUI frames"))
      (unless (characterp ch)
        (signal 'wrong-type-argument (list 'characterp ch)))
      (let* ((candidates (emacs-cc-fontset-1--query-candidates (cdr entry) ch))
             (all-candidates
              (if (equal fontset-name "fontset-default")
                  candidates
                (append candidates
                        (emacs-cc-fontset-1--query-candidates
                         (cdr (emacs-cc-fontset-1--fontset-entry t)) ch))))
             (results nil))
        (catch 'done
          (dolist (spec all-candidates)
            (when (null spec) (throw 'done nil))
            (when (emacs-cc-fontset-1--font-repertory-matches-p spec ch)
              (let ((result (emacs-cc-fontset-1--font-result spec)))
                (if all
                    (push result results)
                  (throw 'done result)))))
          (when all (nreverse results)))))))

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
    (setq name (emacs-cc-fontset-1--validate-new-fontset-name name))
    (unless (listp fontlist)
      (signal 'wrong-type-argument (list 'listp fontlist)))
    (let ((rules nil))
      (dolist (entry fontlist)
        (unless (consp entry)
          (signal 'wrong-type-argument (list 'consp entry)))
        (setq rules (append rules
                            (mapcar (lambda (font) (cons (car entry) font))
                                    (cdr entry)))))
      (emacs-cc-fontset-1--put-fontset name rules))
    name))

(unless (fboundp 'query-fontset)
  (defun query-fontset (pattern &optional regexpp)
    "Return the name of a fontset that matches PATTERN.
The value is nil if there is no matching fontset.
PATTERN can contain `*' or `?' as a wildcard
just as X font name matching algorithm allows.
If REGEXPP is non-nil, PATTERN is a regular expression."
    (ignore pattern regexpp)
    (error "Window system is not in use or not initialized")))

(defun emacs-cc-fontset-1--store-named-rule (name selector font-spec add)
  (let* ((entry (emacs-cc-fontset-1--fontset-entry name))
         (rules (copy-sequence (cdr entry)))
         (rule (cons selector font-spec)))
    (unless entry
      (error "Fontset ‘%s’ does not exist" name))
    (unless (memq add '(nil append prepend))
      (signal 'wrong-type-argument (list '(member nil append prepend) add)))
    (setq rules
          (cond ((eq add 'append) (append rules (list rule)))
                ((eq add 'prepend) (cons rule rules))
                (t (cons rule (emacs-cc-fontset-1--remove-selector selector rules)))))
    (emacs-cc-fontset-1--put-fontset name rules)
    font-spec))

(unless (fboundp 'set-fontset-font)
  (defun set-fontset-font (fontset characters font-spec &optional frame add)
    "Set FONTSET's font for CHARACTERS, or FRAME's character rule."
    (let ((name (and fontset (emacs-cc-fontset-1--fontset-name fontset)))
          (target (or frame (and (fboundp 'selected-frame) (selected-frame)))))
      (unless (or (null font-spec)
                  (stringp font-spec)
                  (and (consp font-spec)
                       (or (stringp (cdr font-spec))
                           (and (fboundp 'emacs-cc-font-2--font-spec-p)
                                (emacs-cc-font-2--font-spec-p font-spec)))))
        (signal 'wrong-type-argument (list 'font-spec font-spec)))
      (unless (or (null characters)
                  (emacs-cc-fontset-1--selector-p characters))
        (if (symbolp characters)
            (error "Invalid script or charset name: %s" characters)
          (signal 'wrong-type-argument (list 'characterp characters))))
      (cond
       ((and name (emacs-cc-fontset-1--fontset-entry name))
        (emacs-cc-fontset-1--store-named-rule name characters font-spec add))
       ((or name (not (emacs-cc-fontset-1--gui-frame-p target)))
        (emacs-cc-fontset-1--legacy-set-fontset-font
         fontset characters font-spec frame add))
       ((and (characterp characters) (< characters 128))
        (error "Can’t set a font for partial ASCII range"))
       ((and (consp characters) (<= (car characters) 127))
        (error "Can’t set a font for partial ASCII range"))
       ((not (null add))
        (error "Appending fontset font preferences is unsupported"))
       ((null characters) nil)
       (t (emacs-cc-fontset-1--set-frame-rules
           target characters (emacs-cc-fontset-1--font-family font-spec)))))))

(provide 'emacs-cc-fontset-1)
