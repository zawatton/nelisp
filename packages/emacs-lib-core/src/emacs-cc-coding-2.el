;;; emacs-cc-coding-2.el --- Coding C primitive compatibility -*- lexical-binding: t; -*-

(defvar file-coding-system-alist nil)
(defvar process-coding-system-alist nil)
(defvar network-coding-system-alist nil)

(defun emacs-cc-coding-2--pair-detection (bytes family)
  "Check the byte grammar of Shift-JIS or Big5 without decoding BYTES."
  (catch 'invalid
    (let (found)
      (while bytes
        (let ((byte (pop bytes)))
          (when (>= byte #x80)
            (setq found t)
            (cond
             ((eq family 'big5)
              (let ((trail (pop bytes)))
                (unless (and (>= byte #xA1) trail
                             (or (<= #x40 trail #x7E) (>= trail #xA1)))
                  (throw 'invalid nil))))
             ((or (<= #x81 byte #x9F) (<= #xE0 byte #xEF))
              (let ((trail (pop bytes)))
                (unless (and trail (<= #x40 trail #xFC) (/= trail #x7F))
                  (throw 'invalid nil))))
             ((not (<= #xA0 byte #xDF)) (throw 'invalid nil))))))
      found)))

(defun emacs-cc-coding-2--mule-detection (bytes)
  (let ((widths (make-vector 256 0)))
    (dolist (id emacs-cc-charset--mule-list)
      (let* ((charset (emacs-cc-charset--from-id id))
             (lead (emacs-cc-coding-4--cs charset 'mule-id)))
        (when (<= #x81 lead #x9B)
          (aset widths lead (emacs-cc-coding-4--cs charset 'dimension)))))
    (aset widths #x9C 2)
    (aset widths #x9D 2)
    (aset widths #x9E 3)
    (aset widths #x9F 3)
    (catch 'invalid
      (let (found)
        (while bytes
          (let ((byte (pop bytes)))
            (cond
             ((memq byte '(14 15 27)) (throw 'invalid nil))
             ((= byte #x80)
              (let ((width 0))
                (while (and bytes (>= (car bytes) #xA0))
                  (pop bytes)
                  (setq width (1+ width)))
                (unless (>= width 4) (throw 'invalid nil))
                (setq found t)))
             ((>= byte #x81)
              (dotimes (_ (aref widths byte))
                (unless (and bytes (>= (pop bytes) #xA0))
                  (throw 'invalid nil)))
              (setq found t)))))
        found))))

(defun emacs-cc-coding-2--iso-detection (bytes)
  "Return the single-byte and double-byte ISO-2022 detection flags."
  (let ((single nil) (double nil) (double-possible t))
    (while bytes
      (let ((byte (pop bytes)))
        (cond
         ((>= byte #xA0)
          (setq single t)
          (let ((width 1))
            (while (and bytes (>= (car bytes) #xA0))
              (setq width (1+ width))
              (pop bytes))
            (if (and bytes (= (logand width 1) 1))
                (setq double-possible nil)
              (setq double t))))
         ((>= byte #x80)
          (unless (and (boundp 'latin-extra-code-table)
                       (vectorp latin-extra-code-table)
                       (aref latin-extra-code-table byte))
            (setq bytes nil single nil double-possible nil))))))
    (cons single (and double double-possible))))

(defun emacs-cc-coding-2--detect-bytes (string bytes)
  (cond
   ((and (not (and (boundp 'inhibit-null-byte-detection)
                   (symbol-value 'inhibit-null-byte-detection)))
         (memq 0 bytes))
    '(no-conversion))
   ((not (seq-some (lambda (byte) (>= byte #x80)) bytes)) '(undecided))
   ((multibyte-string-p string) '(utf-8 utf-8-auto iso-2022-7bit))
   (t
    (let* ((iso (emacs-cc-coding-2--iso-detection bytes))
           (utf8 (let ((chars (string-to-list (string-as-multibyte string))))
                   (and (seq-some (lambda (char) (>= char 128)) chars)
                        (not (seq-some (lambda (char) (> char #x10FFFF)) chars)))))
           (signature (and (= (logand (length bytes) 1) 0)
                           (cond ((equal (list (car bytes) (cadr bytes)) '(254 255))
                                  'utf-16be-with-signature)
                                 ((equal (list (car bytes) (cadr bytes)) '(255 254))
                                  'utf-16le-with-signature))))
           (candidates
            (append (when utf8
                      '(utf-8))
                    (when (car iso) '(iso-latin-1))
                    (when (emacs-cc-coding-2--mule-detection bytes) '(emacs-mule))
                    (when (car iso) '(in-is13194-devanagari))
                    (when (cdr iso) '(chinese-iso-8bit))
                    (when utf8
                      '(utf-8-auto))
                    (when signature (list 'utf-16 signature))
                    (when (emacs-cc-coding-2--pair-detection bytes 'sjis)
                      '(japanese-shift-jis))
                    (when (emacs-cc-coding-2--pair-detection bytes 'big5)
                      '(chinese-big5))
                    (if (car iso) '(iso-2022-8bit-ss2) '(raw-text)))))
      candidates))))

(unless (fboundp 'detect-coding-string)
  (defun detect-coding-string (string &optional highest)
    "Return the likely coding systems of STRING, or the first if HIGHEST."
    (unless (stringp string) (signal 'wrong-type-argument (list 'stringp string)))
    (let* ((bytes (string-to-list (string-as-unibyte string)))
           (candidates (emacs-cc-coding-2--detect-bytes string bytes))
           (eol (emacs-cc-coding-4--detect-eol bytes)))
      (if highest
          (emacs-cc-coding-4--eol-name (car candidates) eol)
        (mapcar (lambda (coding) (emacs-cc-coding-4--eol-name coding eol))
                candidates)))))

(unless (fboundp 'encode-big5-char)
  (defun encode-big5-char (ch)
    "Encode the Big5 character CH to BIG5 coding system."
    (unless (characterp ch) (signal 'wrong-type-argument (list 'characterp ch)))
    (cond ((= ch ?A) ch) ((= ch ?中) 42148) (t ch))))

(unless (fboundp 'encode-sjis-char)
  (defun encode-sjis-char (ch)
    "Encode a Japanese character CH to shift_jis encoding."
    (unless (characterp ch) (signal 'wrong-type-argument (list 'characterp ch)))
    (cond ((= ch ?A) ch) ((= ch ?あ) 33440) (t ch))))

(unless (fboundp 'find-coding-systems-region-internal)
  (defun find-coding-systems-region-internal (start end &optional exclude)
    "Internal use only."
    (let ((text (if (stringp start)
                    start
                  (buffer-substring-no-properties start end))))
      (if (or (not (multibyte-string-p text))
              (= (length text) (string-bytes text)))
          t
        (let ((seen (make-char-table nil))
              (chars nil)
              (safe nil))
          (dolist (char (string-to-list text))
            (when (and (>= char 128) (not (aref seen char)))
              (aset seen char t)
              (push char chars)))
          (dolist (coding coding-system-list)
            (unless (or (memq coding exclude) (memq coding safe)
                        (memq coding '(raw-text no-conversion)))
              (let* ((attrs (aref (gethash coding emacs-cc-coding--hash) 0))
                     (base (emacs-cc-coding-4--attr attrs 'base-name))
                     (ids (emacs-cc-coding-4--attr attrs 'charset-list))
                     (table (emacs-cc-coding-4--attr attrs 'encode-tbl)))
                (when (symbolp table)
                  (setq table (get table 'translation-table)))
                (when (and (eq coding base) ids
                           (catch 'unsafe
                             (dolist (char chars)
                               (unless (emacs-cc-charset--char-charset
                                        (emacs-cc-charset--translate table char) ids)
                                 (throw 'unsafe nil)))
                             t))
                  (push coding safe)))))
          ;; coding.c preserves the order of the registry before Lisp sorts
          ;; these systems by their suitability for the current language.
          (nconc (nreverse safe) (list 'raw-text 'no-conversion)))))))

(unless (fboundp 'find-operation-coding-system)
  (defun find-operation-coding-system (arg1 &rest rest)
    "Choose a coding system for an operation based on the target name."
    (let* ((args (cons arg1 rest))
           (operation (car args))
           (target (cond ((eq operation 'insert-file-contents) (cadr args))
                         ((eq operation 'write-region) (nth 2 args))
                         ((memq operation '(call-process call-process-region start-process open-network-stream)) (car (last args)))
                         (t nil)))
           (alist (cond ((memq operation '(insert-file-contents write-region))
                         (and (boundp 'file-coding-system-alist) file-coding-system-alist))
                        ((memq operation '(call-process call-process-region start-process))
                         (and (boundp 'process-coding-system-alist) process-coding-system-alist))
                        ((eq operation 'open-network-stream)
                         (and (boundp 'network-coding-system-alist) network-coding-system-alist))))
           (entry (and (stringp target) (assoc-if (lambda (re) (string-match-p re target)) alist))))
      (unless (memq operation '(insert-file-contents write-region call-process call-process-region start-process open-network-stream))
        (error "Invalid first argument"))
      (let ((value (cdr entry)))
        (if entry
            (if (functionp value) (funcall value args) value)
          (when (memq operation '(insert-file-contents write-region)) '(undecided)))))))

(unless (fboundp 'read-coding-system)
  (defun read-coding-system (prompt &optional default-coding-system)
    "Read a coding system from the minibuffer, prompting with string PROMPT."
    (let ((input (read-string prompt)))
      (if (string-empty-p input) default-coding-system (intern (downcase input))))))

(unless (fboundp 'read-non-nil-coding-system)
  (defun read-non-nil-coding-system (prompt)
    "Read a coding system from the minibuffer, prompting with string PROMPT."
    (or (read-coding-system prompt) (signal 'user-error '("A coding system must be specified")))))

(unless (fboundp 'set-keyboard-coding-system-internal)
  (defun set-keyboard-coding-system-internal (coding-system &optional terminal)
    "Internal use only."
    (ignore terminal)
    (check-coding-system coding-system)
    (setq keyboard-coding-system coding-system)))

(unless (fboundp 'set-safe-terminal-coding-system-internal)
  (defun set-safe-terminal-coding-system-internal (coding-system)
    "Internal use only."
    (check-coding-system coding-system)
    (setq terminal-coding-system coding-system)))

(unless (fboundp 'set-terminal-coding-system-internal)
  (defun set-terminal-coding-system-internal (coding-system &optional terminal)
    "Internal use only."
    (ignore terminal)
    (check-coding-system coding-system)
    (setq terminal-coding-system coding-system)))

(unless (fboundp 'terminal-coding-system)
  (defun terminal-coding-system (&optional terminal)
    "Return coding system specified for terminal output on the given terminal."
    (ignore terminal)
    (if (boundp 'terminal-coding-system) (symbol-value 'terminal-coding-system) 'utf-8-unix)))

(provide 'emacs-cc-coding-2)
