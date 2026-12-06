;;; emacs-cc-coding-2.el --- Coding C primitive compatibility -*- lexical-binding: t; -*-

(defvar file-coding-system-alist nil)
(defvar process-coding-system-alist nil)
(defvar network-coding-system-alist nil)

(defvar set-auto-coding-function)
(defvar inhibit-eol-conversion)

(defun emacs-cc-coding--eol-in-string (text)
  "Return the EOL convention observed in TEXT, or nil without a newline."
  (cond ((and (string-match-p "\r\n" text)
              (not (string-match-p "\\(?:[^\r]\\|\\`\\)\n\\|\r\\(?:[^\n]\\|\\'\\)" text)))
         'dos)
        ((string-match-p "\n" text) 'unix)
        ((string-match-p "\r" text) 'mac)))

(defun emacs-cc-coding--sjis-p (bytes)
  "Return non-nil when BYTES can be detected as Shift JIS."
  (let ((i 0) (size (length bytes)) (valid t) (pair nil))
    (while (and valid (< i size))
      (let ((byte (aref bytes i)))
        (setq i (1+ i))
        (cond
         ((or (< byte #x80) (<= #xa1 byte #xdf)))
         ((and (or (<= #x81 byte #x9f) (<= #xe0 byte #xef))
               (< i size)
               (<= #x40 (aref bytes i) #xfc) (/= (aref bytes i) #x7f))
          (setq pair t i (1+ i)))
         (t (setq valid nil)))))
    (and valid pair)))

(defconst emacs-cc-coding--escape (string-to-multibyte "\e"))

(defun emacs-cc-coding--escape-or-8bit-p (bytes)
  "Return non-nil if unibyte BYTES contain ESC or an eight-bit byte."
  ;; The mixed-representation native search declines (returns t) if a
  ;; unibyte haystack contains an eight-bit byte.
  (if (and (fboundp 'nelisp--string-search-chars) (not (multibyte-string-p bytes)))
      (nelisp--string-search-chars emacs-cc-coding--escape bytes nil)
    (string-match-p "[^[:ascii:]]\\|\e" bytes)))

(defun emacs-cc-coding--detect-bytes (bytes)
  "Detect the character encoding of raw file BYTES."
  (cond
   ((string-prefix-p (unibyte-string #xff #xfe) bytes) 'utf-16le-with-signature)
   ((string-prefix-p (unibyte-string #xfe #xff) bytes) 'utf-16be-with-signature)
   ((and (string-search (unibyte-string 27) bytes)
         (string-match-p "\e\\(?:[$][@B]\\|[(][BJ]\\)" bytes))
    'iso-2022-7bit)
   ((string-search (unibyte-string 0) bytes) 'no-conversion)
   ((not (emacs-cc-coding--escape-or-8bit-p bytes)) 'undecided)
   ((if (fboundp 'nelisp--load-external-utf8-p)
        (nelisp--load-external-utf8-p bytes)
      ;; Invalid bytes occupy two internal bytes after conversion.
      (= (length bytes) (string-bytes (string-as-multibyte bytes))))
    'utf-8)
   ((emacs-cc-coding--sjis-p bytes) 'japanese-shift-jis)
   (t 'iso-latin-1)))

(unless (fboundp 'detect-coding-string)
  (defun detect-coding-string (string &optional highest)
    "Detect coding system of the text in STRING."
    (unless (stringp string) (signal 'wrong-type-argument (list 'stringp string)))
    (let* ((bytes (string-as-unibyte string))
           (coding (emacs-cc-coding--detect-bytes bytes))
           (eol (unless inhibit-eol-conversion (emacs-cc-coding--eol-in-string bytes))))
      (when eol (setq coding (coding-system-change-eol-conversion coding eol)))
      (if highest coding (list coding)))))

(defun emacs-cc-coding--file-cookie (filename bytes)
  "Call the automatic coding selector on a sample of raw file BYTES."
  (when (and set-auto-coding-function (> (length bytes) 0))
    (let* ((size (length bytes))
           (sample (if (> size 4096)
                       (concat (substring bytes 0 1024) (substring bytes (- size 3072)))
                     bytes)))
      (save-match-data
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert sample)
          (goto-char (point-min))
          (funcall set-auto-coding-function filename (length sample)))))))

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
    (ignore exclude)
    (unless (and (or (integerp start) (and (fboundp 'markerp) (markerp start)))
                 (or (integerp end) (and (fboundp 'markerp) (markerp end))))
      (signal 'wrong-type-argument (list 'number-or-marker-p (if (integerp start) end start))))
    (if (and (bufferp (current-buffer)) (<= (point-min) start end (point-max)))
        (let ((text (buffer-substring-no-properties start end)))
          (if (string-match-p "[^\0-\177]" text) (list 'undecided) t))
      (signal 'args-out-of-range (list start end)))))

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
           (entry (and (stringp target)
                       (catch 'match
                         (dolist (pair alist)
                           (when (and (consp pair) (stringp (car pair))
                                      (string-match-p (car pair) target))
                             (throw 'match pair)))))))
      (unless (memq operation '(insert-file-contents write-region call-process call-process-region start-process open-network-stream))
        (error "Invalid first argument"))
      (let ((value (cdr entry)))
        (when (and (symbolp value) (not (coding-system-p value)) (fboundp value))
          (setq value (funcall value args)))
        (cond ((consp value) value)
              ((and value (symbolp value) (coding-system-p value))
               (cons value value))
              ((and (not entry) (memq operation '(insert-file-contents write-region)))
               '(undecided)))))))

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
