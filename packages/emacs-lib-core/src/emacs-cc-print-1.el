;;; emacs-cc-print-1.el --- C-core print primitives -*- lexical-binding: t; -*-

(defvar emacs-batch-stdio-pending-newline nil
  "Non-nil after batch stdout printing, until the next displayed message.
GNU separates stdout printing from the next stderr message with an extra
newline, even when the stdout text already ended in a newline.")

(defun emacs-cc-print-1--note-stdout (stream)
  "Remember batch printing to stdout through STREAM."
  (when (and (boundp 'noninteractive) noninteractive
             (let ((target (or stream standard-output)))
               (or (null target) (eq target t))))
    (setq emacs-batch-stdio-pending-newline t)))

(defun emacs-cc-print-1--stdout-around (original &rest args)
  "Track stdout output by `princ', `prin1', or `print'."
  (prog1 (apply original args)
    (emacs-cc-print-1--note-stdout (nth 1 args))))

(defun emacs-cc-print-1--terpri-around (original &rest args)
  "Track stdout output by `terpri'."
  (prog1 (apply original args)
    (emacs-cc-print-1--note-stdout (car args))))

;; Host Emacs owns this state in print.c; only the standalone needs the
;; compatibility tracking.  Buffer/function streams and string rendering
;; do not set the flag, and inhibited messages must not consume it.
;; The printers are wrapped by named functions installed in place of the
;; natives rather than by :around advice, whose generic dispatch cost about
;; 5 us a call.  Each native is captured once, so loading this file again
;; does not wrap the wrapper.  Arguments past the native arity signal the
;; error GNU gives a direct call.
(defvar emacs-cc-print-1--echo-printed nil
  "(COMMAND-SERIAL . TEXT) last printed to the echo area through t.")

(defun emacs-cc-print-1--echo-stream-p (stream)
  "Return non-nil when printing to STREAM goes to the echo area.
GNU print.c sends output for the stream t to the echo area unless Emacs
is noninteractive; only batch sessions write it to stdout.  Only an
explicit t is redirected here: the standalone frontends emit their own
protocol lines with `princ' through the default `standard-output'."
  (and (eq stream t)
       (not (and (boundp 'noninteractive) noninteractive))
       (fboundp 'emacs-special-buffers--set-echo-message)))

(defun emacs-cc-print-1--echo-append (text)
  "Append TEXT to the echo area, as consecutive GNU prints to t do.
A `message' in between, or a new command, starts a new echo text."
  (let* ((serial (and (boundp 'emacs-command-loop-command-serial)
                      emacs-command-loop-command-serial))
         (current (and (boundp 'emacs-special-buffers-echo-message)
                       emacs-special-buffers-echo-message))
         (new (concat (if (and emacs-cc-print-1--echo-printed
                               (eql serial (car emacs-cc-print-1--echo-printed))
                               (equal current (cdr emacs-cc-print-1--echo-printed)))
                          current
                        "")
                      text)))
    ;; Publishing resets the print sequence, so record ours afterwards.
    (emacs-special-buffers--set-echo-message new)
    (setq emacs-cc-print-1--echo-printed (cons serial new))))

(defun emacs-cc-print-1--princ (object &optional printcharfun &rest more)
  "Native `princ' that notes batch printing to stdout."
  (when more
    (signal 'wrong-number-of-arguments (list 'princ (+ 2 (length more)))))
  (let ((dest (or printcharfun standard-output)))
    (cond
     ((emacs-cc-print-1--echo-stream-p printcharfun)
      (emacs-cc-print-1--echo-append
       (if (stringp object) object
         (emacs-cc-print-1--prin1-to-string-current object t)))
      object)
     ((and dest (not (eq dest t)) (nelisp--valid-print-stream-p dest))
      (emacs-cc-print-1--print-to-stream object dest t))
     (t
      (prog1 (emacs-cc-print-1--native-princ object printcharfun)
        (emacs-cc-print-1--note-stdout printcharfun))))))

(defun emacs-cc-print-1--prin1-stdout
    (object &optional printcharfun overrides &rest more)
  "Native `prin1' that notes batch printing to stdout."
  (when more
    (signal 'wrong-number-of-arguments (list 'prin1 (+ 3 (length more)))))
  (if (emacs-cc-print-1--echo-stream-p printcharfun)
      (progn (emacs-cc-print-1--echo-append
              (emacs-cc-print-1--prin1-to-string-current object nil overrides))
             object)
    (prog1 (emacs-cc-print-1--native-prin1 object printcharfun overrides)
      (emacs-cc-print-1--note-stdout printcharfun))))

(defun emacs-cc-print-1--print (object &optional printcharfun &rest more)
  "Native `print' that notes batch printing to stdout."
  (when more
    (signal 'wrong-number-of-arguments (list 'print (+ 2 (length more)))))
  (let ((dest (or printcharfun standard-output)))
    (cond
     ((emacs-cc-print-1--echo-stream-p printcharfun)
      (emacs-cc-print-1--echo-append
       (concat "\n" (emacs-cc-print-1--prin1-to-string-current object) "\n"))
      object)
     ((and dest (not (eq dest t)) (nelisp--valid-print-stream-p dest))
      (emacs-cc-print-1--print-to-stream object dest nil t))
     (t
      (prog1 (emacs-cc-print-1--native-print object printcharfun)
        (emacs-cc-print-1--note-stdout printcharfun))))))

(defun emacs-cc-print-1--terpri (&optional printcharfun ensure &rest more)
  "Native `terpri' that notes batch printing to stdout."
  (when more
    (signal 'wrong-number-of-arguments (list 'terpri (+ 2 (length more)))))
  (if (emacs-cc-print-1--echo-stream-p printcharfun)
      (let ((current (or (and (boundp 'emacs-special-buffers-echo-message)
                              emacs-special-buffers-echo-message)
                         "")))
        (if (and ensure (or (equal current "") (string-suffix-p "\n" current)))
            nil
          (emacs-cc-print-1--echo-append "\n")
          t))
    (prog1 (emacs-cc-print-1--native-terpri printcharfun ensure)
      (emacs-cc-print-1--note-stdout printcharfun))))

(defvar emacs-cc-print-1--debugging-output-file nil)
(defvar print-circle nil)
(defvar print-length nil)
(defvar print-level nil)
(when (fboundp 'nl-ffi-call)
  (defvar print-quoted t))
(defvar print-gensym nil)
(defvar print-charset-text-property 'default)
(defvar print-unreadable-function nil)
(when (fboundp 'nl-ffi-call)
  (defvar float-output-format nil))
(defvar print-integers-as-characters nil)

(defun emacs-cc-print-1--write-stderr-byte (byte)
  "Write BYTE to descriptor 2 without changing or flushing the stream."
  (let ((buffer (syscall-direct 9 0 8 3 #x22 -1 0)))
    (when (< buffer 0)
      (error "external-debugging-output: mmap scratch allocation failed: %S"
             buffer))
    (let ((primary nil) (cleanup nil))
      (unwind-protect
          (condition-case err
              (progn
          (ptr-write-u8 buffer 0 byte)
          (let ((done nil))
            (while (not done)
              (let ((written (syscall-direct 1 2 buffer 1 0 0 0)))
                (cond
                 ((= written -4) nil)
                 ((< written 0)
                  (signal 'emacs-cc-print-1--stderr-write-error
                          (list written)))
                 ((= written 0)
                  (error "external-debugging-output: write(stderr) made no progress"))
                 ((/= written 1)
                  (error "external-debugging-output: invalid write count: %S"
                         written))
                 (t (setq done t)))))))
            (t (setq primary err)))
        (condition-case err
            (let ((released (syscall-direct 11 buffer 8 0 0 0 0)))
              (unless (= released 0)
                (setq cleanup
                      (list 'error
                            (format "external-debugging-output: munmap failed: %S"
                                    released)))))
          (t (setq cleanup err))))
      (cond
       ((and primary cleanup)
        (signal (car primary)
                (append (cdr primary) (list :cleanup-failure cleanup))))
       (primary (signal (car primary) (cdr primary)))
       (cleanup (signal (car cleanup) (cdr cleanup)))))
  byte))

(define-error 'emacs-cc-print-1--stderr-write-error
  "external-debugging-output: write(stderr) failed" 'error)

(defun emacs-cc-print-1--internal-character-bytes (character)
  "Return CHARACTER's GNU multibyte representation as byte integers.
This follows GNU Emacs 31.1 `CHAR_STRING' and `char_string' in
src/character.h and src/character.c, including extended and byte8 chars."
  (cond
   ((<= character #x7f) (list character))
   ((<= character #x7ff)
    (list (logior #xc0 (ash character -6))
          (logior #x80 (logand character #x3f))))
   ((<= character #xffff)
    (list (logior #xe0 (ash character -12))
          (logior #x80 (logand (ash character -6) #x3f))
          (logior #x80 (logand character #x3f))))
   ((<= character #x1fffff)
    (list (logior #xf0 (ash character -18))
          (logior #x80 (logand (ash character -12) #x3f))
          (logior #x80 (logand (ash character -6) #x3f))
          (logior #x80 (logand character #x3f))))
   ((<= character #x3fff7f)
    (list #xf8
          (logior #x80 (logand (ash character -18) #xf))
          (logior #x80 (logand (ash character -12) #x3f))
          (logior #x80 (logand (ash character -6) #x3f))
          (logior #x80 (logand character #x3f))))
   (t
    (let ((byte (- character #x3fff00)))
      (list (logior #xc0 (logand (ash byte -6) 1))
            (logior #x80 (logand byte #x3f)))))))

(defun emacs-cc-print-1--write-character (character)
  "Write the Emacs character CHARACTER using the active output coding."
  (if (<= character 127)
      (emacs-cc-print-1--write-stderr-byte character)
    (let* ((text (string character))
           (coding (or coding-system-for-write locale-coding-system)))
      (if coding
          (let ((bytes (encode-coding-string text coding)) (index 0))
            (while (< index (length bytes))
              (emacs-cc-print-1--write-stderr-byte (aref bytes index))
              (setq index (1+ index))))
        (dolist (byte (emacs-cc-print-1--internal-character-bytes character))
          (emacs-cc-print-1--write-stderr-byte byte)))))
  character)

(defun emacs-cc-print-1--display-table-entry (character)
  "Return CHARACTER's display-table expansion, if one is active."
  (when (and (<= character #x3fffff)
             (boundp 'standard-display-table)
             (char-table-p standard-display-table)
             (eq (char-table-subtype standard-display-table) 'display-table)
             ;; The provider reports allocated capacity, not mutable subtype
             ;; metadata.  Unknown native layouts are not assumed compatible.
             (fboundp 'emacs-char-table-extra-slot-count)
             (eql (emacs-char-table-extra-slot-count standard-display-table) 6))
    (let ((entry (char-table-range standard-display-table character)))
      (and (vectorp entry) (not (stringp entry)) entry))))

(defun emacs-cc-print-1--external-debugging-output (character)
    "Write CHARACTER to stderr.
You can call `print' while debugging emacs, and pass this function
to make it write to the debugging output."
    (unless (fixnump character)
      (signal 'wrong-type-argument (list 'fixnump character)))
    (let* ((code (logand character #xffffffff))
           (display (emacs-cc-print-1--display-table-entry code)))
      (condition-case err
          (if display
              (dotimes (index (length display))
                (let ((entry (aref display index)))
                  (when (characterp entry)
                    (emacs-cc-print-1--write-character entry))))
            (let* ((resolved (char-resolve-modifiers code))
                   (resolved (logand resolved (lognot #x0fc00000))))
              (when (> resolved #x3fffff)
                (signal 'error
                        (list (format "Invalid character: %x" resolved))))
              (emacs-cc-print-1--write-character resolved)))
        (emacs-cc-print-1--stderr-write-error
         (if (plist-get (cddr err) :cleanup-failure)
             (signal (car err) (cdr err))
           nil)))
    character))

(unless (fboundp 'external-debugging-output)
  (defalias 'external-debugging-output
    #'emacs-cc-print-1--external-debugging-output))

(unless (fboundp 'flush-standard-output)
  (defun flush-standard-output ()
    "Flush standard-output.
This can be useful after using `princ' and the like in scripts."
    (and standard-output nil)))

(unless (fboundp 'print--preprocess)
  (defun print--preprocess (object)
    "Extract sharing info from OBJECT needed to print it.
Fills `print-number-table' if `print-circle' is non-nil.  Does nothing
if `print-circle' is nil."
    ;; As print_preprocess in print.c: an object seen once maps to t, one
    ;; seen again maps to the negative of its number.  Char-table contents
    ;; are not traversed.
    (when print-circle
      (let ((stack nil)
            (index 0)
            (more t))
        (while more
          (when (or (consp object) (stringp object) (vectorp object)
                    (recordp object) (hash-table-p object)
                    (char-table-p object) (byte-code-function-p object)
                    (and print-gensym (symbolp object)
                         (not (eq (intern-soft object) object))))
            (unless (hash-table-p print-number-table)
              (setq print-number-table (make-hash-table :test 'eq)))
            (let ((num (gethash object print-number-table)))
              (if (or num
                      (and print-continuous-numbering (symbolp object)
                           (not (eq (intern-soft object) object))))
                  (when (symbolp num)
                    (setq index (1+ index))
                    (puthash object (- index) print-number-table))
                (puthash object t print-number-table)
                (cond
                 ((consp object)
                  (when (cdr object) (push (cdr object) stack))
                  (push (car object) stack))
                 ((stringp object)
                  (let ((pos 0) (end (length object)))
                    (while (< pos end)
                      (let ((props (text-properties-at pos object)))
                        (when props (push props stack)))
                      (setq pos (next-property-change pos object end)))))
                 ((hash-table-p object)
                  (maphash (lambda (k v) (push v stack) (push k stack)) object))
                 ((or (vectorp object) (recordp object)
                      (byte-code-function-p object))
                  (let ((i (length object)))
                    (while (> i 0)
                      (setq i (1- i))
                      (push (aref object i) stack))))))))
          (if stack
              (setq object (pop stack))
            (setq more nil)))))
    nil))

(defun emacs-cc-print-1--collect-strings (object)
  "Return strings in OBJECT's list/vector traversal order, or nil on cycles."
  ;; gnu562: an atom has no cycle to detect; answer before building the two
  ;; tables and the walker (`prin1-to-string' of a symbol spent 74 us here).
  (if (not (or (consp object) (and (vectorp object) (not (stringp object)))))
      (and (stringp object) (list object))
    (let ((active (make-hash-table :test 'eq))
          (seen (make-hash-table :test 'eq))
          (strings nil)
          (cycle nil))
      (cl-labels ((walk (value)
                    (cond
                     ((stringp value) (setq strings (cons value strings)))
                     ((consp value)
                      (let ((tail value))
                        ;; The cdr spine is flat even for a very long list.
                        (while (and (consp tail) (not cycle))
                          (if (gethash tail (if print-circle seen active))
                              (setq cycle t)
                            (puthash tail t active)
                            (puthash tail t seen)
                            (walk (car tail))
                            (setq tail (cdr tail))))
                        (unless cycle
                          (walk tail)
                          (while (not (eq value tail))
                            (remhash value active)
                            (setq value (cdr value))))))
                     ((and (vectorp value) (not (stringp value)))
                      (when (if print-circle (gethash value seen)
                              (gethash value active))
                        (setq cycle t))
                      (unless cycle
                        (puthash value t active)
                        (puthash value t seen)
                        (dotimes (index (length value))
                          (walk (aref value index)))
                        (remhash value active))))))
        (walk object))
      (unless cycle (nreverse strings)))))

(defun emacs-cc-print-1--property-string (orig string)
  "Return STRING's readable property-vector form using ORIG for literals."
  (let ((runs (and (fboundp 'emacs-buffer-string-text-property)
                   (emacs-buffer-string-text-property 'runs string))))
    (if (null runs)
        (funcall orig string)
      (let ((parts (list "#(" (funcall orig string))))
        (dolist (run runs)
          (setq parts
                (nconc parts
                       (list " " (funcall orig (nth 0 run))
                             " " (funcall orig (nth 1 run)) " "
                             (emacs-cc-print-1--prin1-to-string-current
                              (nth 2 run)))))
        (setq parts (nconc parts (list ")"))))
        (apply #'concat parts)))))

(defun emacs-cc-print-1--next-string-token (text start)
  "Find the next quoted string token in printed TEXT after START.
Skip escaped syntax and vertical-bar-quoted symbol names."
  (let ((index start)
        (length (length text))
        (symbol-quoted nil)
        (token nil))
    (while (and (< index length) (null token))
      (let ((character (aref text index)))
        (cond
         ((eq character ?\\)
          (setq index (min length (+ index 2))))
         ((eq character ?|)
          (setq symbol-quoted (not symbol-quoted)
                index (1+ index)))
         ((and (not symbol-quoted) (eq character ?\x22))
          (let ((end (1+ index))
                (escaped nil))
            (while (and (< end length)
                        (or escaped (not (eq (aref text end) ?\x22))))
              (if escaped
                  (setq escaped nil)
                (when (eq (aref text end) ?\\)
                  (setq escaped t)))
              (setq end (1+ end)))
            (if (< end length)
                (setq token (cons index (1+ end)))
              (setq index length))))
         (t (setq index (1+ index))))))
    token))

(defun emacs-cc-print-1--replace-string-literals (orig object strings)
  "Print OBJECT with managed string leaves represented by their sidecar runs."
  (let ((printed (funcall orig object))
        (remaining strings)
        (cursor 0)
        (parts nil)
        (changed nil)
        (failed nil))
    (while (and remaining (not failed))
      (let* ((string (pop remaining))
             (literal (funcall orig string))
             (token (emacs-cc-print-1--next-string-token printed cursor)))
        (if (or (null token)
                (not (equal literal
                            (substring printed (car token) (cdr token)))))
            (setq failed t)
          (let ((position (car token))
                (end (cdr token)))
            (push (substring printed cursor position) parts)
            (push (emacs-cc-print-1--property-string orig string) parts)
            (when (and (fboundp 'emacs-buffer-string-text-property)
                       (emacs-buffer-string-text-property 'runs string))
              (setq changed t))
            (setq cursor end)))))
    (if (or failed (not changed))
        printed
      (push (substring printed cursor) parts)
      (apply #'concat (nreverse parts)))))

(defun emacs-cc-print-1--call-native (orig object noescape overrides)
  "Call ORIG for OBJECT while honoring NOESCAPE and print OVERRIDES."
  (cond
   ((and noescape (stringp object))
    (let ((copy (substring object 0)))
      (set-text-properties 0 (length copy) nil copy)
      copy))
   ((and (listp overrides)
         (or (assq 'length overrides) (assq 'level overrides)))
    (let ((print-length (if (assq 'length overrides)
                            (cdr (assq 'length overrides))
                          print-length))
          (print-level (if (assq 'level overrides)
                           (cdr (assq 'level overrides))
                         print-level)))
      (funcall orig object noescape)))
   ((or noescape overrides)
    (funcall orig object noescape overrides))
   (t (funcall orig object))))

(defun emacs-cc-print-1--prin1-to-string-managed
    (orig object noescape overrides)
  "Print OBJECT, whose strings carry managed properties, through ORIG."
  (let ((native (lambda (value)
                  (emacs-cc-print-1--call-native
                   orig value noescape overrides)))
        (leaves (if (stringp object)
                    (list object)
                  (emacs-cc-print-1--collect-strings object))))
    (if leaves
        (emacs-cc-print-1--replace-string-literals native object leaves)
      (funcall native object))))

(defun emacs-cc-print-1--prin1-to-string-around
    (orig object &optional noescape overrides native-tried)
  "Preserve managed properties and forward NOESCAPE and OVERRIDES.
The closure for managed strings lives in
`emacs-cc-print-1--prin1-to-string-managed': on the standalone VM a
function that builds a closure over its arguments runs several times
slower even when it takes the other branch."
  ;; The tagged printer checks the interval marker on each string it emits.
  ;; A successful result also rules out objects needing the sidecar pass,
  ;; so a plain list or vector need only be traversed by the printer.
  (or (and (not native-tried) (not noescape) (not overrides)
           (nelisp--native-format "%S" object))
      (emacs-cc-print-1--render-fallback orig object noescape overrides)))

(defun emacs-cc-print-1--render-fallback (orig object noescape overrides)
  "Render OBJECT with ORIG, preserving managed string properties."
  (if (or noescape overrides
          (not (fboundp 'emacs-buffer-string-text-property)))
      (emacs-cc-print-1--call-native orig object noescape overrides)
    (let ((strings (if (stringp object)
                       (list object)
                     (emacs-cc-print-1--collect-strings object)))
          (managed nil))
      (while strings
        (when (emacs-buffer-string-text-property 'runs (car strings))
          (setq managed t))
        (setq strings (cdr strings)))
      (if (not managed)
          (emacs-cc-print-1--call-native orig object noescape overrides)
        (emacs-cc-print-1--prin1-to-string-managed
         orig object noescape overrides)))))

(defun emacs-cc-print-1--render-general (object &optional noescape _overrides)
  "Render OBJECT through the general printer with NOESCAPE."
  (nelisp--prn-to-string object (not noescape)))

(defun emacs-cc-print-1--escape-byte8 (text)
  "Escape the raw bytes in TEXT for a stream with `print-escape-nonascii'."
  (let ((unibyte (unibyte-string-p text))
        (start 0)
        (parts nil))
    (dotimes (index (length text))
      (let ((char (aref text index)))
        (when (>= char (if unibyte 128 #x3fff80))
          (push (substring text start index) parts)
          (push (format "\\%03o" (if unibyte char (- char #x3fff00))) parts)
          (setq start (1+ index)))))
    (if parts
        (apply #'concat (nreverse (cons (substring text start) parts)))
      text)))

(defvar emacs-cc-print-1--function-stream nil
  "Non-nil while rendering unquoted data for a character callback.")

(defvar nelisp--prn-stdout)

(defun emacs-cc-print-1--stream-text (object buffer noescape newlines)
  "Render OBJECT for BUFFER, or for a function when BUFFER is nil."
  (let* ((multibyte (and buffer (nelisp--buffer-multibyte-p buffer)))
         (escape-nonascii (or print-escape-nonascii multibyte))
         (unibyte-buffer (and buffer (not multibyte)))
         (raw-quoted (and (not noescape) (not escape-nonascii)))
         (template (cond (noescape "%s") (newlines "\n%S\n") (t "%S")))
         ;; %S already escapes unibyte high bytes, and %s declines them.
         ;; A quoted string for a unibyte buffer also needs hex escapes
         ;; for multibyte characters, so use the native ASCII check there.
         (text (if (and unibyte-buffer (not noescape))
                   (let ((print-escape-multibyte t))
                     (nelisp--native-format template object))
                 (nelisp--native-format template object))))
    ;; %S escapes unibyte high bytes as octal. When the stream accepts
    ;; those bytes, a backslash in the native result requires the general
    ;; renderer to distinguish octal byte escapes from literal backslashes.
    (if (and text (or (not raw-quoted) (not (nelisp--string-search "\\" text 0))))
        text
      (let* ((print-length (and (integerp print-length)
                                (>= print-length 0) print-length))
             (print-level (and (integerp print-level) print-level))
             (print-escape-nonascii escape-nonascii)
             (print-escape-multibyte (or print-escape-multibyte unibyte-buffer))
             (nelisp--prn-stdout raw-quoted)
             (emacs-cc-print-1--function-stream (and noescape (not buffer)))
             (rendered (emacs-cc-print-1--render-fallback
                        #'emacs-cc-print-1--render-general object noescape nil)))
        (cond
         (newlines (concat "\n" rendered "\n"))
         ((and noescape buffer print-escape-nonascii)
          (emacs-cc-print-1--escape-byte8 rendered))
         (t rendered))))))

(defun emacs-cc-print-1--print-to-stream (object stream noescape &optional newlines)
  "Print OBJECT to STREAM, with NOESCAPE and optional surrounding NEWLINES."
  (let ((buffer (cond ((bufferp stream) stream)
                      ((markerp stream)
                       (or (marker-buffer stream)
                           (error "Marker does not point anywhere"))))))
    (if buffer
        ;; GNU emits both newlines and the object in one insertion for
        ;; buffer and marker streams, with one change notification.
        (save-current-buffer
          (unless (eq buffer (current-buffer))
            (set-buffer buffer))
          (unless (eq buffer stream)
            (let ((position (marker-position stream)))
              (unless (<= (point-min) position (point-max))
                (signal 'error
                        (list "Marker is outside the accessible part of the buffer"
                              stream)))))
          (nelisp--emit-to-stream
           (emacs-cc-print-1--stream-text object buffer noescape newlines)
           stream))
      (save-current-buffer
        ;; The first callback can affect settings used to print OBJECT.
        (when newlines (funcall stream ?\n))
        (nelisp--emit-to-stream
         (emacs-cc-print-1--stream-text object nil noescape nil)
         stream)
        (when newlines (funcall stream ?\n))))
    object))

(defun emacs-cc-print-1--prn-to-string-around
    (orig object escape &optional depth)
  "Adapt the rendering of dead buffers and unibyte callback text."
  (cond
   ((and (bufferp object) (not (buffer-live-p object))
         (not print-unreadable-function))
    "#<killed buffer>")
   ((and emacs-cc-print-1--function-stream (not escape)
         (stringp object) (unibyte-string-p object))
    ;; GNU passes the numeric value of each unibyte character to a
    ;; function. Promote those values before concatenating with Unicode.
    (mapconcat #'char-to-string object ""))
   ;; GNU prints in C: the recursion here must not use up the depth of the
   ;; caller.  The printer's own nesting check still bounds it.
   ((memq depth '(nil 0))
    (let ((max-lisp-eval-depth (max max-lisp-eval-depth 16000)))
      (funcall orig object escape depth)))
   (t (funcall orig object escape depth))))

(defun emacs-cc-print-1--call-with-overrides (overrides function)
  "Call FUNCTION with the printer variables set as OVERRIDES says.
Apply settings in order, including resets, as GNU print_bind_overrides does."
  (let ((print-length print-length)
        (print-level print-level)
        (print-circle print-circle)
        (print-quoted print-quoted)
        (print-gensym print-gensym)
        (print-continuous-numbering print-continuous-numbering)
        (print-number-table print-number-table)
        (print-escape-newlines print-escape-newlines)
        (print-escape-control-characters print-escape-control-characters)
        (print-escape-nonascii print-escape-nonascii)
        (print-escape-multibyte print-escape-multibyte)
        (print-charset-text-property print-charset-text-property)
        (print-unreadable-function print-unreadable-function)
        (float-output-format float-output-format)
        (print-integers-as-characters print-integers-as-characters)
        (settings '((length print-length nil)
                    (level print-level nil)
                    (circle print-circle nil)
                    (quoted print-quoted t)
                    (gensym print-gensym nil)
                    (continuous-numbering print-continuous-numbering nil)
                    (number-table print-number-table nil)
                    (escape-newlines print-escape-newlines nil)
                    (escape-control-characters print-escape-control-characters nil)
                    (escape-nonascii print-escape-nonascii nil)
                    (escape-multibyte print-escape-multibyte nil)
                    (charset-text-property print-charset-text-property default)
                    (unreadable-function print-unreadable-function nil)
                    (float-format float-output-format nil)
                    (integers-as-characters print-integers-as-characters nil)))
        (tail (if (eq overrides t) '(t) overrides)))
    (while (consp tail)
      (let ((entry (car tail)))
        (if (eq entry t)
            (dolist (setting settings)
              (set (nth 1 setting) (nth 2 setting)))
          (unless (consp entry)
            (signal 'wrong-type-argument (list 'consp entry)))
          (let ((setting (assq (car entry) settings)))
            (unless setting
              (signal 'wrong-type-argument (list 'symbolp nil)))
            (set (nth 1 setting) (cdr entry)))))
      (setq tail (cdr tail)))
    (when tail
      (signal 'wrong-type-argument (list 'consp overrides)))
    (funcall function)))

(defun emacs-cc-print-1--prin1-with-overrides (orig object stream overrides)
  "Print OBJECT to STREAM with call-local OVERRIDES using ORIG.
The underlying printer already reads dynamically bound print variables."
  (emacs-cc-print-1--call-with-overrides
   overrides
   (lambda ()
    ;; Let ORIG report stream errors before rendering the object.
    (when (and stream (not (nelisp--valid-print-stream-p stream)))
      (funcall orig object stream nil))
    ;; GNU ignores non-integer limits and negative lengths.  Normalize
    ;; only while rendering so output callbacks still see the given values.
    (let ((dest (or stream standard-output)))
      (if (and dest (not (eq dest t)) (nelisp--valid-print-stream-p dest))
          (emacs-cc-print-1--print-to-stream object dest nil)
        (let ((text (let ((print-length (and (integerp print-length)
                                              (>= print-length 0) print-length))
                          (print-level (and (integerp print-level) print-level)))
                      (emacs-cc-print-1--prin1-to-string-current object))))
          (princ text stream)
          object))))))

(defun emacs-cc-print-1--prin1-around
    (orig object &optional stream overrides)
  "Preserve managed string properties when printing OBJECT to STREAM."
  (let ((dest (or stream standard-output)))
    (cond
     (overrides
      (emacs-cc-print-1--prin1-with-overrides orig object stream overrides))
     ((and dest (not (eq dest t)) (nelisp--valid-print-stream-p dest))
      (emacs-cc-print-1--print-to-stream object dest nil))
     ((not (fboundp 'emacs-buffer-string-text-property))
      (funcall orig object stream overrides))
     (t
      (let ((strings (if (stringp object)
                         (list object)
                       (emacs-cc-print-1--collect-strings object)))
            (managed nil))
        (while strings
          (when (emacs-buffer-string-text-property 'runs (car strings))
            (setq managed t))
          (setq strings (cdr strings)))
        (if (not managed)
            (funcall orig object stream overrides)
          (princ (emacs-cc-print-1--prin1-to-string-current object nil overrides)
                 stream)
          object))))))

(defconst emacs-cc-print-1--print-variables
  '(print-length print-level print-circle print-quoted print-gensym
    print-continuous-numbering print-number-table print-escape-newlines
    print-escape-control-characters print-escape-nonascii
    print-escape-multibyte print-charset-text-property
    print-unreadable-function float-output-format
    print-integers-as-characters print-symbols-bare)
  "Variables whose default value string printing reads.")

(defun emacs-cc-print-1--local-print-variables ()
  "Return the printer variables that are local in the current buffer."
  (let ((entries (and (boundp 'nelisp-buffer-local--owned)
                      (gethash (current-buffer) nelisp-buffer-local--owned)))
        (variables nil))
    (while entries
      (when (memq (car (car entries)) emacs-cc-print-1--print-variables)
        (push (car (car entries)) variables))
      (setq entries (cdr entries)))
    variables))

(defun emacs-cc-print-1--prin1-to-string-current (object &optional noescape overrides)
  "Render OBJECT as `prin1-to-string' with the current printer settings.
Printing into a stream uses this; string results go through the public name."
  ;; The tagged printer checks the interval marker on every string it emits.
  ;; A successful result also rules out a managed-properties traversal.
  (or (and (not noescape) (not overrides)
           (nelisp--native-format "%S" object))
      (emacs-cc-print-1--prin1-to-string-around
       #'emacs-cc-print-1--native-prin1-to-string object noescape overrides t)))

(defun emacs-cc-print-1--prin1-to-string-default (object noescape overrides)
  "Render OBJECT for a string result, as GNU does in the buffer \" prin1\".
Buffer-local printer settings are not visible there.  GNU also writes the
raw bytes of a string as octal escapes under NOESCAPE."
  (let* ((variables (emacs-cc-print-1--local-print-variables))
         (text (if variables
                   (cl-progv variables (mapcar #'default-value variables)
                     (emacs-cc-print-1--prin1-to-string-current
                      object noescape overrides))
                 (emacs-cc-print-1--prin1-to-string-current
                  object noescape overrides))))
    ;; A multibyte result has at least one byte per character, so only the
    ;; unibyte case can be tested without walking the string in Lisp.
    (if (and noescape (stringp object)
             (not (multibyte-string-p text))
             (/= (string-bytes (string-to-multibyte text)) (length text)))
        (emacs-cc-print-1--escape-byte8 text)
      text)))

(defun emacs-cc-print-1--prin1-to-string
    (object &optional noescape overrides &rest more)
  "Native `prin1-to-string' that preserves managed string properties."
  (when more
    (signal 'wrong-number-of-arguments
            (list 'prin1-to-string (+ 3 (length more)))))
  ;; The native printer declines a buffer-local setting that would differ.
  ;; The walks before printing recurse in Lisp too; see
  ;; `emacs-cc-print-1--prn-to-string-around'.
  (or (and (not noescape) (not overrides)
           (nelisp--native-format "%S" object))
      (let ((max-lisp-eval-depth (max max-lisp-eval-depth 16000)))
        (if overrides
            (emacs-cc-print-1--prin1-to-string-overridden object noescape overrides)
          (emacs-cc-print-1--prin1-to-string-default object noescape nil)))))

(defun emacs-cc-print-1--prin1-to-string-overridden (object noescape overrides)
  "Render OBJECT for a string result under the print OVERRIDES."
  (emacs-cc-print-1--call-with-overrides
   overrides
   (lambda ()
     (emacs-cc-print-1--prin1-to-string-default object noescape nil))))

(defun emacs-cc-print-1--prn-to-string (object escape &optional depth)
  "Native `nelisp--prn-to-string' that prints dead buffers as GNU does."
  (emacs-cc-print-1--prn-to-string-around
   #'emacs-cc-print-1--native-prn-to-string object escape depth))

(defun emacs-cc-print-1--prin1 (object &optional stream overrides &rest more)
  "`prin1' that preserves managed string properties."
  (when more
    (signal 'wrong-number-of-arguments (list 'prin1 (+ 3 (length more)))))
  (emacs-cc-print-1--prin1-around
   #'emacs-cc-print-1--prin1-inner object stream overrides))

;; Install the wrappers after all rendering helpers have been defined.
(when (and (boundp 'noninteractive) noninteractive
           (fboundp 'nelisp--write-stdout-bytes))
  (unless (fboundp 'emacs-cc-print-1--native-princ)
    (defalias 'emacs-cc-print-1--native-princ (symbol-function 'princ))
    (defalias 'emacs-cc-print-1--native-prin1 (symbol-function 'prin1))
    (defalias 'emacs-cc-print-1--native-print (symbol-function 'print))
    (defalias 'emacs-cc-print-1--native-terpri (symbol-function 'terpri)))
  (defalias 'princ (symbol-function 'emacs-cc-print-1--princ))
  (defalias 'prin1 (symbol-function 'emacs-cc-print-1--prin1-stdout))
  (defalias 'print (symbol-function 'emacs-cc-print-1--print))
  (defalias 'terpri (symbol-function 'emacs-cc-print-1--terpri)))

(when (and (fboundp 'nelisp--buffer-multibyte-p)
           (fboundp 'prin1-to-string))
  (unless (fboundp 'emacs-cc-print-1--native-prin1-to-string)
    (defalias 'emacs-cc-print-1--native-prin1-to-string
      (symbol-function 'prin1-to-string)))
  (defalias 'prin1-to-string
    (symbol-function 'emacs-cc-print-1--prin1-to-string))
  (when (fboundp 'nelisp--prn-to-string)
    (unless (fboundp 'emacs-cc-print-1--native-prn-to-string)
      (defalias 'emacs-cc-print-1--native-prn-to-string
        (symbol-function 'nelisp--prn-to-string)))
    (defalias 'nelisp--prn-to-string
      (symbol-function 'emacs-cc-print-1--prn-to-string)))
  (when (fboundp 'prin1)
    ;; The function found here may be the stdout wrapper above.
    (unless (fboundp 'emacs-cc-print-1--prin1-inner)
      (defalias 'emacs-cc-print-1--prin1-inner (symbol-function 'prin1)))
    (defalias 'prin1 (symbol-function 'emacs-cc-print-1--prin1))))

(unless (fboundp 'redirect-debugging-output)
  (defun redirect-debugging-output (file &optional append)
    "Redirect debugging output (stderr stream) to file FILE.
If FILE is nil, reset target to the initial stderr stream.
Optional arg APPEND non-nil (interactively, with prefix arg) means
append to existing target file."
    (unless (or (null file) (stringp file))
      (signal 'wrong-type-argument (list 'stringp file)))
    (when (and file (not (file-writable-p (or (file-name-directory file) default-directory))))
      (signal 'file-error (list "Opening output file" "Permission denied" file)))
    (when (and file append)
      (with-temp-buffer
        (insert-file-contents file)))
    (setq emacs-cc-print-1--debugging-output-file file)
    nil))

(provide 'emacs-cc-print-1)
