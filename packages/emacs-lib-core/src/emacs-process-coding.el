;;; emacs-process-coding.el --- Shared process coding owner -*- lexical-binding: t; -*-

(require 'emacs-process)
(require 'nelisp-coding)

(defun emacs-process-coding-get (process)
  "Return the directional coding pair owned by PROCESS."
  (cond
   ((and (fboundp 'nelisp-process-buffer-p) (nelisp-process-buffer-p process))
    (let ((coding (nelisp-process-buffer-metadata-get process :coding)))
      (if (consp coding) coding
        (cons (or coding 'utf-8-unix) (or coding 'utf-8-unix)))))
   ((or (emacs-process--process-object-p process)
        (emacs-process--native-metadata-cell process))
    (or (emacs-process--native-metadata process :coding)
        (and (fboundp 'nelisp-process-adapter--name-entry)
             (nelisp-process-adapter--name-entry process)
             (nelisp-process-buffer-metadata-get process :coding))
        '(utf-8-unix . utf-8-unix)))
   ((and (fboundp 'emacs-process-events--processp)
         (emacs-process-events--processp process))
    (let ((coding (emacs-process-events--get process 9)))
      (if (consp coding) coding (cons coding coding))))
   (t (signal 'wrong-type-argument (list 'processp process)))))

(defun emacs-process-coding-set (process &optional decoding encoding)
  "Validate both coding directions before publishing a new pair."
  (unless (or (emacs-process--process-object-p process)
              (and (fboundp 'emacs-process-events--processp)
                   (emacs-process-events--processp process)))
    (signal 'wrong-type-argument (list 'processp process)))
  (check-coding-system decoding)
  (check-coding-system encoding)
  (if (emacs-process--process-object-p process)
      (emacs-process--native-set-metadata process :coding (cons decoding encoding))
    (if (and (fboundp 'emacs-process-events--processp)
             (emacs-process-events--processp process))
        (emacs-process-events--set process 9 (cons decoding encoding))
      (signal 'wrong-type-argument (list 'processp process))))
  nil)

;;;; --- choosing coding systems (callproc.c, process.c) ---------------

(defvar emacs-cc-coding-5--carry)
(defvar emacs-cc-coding-5--more)

(defun emacs-process-coding-choose (direction forced operation arguments)
  "Choose the coding system for one DIRECTION of a process operation.
DIRECTION is `decode' or `encode', FORCED the value of
`coding-system-for-read' or `-write', OPERATION and ARGUMENTS what
`find-operation-coding-system' takes."
  (or forced
      (let ((pair (apply #'find-operation-coding-system operation arguments)))
        (unless (consp pair)
          (setq pair (and (consp default-process-coding-system)
                          default-process-coding-system)))
        (if (eq direction 'decode) (car pair) (cdr pair)))))

(defun emacs-process-coding--eol-vector-p (coding)
  "Non-nil if CODING leaves the line-end type open."
  (vectorp (coding-system-eol-type coding)))

(defun emacs-process-coding-with-eol (coding eol)
  "Return the variant of CODING for line-end type EOL (0, 1 or 2).
CODING itself is the answer if it already says how lines end."
  (let ((types (coding-system-eol-type coding)))
    (if (vectorp types) (aref types eol) coding)))

(defun emacs-process-coding-complement (coding)
  "complement_process_encoding_system: fill in what CODING leaves open."
  (let ((candidate coding) (base nil) (eol nil) (i 0))
    (while (and (< i 3) (not (and base eol)))
      (cond ((= i 1) (setq candidate (cdr-safe default-process-coding-system)))
            ((= i 2) (setq candidate (car (coding-system-priority-list)))))
      (when (and candidate (coding-system-p candidate))
        (unless (or base (eq (coding-system-type candidate) 'undecided))
          (setq base (coding-system-base candidate)))
        (unless (or eol (emacs-process-coding--eol-vector-p candidate))
          (setq eol candidate)))
      (setq i (1+ i)))
    ;; `i' is past the first candidate only if that one was not enough.
    (if (<= i 1)
        coding
      (emacs-process-coding-with-eol
       (or base 'raw-text)
       (let ((type (and eol (coding-system-eol-type eol))))
         (if (integerp type) type 0))))))

(defun emacs-process-coding-raw-text (coding)
  "Return `raw-text' with the line-end convention of CODING."
  (let ((type (and coding (coding-system-eol-type coding))))
    (if (integerp type)
        (emacs-process-coding-with-eol 'raw-text type)
      'raw-text)))

;;;; --- decoding -------------------------------------------------------



(defun emacs-process-coding--used (coding reported bytes)
  "Return the coding system decoding BYTES with CODING has used.
REPORTED is what the decoder left in `last-coding-system-used'."
  (let ((used (if (and reported
                       (or (not (emacs-process-coding--eol-vector-p reported))
                           (eq (coding-system-type coding) 'undecided)
                           ;; A byte order mark chose another system.
                           (not (eq (coding-system-base reported)
                                    (coding-system-base coding)))))
                  reported
                coding)))
    (if (not (emacs-process-coding--eol-vector-p used))
        used
      (let ((eol (and (not (memq (coding-system-type used) '(utf-16)))
                      (not (bound-and-true-p inhibit-eol-conversion))
                      (cond ((not (string-search "\r" bytes))
                             (and (string-search "\n" bytes) 0))
                            ((string-match-p "\\(?:\\`\\|[^\r]\\)\n" bytes) 0)
                            ((string-search "\r\n" bytes) 1)
                            (t 2)))))
        (if eol (emacs-process-coding-with-eol used eol) used)))))

(defun emacs-process-coding-decode (bytes coding &optional carry last)
  "Decode BYTES a process wrote with CODING; return (TEXT . USED).
CARRY is nil or the vector [TAIL ISO-STATE STARTED] kept between the chunks of one
stream; unless LAST is non-nil the stream may go on, and the bytes of an
unfinished character are left in TAIL."
  (setq coding (or coding 'undecided))
  (when (and carry (> (length (aref carry 0)) 0))
    (setq bytes (concat (aref carry 0) bytes))
    (aset carry 0 ""))
  (when (memq (coding-system-base coding) '(binary no-conversion))
    (setq carry nil))
  (let ((kept ""))
    (when (and (eq (coding-system-type coding) 'undecided) (> (length bytes) 0))
      (setq coding (emacs-cc-coding-6--detect-for-decoding
                    bytes coding (and carry (not last)))))
    (when (and carry (not last))
      (cond ((and (eq (coding-system-eol-type coding) 1)
                  (> (length bytes) 0)
                  (= (aref bytes (1- (length bytes))) ?\r))
             (setq kept "\r" bytes (substring bytes 0 -1)))
            ((eq (coding-system-type coding) 'utf-8)
             (let ((tail (nelisp-coding-utf8-tail bytes)))
               (when (> tail 0)
                 (setq kept (substring bytes (- tail))
                       bytes (substring bytes 0 (- tail))))))))
    (if (= (length bytes) 0)
        (progn (when carry (aset carry 0 kept))
               (cons "" coding))
      ;; A byte order mark only starts the stream.
      (when (and carry (aref carry 2)
                 (eq (coding-system-base coding) 'utf-8-with-signature))
        (setq coding (emacs-process-coding-with-eol
                      'utf-8 (let ((type (coding-system-eol-type coding)))
                               (if (integerp type) type 0)))))
      (let* ((state (and carry (not last)
                         (vector "" (aref carry 1) (aref carry 2))))
             (emacs-cc-coding-5--carry state)
             (last-coding-system-used nil)
             (text (decode-coding-string bytes coding t))
             (used (emacs-process-coding--used
                    coding last-coding-system-used bytes)))
        (when state
          (aset carry 0 (concat (aref state 0) kept))
          (aset carry 1 (aref state 1))
          (aset carry 2 t))
        (cons text used)))))

(defun emacs-process-coding-convert (text coding encode)
  "Convert TEXT using one directional coding system."
  (if (memq coding '(nil binary no-conversion)) text
    (if encode (encode-coding-string text coding t)
      (decode-coding-string text coding t))))

(defun emacs-process-coding-encode-for (process string)
  "Encode STRING to be sent to PROCESS, as process.c send_process does."
  (let* ((pair (emacs-process-coding-get process))
         (coding (cdr pair)))
    (if (multibyte-string-p string)
        (progn
          (setq coding (emacs-process-coding-complement coding))
          (unless (eq coding (cdr pair))
            (emacs-process--native-set-metadata
             process :coding (cons (car pair) coding))))
      ;; Unibyte text is sent as it is, except for line ends; `binary' and
      ;; `no-conversion' have none to convert, so they are not asked for.
      (setq coding (if (memq coding '(binary no-conversion))
                       'raw-text-unix
                     (emacs-process-coding-raw-text coding))))
    (setq last-coding-system-used coding)
    (if (and (eq coding 'raw-text-unix) (not (multibyte-string-p string)))
        string
      (let ((emacs-cc-coding-5--more t))
        (emacs-process-coding-convert string coding t)))))

(defun emacs-process-coding-encode-arguments (call arguments)
  "Encode the program ARGUMENTS of CALL, a `call-process' argument list head."
  (if (not (let ((tail arguments) (found nil))
             (while tail
               (when (and (stringp (car tail)) (multibyte-string-p (car tail)))
                 (setq found t))
               (setq tail (cdr tail)))
             found))
      arguments
    (let ((coding (emacs-process-coding-complement
                   (emacs-process-coding-choose
                    'encode coding-system-for-write (car call)
                    (append (cdr call) arguments)))))
      (check-coding-system coding)
      (unless (coding-system-get coding :ascii-compatible-p)
        (setq coding (emacs-process-coding-raw-text coding)))
      (mapcar (lambda (argument)
                (if (and (stringp argument) (multibyte-string-p argument))
                    (encode-coding-string argument coding t)
                  argument))
              arguments))))

(defun emacs-process-coding-argument-encoder (coding name buffer command)
  "Return the function encoding the program arguments of a new process.
Return nil when no argument of COMMAND needs it.  As process.c does, the
arguments are encoded with the system for sending input to the process, which
CODING, NAME, BUFFER and COMMAND choose as in `emacs-process-coding-setup'."
  (let ((tail (cdr command)) (found nil))
    (while tail
      (when (and (stringp (car tail)) (multibyte-string-p (car tail)))
        (setq found t))
      (setq tail (cdr tail)))
    (when found
      (let ((system (emacs-process-coding-complement
                     (emacs-process-coding-choose
                      'encode
                      (or (if (consp coding) (cdr coding) coding)
                          coding-system-for-write)
                      'start-process (append (list name buffer) command)))))
        (lambda (argument)
          (if (and (stringp argument) (multibyte-string-p argument))
              (encode-coding-string argument system t)
            argument))))))

(defun emacs-process-coding-encode-region-text (text call)
  "Encode TEXT, the input of a `call-process-region' with arguments CALL."
  (let ((coding (emacs-process-coding-complement
                 (or coding-system-for-write
                     (and (not enable-multibyte-characters) 'raw-text)
                     (emacs-process-coding-choose
                      'encode nil 'call-process-region call)))))
    (check-coding-system coding)
    (setq last-coding-system-used coding)
    ;; write-region encodes even unibyte text for systems such as UTF-16.
    (encode-coding-string text coding t)))

(defun emacs-process-coding-setup (process coding name buffer command)
  "Give the new PROCESS its coding systems, as `make-process' does.
CODING is the `:coding' value, NAME, BUFFER and COMMAND the rest of the
arguments that `process-coding-system-alist' is consulted with."
  (let ((arguments (append (list 'start-process name buffer) command)))
    (emacs-process--native-set-metadata
     process :coding
     (cons (emacs-process-coding-choose
            'decode
            (or (if (consp coding) (car coding) coding) coding-system-for-read)
            (car arguments) (cdr arguments))
           (emacs-process-coding-choose
            'encode
            (or (if (consp coding) (cdr coding) coding) coding-system-for-write)
            (car arguments) (cdr arguments))))))

(provide 'emacs-process-coding)
