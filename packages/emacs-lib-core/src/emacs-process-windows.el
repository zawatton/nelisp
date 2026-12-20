;;; emacs-process-windows.el --- Windows external-process backend -*- lexical-binding: t; -*-

;; Native Windows (`windows-nt') backend for the process facade in
;; emacs-process.el.  The facade's POSIX code wraps every child in
;; /bin/sh and uses PTYs; neither exists on Windows.  This file runs
;; children through the `nelisp-process-start' family (CreateProcessW with
;; a stdout pipe that stderr shares unless the caller gives a handle, and
;; one stdin pipe) and supplies what the
;; native start lacks -- working directory, environment, program lookup
;; with Windows executable rules, input files and output decoding -- by
;; calling Win32 through `ptr-call'.
;;
;; Calling convention of the native primitives (verified on Windows 11):
;;   (nelisp-process-start [STDERR-HANDLE] PROGRAM ARG...)
;;                                              => process vector or nil
;;   (nelisp-process-read-output P LIMIT RAW)   => string or nil
;;   (nelisp-process-poll P)                    => [READABLE EXITED CODE]
;; `nelisp-process-call-process' is the POSIX fork arm and must not be
;; called on Windows; `emacs-process-windows-install' replaces it.
;;
;; Everything here is inert unless `system-type' is `windows-nt'.

;;; Code:

(defvar emacs-process-windows--fn-cache nil
  "Alist of (NAME . ADDRESS) for resolved kernel32 exports.")

(defvar emacs-process-windows--env-state 'unread
  "Alist (UPCASED-NAME NAME . VALUE) of the process's real environment.
The symbol `unread' until first needed.")

(defvar emacs-process-windows--last-environment nil
  "Copy of `process-environment' last pushed to the real environment.")

(defun emacs-process-windows--fn (name)
  "Return the kernel32 export NAME as an address."
  (or (cdr (assoc name emacs-process-windows--fn-cache))
      (let ((lib (nelisp-native-windows-wide "kernel32.dll"))
            (buf (nelisp-native-windows-buffer 64))
            (i 0))
        (unwind-protect
            (progn
              (dolist (c (string-to-list name))
                (ptr-write-u8 buf i c)
                (setq i (1+ i)))
              (ptr-write-u8 buf i 0)
              (let ((fn (nelisp-native-windows-call
                         "GetProcAddress"
                         (nelisp-native-windows-call "GetModuleHandleW" lib)
                         buf)))
                (unless (> fn 0) (error "Win32 export unavailable: %s" name))
                (push (cons name fn) emacs-process-windows--fn-cache)
                fn))
          (nelisp-native-windows-free buf)
          (nelisp-native-windows-free lib)))))

(defun emacs-process-windows--call (name &optional a b c d e f)
  "Call kernel32 export NAME with up to six integer arguments."
  (ptr-call (emacs-process-windows--fn name) (or a 0) (or b 0) (or c 0)
            (or d 0) (or e 0) (or f 0)))

(defun emacs-process-windows-pid ()
  "Return the id of this process."
  (emacs-process-windows--call "GetCurrentProcessId"))

(defun emacs-process-windows-create-new-file (file)
  "Create FILE, which must not exist yet.  Return non-nil on success."
  (let* ((wide (nelisp-native-windows-wide
                (emacs-process-windows--native-path file)))
         (handle (unwind-protect
                     ;; GENERIC_WRITE, share all, CREATE_NEW.
                     (emacs-process-windows--call
                      "CreateFile2" wide #x40000000 7 1)
                   (nelisp-native-windows-free wide))))
    (and (> handle 0) (/= handle #xffffffff)
         (progn (emacs-process-windows--call "CloseHandle" handle) t))))

(defun emacs-process-windows--native-path (file)
  "Return FILE with backslashes, as the Win32 process APIs expect."
  (subst-char-in-string ?/ ?\\ file))

(defun emacs-process-windows--utf16 (units)
  "Decode the list of UTF-16 code UNITS to a string."
  (let (chars)
    (while units
      (let ((u (car units)))
        (setq units (cdr units))
        (if (and (<= #xd800 u #xdbff) units (<= #xdc00 (car units) #xdfff))
            (progn
              (push (+ #x10000 (* 1024 (- u #xd800)) (- (car units) #xdc00))
                    chars)
              (setq units (cdr units)))
          (push u chars))))
    (apply #'string (nreverse chars))))

(defun emacs-process-windows--read-environment ()
  "Return the real environment as an alist (UPCASED-NAME NAME . VALUE)."
  (let* ((block (emacs-process-windows--call "GetEnvironmentStringsW"))
         (offset 0) result)
    (when (> block 0)
      (unwind-protect
          (let (done)
            (while (not done)
              (let (units unit)
                (while (/= 0 (setq unit
                                   (+ (ptr-read-u8 block offset)
                                      (* 256 (ptr-read-u8 block (1+ offset))))))
                  (push unit units)
                  (setq offset (+ offset 2)))
                (setq offset (+ offset 2))
                (if (null units)
                    (setq done t)
                  (let* ((entry (emacs-process-windows--utf16 (nreverse units)))
                         (eq-pos (string-match "=" entry 1)))
                    (when eq-pos
                      (push (cons (upcase (substring entry 0 eq-pos))
                                  (cons (substring entry 0 eq-pos)
                                        (substring entry (1+ eq-pos))))
                            result)))))))
        (emacs-process-windows--call "FreeEnvironmentStringsW" block)))
    (nreverse result)))

(defun emacs-process-windows--set-variable (name value)
  "Set environment variable NAME to VALUE, or remove it when VALUE is nil."
  (let ((wname (nelisp-native-windows-wide name))
        (wvalue (and value (nelisp-native-windows-wide value))))
    (unwind-protect
        (emacs-process-windows--call "SetEnvironmentVariableW" wname
                                     (or wvalue 0))
      (nelisp-native-windows-free wname)
      (when wvalue (nelisp-native-windows-free wvalue)))))

(defun emacs-process-windows--sync-environment ()
  "Make the real environment match `process-environment'."
  (unless (equal process-environment emacs-process-windows--last-environment)
    (when (eq emacs-process-windows--env-state 'unread)
      (setq emacs-process-windows--env-state
            (emacs-process-windows--read-environment)))
    (let (desired seen)
      (dolist (entry process-environment)
        (let* ((pos (string-match "=" entry))
               (name (if pos (substring entry 0 pos) entry))
               (key (upcase name)))
          (unless (or (member key seen) (equal name ""))
            (push key seen)
            (when pos
              (push (cons key (cons name (substring entry (1+ pos))))
                    desired)))))
      (dolist (item desired)
        (let ((old (cdr (assoc (car item) emacs-process-windows--env-state))))
          (unless (and old (equal (cdr old) (cddr item)))
            (emacs-process-windows--set-variable (cadr item) (cddr item)))))
      (dolist (item emacs-process-windows--env-state)
        (unless (or (assoc (car item) desired)
                    (= (aref (car item) 0) ?=))
          (emacs-process-windows--set-variable (cadr item) nil)))
      (setq emacs-process-windows--env-state desired
            emacs-process-windows--last-environment
            (copy-sequence process-environment)))))

(defun emacs-process-windows--current-directory ()
  "Return the process's real current directory (backslashes)."
  (let* ((buf (nelisp-native-windows-buffer 65536))
         (n (emacs-process-windows--call "GetCurrentDirectoryW" 32000 buf)))
    (unwind-protect
        (and (< 0 n 32000) (nelisp-native-windows-decode-wide buf n))
      (nelisp-native-windows-free buf))))

(defun emacs-process-windows--set-current-directory (dir)
  "Set the real current directory to DIR; return non-nil on success."
  (let ((w (nelisp-native-windows-wide (emacs-process-windows--native-path dir))))
    (unwind-protect
        (/= 0 (emacs-process-windows--call "SetCurrentDirectoryW" w))
      (nelisp-native-windows-free w))))

;;;; Program lookup (GNU w32: only .exe .com .bat .cmd are executable)

(defun emacs-process-windows-executable-file-p (file)
  "Return non-nil when FILE is a regular file Windows can execute."
  (and (stringp file)
       (string-match-p "\\.\\(exe\\|com\\|bat\\|cmd\\)\\'" (downcase file))
       (file-exists-p file)
       (not (file-directory-p file))))

(defun emacs-process-windows--suffixes ()
  (or (and (boundp 'exec-suffixes) exec-suffixes)
      '(".exe" ".com" ".bat" ".cmd" ".btm" "")))

(defun emacs-process-windows-find-program (program)
  "Return the executable file PROGRAM names, or nil.
Searches `exec-path' (or just the given directory) with `exec-suffixes'."
  (let ((bases
         (if (string-match-p "[/\\\\]\\|\\`[A-Za-z]:" program)
             (list (expand-file-name program))
           (mapcar (lambda (dir)
                     (expand-file-name program
                                       (if (or (null dir) (equal dir ""))
                                           default-directory
                                         dir)))
                   exec-path))))
    (catch 'found
      (dolist (base bases)
        (dolist (suffix (emacs-process-windows--suffixes))
          (let ((candidate (concat base suffix)))
            (when (emacs-process-windows-executable-file-p candidate)
              (throw 'found candidate)))))
      nil)))

;;;; Separate stderr

(defun emacs-process-windows--close-handle (handle)
  "Close the Win32 HANDLE."
  (emacs-process-windows--call "CloseHandle" handle))

(defun emacs-process-windows--inherit (handle)
  "Let children inherit HANDLE, and return it."
  (emacs-process-windows--call "SetHandleInformation" handle 1 1)
  handle)

(defun emacs-process-windows--open-output (file)
  "Return an inheritable handle that writes the new contents of FILE.
A nil FILE is the null device.  CreateFile2 takes five arguments, which
`ptr-call' can pass; CreateFileW takes seven."
  (let* ((name (nelisp-native-windows-wide
                (if file (emacs-process-windows--native-path file)
                  "\\\\.\\NUL")))
         (handle (unwind-protect
                     ;; GENERIC_WRITE, share read and write, CREATE_ALWAYS or
                     ;; OPEN_EXISTING.
                     (emacs-process-windows--call
                      "CreateFile2" name #x40000000 3 (if file 2 3) 0)
                   (nelisp-native-windows-free name))))
    (unless (> handle 0)
      (if (and file (not (file-directory-p (file-name-directory file))))
          (signal 'file-missing (list "Opening process output file"
                                      "No such file or directory" file))
        (signal 'file-error (list "Opening process output file"
                                  "Permission denied" (or file "NUL")))))
    (emacs-process-windows--inherit handle)))

(defun emacs-process-windows--pipe ()
  "Return (READ . WRITE) handles of a new pipe; children inherit WRITE."
  (let ((slots (nelisp-native-windows-buffer 16)))
    (unwind-protect
        (progn
          (when (= 0 (emacs-process-windows--call
                      "CreatePipe" slots (+ slots 8) 0 0))
            (signal 'file-error (list "Creating pipe" "Cannot create pipe")))
          (cons (emacs-process-windows--read-u32 slots 0)
                (emacs-process-windows--inherit
                 (emacs-process-windows--read-u32 slots 8))))
      (nelisp-native-windows-free slots))))

(defun emacs-process-windows--read-u32 (address offset)
  "Read the little-endian 32-bit value at ADDRESS plus OFFSET.
Win32 handles have 32 significant bits."
  (+ (ptr-read-u8 address offset)
     (* #x100 (ptr-read-u8 address (+ offset 1)))
     (* #x10000 (ptr-read-u8 address (+ offset 2)))
     (* #x1000000 (ptr-read-u8 address (+ offset 3)))))

(defun emacs-process-windows--read-pipe (handle)
  "Return the bytes ready in pipe HANDLE, nil if none, or `eof'."
  (let ((buffer (nelisp-native-windows-buffer 4104)))
    (unwind-protect
        (if (= 0 (emacs-process-windows--call
                  "PeekNamedPipe" handle 0 0 0 buffer 0))
            'eof
          (and (< 0 (emacs-process-windows--read-u32 buffer 0))
               (if (= 0 (emacs-process-windows--call
                         "ReadFile" handle (+ buffer 8) 4096 buffer 0))
                   'eof
                 (ptr-read-bytes (+ buffer 8)
                                 (emacs-process-windows--read-u32 buffer 0)))))
      (nelisp-native-windows-free buffer))))

(defun emacs-process-windows-drain-stderr (process)
  "Insert what PROCESS wrote to its separate stderr into its stderr buffer.
Close the pipe at its end.  Return non-nil when there was output."
  (let ((handle (emacs-process--native-metadata process :win-stderr))
        (buffer (emacs-process--native-metadata process :stderr-buffer))
        chunks chunk)
    (when handle
      (while (stringp (setq chunk (emacs-process-windows--read-pipe handle)))
        (push chunk chunks))
      (when (eq chunk 'eof) (emacs-process-windows-close-stderr process))
      (let* ((pending (emacs-process--native-metadata
                       process :win-stderr-pending))
             (all (apply #'concat pending (nreverse chunks)))
             (cut (- (length all)
                     (if (eq chunk 'eof) 0
                       (emacs-process-windows--hold-length all)))))
        (emacs-process--native-set-metadata
         process :win-stderr-pending (substring all cut))
        (when (and (> cut 0) buffer (buffer-live-p buffer))
          (let ((text (emacs-process-windows-decode (substring all 0 cut))))
            (with-current-buffer buffer
              (let ((inhibit-read-only t))
                (goto-char (point-max))
                (insert text)))))))
    (and chunks t)))

(defun emacs-process-windows-close-stderr (process)
  "Close the separate stderr pipe of PROCESS, if it is still open."
  (let ((handle (emacs-process--native-metadata process :win-stderr)))
    (when handle
      (emacs-process--native-set-metadata process :win-stderr nil)
      (emacs-process-windows--close-handle handle))))

(defun emacs-process-windows-spawn-separate (command directory)
  "Start COMMAND in DIRECTORY with its own stderr pipe.
Return (PROCESS . READ-HANDLE)."
  (let ((pipe (emacs-process-windows--pipe)) process)
    (unwind-protect
        (setq process (emacs-process-windows-spawn command directory (cdr pipe)))
      (emacs-process-windows--close-handle (cdr pipe))
      (unless process (emacs-process-windows--close-handle (car pipe))))
    (cons process (car pipe))))

;;;; Spawn

(defun emacs-process-windows--cmd-p (program)
  "Return non-nil if PROGRAM is cmd.exe."
  (string-match-p "\\(?:\\`\\|[/\\]\\)cmd\\(?:\\.exe\\)?\\'" (downcase program)))

(defun emacs-process-windows--shell-args (program args)
  "Return the arguments that make PROGRAM see ARGS as given.
cmd.exe does not read the backslash quoting other programs use.  A command
after its /c or /k therefore goes verbatim, as (STRING), in the outer quotes
that /s tells cmd.exe to remove."
  (let ((before nil) (rest args))
    (if (not (emacs-process-windows--cmd-p program))
        args
      (while (and rest (not (member (downcase (car rest)) '("/c" "/k"))))
        (push (pop rest) before))
      (if (= (length rest) 2)
          (append (nreverse before)
                  (list "/s" (car rest) (list (concat "\"" (cadr rest) "\""))))
        args))))

(defun emacs-process-windows-spawn (command &optional directory stderr)
  "Start COMMAND (program and arguments) in DIRECTORY; return a process.
The program must already be resolved.  STDERR is an inheritable handle for
the child's stderr, which otherwise joins its stdout; the caller closes it.
Signals `file-error' on failure."
  (emacs-process-windows--sync-environment)
  (let* ((program (emacs-process-windows--native-path (car command)))
         (args (emacs-process-windows--shell-args program (cdr command)))
         (old (and directory (emacs-process-windows--current-directory)))
         process)
    (when (and directory
               (not (emacs-process-windows--set-current-directory directory)))
      (signal 'file-error (list "Setting current directory"
                                "No such file or directory" directory)))
    (unwind-protect
        (setq process (if stderr
                          (apply #'nelisp-process-start stderr program args)
                        (apply #'nelisp-process-start program args)))
      (when old (emacs-process-windows--set-current-directory old)))
    (or process
        (signal 'file-error (list "Spawning child process"
                                  "Invalid argument" (car command))))))

;;;; Output decoding

(defun emacs-process-windows--utf8-valid-p (bytes)
  "Return non-nil when the unibyte string BYTES is well-formed UTF-8."
  (let ((i 0) (n (length bytes)) (ok t))
    (while (and ok (< i n))
      (let* ((b (aref bytes i))
             (need (cond ((< b #x80) 0) ((<= #xc2 b #xdf) 1)
                         ((<= #xe0 b #xef) 2) ((<= #xf0 b #xf4) 3) (t -1))))
        (if (or (< need 0) (> (+ i need) (1- n)) )
            (setq ok (and (>= need 0) (= need 0)))
          (let ((k 1))
            (while (and ok (<= k need))
              (unless (= (logand (aref bytes (+ i k)) #xc0) #x80) (setq ok nil))
              (setq k (1+ k)))
            (setq i (+ i need 1))))))
    ok))

(defun emacs-process-windows-decode (bytes)
  "Decode child output BYTES the way GNU's `undecided-dos' does.
CRLF becomes LF; ASCII stays, well-formed UTF-8 is UTF-8, anything
else is the ANSI code page (cp932)."
  (let ((text (if (and (string-match-p "\r\n" bytes)
                       (not (string-match-p "[^\r]\n" bytes)))
                  (replace-regexp-in-string "\r\n" "\n" bytes t t)
                bytes))
        (coding (or coding-system-for-read
                    (car-safe default-process-coding-system))))
    (when (or (null coding) (memq coding '(undecided undecided-dos
                                                      undecided-unix)))
      (setq coding
            (cond ((not (string-match-p "[\200-\377]" text)) nil)
                  ((emacs-process-windows--utf8-valid-p text) 'utf-8)
                  (t 'cp932))))
    (cond
     ((or (null coding) (memq coding '(no-conversion binary))) text)
     (t (condition-case nil
            (let ((out (decode-coding-string text coding)))
              (if (fboundp 'substring-no-properties)
                  (substring-no-properties out) out))
          (error text))))))

;;;; Synchronous runner

(defun emacs-process-windows--read-input (infile)
  "Return the contents of INFILE as a unibyte string."
  (unless (file-readable-p infile)
    (signal 'file-missing (list "Opening process input file"
                                "No such file or directory" infile)))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally infile)
    (buffer-string)))

(defconst emacs-process-windows--write-chunk 1024
  "Bytes written to a child's stdin between output drains.
Kept below the 4096-byte default pipe buffer so a write cannot block on a
child that is itself blocked writing output nobody is reading.")

(defun emacs-process-windows-send-string (process string &optional drain)
  "Write STRING to PROCESS stdin in small chunks.
Call DRAIN (a function of no arguments) between chunks so output is read
while a large input is sent."
  (let ((pos 0) (n (length string)))
    (while (< pos n)
      (let ((end (min n (+ pos emacs-process-windows--write-chunk))))
        (nelisp-process-write process (substring string pos end))
        (setq pos end)
        (when (and drain (< pos n)) (funcall drain))))))

(defun emacs-process-windows--spawn-for (program args cwd destination)
  "Start PROGRAM with ARGS in CWD for a `call-process' DESTINATION.
Its stderr part is t (with stdout), nil (discarded) or a file name."
  (let ((target (emacs-process--call-process-stderr-destination destination)))
    (if (or (eq target t)
            (not (emacs-process--destination-list-p destination))
            (eq (car destination) :file))
        (emacs-process-windows-spawn (cons program args) cwd)
      (let ((handle (emacs-process-windows--open-output
                     (and (stringp target) (expand-file-name target)))))
        (unwind-protect
            (emacs-process-windows-spawn (cons program args) cwd handle)
          (emacs-process-windows--close-handle handle))))))

(defun emacs-process-windows-run (program infile destination args)
  "Run PROGRAM synchronously; return (EXIT-CODE . OUTPUT-STRING).
Input from INFILE is written in chunks interleaved with draining the
output, so neither side can fill its pipe and deadlock the other."
  (let* ((cwd (emacs-process--sync-cwd))
         (program (emacs-process--resolve-required-program program))
         (raw (or (emacs-process--call-process-target-file destination)
                  (memq coding-system-for-read '(no-conversion binary))))
         (input (and infile (emacs-process-windows--read-input infile)))
         (pos 0)
         (process (emacs-process-windows--spawn-for program args cwd destination))
         (chunks nil) (done nil) (rc nil) (stdin-open t))
    (unwind-protect
        (progn
          (when (or (null input) (= (length input) 0))
            (nelisp-process-close-stdin process)
            (setq stdin-open nil))
          (while (not done)
            (let* ((event (nelisp-process-poll process))
                   (readable (and (vectorp event) (integerp (aref event 0))
                                  (/= 0 (aref event 0))))
                   (exited (and (vectorp event) (integerp (aref event 1))
                                (/= 0 (aref event 1)))))
              (cond
               (readable
                (let ((chunk (nelisp-process-read-output process 65536 t)))
                  (when (stringp chunk) (push chunk chunks))))
               ((and stdin-open (not exited))
                (let ((end (min (length input)
                                (+ pos emacs-process-windows--write-chunk))))
                  (nelisp-process-write process (substring input pos end))
                  (setq pos end)
                  (when (>= pos (length input))
                    (nelisp-process-close-stdin process)
                    (setq stdin-open nil))))
               (exited (setq done t))
               (t (sleep-for 0.002)))))
          (setq rc (nelisp-process-wait process))
          (let ((bytes (apply #'concat (nreverse chunks))))
            (cons (if (integerp rc) rc 0)
                  (if raw bytes (emacs-process-windows-decode bytes)))))
      (nelisp-process-delete process))))

;;;; Non-blocking reads

(defun emacs-process-windows-read (process limit)
  "Read up to LIMIT bytes (unibyte) from PROCESS, or nil if none is ready.
The native read blocks on an empty pipe, so poll first."
  (let ((event (nelisp-process-poll process)))
    (and (vectorp event) (integerp (aref event 0)) (/= 0 (aref event 0))
         (nelisp-process-read-output process limit t))))

;;;; Incremental decoding for asynchronous output

(defun emacs-process-windows--hold-length (bytes)
  "Return how many trailing bytes of BYTES may be an incomplete character.
Covers a lone final CR (half of CRLF), a truncated UTF-8 sequence and a
dangling cp932 lead byte."
  (let ((n (length bytes)) (hold 0))
    (when (and (> n 0) (= (aref bytes (1- n)) 13))
      (setq hold 1))
    (let* ((body (substring bytes 0 (- n hold))) (m (length body)))
      (when (and (> m 0) (string-match-p "[\200-\377]" body)
                 (not (emacs-process-windows--utf8-valid-p body)))
        (let ((k 1) (found nil))
          (while (and (not found) (<= k 3) (<= k m))
            (let ((lead (aref body (- m k))))
              (when (and (>= lead #xc0)
                         (emacs-process-windows--utf8-valid-p
                          (substring body 0 (- m k))))
                (setq found k hold (+ hold k))))
            (setq k (1+ k)))
          (unless found
            ;; cp932: walk the lead/trail pairs; overshooting means the
            ;; final lead byte lacks its trail byte.
            (let ((i 0))
              (while (< i m)
                (let ((b (aref body i)))
                  (setq i (+ i (if (or (<= #x81 b #x9f) (<= #xe0 b #xfc))
                                   2 1)))))
              (when (> i m) (setq hold (1+ hold))))))))
    hold))

(defun emacs-process-windows-decode-chunk (process bytes)
  "Decode BYTES just read from PROCESS, keeping an incomplete tail.
The tail is stored in the process's `:win-pending' metadata and is
prepended to the next chunk; once the child has exited and its pipe is
empty everything is flushed."
  (let* ((pending (emacs-process--native-metadata process :win-pending))
         (all (if pending (concat pending bytes) bytes))
         (event (ignore-errors (nelisp-process-poll process)))
         (final (and (vectorp event) (integerp (aref event 1))
                     (/= 0 (aref event 1))
                     (integerp (aref event 0)) (= 0 (aref event 0))))
         (hold (if final 0 (emacs-process-windows--hold-length all)))
         (cut (- (length all) hold)))
    (emacs-process--native-set-metadata
     process :win-pending (and (> hold 0) (substring all cut)))
    (if (> cut 0) (emacs-process-windows-decode (substring all 0 cut)) "")))

(defun emacs-process-windows-flush-pending-p (process)
  "Return non-nil when PROCESS holds undecoded bytes and has exited."
  (and (emacs-process--native-metadata process :win-pending)
       (let ((event (ignore-errors (nelisp-process-poll process))))
         (and (vectorp event) (integerp (aref event 1))
              (/= 0 (aref event 1))))))

;;;; Installation

(defvar w32-allow-system-shell)
(defvar w32-quote-process-args)

(defun emacs-process-windows--shell ()
  "Return $SHELL if runnable, as GNU does, else the system shell.
GNU falls back to its own cmdproxy.exe, which this package does not have.
The name has forward slashes, which `file-name-nondirectory' needs here."
  (let ((shell (getenv "SHELL"))
        (system (or (getenv "ComSpec") (getenv "COMSPEC"))))
    (or (and shell (emacs-process-windows-find-program shell))
        (and system (emacs-process-windows-find-program system))
        "cmd.exe")))

(defun emacs-process-windows-init-shell ()
  "Choose the shell from this process's environment."
  (when (eq system-type 'windows-nt)
    (let* ((shell (emacs-process-windows--shell))
           (system-shell (string-match-p
                          "\\(?:\\`\\|[/\\]\\)\\(?:cmd\\|command\\)\\(?:\\.\\(?:exe\\|com\\)\\)?\\'"
                          (downcase shell)))
           (switch (if (or system-shell
                           (string-match-p "cmdproxy\\(?:\\.exe\\)?\\'"
                                           (downcase shell)))
                       "/c" "-c")))
      (setq shell-file-name shell
            shell-command-switch switch
            emacs-process-shell-file-name shell
            emacs-process-shell-command-switch switch)
      ;; The system shell is the intended fallback here, so GNU's startup
      ;; check (`w32-check-shell-configuration') must not warn about it.
      (setq w32-allow-system-shell (and system-shell t)
            w32-quote-process-args (not system-shell)))
    t))

(defun emacs-process-windows-install ()
  "Install Windows defaults: shell, exec-suffixes and primitive guards."
  (when (eq system-type 'windows-nt)
    (when (or (not (boundp 'exec-suffixes)) (null exec-suffixes))
      (setq exec-suffixes '(".exe" ".com" ".bat" ".cmd" ".btm" "")))
    (emacs-process-windows-init-shell)
    (fset 'emacs-pid #'emacs-process-windows-pid)
    ;; GNU w32 `file-executable-p': directories, and files named *.exe,
    ;; *.com, *.bat or *.cmd.  The POSIX access(2) test accepted any file.
    (unless (get 'file-executable-p 'emacs-process-windows-original)
      (put 'file-executable-p 'emacs-process-windows-original
           (symbol-function 'file-executable-p))
      (fset 'file-executable-p
            (lambda (filename)
              (let ((name (expand-file-name filename)))
                (or (file-directory-p name)
                    (emacs-process-windows-executable-file-p name))))))
    (fset 'executable-find
          (lambda (command &optional _remote)
            (and (stringp command) (emacs-process-windows-find-program command))))
    ;; `process-send-string' writes the whole string with one blocking
    ;; WriteFile; a large input then deadlocks against a child whose
    ;; output nobody reads.  Send native subprocess input in chunks and
    ;; drain output between them.
    (unless (get 'process-send-string 'emacs-process-windows-original)
      (put 'process-send-string 'emacs-process-windows-original
           (symbol-function 'process-send-string))
      (fset 'process-send-string
            (lambda (process string)
              (if (and (fboundp 'nelisp-process-object-p)
                       (nelisp-process-object-p process)
                       (stringp string))
                  (progn
                    (unless (process-live-p process)
                      (error "Process %s not running" (process-name process)))
                    (emacs-process-windows-send-string
                     process string
                     (lambda ()
                       (when (fboundp 'emacs-process--native-accept)
                         (emacs-process--native-accept (list process)))))
                    nil)
                (funcall (get 'process-send-string
                              'emacs-process-windows-original)
                         process string)))))
    ;; The native synchronous arm forks; Windows cannot.  Provide a
    ;; start/wait based replacement with the same argument shape.
    (fset 'nelisp-process-call-process
          (lambda (program infile destination _display &rest args)
            (let* ((result (emacs-process-windows-run
                            program (and (stringp infile) infile) nil args))
                   (out (and (vectorp destination)
                             (> (length destination) 1)
                             (aref destination 1))))
              (when (stringp out)
                (emacs-process--write-string-to-file (cdr result) out))
              (car result))))
    t))

(provide 'emacs-process-windows)

;;; emacs-process-windows.el ends here
