;;; emacs-cc-inotify-1.el --- inotify (src/inotify.c) for the runtime -*- lexical-binding: t; -*-

;;; Commentary:

;; GNU Emacs 31.1 src/inotify.c in Lisp on the kernel calls.  One inotify
;; descriptor serves every watch; the shared wait (`emacs-command-loop-wait')
;; polls it and `emacs-cc-inotify-1--drain' turns what it reads into
;; (file-notify (DESCRIPTOR ASPECTS NAME COOKIE) CALLBACK) special events,
;; which `read-event' and the command loop hand to `special-event-map'.
;; Only GNU/Linux has this; the Windows build has its own watch code.

;;; Code:

(defvar emacs-cc-inotify-1--fd -1
  "The inotify file descriptor, or -1 while nothing is watched.")

(defvar emacs-cc-inotify-1--watches nil
  "The watch list, as inotify.c keeps it.
Each element is (WD (ID FILENAME CALLBACK MASK) ...), sorted by ID.")

(defconst emacs-cc-inotify-1--flags
  '((access . #x1) (modify . #x2) (attrib . #x4) (close-write . #x8)
    (close-nowrite . #x10) (open . #x20) (moved-from . #x40)
    (moved-to . #x80) (create . #x100) (delete . #x200)
    (delete-self . #x400) (move-self . #x800) (unmount . #x2000)
    (ignored . #x8000) (dont-follow . #x2000000) (onlydir . #x1000000)
    (move . #xc0) (close . #x18) (all-events . #xfff) (t . #xfff))
  "The inotify bits of each symbol `inotify-add-watch' accepts.")

(defconst emacs-cc-inotify-1--event-aspects
  '((#x1 . access) (#x4 . attrib) (#x8 . close-write) (#x10 . close-nowrite)
    (#x100 . create) (#x200 . delete) (#x400 . delete-self) (#x2 . modify)
    (#x800 . move-self) (#x40 . moved-from) (#x80 . moved-to) (#x20 . open)
    (#x8000 . ignored) (#x40000000 . isdir) (#x4000 . q-overflow)
    (#x2000 . unmount))
  "Event bits in the order inotify.c conses their aspects.")

(defun emacs-cc-inotify-1--syscall-numbers ()
  "Return the numbers of (inotify_init1 add_watch rm_watch read close)."
  (if (string-prefix-p "aarch64" system-configuration)
      '(26 27 28 63 57)
    '(294 254 255 0 3)))

(defun emacs-cc-inotify-1--errstr (errno)
  (or (cdr (assq errno '((1 . "Operation not permitted")
                         (2 . "No such file or directory")
                         (9 . "Bad file descriptor")
                         (12 . "Cannot allocate memory")
                         (13 . "Permission denied")
                         (20 . "Not a directory")
                         (22 . "Invalid argument")
                         (24 . "Too many open files")
                         (28 . "No space left on device")
                         (36 . "File name too long")
                         (40 . "Too many levels of symbolic links"))))
      (format "Error %d" errno)))

(defun emacs-cc-inotify-1--fail (message errno &rest name)
  "Signal `file-notify-error' as `report_file_notify_error' does.
NAME is omitted, or one object; a list is spliced into the data."
  (let ((data (and name (car name))))
    (signal 'file-notify-error
            (cons message
                  (cons (emacs-cc-inotify-1--errstr errno)
                        (cond ((not name) nil)
                              ((listp data) data)
                              (t (list data))))))))

(defun emacs-cc-inotify-1--mask (aspect)
  "Return the inotify mask of ASPECT, a symbol or a list of symbols."
  (if (and aspect (not (consp aspect)))
      (emacs-cc-inotify-1--symbol-mask aspect)
    (let ((tail aspect) (mask 0))
      (while (consp tail)
        (setq mask (logior mask (emacs-cc-inotify-1--symbol-mask (car tail)))
              tail (cdr tail)))
      (when tail (signal 'wrong-type-argument (list 'listp aspect)))
      mask)))

(defun emacs-cc-inotify-1--symbol-mask (symbol)
  (or (and (symbolp symbol) (cdr (assq symbol emacs-cc-inotify-1--flags)))
      (emacs-cc-inotify-1--fail "Unknown aspect" 22 symbol)))

(defun emacs-cc-inotify-1--descriptor-p (object)
  (and (consp object)
       (integerp (car object)) (<= 0 (car object) #x7fffffff)
       (natnump (cdr object))))

(defun emacs-cc-inotify-1--new-watch (wd filename mask callback)
  "Record a watch on descriptor WD and return its (WD . ID)."
  (let ((tail (assoc wd emacs-cc-inotify-1--watches))
        (id 0))
    (if tail
        (while (and (cdr tail) (eq (car (car (cdr tail))) id))
          (setq tail (cdr tail) id (1+ id)))
      (setq tail (list wd))
      (push tail emacs-cc-inotify-1--watches))
    (setcdr tail (cons (list id filename callback mask) (cdr tail)))
    (cons wd id)))

(defun emacs-cc-inotify-1--close ()
  (syscall-direct (nth 4 (emacs-cc-inotify-1--syscall-numbers))
                  emacs-cc-inotify-1--fd 0 0 0 0 0)
  (setq emacs-cc-inotify-1--fd -1))

(defun emacs-cc-inotify-1--remove-descriptor (entry invalid)
  "Drop ENTRY from the watch list; unless INVALID, tell the kernel."
  (let ((result (if invalid 0
                  (syscall-direct (nth 2 (emacs-cc-inotify-1--syscall-numbers))
                                  emacs-cc-inotify-1--fd (car entry) 0 0 0 0))))
    (setq emacs-cc-inotify-1--watches (delq entry emacs-cc-inotify-1--watches))
    (unless emacs-cc-inotify-1--watches (emacs-cc-inotify-1--close))
    (when (< result 0)
      (emacs-cc-inotify-1--fail "Could not rm watch" (- result) entry))))

(defun emacs-cc-inotify-1--add-watch (filename aspect callback)
  (let ((mask (emacs-cc-inotify-1--mask aspect)))
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (let ((numbers (emacs-cc-inotify-1--syscall-numbers)))
      (when (< emacs-cc-inotify-1--fd 0)
        ;; IN_NONBLOCK | IN_CLOEXEC
        (let ((fd (syscall-direct (nth 0 numbers) #x80800 0 0 0 0 0)))
          (when (< fd 0)
            (emacs-cc-inotify-1--fail "File watching is not available" (- fd)))
          (setq emacs-cc-inotify-1--fd fd
                emacs-cc-inotify-1--watches nil)))
      (let* ((owner (nl-ffi-memory-cstring
                     (encode-coding-string filename 'utf-8-unix t)))
             (wd (unwind-protect
                     ;; IN_MASK_ADD | IN_EXCL_UNLINK
                     (syscall-direct (nth 1 numbers) emacs-cc-inotify-1--fd
                                     (nl-ffi-memory-address owner)
                                     (logior mask #x24000000) 0 0 0)
                   (nl-ffi-memory-release owner))))
        (when (< wd 0)
          (unless emacs-cc-inotify-1--watches (emacs-cc-inotify-1--close))
          (emacs-cc-inotify-1--fail "Could not add watch for file" (- wd)
                                    filename))
        (emacs-cc-inotify-1--new-watch wd filename mask callback)))))

(defun emacs-cc-inotify-1--rm-watch (descriptor)
  (unless (emacs-cc-inotify-1--descriptor-p descriptor)
    (emacs-cc-inotify-1--fail "Invalid descriptor " 22 descriptor))
  (let ((entry (assoc (car descriptor) emacs-cc-inotify-1--watches)))
    (when entry
      (let ((prev entry) (id (cdr descriptor)))
        (while (cdr prev)
          (if (not (eq (car (car (cdr prev))) id))
              (setq prev (cdr prev))
            (setcdr prev (cdr (cdr prev)))
            (setq prev (list nil))
            (unless (cdr entry)
              (emacs-cc-inotify-1--remove-descriptor entry nil)))))))
  t)

(defun emacs-cc-inotify-1--valid-p (descriptor)
  (and (emacs-cc-inotify-1--descriptor-p descriptor)
       (assq (cdr descriptor)
             (cdr (assoc (car descriptor) emacs-cc-inotify-1--watches)))
       t))

(defun emacs-cc-inotify-1--event (wd watch bits cookie name)
  "Return the (file-notify EVENT CALLBACK) of one kernel event for WATCH."
  (let ((filename (nth 1 watch))
        (callback (nth 2 watch))
        (mask (nth 3 watch))
        (aspects nil))
    ;; ignored, q-overflow, isdir and unmount are reported unasked.
    (when (or (/= (logand mask bits) 0)
              (/= (logand bits #x4000e000) 0))
      (dolist (pair emacs-cc-inotify-1--event-aspects)
        (when (/= (logand bits (car pair)) 0)
          (push (cdr pair) aspects)))
      (list 'file-notify
            (list (cons wd (car watch)) aspects (or name filename) cookie)
            callback))))

(defun emacs-cc-inotify-1--parse (buffer size)
  "Return the special events of the SIZE bytes of kernel events at BUFFER."
  (let ((offset 0) (events nil))
    (while (< offset size)
      (let* ((wd (ptr-read-u32 buffer offset))
             (bits (ptr-read-u32 buffer (+ offset 4)))
             (cookie (ptr-read-u32 buffer (+ offset 8)))
             (length (ptr-read-u32 buffer (+ offset 12)))
             (name nil))
        (when (>= wd #x80000000) (setq wd (- wd #x100000000)))
        (when (> length 0)
          (let ((n 0))
            (while (and (< n length)
                        (/= (ptr-read-u8 buffer (+ offset 16 n)) 0))
              (setq n (1+ n)))
            (setq name (decode-coding-string
                        (ptr-read-bytes (+ buffer offset 16) n) 'utf-8-unix t))))
        (let ((entry (assoc wd emacs-cc-inotify-1--watches)))
          (when entry
            (dolist (watch (cdr entry))
              (let ((event (emacs-cc-inotify-1--event
                            wd watch bits cookie name)))
                (when event (push event events))))
            ;; The kernel dropped the watch by itself.
            (when (/= (logand bits #x8000) 0)
              (emacs-cc-inotify-1--remove-descriptor entry t))))
        (setq offset (+ offset 16 length))))
    (nreverse events)))

(defun emacs-cc-inotify-1--drain ()
  "Queue the events the kernel holds for the watches.
Return non-nil when something was queued."
  (let ((queued nil))
    (when (>= emacs-cc-inotify-1--fd 0)
      (let ((owner (nl-ffi-memory-allocate 65536))
            (more t))
        (unwind-protect
            (while (and more (>= emacs-cc-inotify-1--fd 0))
              (let* ((buffer (nl-ffi-memory-address owner))
                     (size (syscall-direct
                            (nth 3 (emacs-cc-inotify-1--syscall-numbers))
                            emacs-cc-inotify-1--fd buffer 65536 0 0 0)))
                (if (<= size 0)
                    (setq more nil)
                  (dolist (event (emacs-cc-inotify-1--parse buffer size))
                    (setq queued t)
                    (setq emacs-command-loop--special-events
                          (nconc emacs-command-loop--special-events
                                 (list event)))))))
          (nl-ffi-memory-release owner))))
    queued))

(if (and (eq system-type 'gnu/linux) (fboundp 'syscall-direct))
    (progn
      (defun inotify-add-watch (filename aspect callback)
        "Add a watch for FILENAME to inotify.
ASPECT is a symbol or a list of symbols as in GNU Emacs; CALLBACK is
called with (DESCRIPTOR ASPECTS NAME COOKIE) events."
        (emacs-cc-inotify-1--add-watch filename aspect callback))
      (defun inotify-rm-watch (watch-descriptor)
        "Remove an existing WATCH-DESCRIPTOR."
        (emacs-cc-inotify-1--rm-watch watch-descriptor))
      (defun inotify-valid-p (watch-descriptor)
        "Check a watch specified by its WATCH-DESCRIPTOR."
        (emacs-cc-inotify-1--valid-p watch-descriptor))
      (defun inotify-watch-list ()
        "Return a copy of the internal watch_list."
        (copy-sequence emacs-cc-inotify-1--watches))
      (defun inotify-allocated-p ()
        "Return non-nil, if an inotify instance is allocated."
        (and (>= emacs-cc-inotify-1--fd 0) t))
      (when (and (boundp 'special-event-map) (keymapp special-event-map))
        (define-key special-event-map [file-notify] 'file-notify-handle-event))
      (provide 'inotify)))

(provide 'emacs-cc-inotify-1)
;;; emacs-cc-inotify-1.el ends here
