;;; nelisp-write-tracker.el --- Opt-in Linux write-fault page tracker -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Owner-thread control API. See docs/design/255-native-signal-handlers.md.
(require 'nelisp-write-tracker-code)
(declare-function nelisp-signal-compile "nelisp-signal-compiler" (params body))
(declare-function nelisp-signal-restorer-bytes "nelisp-signal-compiler" ())
(declare-function nelisp-write-tracker-handler-source "nelisp-write-tracker-source" ())

(declare-function syscall-direct "nelisp-runtime" (nr a b c d e f))
(declare-function ptr-write-u64 "nelisp-runtime" (address offset value))
(declare-function ptr-read-u64 "nelisp-runtime" (address offset))
(declare-function ptr-write-u8 "nelisp-runtime" (address offset value))
(declare-function ptr-read-u8 "nelisp-runtime" (address offset))

(defvar nelisp-write-tracker--current nil
  "The one active tracker. Never save an image while it is non-nil.")

(defun nelisp-write-tracker--sys (nr a b c d e f)
  "Run a setup/teardown syscall, reporting raw negative errno."
  (let ((rc (syscall-direct nr a b c d e f)))
    (when (< rc 0) (error "write-tracker syscall %d: %d" nr rc))
    rc))

(defun nelisp-write-tracker--map (size)
  (nelisp-write-tracker--sys 9 0 size 3 34 -1 0))

(defun nelisp-write-tracker--owner (tracker)
  (unless (and tracker (eq tracker nelisp-write-tracker--current)
               (= (syscall-direct 186 0 0 0 0 0 0)
                  (ptr-read-u64 (plist-get tracker :state) 0)))
    (error "write-tracker: inactive tracker or foreign thread")))

(defun nelisp-write-tracker--writable (tracker)
  (dolist (span (plist-get tracker :eligible))
    (nelisp-write-tracker--sys 10 (car span) (- (cdr span) (car span)) 3 0 0 0)))

;;;###autoload
(defun nelisp-write-tracker-register (start bytes)
  "Register caller-owned page range START/BYTES and install a handler.
Does not protect it yet. Supports Linux x86-64, one owner and one range.
Call `nelisp-write-tracker-close' explicitly; GC must not finalize this object."
  (unless (and (eq system-type 'gnu/linux)
               (string-match "x86_64" system-configuration)
               (fboundp 'syscall-direct))
    (error "write-tracker requires standalone Linux x86-64"))
  (when nelisp-write-tracker--current (error "write-tracker already active"))
  (unless (and (integerp start) (integerp bytes) (>= start 4096) (> bytes 0)
               (< start (ash 1 47)) (< bytes (ash 1 47))
               (= (logand start 4095) 0) (= (logand bytes 4095) 0)
               (< (+ start bytes) (ash 1 47)))
    (error "write-tracker invalid page range"))
  (unless (= (length (directory-files "/proc/self/task" nil "^[0-9]+$")) 1)
    (error "write-tracker requires a single-thread process"))
  (let ((state nil) (bitmap nil) (stack nil) (code nil)
        (stack-set nil) (action-set nil) (done nil)
        (bitmap-size (* 4096 (/ (+ (/ bytes 4096) 32767) 32768))))
    (unwind-protect
        (progn
          (setq state (nelisp-write-tracker--map 4096)
                bitmap (nelisp-write-tracker--map (* 2 bitmap-size))
                stack (nelisp-write-tracker--map 139264)
                code (nelisp-write-tracker--map 4096))
          (when (> (+ 10 (length nelisp-write-tracker--handler-code)
                      (length nelisp-write-tracker--restorer-code)) 4096)
            (error "write-tracker code exceeds one page"))
          (dolist (mapping (list (cons state 4096) (cons bitmap (* 2 bitmap-size))
                                 (cons stack 139264) (cons code 4096)))
            (when (and (< start (+ (car mapping) (cdr mapping)))
                       (< (car mapping) (+ start bytes)))
              (error "write-tracker range overlaps control memory")))
          (nelisp-write-tracker--sys 10 stack 4096 0 0 0 0)
          (nelisp-write-tracker--sys 10 (+ stack 135168) 4096 0 0 0 0)
          ;; State: tid, recursion, start, end, bitmap, oldact, dflact,
          ;; armed, reserved, diagnostic fault address, unblock-mask pointer.
          ;; 88=entries, 96=ownership bitmap, 104=ENOMEM injection, 112=all-dirty.
          ;; Inline structs: oldact=128, default=160, newact=192,
          ;; oldstack=224, newstack=256, SIGSEGV-mask=288, oldmask=296.
          (ptr-write-u64 state 0 (syscall-direct 186 0 0 0 0 0 0))
          (ptr-write-u64 state 16 start)
          (ptr-write-u64 state 24 (+ start bytes))
          (ptr-write-u64 state 32 bitmap)
          (ptr-write-u64 state 40 (+ state 128))
          (ptr-write-u64 state 48 (+ state 160))
          (ptr-write-u64 state 56 1)
          (ptr-write-u64 state 80 (+ state 288))
          (ptr-write-u64 state 96 (+ bitmap bitmap-size))
          (ptr-write-u64 state 288 1024)
          (nelisp-write-tracker--sys 14 0 0 (+ state 296) 8 0 0)
          (unless (= (logand (ptr-read-u64 state 296) 1024) 0)
            (error "write-tracker requires SIGSEGV unblocked"))
          ;; Naked ABI adapter: movabs rcx,state; fall through to raw leaf.
          (ptr-write-u8 code 0 #x48)
          (ptr-write-u8 code 1 #xb9)
          (ptr-write-u64 code 2 state)
          (let ((offset 10))
            (dolist (byte (append nelisp-write-tracker--handler-code
                                  nelisp-write-tracker--restorer-code))
              (ptr-write-u8 code offset byte)
              (setq offset (1+ offset))))
          (nelisp-write-tracker--sys 10 code 4096 5 0 0 0)
          (ptr-write-u64 state 192 code)
          (ptr-write-u64 state 200 #x4c000004)
          (ptr-write-u64 state 208 (+ code 10 (length nelisp-write-tracker--handler-code)))
          ;; Block async handlers while this raw leaf runs. Keep SIGSEGV
          ;; unblocked with SA_NODEFER so genuine recursion remains diagnosable.
          (ptr-write-u64 state 216 -1025)
          (ptr-write-u64 state 256 (+ stack 4096))
          (ptr-write-u64 state 272 131072)
          (nelisp-write-tracker--sys 131 (+ state 256) (+ state 224) 0 0 0 0)
          (setq stack-set t)
          (nelisp-write-tracker--sys 13 11 (+ state 192) (+ state 128) 8 0 0)
          (setq action-set t)
          (setq nelisp-write-tracker--current
                (list :state state :start start :bytes bytes :bitmap bitmap
                      :bitmap-size bitmap-size :protected (+ bitmap bitmap-size)
                      :stack stack :code code :started nil :released nil :eligible nil))
          (setq done t)
          nelisp-write-tracker--current)
      (unless done
        ;; A failed restoration deliberately aborts cleanup: never free a mapping
        ;; while a kernel disposition/altstack may still reference it.
        (when action-set
          (nelisp-write-tracker--sys 13 11 (+ state 128) 0 8 0 0))
        (when stack-set
          (nelisp-write-tracker--sys 131 (+ state 224) 0 0 0 0 0))
        (when code (nelisp-write-tracker--sys 11 code 4096 0 0 0 0))
        (when stack (nelisp-write-tracker--sys 11 stack 139264 0 0 0 0))
        (when bitmap (nelisp-write-tracker--sys 11 bitmap (* 2 bitmap-size) 0 0 0 0))
        (when state (nelisp-write-tracker--sys 11 state 4096 0 0 0 0))))))

(defun nelisp-write-tracker--rw-spans (tracker)
  "Snapshot writable mappings intersecting TRACKER, preserving caller guards.
The owner must not change mappings or their permissions while tracking."
  (let ((start (plist-get tracker :start))
        (end (+ (plist-get tracker :start) (plist-get tracker :bytes))) (spans nil))
    (with-temp-buffer
      (insert-file-contents "/proc/self/maps")
      (goto-char (point-min))
      (while (re-search-forward "^\\([0-9a-f]+\\)-\\([0-9a-f]+\\) rw" nil t)
        (let ((a (max start (string-to-number (match-string 1) 16)))
              (b (min end (string-to-number (match-string 2) 16))))
          (when (< a b) (push (cons a b) spans)))))
    (nreverse spans)))

(defun nelisp-write-tracker--mark-bitmap (bitmap first end)
  "Set bitmap bits in the half-open page interval FIRST/END, quiescent only.
Use full words for aligned runs and bytes at edges, keeping tagged writes
within the standalone ptr-write value domain (no positive u64 bignums)."
  (while (< first end)
    (if (and (= (% first 64) 0) (>= (- end first) 64))
        (progn (ptr-write-u64 bitmap (* (/ first 64) 8) -1)
               (setq first (+ first 64)))
      (let ((offset (/ first 8)))
        (ptr-write-u8 bitmap offset
                      (logior (ptr-read-u8 bitmap offset) (ash 1 (% first 8)))))
      (setq first (1+ first)))))

(defun nelisp-write-tracker--protect-span (tracker start bytes)
  "Protect one writable span; on ENOMEM conservatively disable tracking."
  (let ((rc (syscall-direct 10 start bytes 1 0 0 0)))
    (cond ((= rc 0)
           (nelisp-write-tracker--mark-bitmap (plist-get tracker :protected)
             (/ (- start (plist-get tracker :start)) 4096)
             (/ (- (+ start bytes) (plist-get tracker :start)) 4096))
           t)
          ((= rc -12)
           (ptr-write-u64 (plist-get tracker :state) 112 1)
           (nelisp-write-tracker--writable tracker)
           (ptr-write-u64 (plist-get tracker :state) 56 0)
           nil)
          (t (error "write-tracker mprotect: %d" rc)))))

;;;###autoload
(defun nelisp-write-tracker-protect (tracker)
  "Protect TRACKER read-only, preserving the current dirty bits."
  (nelisp-write-tracker--owner tracker)
  (unless (= (ptr-read-u64 (plist-get tracker :state) 56) 1)
    (error "write-tracker disarmed"))
  (unless (plist-get tracker :started)
    (plist-put tracker :eligible (nelisp-write-tracker--rw-spans tracker)))
  (dolist (span (plist-get tracker :eligible))
    (when (= (ptr-read-u64 (plist-get tracker :state) 56) 1)
      (nelisp-write-tracker--protect-span tracker (car span) (- (cdr span) (car span)))))
  (plist-put tracker :started t)
  (plist-put tracker :released nil))

(defun nelisp-write-tracker--reprotect-owned (tracker start bytes)
  "Protect intersections with the initial writable mappings only."
  (dolist (span (plist-get tracker :eligible))
    (let ((a (max start (car span))) (b (min (+ start bytes) (cdr span))))
      (when (and (< a b) (= (ptr-read-u64 (plist-get tracker :state) 56) 1))
        (nelisp-write-tracker--protect-span tracker a (- b a))))))

;;;###autoload
(defun nelisp-write-tracker-dirty-p (tracker page-index)
  "Return whether PAGE-INDEX (zero based) has faulted in this epoch."
  (nelisp-write-tracker--owner tracker)
  (unless (and (integerp page-index) (>= page-index 0)
               (< page-index (/ (plist-get tracker :bytes) 4096)))
    (error "write-tracker page index outside range"))
  (or (= (ptr-read-u64 (plist-get tracker :state) 112) 1)
      (/= (logand (ptr-read-u64 (plist-get tracker :bitmap) (* (/ page-index 64) 8))
                 (ash 1 (% page-index 64))) 0)))

(defun nelisp-write-tracker--range (tracker start bytes)
  "Validate byte range and return its half-open page-index interval."
  (nelisp-write-tracker--owner tracker)
  (let ((base (plist-get tracker :start)))
    (unless (and (integerp start) (integerp bytes) (>= bytes 0)
                 (>= start base) (<= (+ start bytes) (+ base (plist-get tracker :bytes))))
      (error "write-tracker writer range outside registration"))
    (cons (/ (- start base) 4096)
          (if (= bytes 0) (/ (- start base) 4096)
            (/ (+ (- start base) bytes 4095) 4096)))))

;;;###autoload
(defun nelisp-write-tracker-mark-dirty (tracker start bytes)
  "Conservatively mark pages intersecting START/BYTES, without changing protection.
Owner thread only; all writers must be quiescent during bitmap API operations."
  (let* ((range (nelisp-write-tracker--range tracker start bytes))
         (bitmap (plist-get tracker :bitmap)))
    (nelisp-write-tracker--mark-bitmap bitmap (car range) (cdr range))))

;;;###autoload
(defun nelisp-write-tracker-mark-all-dirty (tracker)
  "Mark the entire registered range dirty (padding is ignored by the iterator)."
  (nelisp-write-tracker--owner tracker)
  (let ((offset 0))
    (while (< offset (* 8 (/ (+ (/ (plist-get tracker :bytes) 4096) 63) 64)))
      (ptr-write-u64 (plist-get tracker :bitmap) offset -1)
      (setq offset (+ offset 8)))))

;;;###autoload
(defun nelisp-write-tracker-find-next-set (tracker from)
  "Return the next dirty page index at or after FROM, or nil.
Read whole bitmap words to skip clean spans; never return padding bits."
  (nelisp-write-tracker--owner tracker)
  (let ((pages (/ (plist-get tracker :bytes) 4096)) (index from) (found nil))
    (unless (and (integerp from) (>= from 0) (<= from pages))
      (error "write-tracker iterator outside range"))
    (when (and (< from pages) (= (ptr-read-u64 (plist-get tracker :state) 112) 1))
      (setq found from))
    (while (and (< index pages) (not found))
      (let* ((bit (% index 64))
             (word (logand (ptr-read-u64 (plist-get tracker :bitmap) (* (/ index 64) 8))
                           (ash -1 bit))))
        (if (= word 0)
            (setq index (* (1+ (/ index 64)) 64))
          (while (= (logand word (ash 1 bit)) 0) (setq bit (1+ bit)))
          (setq index (+ (* (/ index 64) 64) bit))
          (when (< index pages) (setq found index)))))
    found))

;;;###autoload
(defun nelisp-write-tracker-unprotect-for-writer (tracker start bytes)
  "Make START/BYTES writable, preserving all dirty bits.
Use mark-dirty BEFORE writes that must be tracked. For GC-private writes,
keep mark/forwarding state outside the tracked image. Re-protect before
resuming mutators; bitmap operations and protection changes require quiescence."
  (let* ((range (nelisp-write-tracker--range tracker start bytes))
         (base (plist-get tracker :start))
         (low (+ base (* (car range) 4096))) (high (+ base (* (cdr range) 4096))))
    (dolist (span (plist-get tracker :eligible))
      (let ((a (max low (car span))) (b (min high (cdr span))))
        (when (< a b)
          (nelisp-write-tracker--sys 10 a (- b a) 3 0 0 0)
          (plist-put tracker :released
             (cons (cons (/ (- a base) 4096) (/ (- b base) 4096))
                   (plist-get tracker :released))))))))

;;;###autoload
(defun nelisp-write-tracker-prepare-kernel-write (tracker destination bytes)
  "Pre-dirty and release tracked destination pages before a kernel writer.
Intersect with the registered range, allowing syscalls to report EFAULT for
untracked addresses. Conservatively retain bits for the ENTIRE request even
on an error or short write. Owner thread, with all writers quiescent."
  (nelisp-write-tracker--owner tracker)
  (unless (and (integerp destination) (>= destination 0)
               (integerp bytes) (>= bytes 0) (< (+ destination bytes) (ash 1 47)))
    (error "write-tracker invalid kernel destination"))
  (let ((start (max destination (plist-get tracker :start)))
        (end (min (+ destination bytes) (+ (plist-get tracker :start) (plist-get tracker :bytes)))))
    (when (< start end)
      (nelisp-write-tracker-mark-dirty tracker start (- end start))
      (nelisp-write-tracker-unprotect-for-writer tracker start (- end start)))))

;;;###autoload
(defun nelisp-write-tracker-read (tracker fd destination bytes)
  "Read FD into DESTINATION safely, returning the raw count or negative errno.
Other read-style wrappers must call prepare-kernel-write before entering the
kernel, since kernel copies do not fault through the user signal handler."
  (nelisp-write-tracker-prepare-kernel-write tracker destination bytes)
  (syscall-direct 0 fd destination bytes 0 0 0))

(defun nelisp-write-tracker-clear-reprotect (tracker)
  "Re-protect released pages and clear bits for a new quiescent epoch.
Clean protected spans are untouched, bounding VMA splitting to the current
writable set. ENOMEM leaves all pages dirty and the tracker disarmed."
  (nelisp-write-tracker--owner tracker)
  (unless (= (ptr-read-u64 (plist-get tracker :state) 56) 1)
    (error "write-tracker disarmed"))
  (if (not (plist-get tracker :started))
      (nelisp-write-tracker-protect tracker)
    (let ((index (nelisp-write-tracker-find-next-set tracker 0)))
      (while (and index (= (ptr-read-u64 (plist-get tracker :state) 56) 1))
        (let* ((first index) (end (1+ index))
               (next (nelisp-write-tracker-find-next-set tracker end)))
          (while (and next (= next end))
            (setq end (1+ end) next (nelisp-write-tracker-find-next-set tracker end)))
          (nelisp-write-tracker--reprotect-owned tracker
             (+ (plist-get tracker :start) (* first 4096)) (* (- end first) 4096))
          (setq index next))))
    ;; A GC-private writer can release a clean page while retaining the bits.
    ;; Its explicitly released spans must also be protected before mutators run.
    (dolist (range (plist-get tracker :released))
      (when (= (ptr-read-u64 (plist-get tracker :state) 56) 1)
        (nelisp-write-tracker--reprotect-owned tracker
          (+ (plist-get tracker :start) (* (car range) 4096))
          (* (- (cdr range) (car range)) 4096)))))
  (when (= (ptr-read-u64 (plist-get tracker :state) 56) 1)
    (let ((offset 0))
      (while (< offset (plist-get tracker :bitmap-size))
        (ptr-write-u64 (plist-get tracker :bitmap) offset 0)
        (setq offset (+ offset 8))))
    (plist-put tracker :released nil)))

;;;###autoload
(defun nelisp-write-tracker-status (tracker)
  "Return tracking or all-dirty for an active, owner-thread registration."
  (nelisp-write-tracker--owner tracker)
  (if (= (ptr-read-u64 (plist-get tracker :state) 56) 1) 'tracking 'all-dirty))

(defun nelisp-write-tracker-after-fork-child (tracker)
  "Close inherited TRACKER before any Lisp work in a fork child.
Call immediately after fork, before exec or child-side writes. The parent
must be single-threaded and quiescent at fork; this is an explicit hook,
not a modification of the runtime fork primitive. Never call in the parent."
  (unless (and tracker (eq tracker nelisp-write-tracker--current)
               (/= (syscall-direct 39 0 0 0 0 0 0)
                   (ptr-read-u64 (plist-get tracker :state) 0)))
    (error "write-tracker fork hook requires child process"))
  (ptr-write-u64 (plist-get tracker :state) 0 (syscall-direct 186 0 0 0 0 0 0))
  (nelisp-write-tracker-close tracker))

;;;###autoload
(defun nelisp-write-tracker-close (tracker)
  "Restore writable pages, old action and altstack; free side mappings.
If a restoring syscall fails, retain mappings and TRACKER for explicit retry."
  (nelisp-write-tracker--owner tracker)
  (let ((state (plist-get tracker :state)))
    ;; A partially completed close is retry-only, including an unprotect error.
    ;; Some pages might already be writable; retain a conservative dirty set.
    (ptr-write-u64 state 112 1)
    (ptr-write-u64 state 56 0)
    (nelisp-write-tracker--writable tracker)
    (nelisp-write-tracker--sys 13 11 (+ state 128) 0 8 0 0)
    (nelisp-write-tracker--sys 131 (+ state 224) 0 0 0 0 0)
    (nelisp-write-tracker--sys 11 (plist-get tracker :code) 4096 0 0 0 0)
    (nelisp-write-tracker--sys 11 (plist-get tracker :stack) 139264 0 0 0 0)
    (nelisp-write-tracker--sys 11 (plist-get tracker :bitmap)
                              (* 2 (plist-get tracker :bitmap-size)) 0 0 0 0)
    (nelisp-write-tracker--sys 11 state 4096 0 0 0 0)
    (setq nelisp-write-tracker--current nil)))

(defun nelisp-write-tracker-validate-code ()
  "Regenerate and compare the byte lists on the host compiler.
Standalone loading intentionally does not load the host compilation graph;
see the supply-chain section of Doc 255 and the required ERT equality check."
  (require 'nelisp-signal-compiler)
  (require 'nelisp-write-tracker-source)
  (unless (and (equal (append (nelisp-signal-compile '(signo info context state)
                                  (nelisp-write-tracker-handler-source)) nil)
                      nelisp-write-tracker--handler-code)
               (equal (append (nelisp-signal-restorer-bytes) nil)
                      nelisp-write-tracker--restorer-code))
    (error "Stale write-tracker code: regenerate with tools/nelisp-signal-codegen.el"))
  t)

;; GNU host loading always validates before setup. The standalone raw loader
;; has no host compilation environment; its mandatory ERT gate validates the
;; exact checked-in lists before deployment, without host tools at runtime.
(unless (fboundp 'syscall-direct) (nelisp-write-tracker-validate-code))

(provide 'nelisp-write-tracker)
;;; nelisp-write-tracker.el ends here
