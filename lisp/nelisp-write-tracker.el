;;; nelisp-write-tracker.el --- Opt-in Linux write-fault page tracker -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Experimental single-thread API. See docs/design/255-native-signal-handlers.md.
(require 'nelisp-write-tracker-code)

(declare-function syscall-direct "nelisp-runtime" (nr a b c d e f))
(declare-function ptr-write-u64 "nelisp-runtime" (address offset value))
(declare-function ptr-read-u64 "nelisp-runtime" (address offset))
(declare-function ptr-write-u8 "nelisp-runtime" (address offset value))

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
  (nelisp-write-tracker--sys 10 (plist-get tracker :start)
                            (plist-get tracker :bytes) 3 0 0 0))

;;;###autoload
(defun nelisp-write-tracker-register (start bytes)
  "Register caller-owned page range START/BYTES and install a handler.
Does not protect it yet. Supports Linux x86-64, one thread and one range.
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
                bitmap (nelisp-write-tracker--map bitmap-size)
                stack (nelisp-write-tracker--map 139264)
                code (nelisp-write-tracker--map 4096))
          (when (> (+ 10 (length nelisp-write-tracker--handler-code)
                      (length nelisp-write-tracker--restorer-code)) 4096)
            (error "write-tracker code exceeds one page"))
          (dolist (mapping (list (cons state 4096) (cons bitmap bitmap-size)
                                 (cons stack 139264) (cons code 4096)))
            (when (and (< start (+ (car mapping) (cdr mapping)))
                       (< (car mapping) (+ start bytes)))
              (error "write-tracker range overlaps control memory")))
          (nelisp-write-tracker--sys 10 stack 4096 0 0 0 0)
          (nelisp-write-tracker--sys 10 (+ stack 135168) 4096 0 0 0 0)
          ;; State: tid, recursion, start, end, bitmap, oldact, dflact,
          ;; armed, reserved, diagnostic fault address, unblock-mask pointer.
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
          (ptr-write-u64 state 256 (+ stack 4096))
          (ptr-write-u64 state 272 131072)
          (nelisp-write-tracker--sys 131 (+ state 256) (+ state 224) 0 0 0 0)
          (setq stack-set t)
          (nelisp-write-tracker--sys 13 11 (+ state 192) (+ state 128) 8 0 0)
          (setq action-set t)
          (setq nelisp-write-tracker--current
                (list :state state :start start :bytes bytes :bitmap bitmap
                      :bitmap-size bitmap-size :stack stack :code code))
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
        (when bitmap (nelisp-write-tracker--sys 11 bitmap bitmap-size 0 0 0 0))
        (when state (nelisp-write-tracker--sys 11 state 4096 0 0 0 0))))))

;;;###autoload
(defun nelisp-write-tracker-protect (tracker)
  "Protect TRACKER read-only, preserving the current dirty bits."
  (nelisp-write-tracker--owner tracker)
  (unless (= (ptr-read-u64 (plist-get tracker :state) 56) 1)
    (error "write-tracker disarmed after chaining"))
  (nelisp-write-tracker--sys 10 (plist-get tracker :start)
                            (plist-get tracker :bytes) 1 0 0 0))

;;;###autoload
(defun nelisp-write-tracker-dirty-p (tracker page-index)
  "Return whether PAGE-INDEX (zero based) has faulted in this epoch."
  (nelisp-write-tracker--owner tracker)
  (unless (and (integerp page-index) (>= page-index 0)
               (< page-index (/ (plist-get tracker :bytes) 4096)))
    (error "write-tracker page index outside range"))
  (/= (logand (ptr-read-u64 (plist-get tracker :bitmap) (* (/ page-index 64) 8))
             (ash 1 (% page-index 64))) 0))

;;;###autoload
(defun nelisp-write-tracker-clear-reprotect (tracker)
  "Clear dirty bits and begin a new read-only epoch on the owner thread.
All writers must be quiescent for this operation."
  (nelisp-write-tracker--owner tracker)
  (nelisp-write-tracker--writable tracker)
  (let ((offset 0) (bitmap (plist-get tracker :bitmap)))
    (while (< offset (plist-get tracker :bitmap-size))
      (ptr-write-u64 bitmap offset 0)
      (setq offset (+ offset 8))))
  (nelisp-write-tracker-protect tracker))

;;;###autoload
(defun nelisp-write-tracker-close (tracker)
  "Restore writable pages, old action and altstack; free side mappings.
If a restoring syscall fails, retain mappings and TRACKER for explicit retry."
  (nelisp-write-tracker--owner tracker)
  (let ((state (plist-get tracker :state)))
    (nelisp-write-tracker--writable tracker)
    ;; A partially completed close is retry-only; protect must not re-arm it
    ;; after the old disposition has already been restored.
    (ptr-write-u64 state 56 0)
    (nelisp-write-tracker--sys 13 11 (+ state 128) 0 8 0 0)
    (nelisp-write-tracker--sys 131 (+ state 224) 0 0 0 0 0)
    (nelisp-write-tracker--sys 11 (plist-get tracker :code) 4096 0 0 0 0)
    (nelisp-write-tracker--sys 11 (plist-get tracker :stack) 139264 0 0 0 0)
    (nelisp-write-tracker--sys 11 (plist-get tracker :bitmap)
                              (plist-get tracker :bitmap-size) 0 0 0 0)
    (nelisp-write-tracker--sys 11 state 4096 0 0 0 0)
    (setq nelisp-write-tracker--current nil)))

(provide 'nelisp-write-tracker)
;;; nelisp-write-tracker.el ends here
