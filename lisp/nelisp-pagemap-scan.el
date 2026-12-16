;;; nelisp-pagemap-scan.el --- Linux async UFFD-WP dirty pages -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Linux x86-64 UAPI, no C shim or new reader native. See design/255.
(require 'nelisp-dirty-pages)
(require 'nelisp-pagemap-uapi)
(declare-function syscall-direct "nelisp-runtime" (nr a b c d e f))
(declare-function ptr-read-u64 "nelisp-runtime" (address offset))
(declare-function ptr-write-u64 "nelisp-runtime" (address offset value))
(declare-function ptr-write-bytes "nelisp-runtime" (address bytes))

(defun nelisp-pagemap-scan--sys (nr a b c d e f)
  "Call the Linux UAPI and reject negative errno. Also the test injection seam."
  (let ((rc (syscall-direct nr a b c d e f)))
    (when (< rc 0) (error "pagemap-scan syscall %d: %d" nr rc)) rc))

(defun nelisp-pagemap-scan--release (handle)
  "Close only this process's descriptor copies; safe after fork and partial open."
  (dolist (key '(:uffd :pagemap))
    (let ((fd (plist-get handle key)))
      (when fd
        (syscall-direct 3 fd 0 0 0 0 0)
        (plist-put handle key nil)))))

(defun nelisp-pagemap-scan--owner (handle)
  (unless (plist-get handle :memory) (error "Closed pagemap-scan handle"))
  ;; No EVENT_FORK: the child has no inherited registration. Never use its
  ;; inherited /proc pagemap fd (it refers to the parent's mm) or bitmap.
  (unless (= (plist-get handle :pid) (syscall-direct 39 0 0 0 0 0 0))
    (nelisp-pagemap-scan--release handle)
    (plist-put handle :all-dirty t)
    (plist-put handle :pid (syscall-direct 39 0 0 0 0 0 0))
    (plist-put handle :tid (syscall-direct 186 0 0 0 0 0 0)))
  (unless (= (plist-get handle :tid) (syscall-direct 186 0 0 0 0 0 0))
    (error "pagemap-scan control from foreign thread")))

(defun nelisp-pagemap-scan--scan (handle initial)
  "Atomically collect and re-protect. INITIAL protects even untouched pages.
The bounded 256-region vector is reused, resuming at walk_end until complete."
  (let* ((arg (plist-get handle :memory)) (vec (+ arg 4096))
         (base (plist-get handle :start)) (end (+ base (plist-get handle :bytes)))
         (walk base) (bits (plist-get handle :bits)))
    (dotimes (i 12) (ptr-write-u64 arg (* i 8) 0))
    (ptr-write-u64 arg (nelisp-pagemap-uapi-field size) nelisp-pagemap-uapi-arg-bytes)
    (ptr-write-u64 arg (nelisp-pagemap-uapi-field flags) 3) ; WP_MATCHING | CHECK_WPASYNC
    (ptr-write-u64 arg (nelisp-pagemap-uapi-field end) end)
    (unless initial
      (ptr-write-u64 arg (nelisp-pagemap-uapi-field vector) vec)
      (ptr-write-u64 arg (nelisp-pagemap-uapi-field vector-length) nelisp-pagemap-uapi-region-capacity)
      (ptr-write-u64 arg (nelisp-pagemap-uapi-field category-mask) 2)
      (ptr-write-u64 arg (nelisp-pagemap-uapi-field return-mask) 2)) ; PAGE_IS_WRITTEN
    (while (< walk end)
      (ptr-write-u64 arg (nelisp-pagemap-uapi-field start) walk)
      (let* ((count (nelisp-pagemap-scan--sys
                     16 (plist-get handle :pagemap) nelisp-pagemap-uapi-scan arg 0 0 0))
             (next (ptr-read-u64 arg (nelisp-pagemap-uapi-field walk-end))))
        (unless (nelisp-pagemap-uapi-walk-valid-p walk next end count initial)
          (error "pagemap-scan invalid walk result"))
        (dotimes (i count)
          (let ((lo (ptr-read-u64 vec (* i 24)))
                (hi (ptr-read-u64 vec (+ (* i 24) 8))))
            (unless (nelisp-pagemap-uapi-region-valid-p walk lo hi next)
              (error "pagemap-scan invalid region"))
            (while (< lo hi)
              (aset bits (/ (- lo base) 4096) t)
              (setq lo (+ lo 4096)))))
        (setq walk next)))))

(defun nelisp-pagemap-scan-open (start bytes)
  "Probe async WP and register caller-owned START/BYTES, without a handler.
The mapping must remain private, mapped and at this address until close.
Open through `nelisp-dirty-pages-open' to validate bounds and choose fallbacks."
  (unless (and (eq system-type 'gnu/linux)
               (string-match "x86_64" system-configuration)
               (fboundp 'syscall-direct))
    (error "pagemap-scan requires standalone Linux x86-64"))
  (let ((h (list :start start :bytes bytes :bits (make-bool-vector (/ bytes 4096) nil)
                 :pid (syscall-direct 39 0 0 0 0 0 0)
                 :tid (syscall-direct 186 0 0 0 0 0 0)
                 :memory nil :uffd nil :pagemap nil :all-dirty nil)) (done nil))
    (unwind-protect
        (progn
          (plist-put h :memory (nelisp-pagemap-scan--sys 9 0 12288 3 34 -1 0))
          (plist-put h :uffd (nelisp-pagemap-scan--sys 323 #x80801 0 0 0 0 0))
          (let ((arg (plist-get h :memory)))
            (ptr-write-u64 arg 0 170) ; UFFD_API
            (ptr-write-u64 arg 8 #xa000) ; WP_ASYNC | WP_UNPOPULATED
            (ptr-write-u64 arg 16 0)
            (nelisp-pagemap-scan--sys 16 (plist-get h :uffd) #xc018aa3f arg 0 0 0)
            (unless (= (logand (ptr-read-u64 arg 8) #xa000) #xa000)
              (error "pagemap-scan async WP unavailable"))
            (ptr-write-u64 arg 0 start) (ptr-write-u64 arg 8 bytes)
            (ptr-write-u64 arg 16 2) ; UFFDIO_REGISTER_MODE_WP
            (ptr-write-u64 arg 24 0)
            (nelisp-pagemap-scan--sys 16 (plist-get h :uffd) #xc020aa00 arg 0 0 0)
            (ptr-write-bytes arg "/proc/self/pagemap\0")
            (plist-put h :pagemap (nelisp-pagemap-scan--sys 2 arg #x80000 0 0 0 0)))
          (nelisp-pagemap-scan--scan h t)
          (setq done t) h)
      (unless done
        (nelisp-pagemap-scan--release h)
        (when (plist-get h :memory)
          (syscall-direct 11 (plist-get h :memory) 12288 0 0 0 0))))))

(defun nelisp-pagemap-scan-begin (handle)
  "Clear the returned set. Protection starts at open or the preceding end.
Writes between end and begin are retained, including collector housekeeping."
  (nelisp-pagemap-scan--owner handle)
  (fillarray (plist-get handle :bits) nil)
  (if (plist-get handle :all-dirty) 'all-dirty 'tracking))

(defun nelisp-pagemap-scan-end (handle)
  "Collect/re-protect; any scan failure permanently degrades to all-dirty."
  (nelisp-pagemap-scan--owner handle)
  (unless (plist-get handle :all-dirty)
    (condition-case err (nelisp-pagemap-scan--scan handle nil)
      (error (plist-put handle :error err) (plist-put handle :all-dirty t)
             (nelisp-pagemap-scan--release handle))))
  (if (plist-get handle :all-dirty) 'all-dirty 'tracking))

(defun nelisp-pagemap-scan-next (handle from)
  (nelisp-pagemap-scan--owner handle)
  (unless (and (integerp from) (>= from 0)) (error "Invalid dirty-page index"))
  (let ((bits (plist-get handle :bits)))
    (while (and (< from (length bits)) (not (plist-get handle :all-dirty))
                (not (aref bits from)))
      (setq from (1+ from)))
    (when (< from (length bits)) from)))

(defun nelisp-pagemap-scan-mark (handle start bytes)
  (nelisp-pagemap-scan--owner handle)
  (let ((base (plist-get handle :start)))
    (unless (and (integerp start) (integerp bytes) (>= bytes 0)
                 (>= start base) (<= (+ start bytes) (+ base (plist-get handle :bytes))))
      (error "Explicit dirty range outside registration"))
    (when (> bytes 0)
      (let ((i (/ (- start base) 4096)) (end (/ (+ (- start base) bytes 4095) 4096)))
        (while (< i end) (aset (plist-get handle :bits) i t) (setq i (1+ i)))))))

(defun nelisp-pagemap-scan-close (handle)
  "Release protection, descriptors and metadata. No image may contain HANDLE."
  (nelisp-pagemap-scan--owner handle)
  (nelisp-pagemap-scan--release handle)
  (nelisp-pagemap-scan--sys 11 (plist-get handle :memory) 12288 0 0 0 0)
  (plist-put handle :memory nil))

(nelisp-dirty-pages-register-provider
 'pagemap-scan (list :open #'nelisp-pagemap-scan-open :begin #'nelisp-pagemap-scan-begin
                    :end #'nelisp-pagemap-scan-end :next #'nelisp-pagemap-scan-next
                    :mark #'nelisp-pagemap-scan-mark :close #'nelisp-pagemap-scan-close))
(provide 'nelisp-pagemap-scan)
;;; nelisp-pagemap-scan.el ends here
