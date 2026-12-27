;;; nelisp-mach-o-codesign.el --- Ad-hoc code signatures for Mach-O  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The kernel of an Apple silicon Mac kills every arm64 process whose main
;; executable has no valid code signature, and dyld refuses an unsigned
;; dylib.  An ad-hoc signature is enough: it names no identity and only
;; holds the SHA-256 of every page of the file.  This file writes one, so
;; that a macOS program can be finished on any host, without `codesign'.
;;
;; The signature is the "linker signed" form that ld64 and ld64.lld write:
;;
;;   SuperBlob (big endian)      magic 0xfade0cc0, one blob
;;     CodeDirectory v2.4        magic 0xfade0c02, flags adhoc|linker-signed
;;       identifier, NUL
;;       SHA-256 of each 4096-byte page up to codeLimit
;;
;; codeLimit is the file offset of the signature itself, so the hashes
;; cover the load commands, including the LC_CODE_SIGNATURE that points
;; here and the final size of __LINKEDIT.  Both are therefore patched
;; before anything is hashed.  The page size of the hashes is 4096 on
;; every machine and has nothing to do with the 16 KiB pages of the VM.
;;
;; See docs/design/151-arm64-targets.org, "macOS", for what was checked.

;;; Code:

(require 'nelisp-mach-o-write)

(defconst nelisp-mach-o-codesign--lc-code-signature #x1D "LC_CODE_SIGNATURE.")
(defconst nelisp-mach-o-codesign--magic-superblob #xFADE0CC0
  "CSMAGIC_EMBEDDED_SIGNATURE.")
(defconst nelisp-mach-o-codesign--magic-codedirectory #xFADE0C02
  "CSMAGIC_CODEDIRECTORY.")
(defconst nelisp-mach-o-codesign--flags #x20002
  "CS_ADHOC | CS_LINKER_SIGNED.
The second bit lets a later `codesign' replace the signature without -f.")
(defconst nelisp-mach-o-codesign--page-size 4096
  "Bytes covered by one code slot.")
(defconst nelisp-mach-o-codesign--blob-headers-size 24
  "Size of the SuperBlob header and one BlobIndex, rounded up to 8.")
(defconst nelisp-mach-o-codesign--directory-size 88
  "Size of struct CS_CodeDirectory, version 0x20400.")

(defun nelisp-mach-o-codesign--le (bytes offset size)
  "Read SIZE little-endian bytes of BYTES at OFFSET."
  (let ((v 0) (i (1- size)))
    (while (>= i 0)
      (setq v (logior (ash v 8) (aref bytes (+ offset i)))
            i (1- i)))
    v))

(defun nelisp-mach-o-codesign--le-string (v size)
  "Return V as SIZE little-endian bytes."
  (let ((out nil) (i (1- size)))
    (while (>= i 0)
      (push (logand (ash v (- (* 8 i))) #xff) out)
      (setq i (1- i)))
    (apply #'unibyte-string out)))

(defun nelisp-mach-o-codesign--be-string (v size)
  "Return V as SIZE big-endian bytes."
  (let ((out nil) (i 0))
    (while (< i size)
      (push (logand (ash v (- (* 8 i))) #xff) out)
      (setq i (1+ i)))
    (apply #'unibyte-string out)))

(defun nelisp-mach-o-codesign--patch (bytes offset new)
  "Return a copy of BYTES with NEW written over the bytes at OFFSET."
  (concat (substring bytes 0 offset) new
          (substring bytes (+ offset (length new)))))

(defun nelisp-mach-o-codesign--segment-name (bytes offset)
  "Return the segment name of the LC_SEGMENT_64 at OFFSET of BYTES."
  (let ((end 0))
    (while (and (< end 16) (/= 0 (aref bytes (+ offset 8 end))))
      (setq end (1+ end)))
    (substring bytes (+ offset 8) (+ offset 8 end))))

(defun nelisp-mach-o-codesign--scan (bytes)
  "Return what signing needs to know about the Mach-O image BYTES.
The result is a plist: `:filetype', `:cputype', `:ncmds', `:sizeofcmds',
`:text' and `:linkedit' (offsets of the segment commands), `:signature'
\(offset of an existing LC_CODE_SIGNATURE, or nil) and `:first-content'
\(the lowest file offset any section uses)."
  (unless (and (stringp bytes) (> (length bytes) nelisp-mach-o--header-size)
               (= (nelisp-mach-o-codesign--le bytes 0 4)
                  nelisp-mach-o--mh-magic-64))
    (signal 'error (list :mach-o-codesign-not-a-thin-64-bit-image)))
  (let* ((ncmds (nelisp-mach-o-codesign--le bytes 16 4))
         (sizeofcmds (nelisp-mach-o-codesign--le bytes 20 4))
         (offset nelisp-mach-o--header-size)
         (first-content (length bytes))
         text linkedit signature)
    (dotimes (_ ncmds)
      (let ((cmd (nelisp-mach-o-codesign--le bytes offset 4))
            (size (nelisp-mach-o-codesign--le bytes (+ offset 4) 4)))
        (cond
         ((= cmd nelisp-mach-o--lc-segment-64)
          (let ((name (nelisp-mach-o-codesign--segment-name bytes offset))
                (section (+ offset nelisp-mach-o--segment-command-size)))
            (cond ((equal name "__TEXT") (setq text offset))
                  ((equal name "__LINKEDIT") (setq linkedit offset)))
            (dotimes (_ (nelisp-mach-o-codesign--le bytes (+ offset 64) 4))
              (let ((where (nelisp-mach-o-codesign--le bytes (+ section 48) 4)))
                (when (> where 0)
                  (setq first-content (min first-content where))))
              (setq section (+ section nelisp-mach-o--section-size)))))
         ((= cmd nelisp-mach-o-codesign--lc-code-signature)
          (setq signature offset)))
        (setq offset (+ offset size))))
    (list :filetype (nelisp-mach-o-codesign--le bytes 12 4)
          :cputype (nelisp-mach-o-codesign--le bytes 4 4)
          :ncmds ncmds :sizeofcmds sizeofcmds
          :text text :linkedit linkedit :signature signature
          :first-content first-content)))

(defun nelisp-mach-o-codesign--slot-count (code-limit)
  "Return the number of page hashes needed for CODE-LIMIT bytes."
  (/ (+ code-limit (1- nelisp-mach-o-codesign--page-size))
     nelisp-mach-o-codesign--page-size))

(defun nelisp-mach-o-codesign--headers-size (identifier)
  "Return the size of everything before the page hashes for IDENTIFIER."
  (nelisp-mach-o--align-up (+ nelisp-mach-o-codesign--blob-headers-size
                              nelisp-mach-o-codesign--directory-size
                              (length identifier) 1)
                           16))

(defun nelisp-mach-o-codesign--signature-size (code-limit identifier)
  "Return the size of the signature of CODE-LIMIT bytes named IDENTIFIER."
  (+ (nelisp-mach-o-codesign--headers-size identifier)
     (* 32 (nelisp-mach-o-codesign--slot-count code-limit))))

(defun nelisp-mach-o-codesign--signature
    (image identifier text-offset text-size executable flags)
  "Return the signature of IMAGE, the file up to the signature.
IDENTIFIER is a unibyte string.  TEXT-OFFSET and TEXT-SIZE describe the
file range of __TEXT; EXECUTABLE is non-nil for a main program.  FLAGS
is the flag word of the CodeDirectory."
  (let* ((limit (length image))
         (slots (nelisp-mach-o-codesign--slot-count limit))
         (headers (nelisp-mach-o-codesign--headers-size identifier))
         (size (nelisp-mach-o-codesign--signature-size limit identifier))
         (skip nelisp-mach-o-codesign--blob-headers-size)
         (page nelisp-mach-o-codesign--page-size)
         (parts nil)
         (at 0))
    (when (> size #xFFFFFFFF)
      (signal 'error (list :mach-o-codesign-too-large limit)))
    (dolist (field
             (list
              ;; CS_SuperBlob, then one CS_BlobIndex and padding to 8.
              (cons nelisp-mach-o-codesign--magic-superblob 4)
              (cons size 4) '(1 . 4)
              '(0 . 4) (cons skip 4) '(0 . 4)
              ;; CS_CodeDirectory.
              (cons nelisp-mach-o-codesign--magic-codedirectory 4)
              (cons (- size skip) 4)
              '(#x20400 . 4)            ; version, the first with execSeg*
              (cons flags 4)
              (cons (- headers skip) 4) ; hashOffset
              (cons nelisp-mach-o-codesign--directory-size 4) ; identOffset
              '(0 . 4)                  ; nSpecialSlots
              (cons slots 4)
              (cons limit 4)            ; codeLimit
              '(32 . 1) '(2 . 1)        ; hashSize, CS_HASHTYPE_SHA256
              '(0 . 1) '(12 . 1)        ; platform, log2 of the page size
              '(0 . 4)                  ; spare2
              '(0 . 4) '(0 . 4)         ; scatterOffset, teamOffset
              '(0 . 4) '(0 . 8)         ; spare3, codeLimit64
              (cons text-offset 8)      ; execSegBase
              (cons text-size 8)        ; execSegLimit
              (cons (if executable 1 0) 8))) ; CS_EXECSEG_MAIN_BINARY
      (push (nelisp-mach-o-codesign--be-string (car field) (cdr field)) parts))
    (push identifier parts)
    (push (make-string (- headers skip nelisp-mach-o-codesign--directory-size
                          (length identifier))
                       0)
          parts)
    (while (< at limit)
      (push (secure-hash 'sha256 (substring image at (min limit (+ at page)))
                         nil nil t)
            parts)
      (setq at (+ at page)))
    (apply #'concat (nreverse parts))))

(defun nelisp-mach-o-codesign-bytes (bytes identifier &optional flags)
  "Return the Mach-O image BYTES with an ad-hoc signature.
IDENTIFIER is the name recorded in the signature; `codesign' and the
linkers use the base name of the file.  FLAGS replaces the default flag
word, `nelisp-mach-o-codesign--flags'.  An existing signature is
replaced.  A missing LC_CODE_SIGNATURE is appended to the load commands,
which needs 16 free bytes before the first section.  Object files and
universal files are refused."
  (let* ((bytes (nelisp-mach-o--coerce-unibyte bytes))
         (identifier (encode-coding-string identifier 'utf-8 t))
         (info (nelisp-mach-o-codesign--scan bytes))
         (text (plist-get info :text))
         (linkedit (plist-get info :linkedit))
         (existing (plist-get info :signature))
         (commands-end (+ nelisp-mach-o--header-size
                          (plist-get info :sizeofcmds)))
         (command (or existing commands-end))
         (head-end (if existing commands-end (+ commands-end 16))))
    (when (= (plist-get info :filetype) nelisp-mach-o--mh-object)
      (signal 'error (list :mach-o-codesign-object-file)))
    (unless (and text linkedit)
      (signal 'error (list :mach-o-codesign-missing-segment
                           (if text "__LINKEDIT" "__TEXT"))))
    (when (> head-end (plist-get info :first-content))
      (signal 'error (list :mach-o-codesign-no-room-for-load-command
                           head-end (plist-get info :first-content))))
    (let* ((content-end (if existing
                            (nelisp-mach-o-codesign--le bytes (+ existing 8) 4)
                          (length bytes)))
           (linkedit-offset (nelisp-mach-o-codesign--le bytes (+ linkedit 40) 8))
           (linkedit-end (+ linkedit-offset
                            (nelisp-mach-o-codesign--le
                             bytes (+ linkedit 48) 8)))
           (limit (nelisp-mach-o--align-up content-end 16))
           (size (nelisp-mach-o-codesign--signature-size limit identifier))
           (linkedit-size (- (+ limit size) linkedit-offset))
           (page (if (= (plist-get info :cputype) nelisp-mach-o--cpu-type-arm64)
                     nelisp-mach-o--exe-page-size-arm64
                   nelisp-mach-o--exe-page-size-x86-64))
           (head (substring bytes 0 head-end)))
      ;; Nothing may follow __LINKEDIT: a byte after it would be lost here
      ;; and is rejected by `codesign' as well.
      (unless (and (= linkedit-end (length bytes))
                   (<= linkedit-offset content-end (length bytes)))
        (signal 'error (list :mach-o-codesign-linkedit-not-last
                             linkedit-end (length bytes))))
      (unless existing
        (setq head (nelisp-mach-o-codesign--patch
                    head 16
                    (concat
                     (nelisp-mach-o-codesign--le-string
                      (1+ (plist-get info :ncmds)) 4)
                     (nelisp-mach-o-codesign--le-string
                      (+ 16 (plist-get info :sizeofcmds)) 4)))))
      (setq head (nelisp-mach-o-codesign--patch
                  head command
                  (concat (nelisp-mach-o-codesign--le-string
                           nelisp-mach-o-codesign--lc-code-signature 4)
                          (nelisp-mach-o-codesign--le-string 16 4)
                          (nelisp-mach-o-codesign--le-string limit 4)
                          (nelisp-mach-o-codesign--le-string size 4)))
            ;; The segment command: vmsize at +32, filesize at +48.  A
            ;; vmsize that is already large enough stays: ld64.lld does
            ;; not round it to a page, and need not.
            head (nelisp-mach-o-codesign--patch
                  head (+ linkedit 32)
                  (nelisp-mach-o-codesign--le-string
                   (max (nelisp-mach-o-codesign--le bytes (+ linkedit 32) 8)
                        (if existing linkedit-size
                          (nelisp-mach-o--align-up linkedit-size page)))
                   8))
            head (nelisp-mach-o-codesign--patch
                  head (+ linkedit 48)
                  (nelisp-mach-o-codesign--le-string linkedit-size 8)))
      (let ((image (concat head (substring bytes head-end content-end)
                           (make-string (- limit content-end) 0))))
        (concat image
                (nelisp-mach-o-codesign--signature
                 image identifier
                 (nelisp-mach-o-codesign--le bytes (+ text 40) 8)
                 (nelisp-mach-o-codesign--le bytes (+ text 48) 8)
                 (= (plist-get info :filetype) nelisp-mach-o--mh-execute)
                 (or flags nelisp-mach-o-codesign--flags)))))))

;;;###autoload
(defun nelisp-mach-o-codesign-file (file &optional identifier flags)
  "Sign the Mach-O executable or dylib FILE in place, ad hoc.
IDENTIFIER defaults to the base name of FILE; FLAGS is as for
`nelisp-mach-o-codesign-bytes'.  The new contents are written to a
temporary file that then replaces FILE: a Mac remembers the signature of
a file it has already run and kills a program rewritten in place.
Return FILE."
  (let* ((bytes (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file)
                  (buffer-string)))
         (signed (nelisp-mach-o-codesign-bytes
                  bytes (or identifier (file-name-nondirectory file)) flags))
         (mode (file-modes file))
         (temporary (concat file ".signing"))
         (coding-system-for-write 'no-conversion))
    (write-region signed nil temporary nil 'silent)
    (set-file-modes temporary mode)
    (rename-file temporary file t)
    file))

(provide 'nelisp-mach-o-codesign)

;;; nelisp-mach-o-codesign.el ends here
