;;; emacs-cc-decompress-1.el --- decompression primitive -*- lexical-binding: t; -*-

(unless (fboundp 'zlib-decompress-region)
  ;; xml.c parse_region checks the region and BASE-URL before parsing.  There is
;; no libxml2 here, so the parse itself answers nil.
(defun emacs-cc-decompress-1--check-parse-region (start end base-url)
  (let ((beg (or start (point-min)))
        (lim (or end (point-max))))
    (unless (or (integerp beg) (markerp beg))
      (signal 'wrong-type-argument (list 'integer-or-marker-p beg)))
    (unless (or (integerp lim) (markerp lim))
      (signal 'wrong-type-argument (list 'integer-or-marker-p lim)))
    (unless (and (<= (point-min) (min beg lim)) (<= (max beg lim) (point-max)))
      (signal 'args-out-of-range (list (current-buffer) beg lim))))
  (unless (or (null base-url) (stringp base-url))
    (signal 'wrong-type-argument (list 'stringp base-url)))
  nil)

(defun libxml-parse-html-region (&optional start end base-url _discard-comments)
  "Parse the region as an HTML document and return the parse tree."
  (emacs-cc-decompress-1--check-parse-region start end base-url))

(defun libxml-parse-xml-region (&optional start end base-url _discard-comments)
  "Parse the region as an XML document and return the parse tree."
  (emacs-cc-decompress-1--check-parse-region start end base-url))

(defun zlib-decompress-region (start end &optional allow-partial)
    "Decompress a gzip- or zlib-compressed region.
Replace the text in the region by the decompressed data.

If optional parameter ALLOW-PARTIAL is nil or omitted, then on
failure, return nil and leave the data in place.  Otherwise, return
the number of bytes that were not decompressed and replace the region
text by whatever data was successfully decompressed (similar to gzip).
If decompression is completely successful return t.

This function can be called only in unibyte buffers."
    (unless (or (integerp start) (markerp start))
      (signal 'wrong-type-argument (list 'integer-or-marker-p start)))
    (unless (or (integerp end) (markerp end))
      (signal 'wrong-type-argument (list 'integer-or-marker-p end)))
    (unless (and (<= (point-min) start) (<= start end) (<= end (point-max)))
      (signal 'args-out-of-range (list start end)))
    (when enable-multibyte-characters
      (error "This function can be called only in unibyte buffers"))
    (let* ((input (buffer-substring-no-properties start end))
           ;; (REMAINING . OUTPUT); REMAINING is nil when all went well.
           (result (if (eq system-type 'windows-nt)
                       (emacs-cc-decompress-1--inflate-dll input)
                     (emacs-cc-decompress-1--inflate-gzip input)))
           (remaining (car result)))
      (if (and remaining (not allow-partial))
          nil
        (delete-region start end) (goto-char start) (insert (cdr result))
        (or remaining t))))

  (defun emacs-cc-decompress-1--inflate-gzip (input)
    "Decompress INPUT with the gzip program.  Return (REMAINING . OUTPUT)."
    (let ((out (generate-new-buffer " *zlib-decompress*")))
      (unwind-protect
          (with-current-buffer out
            (set-buffer-multibyte nil)
            (insert input)
            (let ((status (call-process-region (point-min) (point-max)
                                               "gzip" t t nil "-dc"))
                  (output (buffer-substring-no-properties (point-min)
                                                          (point-max))))
              (cons (if (eql status 0) nil
                      (max 0 (- (length input) (length output))))
                    output)))
        (kill-buffer out))))

  (defvar emacs-cc-decompress-1--zlib nil
    "Vector of process id, C functions and zlib functions on Windows, or nil.")

  (defun emacs-cc-decompress-1--zlib-functions ()
    "Return the addresses of calloc, free and zlib's inflate on Windows.
libz-1.dll is loaded by full path from the directory of the GnuTLS DLLs.
The error names the file when it is missing or damaged."
    (if (and emacs-cc-decompress-1--zlib
             (eql (aref emacs-cc-decompress-1--zlib 0) (emacs-pid)))
        emacs-cc-decompress-1--zlib
      (require 'nelisp-process-adapter)
      (require 'emacs-tls-ffi)
      (let* ((file (expand-file-name
                    "libz-1.dll"
                    (expand-file-name (or (getenv "NELISP_GNUTLS_DIR")
                                          invocation-directory))))
             (zlib (if (file-exists-p file)
                       (emacs-tls-ffi--windows-load file)
                     (error "zlib not available: %s not found" file)))
             (crt (emacs-tls-ffi--windows-load "msvcrt.dll" #x800)))
        (when (eql zlib 0)
          (error "zlib not available: %s could not be loaded" file))
        (setq emacs-cc-decompress-1--zlib
              (vector (emacs-pid)
                      (emacs-tls-ffi--windows-symbol crt "calloc")
                      (emacs-tls-ffi--windows-symbol crt "free")
                      (emacs-tls-ffi--windows-symbol zlib "zlibVersion")
                      (emacs-tls-ffi--windows-symbol zlib "inflateInit2_")
                      (emacs-tls-ffi--windows-symbol zlib "inflate")
                      (emacs-tls-ffi--windows-symbol zlib "inflateEnd"))))))

  (defun emacs-cc-decompress-1--inflate-dll (input)
    "Decompress INPUT with libz-1.dll.  Return (REMAINING . OUTPUT)."
    (let* ((zlib (emacs-cc-decompress-1--zlib-functions))
           (calloc (aref zlib 1))
           (free (aref zlib 2))
           (size (string-bytes input))
           (chunk 65536)
           ;; z_stream with 32 bit `long': 88 bytes.  next_in at 0, avail_in
           ;; at 8, next_out at 16, avail_out at 24.
           (stream (ptr-call calloc 88 1 0 0 0 0))
           (in (ptr-call calloc (1+ size) 1 0 0 0 0))
           (out (ptr-call calloc chunk 1 0 0 0 0))
           (pieces nil) (status 0) (left size))
      (unwind-protect
          (progn
            (when (or (eql stream 0) (eql in 0) (eql out 0))
              (error "Memory exhausted in zlib"))
            (ptr-write-bytes in input)
            (ptr-write-u64 stream 0 in)
            (ptr-write-u32 stream 8 size)
            ;; 47: the largest window, gzip and zlib headers both accepted.
            (unless (eql (logand (ptr-call (aref zlib 4) stream 47
                                           (ptr-call (aref zlib 3) 0 0 0 0 0 0)
                                           88 0 0)
                                 #xffffffff)
                         0)
              (error "zlib cannot be initialized"))
            (while (eql status 0)
              (ptr-write-u64 stream 16 out)
              (ptr-write-u32 stream 24 chunk)
              (setq status (logand (ptr-call (aref zlib 5) stream 0 0 0 0 0)
                                   #xffffffff))
              (let ((made (- chunk (ptr-read-u32 stream 24))))
                (when (> made 0)
                  (push (ptr-read-bytes out made) pieces))))
            (setq left (ptr-read-u32 stream 8))
            (ptr-call (aref zlib 6) stream 0 0 0 0 0))
        (ptr-call free stream 0 0 0 0 0)
        (ptr-call free in 0 0 0 0 0)
        (ptr-call free out 0 0 0 0 0))
      ;; 1 is Z_STREAM_END.
      (cons (if (eql status 1) nil left)
            (apply #'concat (nreverse pieces))))))

(provide 'emacs-cc-decompress-1)
