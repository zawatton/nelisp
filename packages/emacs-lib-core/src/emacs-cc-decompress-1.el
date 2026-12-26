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
    (let ((input (buffer-substring-no-properties start end))
          (out (generate-new-buffer " *zlib-decompress*"))
          status output)
      (unwind-protect
          (progn
            (with-current-buffer out
              (set-buffer-multibyte nil)
              (insert input)
              (setq status (call-process-region (point-min) (point-max)
                                                "gzip" t t nil "-dc"))
              (setq output (buffer-substring-no-properties (point-min) (point-max))))
            (if (and (integerp status) (= status 0))
                (progn (delete-region start end) (goto-char start) (insert output) t)
              (if (not allow-partial) nil
                (let ((remaining (max 0 (- (length input) (length output)))))
                  (delete-region start end) (goto-char start) (insert output)
                  remaining))))
        (kill-buffer out)))))

(provide 'emacs-cc-decompress-1)
