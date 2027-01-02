;;; nelisp-native-rooted-build-evidence.el --- Capture actual prelink inputs -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'json)

(defconst nelisp-native-rooted-build-evidence-metadata-limit (* 16 1024 1024)
  "Maximum byte size of active-unit-metadata.json.")

(defconst nelisp-native-rooted-build-evidence-unit-limit (* 64 1024 1024)
  "Maximum serialized unit size accepted by the rooted prelink readers.")

(defun nelisp-native-rooted-build-evidence-source-hash (path limit)
  "Hash a bounded existing generation input before reading it."
  (unless (and (file-regular-p path)
               (<= (file-attribute-size (file-attributes path)) limit))
    (error "Missing or oversized rooted build input: %s, %s bytes, limit %d"
           (file-name-nondirectory path)
           (file-attribute-size (file-attributes path)) limit))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (secure-hash 'sha256 (current-buffer))))

(defconst nelisp-native-rooted-build-evidence--hex-digits
  (let ((table (make-vector 256 nil)))
    (dotimes (byte 256) (aset table byte (format "%02x" byte)))
    table)
  "Two lowercase hex digits of every byte value.
A table lookup instead of `format' per byte: this file runs interpreted
during the build, where `format' made encoding the units cost ~8.5 s.")

(defvar nelisp-native-rooted-build-evidence--hex-cache
  (make-hash-table :test #'equal :weakness 'key)
  "Hex encodings of unit section bytes, keyed by the bytes.")

(defun nelisp-native-rooted-build-evidence--hex (bytes)
  "Encode exact unit BYTES without character decoding."
  (unless (and (stringp bytes) (not (multibyte-string-p bytes)))
    (error "Rooted unit payload is not exact bytes"))
  ;; One build writes the same units for three proofs; reuse the encoding
  ;; of equal bytes (keys compared by content, so a changed string misses).
  (or (gethash bytes nelisp-native-rooted-build-evidence--hex-cache)
      (puthash bytes
               ;; `apply-partially' builds a compiled closure; this file runs
               ;; interpreted in the build, where a lambda costs more per byte.
               (mapconcat (apply-partially #'aref
                                           nelisp-native-rooted-build-evidence--hex-digits)
                          bytes "")
               nelisp-native-rooted-build-evidence--hex-cache)))

(defun nelisp-native-rooted-build-evidence--relocations (relocations)
  "Intern relocation symbol names while preserving every relocation in order."
  (let ((indices (make-hash-table :test #'equal)) names encoded)
    (dolist (relocation relocations)
      (let* ((name (plist-get relocation :symbol))
             (index (gethash name indices)))
        (unless (stringp name) (error "Invalid relocation symbol"))
        (unless index
          (setq index (hash-table-count indices))
          (puthash name index indices)
          (push name names))
        (let ((copy (copy-sequence relocation)))
          (plist-put copy :symbol index)
          (push copy encoded))))
    (cons (vconcat (nreverse names)) (vconcat (nreverse encoded)))))

(defun nelisp-native-rooted-build-evidence-unit-string (unit)
  "Serialize UNIT for the rooted prelink readers."
  (let ((encoded (copy-sequence unit))
        (print-circle t)
        (print-length nil)
        (print-level nil)
        (strings (make-hash-table :test #'equal))
        (nodes (make-hash-table :test #'equal)))
    ;; Canonicalise sharing before printing: compiled and cache-read units
    ;; have different object identities. Share only metadata strings, never
    ;; section hex (the bounded prelink scanner reads that literal directly).
    ;; Fresh spines discard incidental sharing; equal strings and bounded
    ;; metadata forms share in first traversal order. Reader labels preserve
    ;; the complete unit, including repeated stack-map source expressions.
    (cl-labels ((canonical (value)
                  (cond ((stringp value)
                         (or (gethash value strings)
                             (puthash value (copy-sequence value) strings)))
                        ((consp value)
                         (let ((tail value) (count 0) result answer)
                           (while (consp tail)
                             (push (canonical (car tail)) result)
                             (setq tail (cdr tail)))
                           (setq answer (canonical tail))
                           ;; Do not hash long spines: repeated equal-prefix
                           ;; hashing of a relocation list would be quadratic.
                           (dolist (head result)
                             (setq answer (cons head answer) count (1+ count))
                             (when (<= count 32)
                               (setq answer (or (gethash answer nodes)
                                                (puthash answer answer nodes)))))
                           answer))
                        ((vectorp value)
                         (let ((result (vconcat (mapcar #'canonical value))))
                           (if (> (length result) 32) result
                             (or (gethash result nodes) (puthash result result nodes)))))
                        (t value))))
      (setq encoded (canonical encoded)))
    (plist-put encoded :sections
               (mapcar (lambda (section)
                         (if (stringp (cdr section))
                             (list (car section) :nelisp-cache-bytes-hex
                                   (copy-sequence
                                    (nelisp-native-rooted-build-evidence--hex (cdr section))))
                           section))
                       (plist-get unit :sections)))
    (prin1-to-string encoded)))

(defun nelisp-native-rooted-build-evidence-write (units builder root directory)
  "Capture exact active non-driver UNITS and BUILDER beneath ROOT.
Return manifest, metadata and generated data paths. This does not issue a
runtime certificate; the caller must decode the units and generate startup
evidence before compiling the driver. Unknown or ambiguous inputs are refused."
  (unless (and (proper-list-p units) (<= 1 (length units) 256)
               (file-directory-p root))
    (error "Rooted active unit input bound"))
  (let* ((relative (file-relative-name (file-truename builder) (file-truename root)))
         (builder-hash (nelisp-native-rooted-build-evidence-source-hash builder 8388608))
         (names (make-hash-table :test #'equal))
         (symbols (make-hash-table :test #'equal))
         (total 0) (encoded-total 0) records metadata generated-data)
    (when (or (file-name-absolute-p relative) (string-prefix-p "../" relative))
      (error "Rooted builder source escapes generation root"))
    (when (and (file-directory-p directory)
               (directory-files directory nil directory-files-no-dot-files-regexp))
      (error "Rooted generation output is not fresh"))
    (make-directory directory t)
    (dolist (unit units)
      (let* ((name (plist-get unit :name))
             (sections (plist-get unit :sections))
             (text (cdr (assq 'text sections)))
             (bss (cdr (assq 'bss sections)))
             (unit-symbols (plist-get unit :symbols))
             (size 0))
        (unless (and (stringp name) (<= 1 (length name) 256)
                     (equal name (file-name-nondirectory name))
                     (not (gethash name names)) (proper-list-p unit-symbols)
                     (<= (length unit-symbols) 20000)
                     (proper-list-p sections) (<= (length sections) 16))
          (error "Ambiguous or malformed active unit"))
        (puthash name t names)
        (dolist (symbol unit-symbols)
          (let ((symbol-name (plist-get symbol :name)))
            (when (and (memq (plist-get symbol :section) '(text rodata data bss))
                       (equal (plist-get symbol :bind) 'global))
              (when (gethash symbol-name symbols)
                (error "Duplicate active symbol owner"))
              (puthash symbol-name name symbols))))
        (dolist (section sections)
          (when (stringp (cdr section))
            (setq size (+ size (string-bytes (cdr section))))))
        (setq total (+ total size))
        (unless (and (<= size 33554432) (<= total 67108864))
          (error "Active unit byte input bound"))
        (let ((path (expand-file-name (concat name ".unit") directory)))
          ;; Unit serialization canonicalises metadata sharing so fresh and
          ;; cache-read objects produce identical reader labels and hashes.
          ;; Printed text is ASCII (hex sections, plain names), so its bytes
          ;; are known before writing: write them unconverted and hash them
          ;; directly instead of `with-temp-file' plus reading the file back
          ;; (~1 s over a build).  Anything else keeps the original path.
          (let* ((printed (nelisp-native-rooted-build-evidence-unit-string unit))
                 (ascii (not (string-match-p "[^\0-\177]" printed)))
                 (hash nil))
            (if ascii
                (let ((coding-system-for-write 'no-conversion)
                      (write-region-inhibit-fsync t))
                  (write-region printed nil path nil 'silent))
              (let ((coding-system-for-write 'utf-8-unix))
                (with-temp-file path (insert printed))))
            (setq encoded-total (+ encoded-total (file-attribute-size (file-attributes path))))
            ;; Encoded bounds are twice the raw byte bounds above: each section byte
            ;; prints as two hex digits.  The old 16/32 MiB encoded limits equalled
            ;; the raw limits and were exceeded once applyfn-reader.obj grew past
            ;; ~8 MiB of text (larger AOT code), failing the Windows build.  Doubled
            ;; again when Windows took the baked native rows.
            (unless (<= encoded-total 134217728) (error "Encoded active unit aggregate bound"))
            (setq hash (if (and ascii (= (length printed)
                                         (file-attribute-size (file-attributes path)))
                                (<= (length printed) nelisp-native-rooted-build-evidence-unit-limit))
                           (secure-hash 'sha256 printed)
                         (nelisp-native-rooted-build-evidence-source-hash
                          path nelisp-native-rooted-build-evidence-unit-limit)))
            (push (list :name name :path (file-name-nondirectory path) :unit-sha256 hash) records)
            (when (and (stringp text) (> (length text) 0))
              (let ((relocations (nelisp-native-rooted-build-evidence--relocations
                                  (plist-get unit :relocs))))
                (push (list :name name :path (file-name-nondirectory path) :unit-sha256 hash
                            :symbols (vconcat unit-symbols)
                            :relocation-symbol-format "dictionary-v1"
                            :relocation-symbols (car relocations)
                            :relocations (cdr relocations)) metadata)))))
        (when (and (integerp bss) (> bss 0)
                   (cl-find "nl_arena_base" unit-symbols
                            :key (lambda (symbol) (plist-get symbol :name)) :test #'equal))
          (when generated-data (error "Ambiguous generated arena owner"))
          (setq generated-data
                (list :unit name :owner-source-sha256 builder-hash
                      :owner-forms-sha256 (secure-hash 'sha256 (prin1-to-string unit))
                      :bss-size bss :symbols (vconcat unit-symbols)))
          (when (and (fboundp 'nelisp-native-load--windows-p) (nelisp-native-load--windows-p))
            (setq generated-data (append generated-data
                                   (list :target "windows-x86_64" :initial-chunk-bytes 67108864)))))))
    (unless generated-data (error "Missing generated arena owner"))
    (unless (equal builder-hash (nelisp-native-rooted-build-evidence-source-hash builder 8388608))
      (error "Builder source changed during rooted generation"))
    (let ((manifest (expand-file-name "active-build.json" directory))
          (meta (expand-file-name "active-unit-metadata.json" directory))
          (data (expand-file-name "generated-data-owner.json" directory)))
      (with-temp-file meta (insert (json-encode (vconcat (nreverse metadata))) "\n"))
      (with-temp-file data (insert (json-encode generated-data) "\n"))
      (with-temp-file manifest
        (insert (json-encode
                 (list :domain "nelisp-rooted-active-build-v1" :builder-source relative
                       :builder-sha256 builder-hash :units (vconcat (nreverse records))
                       :metadata-sha256
                       (nelisp-native-rooted-build-evidence-source-hash
                        meta nelisp-native-rooted-build-evidence-metadata-limit)
                       :generated-data-sha256 (nelisp-native-rooted-build-evidence-source-hash data 1048576))) "\n"))
      (list :manifest manifest :metadata meta :generated-data data))))

(provide 'nelisp-native-rooted-build-evidence)
