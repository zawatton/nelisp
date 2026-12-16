;;; compall2-unit.el --- offline pre-build gate: compile fxir-native.o, size its metadata  -*- lexical-binding: t; -*-
;; NELISP_READER_DYNAMIC=1 emacs --batch -Q -L lisp -L src -L scripts -l tools/ai/compall2-unit.el
;; Optional: COMPALL2_META_CEILING (bytes this unit's metadata entry may take; default
;; `compall2-unit-ceiling'), COMPALL2_UNIT_DATA (a data file to lower instead of
;; lisp/nelisp-fxir-native-data.el), COMPALL2_UNIT_META_OUT (write the JSON
;; metadata entry, including symbol and relocation offsets).
;;
;; Lowers the native rows (as the build does when it loads nelisp-cc-fxir-native) and
;; compiles the fxir-native.o unit the way the build does, then checks the
;; serialized prelink input against the readers' 32 MiB limit.  The lane's
;; metadata budget uses the historical JSON encoding with uninterned
;; relocation names, so it remains comparable to earlier META-FIT results.
;; Prints
;;   LOWER ROWS SECS
;;   UNIT ok|fail SECS SYMBOLS RELOCS TEXT-BYTES
;;   UNIT-SIZE fxir-native.o.unit BYTES LIMIT
;;   META BYTES CEILING
;;   META-FIT yes|no
;;   RELOC-TOP SYMBOL COUNT     (the ten most relocated symbols)
;;   ERR ...
(setq load-prefer-newer t max-lisp-eval-depth 200000)
(require 'json)
(require 'cl-lib)
;; The owner approved 195,000 additional metadata bytes on 2026-12-14.
(defconst compall2-unit-ceiling 2456797
  "Default metadata budget for the FXIR native unit.")
(require 'nelisp-standalone-build)
(require 'nelisp-native-rooted-build-evidence)

(defun compall2-unit--reader-unit ()
  "Use the reader build's prewarm path to compile just the FXIR unit."
  (let* ((nelisp-standalone--prewarm-unit "fxir-native.o")
         (path (catch 'nelisp-standalone--prewarm-done
                 (nelisp-standalone-build-reader)
                 nil)))
    (unless (and (stringp path) (string-match "\\.\\([[:xdigit:]]+\\)\\.unit\\'" path))
      (error "The reader build did not produce an FXIR unit cache entry"))
    (let ((entry (nelisp-standalone-cachekey-entry-read path (match-string 1 path))))
      (unless (car entry)
        (error "Cannot read the prewarmed FXIR unit: %s" (cdr entry)))
      (nelisp-standalone--unit-cache-decode (car (read-from-string (cdr entry)))))))

(let ((t0 (float-time)))
  (condition-case err
      (when-let* ((data (getenv "COMPALL2_UNIT_DATA")))
        (unless (file-readable-p data)
          (error "Cannot read COMPALL2_UNIT_DATA: %s" data))
        (setq nelisp-cc-fxir-native--data-files
              (mapcar (lambda (entry)
                        (if (eq (cdr entry) 'nelisp-fxir-native-data)
                            (cons (expand-file-name data) (cdr entry))
                          entry))
                      nelisp-cc-fxir-native--data-files))
        (let ((previous-wrappers nelisp-cc-fxir-native--wrapper-names))
          (setq nelisp-cc-fxir-native--source (nelisp-cc-fxir-native-source)
                nelisp-standalone--inline-boundaries
                (append nelisp-cc-fxir-native--wrapper-names
                        (cl-set-difference nelisp-standalone--inline-boundaries
                                           previous-wrappers)))))
    (error
     (message "ERR lower %s" (error-message-string err))
     (kill-emacs 1)))
  (message "LOWER %d %.1f" (length (nelisp-cc-fxir-native-all-rows))
           (- (float-time) t0)))

(let* ((t0 (float-time))
       (unit
        (condition-case err
            (compall2-unit--reader-unit)
          (error
           (message "ERR unit %s" (error-message-string err))
           nil)))
       (syms (plist-get unit :symbols))
       (relocs (plist-get unit :relocs))
       (text (cdr (assq 'text (plist-get unit :sections)))))
  (message "UNIT %s %.1f %d %d %d" (if unit "ok" "fail") (- (float-time) t0)
           (length syms) (length relocs) (if (stringp text) (string-bytes text) -1))
  (unless (and syms relocs) (kill-emacs 1))
  (let* ((unit-bytes (length (encode-coding-string
                              (nelisp-native-rooted-build-evidence-unit-string unit)
                              'utf-8-unix)))
         (unit-limit nelisp-native-rooted-build-evidence-unit-limit)
         (unit-fits (<= unit-bytes unit-limit))
         (entry (list :name "fxir-native.o" :path "fxir-native.o.unit"
                      :unit-sha256 (make-string 64 ?0)
                      :symbols (vconcat syms) :relocations (vconcat relocs)))
         (json (json-encode entry))
         (bytes (1+ (string-bytes json)))
         (ceiling (if-let* ((value (getenv "COMPALL2_META_CEILING")))
                      (string-to-number value)
                    compall2-unit-ceiling))
         (fits (and unit-fits (<= bytes ceiling)))
         (count (make-hash-table :test 'equal))
         (top nil))
    (message "UNIT-SIZE fxir-native.o.unit %d %d"
             unit-bytes unit-limit)
    (message "META %d %d" bytes ceiling)
    (message "META-FIT %s" (if fits "yes" "no"))
    (unless unit-fits
      (message "ERR fxir-native.o.unit exceeds the 32 MiB prelink read limit by %d bytes"
               (- unit-bytes unit-limit)))
    (when-let* ((out (getenv "COMPALL2_UNIT_META_OUT")))
      (with-temp-file out (insert json)))
    (dolist (reloc relocs)
      (cl-incf (gethash (plist-get reloc :symbol) count 0)))
    (maphash (lambda (name n) (push (cons name n) top)) count)
    (setq top (sort top (lambda (a b) (> (cdr a) (cdr b)))))
    (dotimes (i (min 10 (length top)))
      (message "RELOC-TOP %s %d" (car (nth i top)) (cdr (nth i top))))
    (unless fits (kill-emacs 1))))
