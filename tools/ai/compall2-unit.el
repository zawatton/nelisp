;;; compall2-unit.el --- offline size probe for fxir-native.o  -*- lexical-binding: t; -*-
;; emacs --batch -Q -L lisp -L src -L scripts -l tools/ai/compall2-unit.el
;; Optional: COMPALL2_META_CEILING (bytes this unit's metadata entry may take; default
;; `compall2-unit-ceiling'), COMPALL2_UNIT_DATA (a data file to lower instead of
;; lisp/nelisp-fxir-native-data.el), COMPALL2_OTHER_META_BYTES (total metadata
;; bytes excluding this entry and its separator), COMPALL2_UNIT_META_OUT
;; (write the encoded unit entry).
;;
;; Lowers and compiles fxir-native.o as the build does. META measures the
;; dictionary-encoded active-unit-metadata.json entry plus its array separator.
;; The production bound covers the whole file, including all other units.
;; This script reports the per-unit budget comparison without failing the build.
;; Prints
;;   LOWER ROWS SECS
;;   UNIT ok|fail SECS SYMBOLS RELOCS TEXT-BYTES
;;   META BYTES CEILING
;;   META-FIT yes|no
;;   META-TOTAL BYTES LIMIT     (if COMPALL2_OTHER_META_BYTES is supplied)
;;   RELOC-TOP SYMBOL COUNT     (the ten most relocated symbols)
;;   ERR ...
(setq load-prefer-newer t max-lisp-eval-depth 200000)
(require 'json)
(require 'cl-lib)
(require 'nelisp-native-rooted-build-evidence)
(defconst compall2-unit-ceiling (- (* 5 1024 1024) 2831083 150000)
  "Historical advisory budget for the FXIR metadata entry.
The r19 recipe used the old 5 MiB total bound, minus 2,831,083 bytes
for the other v35 units and 150,000 bytes of headroom.")
(require 'nelisp-standalone-build)
(let* ((t0 (float-time))
       (ok (condition-case e
               (progn (require 'nelisp-cc-fxir-native)
                      (when (getenv "COMPALL2_UNIT_DATA")
                        (setq nelisp-cc-fxir-native--data-files
                              (mapcar
                               (lambda (entry)
                                 (if (eq (cdr entry) 'nelisp-fxir-native-data)
                                     (cons (expand-file-name (getenv "COMPALL2_UNIT_DATA"))
                                           (cdr entry))
                                   entry))
                               nelisp-cc-fxir-native--data-files)))
                      (setq nelisp-cc-fxir-native--source (nelisp-cc-fxir-native-source))
                      (setq nelisp-cc-fxir-native--boundaries
                            (append nelisp-cc-fxir-native--fixed-boundaries
                                    nelisp-cc-fxir-native--wrapper-names))
                      (setq nelisp-standalone--inline-boundaries
                            (append nelisp-standalone--inline-boundaries
                                    nelisp-cc-fxir-native--wrapper-names))
                      t)
             (error (message "ERR lower %S" e) nil))))
  (message "LOWER %d %.1f" (if ok (length (nelisp-cc-fxir-native-all-rows)) 0) (- (float-time) t0))
  (when ok
    (let* ((t1 (float-time))
           (r (condition-case e
                  (let ((nelisp-standalone--inline-import-sources
                         (nelisp-standalone--unit-inline-imports "fxir-native.o")))
                    (nelisp-standalone--compile-to-unit "fxir-native.o" nelisp-cc-fxir-native--source))
                (error (message "ERR unit %S" e) nil)))
           (syms (and (consp r) (plist-get r :symbols)))
           (relocs (and (consp r) (plist-get r :relocs)))
           (text (cdr (assq 'text (and (consp r) (plist-get r :sections))))))
      (message "UNIT %s %.1f %d %d %d" (if r "ok" "fail") (- (float-time) t1)
               (length syms) (length relocs) (if (stringp text) (string-bytes text) -1))
      (unless (and syms relocs) (message "ERR unit keys %S" (and (consp r) (cl-loop for (k _v) on r by #'cddr collect k))))
      (when (and syms relocs)
        (let* ((entry (json-encode
                       (nelisp-native-rooted-build-evidence-unit-metadata
                        r "fxir-native.o.unit" (make-string 64 ?0))))
               (bytes (1+ (string-bytes (encode-coding-string entry 'utf-8-unix))))
               (ceiling (if (getenv "COMPALL2_META_CEILING")
                            (string-to-number (getenv "COMPALL2_META_CEILING"))
                          compall2-unit-ceiling))
               (other (getenv "COMPALL2_OTHER_META_BYTES"))
               (count (make-hash-table :test 'equal)) (top nil))
          (message "META %d %d" bytes ceiling)
          (message "META-FIT %s" (if (<= bytes ceiling) "yes" "no"))
          (when other
            (unless (string-match-p "\\`[0-9]+\\'" other)
              (error "Invalid COMPALL2_OTHER_META_BYTES: %s" other))
            (message "META-TOTAL %d %d" (+ bytes (string-to-number other))
                     nelisp-native-rooted-build-evidence-metadata-limit))
          (when (getenv "COMPALL2_UNIT_META_OUT")
            (with-temp-file (getenv "COMPALL2_UNIT_META_OUT")
              (insert entry)))
          (dolist (x relocs) (cl-incf (gethash (format "%s" (plist-get x :symbol)) count 0)))
          (maphash (lambda (k v) (push (cons k v) top)) count)
          (setq top (sort top (lambda (a b) (> (cdr a) (cdr b)))))
          (dotimes (i (min 10 (length top)))
            (message "RELOC-TOP %s %d" (car (nth i top)) (cdr (nth i top)))))))))
