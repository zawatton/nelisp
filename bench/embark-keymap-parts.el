;;; embark-keymap-parts.el --- Isolate keymap and parser costs -*- lexical-binding: t; -*-

;; Byte-compile with GNU Emacs 31.1, then load the .elc and call
;; embark-keymap-parts-run in a fresh process.  Set EMBARK_PART and
;; EMBARK_IR_N.  Load a pcf-ir-request provider for Callgrind measurements.
;; Subtract an N=0 run with the same settings.  For string-tail and
;; vector-tail, EMBARK_MAP_SIZE is the number of preceding sparse entries.
;; For substitute-leaf, it is the number of nonmatching ordinary bindings.
;; Compare size 1 with size 0 to isolate a single callback.

(declare-function pcf-ir-request nil (phase))
(defvar text-mode-map)

(defun embark-keymap-parts-run ()
  "Run one isolated keymap operation and print its elapsed time."
  (require 'text-mode)
  (require 'easymenu)
  (let* ((gc-cons-threshold most-positive-fixnum)
         (row (getenv "EMBARK_PART"))
         (n (string-to-number (or (getenv "EMBARK_IR_N") "1000")))
         (size (string-to-number (or (getenv "EMBARK_MAP_SIZE") "0")))
         (map (make-sparse-keymap))
         (scan (make-sparse-keymap))
         (text "C-c a")
         (prefixes "\\(A-\\)?\\(C-\\)?\\(H-\\)?\\(M-\\)?\\(S-\\)?\\(s-\\)?")
         (prefix-regexp (concat "\\`" prefixes))
         (saved (list 0 4 1 3))
         (case-fold-search nil)
         (marker (fboundp 'pcf-ir-request))
         (operation
          (pcase row
            ("string-tail" (lambda () (define-key map "a" 'ignore)))
            ("vector-tail" (lambda () (define-key map [?a] 'ignore)))
            ("substitute" (lambda () (substitute-key-definition
                                       'backward-sentence 'ignore map global-map)))
            ("substitute-leaf" (lambda () (substitute-key-definition
                                            'backward-sentence 'ignore map scan)))
            ("menu" (lambda () (easy-menu-do-define nil map nil
                                                   '("Actions" ["Run" ignore t]))))
            ("key-description" (lambda () (key-description [3 ?a])))
            ("define-keymap" (lambda () (define-keymap "C-c a" #'ignore "M-x" #'ignore)))
            ("copy-keymap" (lambda () (copy-keymap text-mode-map)))
            ("set-keymap-parent" (lambda () (set-keymap-parent map text-mode-map)))
            ("key-valid-p" (lambda () (key-valid-p text)))
            ("key-parse" (lambda () (key-parse text)))
            ("anchored-match" (lambda () (string-match-p "\\`[^ ]+\\( [^ ]+\\)*\\'" text)))
            ("split-string" (lambda () (split-string text " ")))
            ("prefix-concat" (lambda () (concat "\\`" prefixes)))
            ("prefix-match" (lambda () (string-match prefix-regexp "C-c")))
            ("save-match-data" (lambda () (save-match-data (ignore))))
            (_ (error "Unknown EMBARK_PART %S" row)))))
    (when (member row '("string-tail" "vector-tail"))
      (define-key map [?a] 'ignore)
      (dotimes (offset size)
        (define-key map (vector (+ 256 offset)) 'ignore)))
    (when (equal row "substitute-leaf")
      (dotimes (offset size)
        (define-key scan (vector (+ 256 offset)) 'forward-char)))
    (set-match-data saved)
    (let ((start (current-time)))
      (when marker (pcf-ir-request 0))
      (dotimes (_ n) (funcall operation))
      (when marker (pcf-ir-request 1))
      (princ (format "%s\t%d\t%d\t%.9f\n"
                     row size n (float-time (time-subtract (current-time) start)))))))

;;; embark-keymap-parts.el ends here
