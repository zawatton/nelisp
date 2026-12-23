;;; hashsort1-run.el --- Run the hash and sort census -*- lexical-binding: t; -*-

;; From the repository root, under ulimit -v 8388608:
;; emacs-31.1 -Q --batch -f batch-byte-compile bench/census/hashsort1.el
;; HASHSORT_CASE=headline emacs-31.1 -Q --batch -l bench/census/hashsort1-run.el
;; NeLisp: load this file after nemacs-runtime-dump-reinit, from the repo root.
;; HASHSORT_CASE=sort runs all sort combinations. HASHSORT_CASE=hash runs
;; the hash matrix. Each timing is milliseconds for the best of three runs.
;; To profile on NeLisp, load hashsort1.elc and sort in PCF_SETUP, then use
;; this file with HASHSORT_CASE=profile in PCF_INTERVALS for the Callgrind
;; windows in tools/ai/word-heap-frames-ir-probe.el.

(require 'sort)
(unless (fboundp 'hashsort1-hash-round)
  (load (expand-file-name "hashsort1.elc" (file-name-directory load-file-name))
        nil t t))

(let ((which (getenv "HASHSORT_CASE")))
  (cond
   ((equal which "headline")
    (hashsort1-time "hash-pair" #'hashsort1-hash-round 'eql 'fixnum 'pair 10000)
    (hashsort1-time "sort-numbers" #'hashsort1-sort-round 10000 'fixnum nil)
    (hashsort1-time "sort-lines" #'hashsort1-lines-round 1000))
   ((equal which "sort")
    (dolist (kind '(fixnum strings lambda key))
      (dolist (shape '(list vector))
        (hashsort1-time (format "%s-%s" kind shape)
                        #'hashsort1-sort-round 10000 kind (eq shape 'vector))))
    (hashsort1-time "sort-lines" #'hashsort1-lines-round 1000))
   ((equal which "profile")
    (let ((hashsort1-instructions t))
      (dolist (test '(eq eql equal))
        (dolist (kind '(fixnum symbol short long list))
          (dolist (op '(put get rem grow map weak))
            (princ (format "PROFILE %s-%s-%s\n" test kind op))
            (hashsort1-hash-round test kind op 10000))))
      (dolist (kind '(fixnum strings lambda key))
        (dolist (shape '(list vector))
          (princ (format "PROFILE %s-%s\n" kind shape))
          (hashsort1-sort-round 10000 kind (eq shape 'vector))))
      (princ "PROFILE sort-lines\n")
      (hashsort1-lines-round 1000)))
   (t
    (dolist (test '(eq eql equal))
      (dolist (kind '(fixnum symbol short long list))
        (dolist (op '(put get rem grow map weak))
          (hashsort1-time (format "%s-%s-%s" test kind op)
                          #'hashsort1-hash-round test kind op 10000)))))))
(princ "HASHSORT-COMPLETE\n")
