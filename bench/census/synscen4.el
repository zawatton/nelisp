;;; synscen4.el --- census driver, never loaded by product -*- lexical-binding: t; -*-

;; Generate stable inputs once with GNU:
;; SYN4_GENERATE=1 SYN4_DIR=.lane-tmp/syn4 emacs-31.1 -Q --batch -l this-file
;; Then load and call (syn4-run) outside `load', with SYN4_ROW=uc|in,
;; SYN4_N=0|1, SYN4_DIR and optionally SYN4_PROBE=1. Probe wrappers are
;; deliberately absent from Callgrind runs.
(require 'newcomment)
(defvar syn4-dir (getenv "SYN4_DIR"))
(defvar syn4-row (getenv "SYN4_ROW"))
(defvar syn4-active nil)
(defvar syn4-context 'other)
(defvar syn4-counts (make-hash-table :test 'equal))
(defvar syn4-min-bytes nil)
(defvar syn4-max-bytes 0)
(defvar syn4-edits 0)
(defvar syn4-materialized-edits (make-hash-table :test 'eql))
(defun syn4-add (key amount)
  (puthash key (+ amount (gethash key syn4-counts 0)) syn4-counts))

(defun syn4-generate ()
  (make-directory syn4-dir t)
  (dolist (row '("uc" "in"))
    (with-temp-buffer
      (insert-file-contents "vendor/emacs-lisp/subr.el")
      (goto-char 1)
      (forward-line 3000)
      (let ((end (point)))
        (emacs-lisp-mode)
        (if (equal row "uc")
            (comment-region 1 end)
          (save-restriction
            (narrow-to-region 1 end)
            (goto-char 1)
            (while (re-search-forward "^[ \t]+" nil t)
              (replace-match ""))))
        (goto-char 1) (forward-line 3000)
        (write-region 1 (point-max) (concat syn4-dir "/" row ".input") nil 'silent)
        (if (equal row "uc") (uncomment-region 1 (point))
          (narrow-to-region 1 (point))
          (indent-region 1 (point-max)))
        (widen)
        (write-region 1 (point-max) (concat syn4-dir "/" row ".expected") nil 'silent)))))

(defun syn4-probes ()
  ;; Symbol replacement invalidates prepared direct call guards. Counts are
  ;; diagnostic only; native fast-leaf decline counts/cost come from Callgrind.
  (fset 'syn4-original-buffer-string (symbol-function 'nelisp-buffer-string))
  (fset 'nelisp-buffer-string
        (lambda (&optional buffer)
          (let* ((b (or buffer (current-buffer)))
                 (memo (nelisp-buffer-tcache b))
                 (hit (and memo (= (car memo) (nelisp-buffer-tick b))))
                 (text (syn4-original-buffer-string b)))
            (when syn4-active
              (syn4-add (list 'snapshot syn4-context (if hit 'hit 'miss)) 1)
              (unless hit
                (syn4-add 'copied-bytes (string-bytes text))
                (setq syn4-min-bytes (min (or syn4-min-bytes (string-bytes text)) (string-bytes text))
                      syn4-max-bytes (max syn4-max-bytes (string-bytes text)))
                (puthash syn4-edits (1+ (gethash syn4-edits syn4-materialized-edits 0)) syn4-materialized-edits)
                (syn4-add 'materializations 1)))
            text)))
  (fset 'syn4-original-nat-text (symbol-function 'nlre--nat-buffer-text))
  (fset 'nlre--nat-buffer-text
        (lambda (b &optional eager)
          (let* ((syn4-context 'regexp)
                 (memo (aref b 15))
                 (hit (and memo (= (car memo) (aref b 11))))
                 (text (syn4-original-nat-text b eager)))
            (when syn4-active
              (syn4-add (list 'nat-text (if hit 'hit (if text 'materialize 'defer))) 1))
            text)))
  (fset 'syn4-original-skip (symbol-function 'emacs-syntax-table--skip-syntaxes))
  (fset 'emacs-syntax-table--skip-syntaxes
        (lambda (&rest args)
          (let ((syn4-context 'skip-syntax))
            (apply #'syn4-original-skip args))))
  (fset 'syn4-original-delete (symbol-function 'nelisp-delete-region))
  (fset 'nelisp-delete-region
        (lambda (&rest args)
          (when syn4-active (syn4-add 'slow-deletes 1))
          (apply #'syn4-original-delete args)))
  (fset 'syn4-original-reference-delete (symbol-function 'nelisp--delete-region-reference))
  (fset 'nelisp--delete-region-reference
        (lambda (start end)
          (let ((started nil))
          (when syn4-active
            (syn4-add 'declined-deletes 1)
            (when (/= start end) (setq syn4-edits (1+ syn4-edits)))
            (when (or (markerp start) (markerp end)) (syn4-add 'delete-marker-args 1))
            (let ((markers (nelisp-buffer-markers (current-buffer)))
                  (position (min start end))
                  (affected nil))
              (when markers
                (maphash (lambda (marker _)
                           (let ((p (marker-position marker)))
                             (when (and p (>= p position)) (setq affected t)))) markers))
              (when affected (syn4-add 'delete-affected-marker 1))))
          (setq started (and syn4-active (float-time)))
          (let ((syn4-context 'delete)) (syn4-original-reference-delete start end))
          (when started (syn4-add 'delete-diagnostic-ns (round (* 1e9 (- (float-time) started)))))))))

(defun syn4-run ()
  (let ((n (string-to-number (or (getenv "SYN4_N") "1")))
        (inhibit-message t))
    (when (getenv "SYN4_PROBE") (syn4-probes))
    (with-temp-buffer
      (insert-file-contents (concat syn4-dir "/" syn4-row ".input"))
      (when (getenv "SYN4_PADDING")
        (goto-char (point-max))
        (insert (make-string (string-to-number (getenv "SYN4_PADDING")) ?x)))
      (emacs-lisp-mode)
      ;; Do identical oracle setup in active and control processes.
      (let ((expected (with-temp-buffer
                        (insert-file-contents (concat syn4-dir "/" syn4-row ".expected"))
                        (md5 (current-buffer))))
            (original (md5 (current-buffer))))
      (goto-char 1) (forward-line (string-to-number (or (getenv "SYN4_LINES") "3000")))
      (let ((end (point)))
      (unless (equal syn4-row "uc") (narrow-to-region 1 end))
      (let ((start (float-time)) (syn4-active t))
        (dotimes (_ n)
          (if (equal syn4-row "uc") (uncomment-region 1 end)
            (indent-region 1 (point-max))))
        (princ (format "SYN4-TIME %.9f\n" (- (float-time) start))))
      (widen)
      (let ((actual (md5 (current-buffer))))
        (unless (or (getenv "SYN4_LINES") (getenv "SYN4_PADDING")
                    (equal actual (if (> n 0) expected original)))
          (error "synscen4 GNU text mismatch"))
        (princ (format "SYN4-CHECK %s %d %d %s\n" syn4-row n (buffer-size) actual))))))
    (maphash (lambda (key value) (princ (format "SYN4-COUNT %S %d\n" key value))) syn4-counts)
    (when syn4-min-bytes (princ (format "SYN4-SPAN %d %d\n" syn4-min-bytes syn4-max-bytes)))
    (when (getenv "SYN4_PROBE")
      (let ((distribution (make-hash-table :test 'eql)))
        (dotimes (i (1+ syn4-edits))
          (let ((copies (gethash i syn4-materialized-edits 0)))
            (puthash copies (1+ (gethash copies distribution 0)) distribution)))
        (maphash (lambda (copies edits) (princ (format "SYN4-EDIT-COPIES %d %d\n" copies edits))) distribution)))
    (princ "SYN4-COMPLETE\n")))

(when (getenv "SYN4_GENERATE") (syn4-generate))
