;;; regexp-buffer-entry.el --- Buffer entry and compile miss timings -*- lexical-binding: t; -*-
;; Set REGEXP_ENTRY_ROW to fixed, jump, edit, char-after, cold, full, org-cycle, or moving-edit.
;; REGEXP_ENTRY_CHECK prints match counts instead of microseconds per call.
(let* ((row (getenv "REGEXP_ENTRY_ROW"))
       (cold (member row '("cold" "full")))
       (cycle (equal row "org-cycle"))
       (stationary-edit (equal row "edit"))
       (moving-edit (equal row "moving-edit"))
       (char-row (equal row "char-after"))
       (jump (or char-row moving-edit (member row '("jump" "edit"))))
       (edit (or stationary-edit moving-edit))
       (count (if cold 150 (if edit 300 1000)))
       (patterns
        (when (or cold cycle)
          (vconcat
           (mapcar (lambda (number)
                     (format "\\(?:a[0-9]\\|item-%d\\)\\(?::[[:digit:]]+\\)?" number))
                   (number-sequence 0 (if cycle 49 (1- count)))))))
       (hits 0) (edit-position 162500) misses start)
  (when cycle (require 'org))
  (with-temp-buffer
    (unless cold
      (insert "a" (make-string 324999 ?日))
      (when cycle (org-mode))
      (goto-char (point-min)))
    (when (equal row "full")
      (dotimes (i 1024)
        (let ((pattern (format "warm-%d\\'" i)))
          (if (fboundp 'nlre--compiled-pattern)
              (nlre--compiled-pattern pattern)
            (string-match pattern "")))))
    (when cycle
      (dotimes (i (length patterns)) (looking-at (aref patterns i))))
    (when (and cycle (boundp 'nlre--compiled-cache-misses))
      (setq misses nlre--compiled-cache-misses))
    (setq start (current-time))
    (dotimes (i count)
      (when stationary-edit
        (goto-char edit-position)
        (insert "x")
        (setq edit-position (point)))
      (when jump
        (goto-char (if (= (% i 2) 0) (point-min) (point-max))))
      (when moving-edit (insert "x"))
      (when (cond (cold (string-match (aref patterns i) "a9"))
                  (cycle (looking-at (aref patterns (% i 50))))
                  (char-row (char-after))
                  (t (looking-at "a")))
        (setq hits (1+ hits)))))
  (prin1 (if (getenv "REGEXP_ENTRY_CHECK") hits
           (/ (* 1000000 (float-time (time-subtract (current-time) start))) count)))
  (terpri)
  (when (and misses (getenv "REGEXP_ENTRY_CACHE_CHECK"))
    (prin1 (list 'warm-compile-misses (- nlre--compiled-cache-misses misses)))
    (terpri)))
