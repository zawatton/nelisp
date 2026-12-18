;;; search-bytes-reference.el --- Scalar byte-search reference -*- lexical-binding: t; -*-
(defun nelisp-search-bytes-reference (haystack needle start)
  "Return the first byte index of NEEDLE in unibyte HAYSTACK from START.
This scalar reference avoids substring copies and is independent of the
native text scanner used by m5_string_search_bytes. Inputs have valid bounds."
  (let ((i start) (n (length needle)) (end (- (length haystack) (length needle)))
        result)
    (while (and (not result) (<= i end))
      (let ((j 0))
        (while (and (< j n) (= (aref haystack (+ i j)) (aref needle j)))
          (setq j (1+ j)))
        (when (= j n) (setq result i)))
      (setq i (1+ i)))
    result))
(defun nelisp-search-byte-reference (haystack byte start end)
  "Reference nl_gb_fscan on a contiguous unibyte string, END inclusive."
  (let ((i start))
    (while (and (<= i end) (/= (aref haystack i) byte))
      (setq i (1+ i)))
    (if (<= i end) i -1)))
(defun nelisp-search-chars-reference (needle haystack start)
  "Scalar character-indexed reference for the native string search wrapper."
  (let ((i start) (n (length needle))
        (end (- (length haystack) (length needle))) result)
    (while (and (not result) (<= i end))
      (let ((j 0))
        (while (and (< j n) (= (aref haystack (+ i j)) (aref needle j)))
          (setq j (1+ j)))
        (when (= j n) (setq result i)))
      (setq i (1+ i)))
    result))
(provide 'nelisp-search-bytes-reference)
