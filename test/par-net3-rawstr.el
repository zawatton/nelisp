;;; par-net3-rawstr.el --- escapes above Unicode in string literals  -*- lexical-binding: t -*-

;;; Commentary:

;; A raw-byte or above-Unicode character written as an escape once made a
;; string whose character count and byte layout disagreed, so `aref' near
;; its end read past it.

;;; Code:

(defun par-net3-rawstr-row (name string)
  (let ((n (length string)))
    (princ (format "%s len=%d bytes=%d mb=%s chars=%S tail=%S\n"
                   name n (string-bytes string) (multibyte-string-p string)
                   (append string nil)
                   (and (> n 0) (substring string (1- n)))))))

(par-net3-rawstr-row "raw-low" "\x3fff80")
(par-net3-rawstr-row "raw-high" "\x3fffff")
(par-net3-rawstr-row "raw-class" "[\x3fff80-\x3fffff]")
(par-net3-rawstr-row "raw-mixed" "é\x3fff80z")
(par-net3-rawstr-row "raw-first" "\x3fff80é")
(par-net3-rawstr-row "five-byte" "a\x200000z")
(par-net3-rawstr-row "five-top" "a\x3fff7fz")
(par-net3-rawstr-row "four-byte" "a\x1fffffz")

;; A long multibyte string: index from the far end after indexing elsewhere.
(let* ((s (concat (make-string 100000 ?é) "[\x3fff80-\x3fffff]"
                  (make-string 100000 ?x) "end"))
       (n (length s)))
  (princ (format "long len=%d last=%c first=%c again=%c sub=%S\n"
                 n (aref s (1- n)) (aref s 0) (aref s (1- n))
                 (substring s (- n 3)))))

;;; par-net3-rawstr.el ends here
