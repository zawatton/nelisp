;;; nelisp-symbol-hash-standalone.el --- the symbol hash is a function of the name -*- lexical-binding: t; -*-
;; GNU has no counterpart: its symbol hash is the object's address.  Here the
;; hash of every interned symbol is the FNV-1a hash of its name, so it does not
;; depend on where the name sits in the intern arena.  Prints PASS or FAIL.
(defun nelisp-sh--fnv (name)
  (let ((h 2166136261) (bytes (encode-coding-string name 'utf-8)) (i 0))
    (while (< i (length bytes))
      (setq h (logand (* (logxor h (aref bytes i)) 16777619) 4294967295))
      (setq i (1+ i)))
    (logand h 1073741823)))

(let ((n 0) (bad nil))
  (dolist (name (list "" "a" "abcdefg" "abcdefgh" "abcdefghi"
                      "nelisp-sh-0123456789012345678901234567"
                      "nelisp-sh-日本語のシンボル" "nelisp-sh-é" "car" "if"))
    (intern name))
  (mapatoms (lambda (s)
              (unless (memq s '(nil t))
                (setq n (1+ n))
                (unless (= (sxhash-eq s) (nelisp-sh--fnv (symbol-name s)))
                  (push s bad)))))
  (princ (format "%s symbols=%d mismatches=%d %S\n" (if bad "FAIL" "PASS") n (length bad)
                 (let ((r (nreverse bad))) (when (> (length r) 5) (setcdr (nthcdr 4 r) nil)) r))))
