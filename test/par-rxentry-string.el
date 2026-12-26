;;; -*- lexical-binding: t -*-
;; A compiled caller matches strings again and again; what its pattern was
;; compiled under changes in between: the pattern's own text, the fold
;; setting, a buffer-local fold setting and the case table.
(with-temp-buffer
  (let* ((case-fold-search nil)
         (first (copy-sequence "b\\(c+\\)d")) (second (copy-sequence "b\\(c+\\)e"))
         (text "xxabccdyy") (other "xxabcceyy") (out nil)
         (named (byte-compile '(lambda (re str) (string-match re str))))
         (indirect (byte-compile '(lambda (entry re str) (funcall entry re str)))))
    (push (list 'first (funcall named first text) (match-data t)) out)
    (dotimes (_ 5)
      (push (list 'turn (funcall named second other) (match-data t) (funcall named first text)) out))
    (push (list 'copy (funcall indirect #'string-match (copy-sequence first) text) (match-data t)) out)
    (aset first 0 ?x)
    (push (list 'aset (funcall named first text)) out)
    (aset first 0 ?b)
    (push (list 'aset-back (funcall named first text) (match-data t)) out)
    (push (list 'p (funcall indirect #'string-match-p second other)
                (funcall indirect #'string-match-p second text) (match-data t)) out)
    (let ((case-fold-search t))
      (push (list 'fold (funcall named second "XXABCCEYY") (funcall named second "XXABCCEYY")) out)
      (with-temp-buffer
        (setq-local case-fold-search nil)
        (push (list 'local (funcall named second "XXABCCEYY")) out))
      (push (list 'fold-again (funcall named second "XXABCCEYY")) out)
      (let ((regexp (copy-sequence "q+")) (table (copy-case-table (standard-case-table))))
        (push (list 'case (funcall named regexp "XX")) out)
        (set-case-syntax-pair ?X ?q table)
        (set-case-table table)
        (push (list 'new-case (funcall named regexp "XX") (match-data t)) out)
        (set-case-table (standard-case-table))
        (push (list 'old-case (funcall named regexp "XX")) out)))
    (dolist (row (nreverse out)) (princ (format "%S\n" row)))))
