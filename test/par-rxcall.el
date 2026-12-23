;;; par-rxcall.el --- Native regexp entry points -*- lexical-binding: t; -*-

(require 'cl-lib)

(defun rxcall-match-data ()
  (mapcar (lambda (value)
            (cond ((bufferp value) 'buffer)
                  ((markerp value) (list 'marker (marker-position value)))
                  (t value)))
          (match-data)))

(defun rxcall-observe (label operation)
  (let ((answer (condition-case err
                    (funcall operation)
                  (error err))))
    (prin1 (list label answer (point) (rxcall-match-data)))
    (terpri)))

(with-temp-buffer
  (insert "abc ABC")
  (let ((regexp (copy-sequence "a.c"))
        (case-fold-search nil))
    (goto-char 1)
    (looking-at regexp)
    (rxcall-observe 'looking-at-warm (lambda () (looking-at regexp)))
    (aset regexp 0 ?z)
    (rxcall-observe 'looking-at-edited (lambda () (looking-at regexp)))
    (aset regexp 0 ?a)
    (goto-char 5)
    (let ((case-fold-search t))
      (looking-at regexp)
      (rxcall-observe 'looking-at-folded (lambda () (looking-at regexp))))
    (rxcall-observe 'looking-at-unfolded (lambda () (looking-at regexp)))))

(defun rxcall-looking-at-two (first second)
  (list (looking-at first t) (looking-at second t)))

(byte-compile 'rxcall-looking-at-two)

(with-temp-buffer
  (insert "abc")
  (goto-char (point-min))
  (set-match-data nil)
  (let ((case-fold-search nil)
        (first (copy-sequence "a.c"))
        (second (copy-sequence "z.c")))
    (rxcall-looking-at-two first second)
    (rxcall-observe 'looking-at-other-regexp
                    (lambda () (rxcall-looking-at-two first second)))))

(dolist (mutation '(aset fillarray store-substring clear-string))
  (with-temp-buffer
    (insert "abc")
    (goto-char (point-min))
    (let* ((regexp (copy-sequence "a.c"))
           (case-fold-search nil)
           (before (looking-at regexp t))
           (ok (condition-case nil
                   (progn
                     (pcase mutation
                       ('aset (aset regexp 0 ?z))
                       ('fillarray (fillarray regexp ?z))
                       ('store-substring (store-substring regexp 0 "z"))
                       ('clear-string (clear-string regexp)))
                     t)
                 (void-function nil))))
      (prin1 (list mutation before ok (looking-at regexp t)))
      (terpri))))
