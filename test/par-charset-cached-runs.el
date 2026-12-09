;;; par-charset-cached-runs.el --- Charset ranges across collections -*- lexical-binding: t; -*-

(define-charset 'par-charset-run-wide "Test two characters with the same code."
  :code-space [0 255]
  :map [1 #x101 1 #x102 2 #x103 4 #x201])

(defun par-charset-cached-runs-snapshot ()
  (dolist (row '((ascii) (iso-8859-1) (unicode 161 172)
                 (japanese-jisx0208) (japanese-jisx0208 #x2421 #x2453)
                 (japanese-jisx0208 #x3022 #x3128)
                 (japanese-jisx0212 #x3022 #x3128)
                 (big5) (big5 #xa440 #xa453)
                 (gb2312 #x3022 #x3128) (windows-1252 #x75 #x93)
                 (cp932 #x8140 #x8199)
                 (par-charset-run-wide) (par-charset-run-wide 1 2)))
    (condition-case data
        (let ((arg (list (car row))) (ranges nil)
              (previous nil) (reused t) (same-arg t))
          (map-charset-chars
           (lambda (range actual-arg)
             (when (and (eq (car row) 'par-charset-run-wide) (null previous))
               (garbage-collect))
             (setq reused (and reused (or (null previous) (eq previous range)))
                   previous range
                   same-arg (and same-arg (eq arg actual-arg)))
             (push (cons (car range) (cdr range)) ranges))
           (car row) arg (nth 1 row) (nth 2 row))
          (prin1 (list row (length ranges) reused same-arg
                       (secure-hash 'sha256 (prin1-to-string (nreverse ranges)))))
          (terpri))
      (error (prin1 (list row data)) (terpri)))))

(par-charset-cached-runs-snapshot)
(garbage-collect)
(garbage-collect)
(par-charset-cached-runs-snapshot)

;;; par-charset-cached-runs.el ends here
