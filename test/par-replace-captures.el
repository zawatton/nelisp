;;; par-replace-captures.el --- replacement case, point, mark and captures -*- lexical-binding: t; -*-

(dolist (match '("ABC DEF" "Abc Def" "abc def"))
  (dolist (subexp '(nil 2))
    (with-temp-buffer
      (insert "<<" match ">>")
      (goto-char (point-min))
      (re-search-forward "\\([[:alpha:]]+\\) \\([[:alpha:]]+\\)")
      (set-mark (match-end 0))
      (goto-char 2)
      (replace-match "\\2-long-\\1" nil nil nil subexp)
      (prin1 (list (buffer-string) (point) (mark)
                   (mapcar (lambda (n) (cons (match-beginning n) (match-end n)))
                           '(0 1 2))))
      (terpri))))

(with-temp-buffer
  (insert "aa foo zz")
  (search-backward "foo")
  (goto-char 2)
  (let* ((overlay (make-overlay 4 7))
         (events nil)
         (before-change-functions
          (list (lambda (beg end)
                  (push (list 'before beg end (point) (match-end 0)) events))))
         (after-change-functions
          (list (lambda (beg end old)
                  (push (list 'after beg end old (point) (match-end 0)) events)))))
    (replace-match "longer" t t)
    (prin1 (list (nreverse events) (point) (overlay-start overlay) (overlay-end overlay)))
    (terpri)))

(with-temp-buffer
  (insert "a foo b")
  (goto-char (point-min))
  (search-forward "foo")
  (let ((events nil)
        (before-change-functions
         (list (lambda (&rest _)
                 (save-excursion (goto-char (point-min)) (insert "x "))))))
    (let ((after-change-functions
           (list (lambda (&rest args) (push args events)))))
      (replace-match "long" t t))
    (prin1 (list (buffer-string) (point) (match-beginning 0) (match-end 0) events))
    (terpri)))

(with-temp-buffer
  (insert "<AB CD>")
  (goto-char (point-min))
  (re-search-forward "\\(..\\) \\(..\\)")
  (put-text-property 2 4 'original t)
  (set-mark (match-end 0))
  (let ((events nil))
    (let ((before-change-functions
           (list (lambda (beg end)
                   (push (list 'before beg end (point) (match-end 0)) events))))
          (after-change-functions
           (list (lambda (beg end old)
                   (push (list 'after beg end old (point) (match-end 0)) events)))))
      (replace-match (propertize "\\&-ß-\\1" 'replacement t) nil nil nil 2))
    (prin1 (list (buffer-string) (point) (mark) (butlast (match-data t))
                 (nreverse events)))
    (terpri)))
