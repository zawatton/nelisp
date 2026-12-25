;;; par-overlay-iterator-r15.el --- R15 interval-tree intersection parity -*- lexical-binding: t; -*-

(defun poir15-ids (overlays)
  (sort (mapcar (lambda (overlay) (overlay-get overlay 'poir15-id)) overlays)
        (lambda (a b) (string< (symbol-name a) (symbol-name b)))))

(with-temp-buffer
  (insert "abcdefgh")
  (let ((specs '((a 1 4) (b 2 2) (c 3 6) (d 6 8) (e 8 8)))
        overlays)
    (dolist (spec specs)
      (let ((overlay (make-overlay (nth 1 spec) (nth 2 spec))))
        (overlay-put overlay 'poir15-id (car spec))
        (push overlay overlays)))
    (setq overlays (nreverse overlays))
    (princ
     (format "OVERLAYS %S\n"
             (mapcar (lambda (range)
                       (cons range
                             (poir15-ids (overlays-in (car range) (cadr range)))))
                     '((1 2) (2 3) (3 4) (4 6) (6 8) (8 9) (1 9)))))
    (princ
     (format "PROPERTIES %S\n"
             (mapcar (lambda (position)
                       (cons position (get-char-property position 'poir15-id)))
                     '(1 2 3 4 5 6 7 8))))))

;;; par-overlay-iterator-r15.el ends here
