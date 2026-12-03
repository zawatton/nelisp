;;; par-text-property-direct.el --- mutation entry points -*- lexical-binding: t; -*-

(require 'nadvice)

(dolist (name '(put-text-property add-text-properties remove-text-properties
                set-text-properties remove-list-of-text-properties))
  (let ((advised nil))
    (advice-mapc (lambda (_function _props) (setq advised t)) name)
    (prin1 (list name advised))
    (terpri)))

(with-temp-buffer
  (insert "abcdef")
  (put-text-property 2 4 'face 'bold)
  (let ((before-change-functions (list (lambda (_a _b) (delete-region 3 7)))))
    (prin1 (condition-case err (put-text-property 2 6 'face 'italic)
             (error (car err)))))
  (terpri)
  (prin1 (list (buffer-string) (point-max) (get-text-property 2 'face)))
  (terpri))

(with-temp-buffer
  (insert "abcdef")
  (put-text-property 2 4 'face 'bold)
  (put-text-property 4 7 'face 'italic)
  (let ((overlay (make-overlay 3 6)))
    (overlay-put overlay 'face 'bold)
    (dolist (bounds '((1 7) (2 6)))
      (save-restriction
        (narrow-to-region (car bounds) (cadr bounds))
        (let ((pos (point-min)))
          (while (<= pos (point-max))
            (prin1 (list pos
                         (next-single-char-property-change pos 'face nil 5)
                         (previous-single-char-property-change pos 'face nil 3)))
            (terpri)
            (setq pos (1+ pos))))))
    (move-overlay overlay 3 3)
    (prin1 (list (next-single-char-property-change 2 'face)
                 (previous-single-char-property-change 6 'face)))
    (terpri)))

(with-temp-buffer
  (insert "abcdef")
  (let ((tick (buffer-modified-tick))
        (chars (buffer-chars-modified-tick)))
    (delete-region 2 5)
    (prin1 (list (buffer-string) (- (buffer-modified-tick) tick)
                 (- (buffer-chars-modified-tick) chars)))
    (terpri)))

(with-temp-buffer
  (insert (make-string 128 ?a))
  (put-text-property 1 110 'tag 'constant)
  (let ((pos 1))
    (while (< pos 129)
      (put-text-property pos (1+ pos) 'face (if (zerop (% pos 2)) 'bold 'italic))
      (setq pos (1+ pos))))
  (prin1 (list (next-property-change 1)
               (next-single-property-change 1 'tag)
               (next-single-property-change 1 'tag nil 90)
               (next-single-char-property-change 1 'tag)))
  (terpri))
