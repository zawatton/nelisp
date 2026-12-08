;;; -*- lexical-binding: t; -*-

(defun par-coding-region-edit (function text point)
  (with-temp-buffer
    (insert text)
    (put-text-property 1 2 'par-property t)
    (goto-char point)
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (let* ((events nil)
           (before-change-functions
            (list (lambda (beg end)
                    (push (list 'before beg end (point)) events))))
           (after-change-functions
            (list (lambda (beg end old-length)
                    (push (list 'after beg end old-length (point))
                          events))))
           (length (funcall function (point-min) (point-max) 'utf-8)))
      (list function length (point) (get-text-property 1 'par-property)
            (reverse events) buffer-undo-list))))

(dolist (function '(decode-coding-region encode-coding-region))
  (prin1 (par-coding-region-edit function "abc" 4))
  (terpri)
  (prin1 (par-coding-region-edit function "abc" 2))
  (terpri))

(with-temp-buffer
  (insert "abcdefghijklmnopqrstuvwxyz")
  (goto-char 7)
  (set-buffer-modified-p nil)
  (let ((tick (buffer-chars-modified-tick))
        (length (decode-coding-region 2 27 'utf-8)))
    (prin1 (list 'quiet length (point) (buffer-string) (buffer-modified-p)
                 (- (buffer-chars-modified-tick) tick))))
  (terpri))

(with-temp-buffer
  (insert "abcd")
  (let ((front (copy-marker 2 t))
        (back (copy-marker 4))
        (interior (copy-marker 3)))
    (decode-coding-region 2 4 'utf-8)
    (prin1 (list 'markers (marker-position front) (marker-position back)
                 (marker-position interior))))
  (terpri))

(dolist (function '(decode-coding-region encode-coding-region))
  (with-temp-buffer
    (buffer-enable-undo)
    (let* ((events nil)
           (first-change-hook (list (lambda () (push (point) events))))
           (tick (buffer-chars-modified-tick))
           (length (funcall function 1 1 'utf-8)))
      (prin1 (list 'empty function length events buffer-undo-list
                   (buffer-modified-p) (- (buffer-chars-modified-tick) tick))))
    (terpri)))

(dolist (function '(decode-coding-region encode-coding-region))
  (with-temp-buffer
    (insert "0abc9")
    (goto-char 4)
    (let ((before-change-functions
           (list (lambda (_beg _end) (subst-char-in-region 2 5 ?a ?x)))))
      (funcall function 2 5 'utf-8)
      (prin1 (list 'hook-edits function (point) (buffer-string))))
    (terpri)))

(with-temp-buffer
  (insert "abc")
  (let ((overlay (make-overlay 1 4))
        (inhibit-modification-hooks t))
    (decode-coding-region 1 4 'utf-8)
    (prin1 (list 'inhibited-overlay (overlay-start overlay) (overlay-end overlay)))
    (terpri)))
