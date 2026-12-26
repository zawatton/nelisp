;;; par-set-buffer-multibyte-moves.el --- positions, properties and undo  -*- lexical-binding: t; coding: utf-8 -*-

(defun par-sbm-p (x) (princ (format "%S\n" x)))
(defun par-sbm-state (ovs markers)
  (list (point) (append (buffer-string) nil)
        (mapcar (lambda (o) (list (overlay-start o) (overlay-end o))) ovs)
        (mapcar #'marker-position markers)
        (let ((p (point-min)) r)
          (while (< p (point-max))
            (let ((n (next-property-change p nil (point-max))))
              (push (list p n (text-properties-at p)) r)
              (setq p n)))
          (nreverse r))
        (buffer-modified-p) enable-multibyte-characters buffer-undo-list))

(dolist (text '("ääää" "aäb\u3042c\U0001f600d" "abcd" "\303\244x\200\377ä" "ä\303x"))
  (dolist (flags '((nil t) (nil to) (nil t nil to)))
    (dolist (pt '(1 2 3 4))
      (with-temp-buffer
        (insert text)
        (buffer-enable-undo)
        (set-buffer-modified-p nil)
        (let (ovs markers)
          (dotimes (i (1+ (length text)))
            (push (copy-marker (1+ i) (= 0 (% i 2))) markers)
            (push (make-overlay (1+ i) (min (point-max) (+ i 2)) nil t nil) ovs)
            (push (make-overlay (1+ i) (1+ i)) ovs))
          (put-text-property 2 3 'a 1)
          (put-text-property 3 (point-max) 'b 2)
          (set-buffer-modified-p nil)
          (setq buffer-undo-list nil)
          (goto-char pt)
          (par-sbm-p (list text flags pt))
          (dolist (f flags)
            (par-sbm-p (set-buffer-multibyte f))
            (par-sbm-p (par-sbm-state ovs markers))))))))

;; Positions inside a character go to its end.
(with-temp-buffer
  (insert "ä\u3042b\200ä")
  (set-buffer-multibyte nil)
  (let ((ovs nil) (markers nil) (n (point-max)))
    (dotimes (i n)
      (push (copy-marker (1+ i)) markers)
      (dotimes (j (- n i)) (push (make-overlay (1+ i) (+ 1 i j)) ovs)))
    (goto-char 4)
    (set-buffer-multibyte t)
    (par-sbm-p (list (par-sbm-state ovs markers)))))

(with-temp-buffer
  (insert "xäy")
  (let ((ind (make-indirect-buffer (current-buffer) " *par-sbm*")))
    (with-current-buffer ind
      (par-sbm-p (condition-case e (set-buffer-multibyte nil) (error e)))
      (par-sbm-p (condition-case e (set-buffer-multibyte t) (error e))))
    (kill-buffer ind)))

(with-temp-buffer
  (insert "xäy")
  (setq buffer-undo-list t)
  (set-buffer-multibyte nil)
  (par-sbm-p buffer-undo-list)
  (set-buffer-multibyte t)
  (narrow-to-region 1 2)
  (par-sbm-p (condition-case e (set-buffer-multibyte nil) (error e)))
  (par-sbm-p enable-multibyte-characters))

(with-temp-buffer
  (buffer-enable-undo)
  (insert "This") (undo-boundary)
  (erase-buffer) (undo-boundary)
  (insert "Thät") (undo-boundary)
  (set-buffer-multibyte nil) (undo-boundary)
  (undo)
  (par-sbm-p (list (buffer-string) buffer-undo-list))
  (undo-more 2)
  (par-sbm-p (buffer-string)))

;;; par-set-buffer-multibyte-moves.el ends here
