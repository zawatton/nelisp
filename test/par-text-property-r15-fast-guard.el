;;; par-text-property-r15-fast-guard.el --- R15 fast-path boundary parity -*- lexical-binding: t; -*-

(defun ptr15-row (name thunk)
  (princ (format "%-30s %S\n" name
                 (condition-case err (funcall thunk)
                   (error (list 'ERR (car err)))))))

(ptr15-row "silent undo disabled" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (setq buffer-undo-list nil)
    (let (inside)
      (with-silent-modifications
        (put-text-property 2 4 'ptr15-p 'silent)
        (setq inside (eq buffer-undo-list t)))
      (list inside (get-text-property 2 'ptr15-p)
            (eq buffer-undo-list t))))))

(ptr15-row "undo enabled and restored" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (setq buffer-undo-list nil)
    (undo-boundary)
    (put-text-property 2 4 'ptr15-p 'undoable)
    (undo-boundary)
    (let ((after (get-text-property 2 'ptr15-p)))
      (let ((inhibit-message t)) (undo 1))
      (list after (get-text-property 2 'ptr15-p))))))

(ptr15-row "hooks present" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (let (events)
      (add-hook 'before-change-functions
                (lambda (beg end) (push (list 'before beg end) events)) nil t)
      (add-hook 'after-change-functions
                (lambda (beg end old) (push (list 'after beg end old) events)) nil t)
      (put-text-property 2 4 'ptr15-p 'hooked)
      (nreverse events)))))

(ptr15-row "hooks inhibited" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (let (events)
      (add-hook 'before-change-functions
                (lambda (&rest args) (push (cons 'before args) events)) nil t)
      (add-hook 'after-change-functions
                (lambda (&rest args) (push (cons 'after args) events)) nil t)
      (let ((inhibit-modification-hooks t))
        (put-text-property 2 4 'ptr15-p 'inhibited))
      (list (nreverse events) (get-text-property 2 'ptr15-p))))))

(ptr15-row "read-only text" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 2 4 'read-only t)
    (let ((blocked (condition-case err
                       (progn (put-text-property 2 3 'ptr15-p 'blocked) 'ok)
                     (error (car err))))
          (allowed (let ((inhibit-read-only t))
                     (put-text-property 2 3 'ptr15-p 'allowed)
                     (get-text-property 2 'ptr15-p))))
      (list blocked allowed (get-text-property 3 'ptr15-p))))))

(ptr15-row "integer and marker positions" (lambda ()
  (with-temp-buffer
    (insert "abcdef")
    (let ((start (copy-marker 2)) (end (copy-marker 5)))
      (put-text-property start end 'ptr15-p 'marker)
      (list (get-text-property 2 'ptr15-p)
            (get-text-property 4 'ptr15-p)
            (get-text-property 5 'ptr15-p)
            (next-single-char-property-change start 'ptr15-p))))))

(ptr15-row "out-of-range positions" (lambda ()
  (with-temp-buffer
    (insert "abc")
    (list (condition-case err (put-text-property 0 2 'ptr15-p 'left)
            (error (car err)))
          (condition-case err (put-text-property 2 5 'ptr15-p 'right)
            (error (car err)))
          (condition-case err (next-single-char-property-change 0 'ptr15-p)
            (error (car err)))))))

(ptr15-row "string properties and change" (lambda ()
  (let ((string (copy-sequence "abcdef")))
    (put-text-property 2 5 'ptr15-p 'string string)
    (list (get-char-property 2 'ptr15-p string)
          (next-single-char-property-change 1 'ptr15-p string)
          (next-single-char-property-change 2 'ptr15-p string)
          (get-text-property 5 'ptr15-p string)))))

(ptr15-row "no-property native reads" (lambda ()
  (with-temp-buffer
    (insert "abcdef")
    (list (get-char-property 3 'ptr15-absent)
          (next-single-char-property-change 2 'ptr15-absent)
          (next-single-char-property-change 2 'ptr15-absent nil 4)))))

(ptr15-row "indirect buffer mutation" (lambda ()
  (let* ((base (generate-new-buffer " *ptr15-base*"))
         (indirect nil))
    (unwind-protect
        (progn
          (with-current-buffer base (insert "abcdef"))
          (setq indirect (make-indirect-buffer base " *ptr15-indirect*"))
          (with-current-buffer indirect
            (put-text-property 2 5 'ptr15-p 'indirect))
          (with-current-buffer base
            (list (get-text-property 2 'ptr15-p)
                  (get-text-property 4 'ptr15-p)
                  (get-text-property 5 'ptr15-p))))
      (when (buffer-live-p indirect) (kill-buffer indirect))
      (kill-buffer base)))))

(ptr15-row "explicit buffer object" (lambda ()
  (let ((buffer (generate-new-buffer " *ptr15-explicit*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer (insert "abcdef"))
          (put-text-property 2 5 'ptr15-p 'explicit buffer)
          (list (get-char-property 2 'ptr15-p buffer)
                (next-single-char-property-change 2 'ptr15-p buffer)))
      (kill-buffer buffer)))))

;;; par-text-property-r15-fast-guard.el ends here
