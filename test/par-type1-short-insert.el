;;; par-type1-short-insert.el --- Character insertion edit parity -*- lexical-binding: t; -*-

(setq-default lexical-binding t)

(defun par-type1-short-insert-undo (name character count)
  (with-temp-buffer
    (insert "ab")
    (goto-char 2)
    (buffer-enable-undo)
    (set-buffer-modified-p t)
    (setq buffer-undo-list nil)
    (insert-char character count t)
    (let ((before (list (buffer-string) (point) buffer-undo-list)))
      (undo-boundary)
      (let ((inhibit-message t)) (undo))
      (prin1 (list name before (buffer-string) (point)))
      (terpri))))

(par-type1-short-insert-undo 'ascii ?x 1)
(par-type1-short-insert-undo 'repeat ?x 3)
(par-type1-short-insert-undo 'multibyte ?λ 1)

(with-temp-buffer
  (let ((base (current-buffer)))
    (insert "ab")
    (let ((indirect (make-indirect-buffer base "type1-insert-parity-indirect")))
      (unwind-protect
          (progn
            (with-current-buffer indirect
              (goto-char 2)
              (insert-char ?x 1 t))
            (prin1 (list 'indirect (buffer-string)
                         (with-current-buffer indirect (buffer-string))))
            (terpri))
        (kill-buffer indirect)))))

(with-temp-buffer
  (insert "ab")
  (goto-char 2)
  (let (events)
    (let ((before-change-functions
           (list (lambda (beg end) (push (list 'before beg end) events))))
          (after-change-functions
           (list (lambda (beg end old) (push (list 'after beg end old) events)))))
      (insert-char ?x 1 t))
    (prin1 (list 'hooks (buffer-string) (point) (nreverse events)))
    (terpri)))

(with-temp-buffer
  (insert (propertize "a" 'face 'bold))
  (insert-char ?x 1 t)
  (prin1 (list 'inherit (buffer-string) (get-text-property 2 'face)))
  (terpri))

(with-temp-buffer
  (buffer-disable-undo)
  (insert-char ?x 1)
  (prin1 (list 'undo-disabled (buffer-string) (point) buffer-undo-list))
  (terpri))

(with-temp-buffer
  (setq buffer-read-only t)
  (prin1 (list 'read-only
               (condition-case err (insert-char ?x 1) (error (car err)))
               (buffer-string) (point)))
  (terpri))

(with-temp-buffer
  (insert "ab")
  (narrow-to-region 2 3)
  (goto-char 2)
  (setq buffer-read-only t)
  (let ((inhibit-read-only t)) (insert-char ?x 1))
  (prin1 (list 'narrowed (buffer-string) (point) (point-min) (point-max)))
  (terpri))

(with-temp-buffer
  (buffer-enable-undo)
  (insert "a")
  (undo-boundary)
  (insert-char ?x 1)
  (insert-char ?y 1)
  (prin1 (list 'coalesced (buffer-string) (point) (car buffer-undo-list)))
  (terpri))

(with-temp-buffer
  (let ((observed nil)
        (call (byte-compile (lambda () (insert-char ?x 1)))))
    (let ((around (lambda (next character count &optional inherit)
                    (setq observed (list character count inherit))
                    (funcall next character count inherit))))
      (advice-add 'insert-char :around around)
      (unwind-protect (funcall call)
        (advice-remove 'insert-char around)))
    (prin1 (list 'advice observed (buffer-string) (point)))
    (terpri)))
