;;; par-type1-change-hooks.el --- Change hook order and arguments -*- lexical-binding: t; -*-

(defun par-type1-hooks-emit (label value)
  (prin1 (list label value))
  (terpri))

(defun par-type1-hooks-case (failure)
  (let (events)
    (with-temp-buffer
      (insert ";; end")
      (rename-buffer "type1-hook-parity" t)
      (emacs-lisp-mode)
      (let ((noninteractive nil)) (font-lock-mode 1))
      (font-lock-ensure)
      (buffer-enable-undo)
      (setq buffer-undo-list nil)
      (goto-char (point-max))
      (let ((global-before (lambda (beg end) (push (list 'before-global beg end) events)))
            (global-after (lambda (beg end old) (push (list 'after-global beg end old) events)))
            (first (lambda (beg end old)
                     (push (list 'after-edit beg end old) events)
                     (save-excursion (goto-char end) (insert "!"))))
            (second (lambda (beg end old) (push (list 'after-late beg end old) events)))
            (early (lambda (beg end)
                     (push (list 'before-local beg end) events)
                     (when (eq failure 'before) (error "type1 before hook"))))
            (late (lambda (beg end old)
                    (push (list 'after-local beg end old) events)
                    (when (eq failure 'after) (error "type1 after hook"))))
            (default-before (default-value 'before-change-functions))
            (default-after (default-value 'after-change-functions))
            outcome)
        (unwind-protect
            (progn
              (set-default 'before-change-functions (list global-before))
              (set-default 'after-change-functions (list global-after))
              (setq-local before-change-functions
                          (cons early before-change-functions))
              (setq-local after-change-functions
                          (append after-change-functions (list late first second)))
              (setq outcome
                    (condition-case err
                        (let ((last-command-event ?x))
                          (self-insert-command 1)
                          'ok)
                      (error (car (cdr err)))))
              (list outcome (buffer-substring-no-properties (point-min) (point-max))
                    (point) (nreverse events)
                    (null before-change-functions) (null after-change-functions)))
          (set-default 'before-change-functions default-before)
          (set-default 'after-change-functions default-after))))))

(dolist (failure '(nil before after))
  (par-type1-hooks-emit failure (par-type1-hooks-case failure)))
(with-temp-buffer
  (let (seen)
    (insert ";; text")
    (rename-buffer "type1-jit-binding" t)
    (emacs-lisp-mode)
    (let ((noninteractive nil)) (font-lock-mode 1))
    (font-lock-ensure)
    (add-hook 'jit-lock-after-change-extend-region-functions
              (lambda (start end old)
                (push (list start end old (symbol-value 'jit-lock-start)
                            (symbol-value 'jit-lock-end))
                      seen)
                (set 'jit-lock-start 1))
              90 t)
    (let ((last-command-event ?x))
      (self-insert-command 1))
    (par-type1-hooks-emit
     'region-binding
     (list (nreverse seen) (boundp 'jit-lock-start) (boundp 'jit-lock-end)
           (buffer-substring-no-properties (point-min) (point-max))))))

(dolist (kind '(same absent partitioned partitioned-reverse positive other-property))
  (with-temp-buffer
    (insert "text")
    (pcase kind
      ((or 'same 'positive 'other-property)
       (put-text-property 1 5 'fontified nil)
       (put-text-property 1 5 'face 'bold))
      ('partitioned
       (put-text-property 1 3 'fontified nil)
       (put-text-property 3 5 'fontified t))
      ('partitioned-reverse
       (put-text-property 1 3 'fontified t)
       (put-text-property 3 5 'fontified nil)))
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (let ((tick (buffer-modified-tick)))
      (with-silent-modifications
        (put-text-property 1 5
                           (if (eq kind 'other-property) 'face 'fontified)
                           (eq kind 'positive)))
      (par-type1-hooks-emit
       kind
       (list (> (buffer-modified-tick) tick)
             (not (null (plist-member (text-properties-at 4) 'fontified)))
             (get-text-property 4 'fontified) (get-text-property 4 'face)
             buffer-undo-list)))))

(with-temp-buffer
  (insert "text")
  (put-text-property 1 5 'face 'bold)
  (with-silent-modifications (put-text-property 1 5 'fontified nil))
  (par-type1-hooks-emit
   'missing-fontified (not (null (plist-member (text-properties-at 4) 'fontified)))))

(let (all-cleared)
  (dotimes (fontified 4)
    (with-temp-buffer
      (insert "text")
      (dotimes (index 4)
        (put-text-property (1+ index) (+ 2 index) 'face (if (memq index '(0 2)) 'bold 'italic))
        (put-text-property (1+ index) (+ 2 index) 'fontified (= index fontified)))
      (with-silent-modifications (put-text-property 1 5 'fontified nil))
      (push (not (text-property-not-all 1 5 'fontified nil)) all-cleared)))
  (par-type1-hooks-emit 'spanning-runs all-cleared))
