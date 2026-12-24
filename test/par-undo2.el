;;; par-undo2.el --- Undo recording through ordinary edits -*- lexical-binding: t; -*-

(defun undo2-test-edit (state)
  (with-temp-buffer
    (insert "abcd")
    (goto-char 3)
    (buffer-enable-undo)
    (set-buffer-modified-p t)
    (pcase state
      ('disabled (buffer-disable-undo))
      ('first-change (set-buffer-modified-p nil))
      ('boundary (insert "x") (undo-boundary))
      ('boundary-point (insert "x") (undo-boundary) (goto-char 2))
      ('adjacent (insert "x"))
      ('nonadjacent (insert "x") (goto-char 2))
      ('properties (let ((buffer-undo-list t))
                     (put-text-property 2 4 'face 'bold)))
      ('read-only (setq buffer-read-only t))
      ('before-error
       (add-hook 'before-change-functions (lambda (&rest _) (error "before")) nil t))
      ('after-error
       (add-hook 'after-change-functions (lambda (&rest _) (error "after")) nil t)))
    (let ((result
           (condition-case err
               (progn
                 (if (eq state 'empty)
                     (insert "" "")
                   (insert "y")
                   (delete-char -1))
                 'ok)
             (buffer-read-only (car err))
             (error (error-message-string err)))))
      (list state result (buffer-substring-no-properties (point-min) (point-max))
            (point) (buffer-modified-p)
            (mapcar (lambda (pos) (get-text-property pos 'face))
                    (number-sequence (point-min) (1- (point-max))))
            (if (listp buffer-undo-list)
                (mapcar (lambda (entry)
                          (if (and (consp entry) (markerp (car entry)))
                              (cons 'marker (cdr entry))
                            entry))
                        buffer-undo-list)
              buffer-undo-list)))))

(dolist (state '(ordinary disabled empty first-change boundary boundary-point adjacent nonadjacent properties
                          read-only before-error after-error))
  (prin1 (undo2-test-edit state))
  (terpri))

(with-temp-buffer
  (insert "abcd")
  (goto-char 3)
  (buffer-enable-undo)
  (let ((buffer-undo-list nil))
    (insert "x")
    (delete-char -1)
    (prin1 (list 'dynamic buffer-undo-list)))
  (prin1 (list 'restored buffer-undo-list))
  (terpri))

;; A compiled caller should see advice installed after it was compiled.
(let ((edit (byte-compile (lambda (insert-name delete-name)
                            (funcall insert-name "x")
                            (funcall delete-name -1))))
      calls
      (insert-advice nil)
      (delete-advice nil))
  (setq insert-advice (lambda (&rest _) (push 'insert calls))
        delete-advice (lambda (&rest _) (push 'delete-char calls)))
  (with-temp-buffer
    (unwind-protect
        (progn
          (advice-add 'insert :before insert-advice)
          (advice-add 'delete-char :before delete-advice)
          ;; GNU compiles a trampoline for `insert' the first time (fresh HOME)
          ;; and calls the advised function meanwhile.
          (setq calls nil)
          (funcall edit 'insert 'delete-char))
      (advice-remove 'insert insert-advice)
      (advice-remove 'delete-char delete-advice))
    (prin1 (list 'advice (nreverse calls) (point) (buffer-string)))
    (terpri)
    (setq calls nil)
    (let ((original-insert (symbol-function 'insert))
          (original-delete (symbol-function 'delete-char)))
      (unwind-protect
          (progn
            (fset 'insert (lambda (text) (push text calls)))
            (fset 'delete-char (lambda (count) (push count calls)))
            (funcall edit 'insert 'delete-char))
        (fset 'insert original-insert)
        (fset 'delete-char original-delete)))
    (prin1 (list 'redefinition (nreverse calls) (point) (buffer-string)))
    (terpri)))

(with-temp-buffer
  (insert "abcdef")
  (goto-char 5)
  (buffer-enable-undo)
  (let ((keep (copy-marker 4)))
    (delete-region 2 5)
    (prin1 (list 'markers (marker-position keep)
                 (mapcar (lambda (record)
                           (if (markerp (car-safe record))
                               (cons 'marker (cdr record))
                             record))
                         buffer-undo-list)))
    (terpri)))

(with-temp-buffer
  (insert "a")
  (goto-char 1)
  (let ((undo-auto--last-boundary-cause nil)
        (undo-auto--this-command-amalgamating nil))
    (delete-char 1)
    (prin1 (list 'amalgamating undo-auto--this-command-amalgamating))
    (terpri)))

;; A stock no-op can be skipped, but an advised implementation must run.
(dolist (function '(undo-auto-amalgamate
                    undo-auto--last-boundary-amalgamating-number))
  (with-temp-buffer
    (insert "a")
    (goto-char 1)
    (let ((undo-auto--last-boundary-cause nil)
          (undo-auto--this-command-amalgamating t)
          (calls 0))
      (let ((observer (lambda () (setq calls (1+ calls)))))
        (advice-add function :before observer)
        (unwind-protect (delete-char 1)
          (advice-remove function observer)))
      (prin1 (list function calls undo-auto--this-command-amalgamating))
      (terpri))))

(with-temp-buffer
  (insert "ab")
  (goto-char 1)
  (let ((other (generate-new-buffer " undo2-other"))
        (this-command 'undo2-delete)
        (last-command 'undo2-delete))
    (unwind-protect
        (progn
          (with-current-buffer other
            (setq buffer-undo-list (list nil (cons 1 2))))
          (let ((undo-auto--last-boundary-cause (list 1 other))
                (undo-auto--this-command-amalgamating t))
            (delete-char 1)
            (prin1 (list 'amalgamate-boundary
                         (buffer-local-value 'buffer-undo-list other)))
            (terpri)))
      (kill-buffer other))))

(with-temp-buffer
  (buffer-enable-undo)
  (let ((undo-auto-current-boundary-timer nil)
        (undo-auto--undoably-changed-buffers (list (current-buffer))))
    (unwind-protect
        (progn
          (insert "x")
          (prin1 (list 'restart-timer (timerp undo-auto-current-boundary-timer)))
          (terpri))
      (when (timerp undo-auto-current-boundary-timer)
        (cancel-timer undo-auto-current-boundary-timer)))))

(with-temp-buffer
  (buffer-enable-undo)
  (let ((undo-auto-current-boundary-timer 'disabled)
        (undo-auto--undoably-changed-buffers nil))
    (insert "x")
    (prin1 (list 'register-buffer
                 (eq (car undo-auto--undoably-changed-buffers) (current-buffer))))
    (terpri)))

(dolist (function '(undo-auto--undoable-change undo-auto--boundary-ensure-timer))
  (with-temp-buffer
    (buffer-enable-undo)
    (let ((undo-auto-current-boundary-timer 'disabled)
          (undo-auto--undoably-changed-buffers (list (current-buffer)))
          (calls 0))
      (let ((observer (lambda () (setq calls (1+ calls)))))
        (advice-add function :before observer)
        (unwind-protect
            (progn (insert "x") (delete-char -1))
          (advice-remove function observer)))
      (prin1 (list function calls))
      (terpri))))

(princ "undo2 complete\n")
