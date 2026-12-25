;;; par-text-property-r14.el --- mutation, hooks, inheritance and overlay parity -*- lexical-binding: t; -*-
(defun ptr14-row (name thunk)
  (princ (format "%-24s %S\n" name (condition-case err (funcall thunk) (error (list 'ERR (car err)))))))

(defun ptr14-probe-mutation (operation)
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 2 4 'r14-prop 'old)
    (setq buffer-undo-list nil)
    (undo-boundary)
    (let (events)
      (add-hook 'before-change-functions
                (lambda (beg end)
                  (push (list 'before beg end (get-text-property beg 'r14-prop)) events)) nil t)
      (add-hook 'after-change-functions
                (lambda (beg end old)
                  (push (list 'after beg end old (get-text-property beg 'r14-prop)) events)) nil t)
      (pcase operation
        ('add (add-text-properties 2 4 '(r14-prop new)))
        ('remove (remove-text-properties 2 4 '(r14-prop)))
        ('set (set-text-properties 2 4 '(r14-prop new))))
      (undo-boundary)
      (let ((after (get-text-property 2 'r14-prop)))
        (let ((inhibit-message t)) (undo 1))
        (list (nreverse events) after (get-text-property 2 'r14-prop))))))

(defun ptr14-property-undo-records ()
  (let ((tail buffer-undo-list) (records nil))
    (while tail
      (let ((record (car tail)))
        (when (and (consp record) (null (car record))
                   (symbolp (cadr record)))
          (push record records)))
      (setq tail (cdr tail)))
    (nreverse records)))

(ptr14-row "undo property change" (lambda ()
  (with-temp-buffer
    (buffer-enable-undo)
    (insert "abcd")
    (setq buffer-undo-list nil)
    (undo-boundary)
    (put-text-property 2 4 'r14-prop 'set)
    (undo-boundary)
    (let ((before (get-text-property 2 'r14-prop)))
      (let ((inhibit-message t)) (undo 1))
      (list before (buffer-string) (get-text-property 2 'r14-prop) (get-text-property 3 'r14-prop))))))

(ptr14-row "change hook arguments" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (let (events)
      (add-hook 'before-change-functions
                (lambda (beg end)
                  (push (list 'before beg end (get-text-property beg 'r14-prop)) events)) nil t)
      (add-hook 'after-change-functions
                (lambda (beg end old)
                  (push (list 'after beg end old (get-text-property beg 'r14-prop)) events)) nil t)
      (put-text-property 2 4 'r14-prop 'v)
      (nreverse events)))))

(ptr14-row "read-only and inhibit" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 2 4 'read-only t)
    (let ((blocked (condition-case err
                       (progn (put-text-property 2 3 'r14-prop 'blocked) 'ok)
                     (error (car err)))))
      (let ((allowed (let ((inhibit-read-only t))
                       (put-text-property 2 3 'r14-prop 'allowed)
                       (get-text-property 2 'r14-prop))))
        (list blocked allowed (get-text-property 3 'r14-prop)))))))

(ptr14-row "indirect property sharing" (lambda ()
  (let* ((base (generate-new-buffer " *ptr14-base*"))
         (indirect nil))
    (unwind-protect
        (progn
          (with-current-buffer base (insert "abcdef"))
          (setq indirect (make-indirect-buffer base " *ptr14-indirect*"))
          (with-current-buffer indirect (put-text-property 2 5 'r14-prop 'indirect))
          (with-current-buffer base
            (list (get-text-property 2 'r14-prop) (get-text-property 4 'r14-prop)
                  (get-text-property 5 'r14-prop))))
      (when (buffer-live-p indirect) (kill-buffer indirect))
      (kill-buffer base)))))

(ptr14-row "inheritance and stickiness" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 1 3 'r14-prop 'left)
    (put-text-property 1 3 'rear-nonsticky '(r14-prop))
    (put-text-property 3 5 'r14-prop 'right)
    (put-text-property 3 5 'front-sticky '(r14-prop))
    (goto-char 3)
    (insert "X")
    (let ((ordinary (list (get-text-property 3 'r14-prop) (get-text-property 4 'r14-prop))))
      (goto-char 5)
      (insert-and-inherit "Y")
      (list ordinary (buffer-string)
            (get-text-property 5 'r14-prop) (get-text-property 6 'r14-prop))))))

(ptr14-row "substring property copy" (lambda ()
  (with-temp-buffer
    (insert "abcdef")
    (put-text-property 2 5 'r14-prop 'copied)
    (let ((copy (buffer-substring 1 6)))
      (list (text-properties-at 1 copy) (text-properties-at 2 copy)
            (text-properties-at 4 copy) (text-properties-at 5 copy))))))

(ptr14-row "overlay priority lookup" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (let ((low (make-overlay 2 4)) (high (make-overlay 2 4)))
      (unwind-protect
          (progn
            (overlay-put low 'r14-prop 'low)
            (overlay-put low 'priority 1)
            (overlay-put high 'r14-prop 'high)
            (overlay-put high 'priority 9)
            (list (get-char-property 2 'r14-prop)
                  (get-char-property-and-overlay 2 'r14-prop)
                  (next-char-property-change 1)
                  (next-overlay-change 1)))
        (delete-overlay low)
        (delete-overlay high))))))

(ptr14-row "single property change bounds" (lambda ()
  (with-temp-buffer
    (insert "abcdefg")
    (put-text-property 2 4 'r14-prop 'a)
    (put-text-property 4 6 'r14-prop 'b)
    (let ((full (list (next-single-char-property-change 1 'r14-prop)
                      (next-single-char-property-change 3 'r14-prop nil 3)
                      (previous-single-char-property-change 5 'r14-prop)
                      (previous-single-char-property-change 3 'r14-prop))))
      (save-restriction
        (narrow-to-region 3 6)
        (list full (point-min) (point-max)
              (next-single-char-property-change 3 'r14-prop nil 99)
              (previous-single-char-property-change 5 'r14-prop nil 1)
              (condition-case err (next-single-char-property-change 0 'r14-prop)
                (error (car err)))))))))

(ptr14-row "crossing overlay precedence" (lambda ()
  (with-temp-buffer
    (insert "abcdefg")
    (let ((first (make-overlay 2 5))
          (second (make-overlay 3 6))
          (third (make-overlay 4 7)))
      (unwind-protect
          (progn
            (overlay-put first 'r14-prop 'first)
            (overlay-put first 'priority '(0 . 3))
            (overlay-put second 'r14-prop 'second)
            (overlay-put second 'priority '(0 . 1))
            (overlay-put third 'r14-prop 'third)
            (overlay-put third 'priority '(0 . 2))
            (list (get-char-property 4 'r14-prop)
                  (get-char-property 5 'r14-prop)
                  (car (get-char-property-and-overlay 4 'r14-prop))))
        (delete-overlay first)
        (delete-overlay second)
        (delete-overlay third))))))

(ptr14-row "native object intervals" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 2 4 'r14-prop 'interval)
    (object-intervals (current-buffer)))))

(ptr14-row "native field constrains word" (lambda ()
  (with-temp-buffer
    (insert "one two three four")
    (put-text-property 5 14 'field 'r14-field)
    (goto-char 1)
    (let ((result (forward-word 3)))
      (list (point) result)))))

(ptr14-row "backward scan limit shortcut" (lambda ()
  (with-temp-buffer
    (insert "abc")
    (list (previous-single-char-property-change 0 'r14-prop nil 1)
          (previous-single-char-property-change 99 'r14-prop nil 100)
          (previous-single-char-property-change 0 'r14-prop)
          (condition-case err (next-single-char-property-change 0 'r14-prop nil -1)
            (error (car err)))))))

(ptr14-row "single string validates before limits" (lambda ()
  (let ((string (propertize "abc" 'r14-prop t)))
    (list (condition-case err
              (next-single-char-property-change 99 'r14-prop string 1)
            (error (car err)))
          (condition-case err
              (previous-single-char-property-change 99 'r14-prop string 100)
            (error (car err)))))))

(ptr14-row "add remove set hooks undo" (lambda ()
  (mapcar #'ptr14-probe-mutation '(add remove set))))

(ptr14-row "undo multi-property interval boundaries" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 1 5 'p 'a)
    (put-text-property 1 3 'q 'b)
    (put-text-property 3 5 'q 'c)
    (setq buffer-undo-list nil)
    (undo-boundary)
    (add-text-properties 1 5 '(p z q z))
    (let ((records (ptr14-property-undo-records)))
      (undo-boundary)
      (let ((inhibit-message t)) (undo 1))
      (list records (get-text-property 1 'p) (get-text-property 2 'q)
            (get-text-property 3 'q) (get-text-property 4 'p))))))

(ptr14-row "undo distinct old property values" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 1 3 'p 'a)
    (put-text-property 3 5 'p 'b)
    (setq buffer-undo-list nil)
    (undo-boundary)
    (put-text-property 1 5 'p 'z)
    (let ((records (ptr14-property-undo-records)))
      (undo-boundary)
      (let ((inhibit-message t)) (undo 1))
      (list records (get-text-property 1 'p) (get-text-property 2 'p)
            (get-text-property 3 'p) (get-text-property 4 'p))))))

(ptr14-row "no-op property tick" (lambda ()
  (with-temp-buffer
    (insert "abc")
    (put-text-property 1 3 'r14-prop 'same)
    (let ((tick (buffer-modified-tick)))
      (put-text-property 1 3 'r14-prop 'same)
      (= tick (buffer-modified-tick))))))

(ptr14-row "delete after properties" (lambda ()
  (with-temp-buffer
    (insert "abcdef")
    (put-text-property 2 6 'r14-prop 'deleted)
    (delete-region 3 5)
    (list (buffer-string) (text-properties-at 1) (text-properties-at 2)
          (get-text-property 3 'r14-prop) (get-text-property 4 'r14-prop)))))

(ptr14-row "marker insert then copy" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 2 4 'r14-prop 'left)
    (let ((before (copy-marker 2)) (after (copy-marker 2 t)))
      (goto-char 2)
      (insert-before-markers "XY")
      (put-text-property 2 4 'r14-new 'marked)
      (list (marker-position before) (marker-position after)
            (get-text-property 2 'r14-prop) (get-text-property 3 'r14-new)
            (buffer-string) (buffer-substring 1 (point-max)))))))

(ptr14-row "indirect insert undo restriction" (lambda ()
  (let* ((base (generate-new-buffer " *ptr14-undo-base*"))
         (indirect nil))
    (unwind-protect
        (progn
          (with-current-buffer base
            (insert "abcdef")
            (setq buffer-undo-list nil)
            (undo-boundary))
          (setq indirect (make-indirect-buffer base " *ptr14-undo-indirect*"))
          (with-current-buffer indirect
            (buffer-enable-undo)
            (narrow-to-region 2 6)
            (goto-char 3)
            (insert-before-markers "X")
            (undo-boundary)
            (put-text-property 3 4 'r14-prop 'inserted))
          (let ((inserted (with-current-buffer base
                            (list (buffer-string) (get-text-property 3 'r14-prop)))))
            (with-current-buffer indirect
              (let ((inhibit-message t))
                (undo 1)
                (undo 1)))
            (list inserted
                  (with-current-buffer base (buffer-string))
                  (with-current-buffer indirect (list (point-min) (point-max) (buffer-string))))))
      (when (buffer-live-p indirect) (kill-buffer indirect))
      (kill-buffer base)))))

(ptr14-row "first native field with flag clear" (lambda ()
  (let ((emacs-buffer--char-props-seen nil))
    (with-temp-buffer
      (insert "one two three four")
      (put-text-property 5 14 'field 'fresh-field)
      (goto-char 1)
      (forward-word 3)
      (point)))))

(ptr14-row "first native syntax property motion" (lambda ()
  (let ((emacs-buffer--char-props-seen nil)
        (parse-sexp-lookup-properties t))
    (with-temp-buffer
      (insert "ab")
      (put-text-property 1 2 'syntax-table (string-to-syntax "("))
      (put-text-property 2 3 'syntax-table (string-to-syntax ")"))
      (goto-char 1)
      (forward-sexp 1)
      (point)))))

(ptr14-row "case expansion keeps properties" (lambda ()
  (with-temp-buffer
    (insert "ßabc")
    (put-text-property 1 2 'r14-prop 'case)
    (upcase-region 1 (point-max))
    (list (buffer-string) (get-text-property 1 'r14-prop)
          (get-text-property 2 'r14-prop)))))
