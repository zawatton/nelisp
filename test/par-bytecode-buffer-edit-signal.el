;;; par-bytecode-buffer-edit-signal.el --- Non-local exits in fixed edits -*- lexical-binding: t; -*-

(defvar pbbes-hook-count 0)
(defvar pbbes-hook-action nil)

(defun pbbes-after-change (&rest _)
  (setq pbbes-hook-count (1+ pbbes-hook-count))
  (cond
   ((eq pbbes-hook-action 'error) (error "hook-error"))
   ((eq pbbes-hook-action 'throw) (throw 'pbbes-hook-exit 'hook-throw))
   ((eq pbbes-hook-action 'quit) (signal 'quit nil))))

(defun pbbes-bytecode (operation)
  (byte-compile
   (cond
    ((eq operation 'insert) (lambda () (insert "XY")))
    ((eq operation 'delete) (lambda () (delete-region 2 4)))
    ((eq operation 'indent) (lambda () (indent-to 6))))))

(defun pbbes-undo-records ()
  ;; The (t . 0) entry is an undo boundary, not an edit record.  The row
  ;; compares the edit records and separately checks that primitive-undo
  ;; restores the original text.
  (let ((tail buffer-undo-list) records)
    (while (consp tail)
      (unless (equal (car tail) '(t . 0))
        (push (car tail) records))
      (setq tail (cdr tail)))
    (nreverse records)))

(defun pbbes-run (operation action)
  (with-temp-buffer
    (insert "abcdefgh")
    (buffer-enable-undo)
    (set-buffer-modified-p nil)
    (setq buffer-undo-list nil)
    (goto-char 3)
    (let ((pbbes-hook-count 0)
          (pbbes-hook-action action)
          (after-change-functions '(pbbes-after-change))
          outcome)
      (setq outcome
            (catch 'pbbes-hook-exit
              (condition-case err
                  (list 'return (funcall (pbbes-bytecode operation)))
                (error (list 'error (car err)))
                (quit (list 'quit (car err))))))
      (princ (format "%s/%s outcome=%S calls=%d text=%S point=%d undo-records=%S\n"
                     operation action outcome pbbes-hook-count
                     (buffer-string) (point) (pbbes-undo-records))))
    (primitive-undo 1 buffer-undo-list)
    (princ (format "%s/%s restored=%S text=%S\n"
                   operation action (equal (buffer-string) "abcdefgh")
                   (buffer-string)))))

(pbbes-run 'delete 'error)
(pbbes-run 'insert 'error)
(pbbes-run 'indent 'error)
(pbbes-run 'delete 'throw)
(pbbes-run 'insert 'throw)
(pbbes-run 'indent 'throw)
(pbbes-run 'delete 'quit)
(pbbes-run 'insert 'quit)
(pbbes-run 'indent 'quit)

;;; par-bytecode-buffer-edit-signal.el ends here
