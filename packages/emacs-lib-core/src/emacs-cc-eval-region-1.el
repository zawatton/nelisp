;;; emacs-cc-eval-region-1.el --- Evaluate a bounded buffer stream -*- lexical-binding: t; -*-

(defvar emacs-eval-region--source nil)
(defvar emacs-eval-region--end nil)

(defun emacs-eval-region--skip-space (limit)
  "Advance over whitespace and comments and return non-nil before LIMIT."
  (while (progn
           (skip-chars-forward " \t\r\n\f\u00a0" limit)
           (and (< (point) limit) (eq (char-after) ?\;)))
    (skip-chars-forward "^\n" limit))
  (< (point) limit))

(defvar nelisp--lh-file)
(defvar nelisp--lh-seg)
(unless (fboundp 'eval-region)
  (defalias 'emacs-eval-region--original-read (symbol-function 'read))

  (defun emacs-eval-region--read (&optional stream)
    (if (and emacs-eval-region--source
             (eq stream emacs-eval-region--source))
        (let* ((origin (point))
               (limit (marker-position emacs-eval-region--end))
               (text (buffer-substring-no-properties origin limit))
               (nelisp--rd-error-index nil))
          (condition-case err
              (let ((result (read-from-string text)))
                (goto-char (+ origin (cdr result)))
                (car result))
            (end-of-file
             (goto-char limit)
             (signal (car err) (cdr err)))
            (invalid-read-syntax
             (let ((kind (nelisp--read-buffer-scan text 0 (length text))))
               (cond ((consp kind) (goto-char (+ origin 1 (cdr kind))))
                     ((integerp nelisp--rd-error-index)
                      (goto-char (+ origin 1 nelisp--rd-error-index)))))
             (signal (car err) (cdr err)))))
      (emacs-eval-region--original-read stream)))

  (defun emacs-eval-region--next (cursor reader custom-reader)
    (set-buffer emacs-eval-region--source)
    (goto-char (marker-position cursor))
    (when (emacs-eval-region--skip-space (marker-position emacs-eval-region--end))
      (let ((form
             (if custom-reader
                 (let ((original-read (symbol-function 'read)))
                   (unwind-protect
                       (progn
                         (fset 'read #'emacs-eval-region--read)
                         (funcall reader emacs-eval-region--source))
                     (fset 'read original-read)))
               (funcall reader emacs-eval-region--source))))
        (set-marker cursor (point))
        (cons t form))))

  (defun emacs-eval-region--eval (form lexical)
    "Evaluate FORM as lread.c readevalloop does, expanding its macros first.
The children of a top-level `progn' are expanded one at a time, so that an
earlier one can define a macro the later ones use."
    (if (not (and (bound-and-true-p emacs-load--eager-all)
                  (fboundp 'internal-macroexpand-for-load)))
        (eval form lexical)
      (setq form (internal-macroexpand-for-load form nil))
      (if (eq (car-safe form) 'progn)
          (let (value)
            (dolist (child (cdr form) value)
              (setq value (emacs-eval-region--eval child lexical))))
        (eval (internal-macroexpand-for-load form t) lexical))))

  (defun eval-region (start end &optional printflag read-function)
    "Evaluate forms between START and END, optionally printing their values."
    (let ((private-point (not (null start))))
      (setq start (if (null start) (point)
                    (if (markerp start) (marker-position start) start)))
      (setq end (if (null end) (point-max)
                  (if (markerp end) (marker-position end) end)))
      (unless (integerp start)
        (signal 'wrong-type-argument (list 'integer-or-marker-p start)))
      (unless (integerp end)
        (signal 'wrong-type-argument (list 'integer-or-marker-p end)))
      (unless (and (<= (point-min) end) (<= end (point-max)))
        (signal 'args-out-of-range (list start end)))
      ;; GNU: READ-FUNCTION, else `load-read-function' (edebug advises it).
      (when (and (null read-function) (boundp 'load-read-function)
                 load-read-function (not (eq load-read-function 'read)))
        (setq read-function load-read-function))
      (let* ((file (buffer-local-value 'buffer-file-name (current-buffer)))
            ;; lread.c readevalloop: definitions are recorded for the
            ;; buffer's file, which ends `current-load-list'.
            (current-load-list (if file (list file) current-load-list))
            (nelisp--lh-file (or file (bound-and-true-p nelisp--lh-file)))
            (nelisp--lh-seg (or file (bound-and-true-p nelisp--lh-seg)))
            (emacs-eval-region--source (current-buffer))
            (emacs-eval-region--end (copy-marker end))
            (cursor (copy-marker (max (point-min) (min start (point-max)))))
            (reader (or read-function #'emacs-eval-region--read))
            (lexical lexical-binding)
            (finished nil))
        (unwind-protect
            (while (not finished)
              ;; An explicit START gives the reader private point movement.
              ;; A nil START leaves read movement visible, including errors.
              (let ((item
                     (if private-point
                         (save-excursion
                           (emacs-eval-region--next cursor reader read-function))
                       (save-current-buffer
                         (emacs-eval-region--next cursor reader read-function)))))
                (if (null item)
                    (setq finished t)
                  (let ((value (emacs-eval-region--eval (cdr item) lexical)))
                    (when printflag (print value printflag))))))
          (when (and file (fboundp 'nelisp--lh-record))
            (let ((old (cdr (assoc file load-history))))
              (dolist (entry (cdr (reverse current-load-list)))
                (unless (member entry old)
                  (setq old (cons entry old))))
              (nelisp--lh-record file old)))
          (set-marker cursor nil)
          (set-marker emacs-eval-region--end nil)))
      nil)))

(provide 'emacs-cc-eval-region-1)
