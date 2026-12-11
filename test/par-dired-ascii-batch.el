;;; -*- lexical-binding: t; -*-
(require 'dired)
(defvar default-text-properties nil)
(defvar par-dired-ascii-batch-hook-count 0)
(defun par-dired-ascii-batch-hook (&rest _args)
  (setq par-dired-ascii-batch-hook-count
        (1+ par-dired-ascii-batch-hook-count)))
(when (boundp 'native-comp-enable-subr-trampolines)
  (setq native-comp-enable-subr-trampolines nil))

(defun par-dired-ascii-batch-filename-runs (beg end)
  (let ((pos beg) runs)
    (while (< pos end)
      (let* ((value (get-text-property pos 'dired-filename))
             (next (or (next-single-property-change
                        pos 'dired-filename nil end)
                       end)))
        (when value
          (push (list (buffer-substring-no-properties pos next)
                      (- next pos)
                      (get-text-property pos 'dired-filename)
                      (get-text-property (1- next) 'dired-filename))
                runs))
        (setq pos next)))
    (nreverse runs)))

(let ((directory (make-temp-file "par-dired-ascii-batch-" t))
      (coding-system-for-read 'utf-8-unix)
      (file-name-coding-system 'utf-8-unix)
      (process-environment (copy-sequence process-environment)))
  (unwind-protect
      (progn
        (setenv "LC_ALL" "C")
        (dolist (name '("batch-a.txt" "batch-b.txt" "batch-c.txt"))
          (write-region "x\n" nil (expand-file-name name directory) nil 'silent))
        (with-temp-buffer
          (insert "prefix\n")
          (let ((buffer-undo-list t)
                (start (point)))
            (insert-directory directory "-al --dired --quoting-style=literal" nil t)
            (prin1 (list (= (point) (point-max))
                         (equal (buffer-substring-no-properties (point-min) start)
                                "prefix\n")
                         (par-dired-ascii-batch-filename-runs start (point-max))
                         last-coding-system-used))
            (terpri)))
        ;; Redefined decoder function cells must force the original loop.
        (with-temp-buffer
          (insert "prefix\n")
          (let ((buffer-undo-list t)
                (start (point))
                (original (symbol-function 'decode-coding-region))
                (trampolines (and (boundp 'native-comp-enable-subr-trampolines)
                                  native-comp-enable-subr-trampolines))
                (calls 0))
            (unwind-protect
                (progn
                  ;; GNU's precompiled insert-directory observes this Lisp override only
                  ;; with subr trampolines enabled.
                  (when (boundp 'native-comp-enable-subr-trampolines)
                    (setq native-comp-enable-subr-trampolines t))
                  (fset 'decode-coding-region
                        (lambda (&rest args)
                          (setq calls (1+ calls))
                          (apply original args)))
                  (insert-directory directory "-al --dired --quoting-style=literal" nil t)
                  (prin1 (list (eq buffer-undo-list t)
                               (> calls 1) calls
                               (= (point) (point-max))
                               (par-dired-ascii-batch-filename-runs start (point-max))
                               last-coding-system-used))
                  (terpri))
              (progn
                (fset 'decode-coding-region original)
                (when (boundp 'native-comp-enable-subr-trampolines)
                  (setq native-comp-enable-subr-trampolines trampolines))))))
        ;; Inherited hook defaults must force the observable decode edits.
        (with-temp-buffer
          (let ((buffer-undo-list t)
                (coding-system-for-read 'utf-8-unix)
                (file-name-coding-system 'utf-8-unix)
                (default-text-properties
                 '(modification-hooks (par-dired-ascii-batch-hook))))
            (setq par-dired-ascii-batch-hook-count 0)
            (insert-directory directory "-al --dired --quoting-style=literal" nil t)
            (prin1 (list (> par-dired-ascii-batch-hook-count 0)
                         (= (point) (point-max))))
            (terpri))))
    (delete-directory directory t)))
