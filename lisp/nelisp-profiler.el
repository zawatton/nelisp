;;; nelisp-profiler.el --- profile a region in the standalone runtime -*- lexical-binding: t; -*-

(declare-function nelisp--profiler-control "ext:nelisp-runtime" (operation &optional data))

(defvar nelisp-profiler-renderer
  (expand-file-name "../tools/dev/nelisp-profiler.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Path to the standalone profiler report renderer.")

(defun nelisp-profiler-start ()
  "Start recording calls in the current evaluator, replacing a stopped session."
  (unless (and (fboundp 'nelisp--profiler-control)
               (nelisp--profiler-control 0))
    (error "Could not start NeLisp profiling"))
  t)

(defun nelisp-profiler-stop ()
  "Stop the current session and account for its still-open activations."
  (unless (and (fboundp 'nelisp--profiler-control)
               (nelisp--profiler-control 1))
    (error "No active NeLisp profile in this evaluator"))
  t)

(defun nelisp-profiler-report (file)
  "Write the stopped profile to FILE as text and to FILE.tsv as TSV."
  (let ((snapshot (make-temp-file "nelisp-profiler-"))
        (report (expand-file-name file)))
    (unwind-protect
        (progn
          (unless (nelisp--profiler-control 2 snapshot)
            (error "Could not export the stopped NeLisp profile"))
          (unless (equal (call-process "python3" nil nil nil nelisp-profiler-renderer
                                       "render" snapshot report)
                         0)
            (error "Could not render the NeLisp profile"))
          report)
      (delete-file snapshot))))

(provide 'nelisp-profiler)
;;; nelisp-profiler.el ends here
