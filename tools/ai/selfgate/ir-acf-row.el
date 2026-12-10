;;; ir-acf-row.el --- Complete command names with a prefix -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-acf (iterations)
  (let ((step (byte-compile (lambda () (all-completions "fi" obarray 'commandp)))))
    (unless (byte-code-function-p step)
      (error "Expected a byte-compiled command completion step"))
    (dotimes (_ iterations)
      (setq selfgate-sink (funcall step)))
    (when (and (> iterations 0) (not (member "find-file" selfgate-sink)))
      (error "Command completion omitted find-file"))
    (princ "IR-ROW-COMPLETE\n")))
