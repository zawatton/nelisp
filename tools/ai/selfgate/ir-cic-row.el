;;; ir-cic-row.el --- Cold case-insensitive command completion row -*- lexical-binding: t; -*-

(defun selfgate-cic (n)
  "Collect case-insensitive command-name completions in the initial obarray."
  (let ((completion-ignore-case t))
    (pcf-ir-request 0)
    (dotimes (_ n)
      (setq selfgate-sink
            (and (member "forward-word" (all-completions "forward-wo" obarray)) t)))
    (pcf-ir-request 1)
    (when (> n 0)
      (unless (eq selfgate-sink t)
        (error "Case-insensitive command completion omitted forward-word")))
    (princ "IR-ROW-COMPLETE\n")))
