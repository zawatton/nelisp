;;; -*- lexical-binding: t; -*-
;; slowcensus1 rows.el's empty command completion, source caller retained.
(load (expand-file-name "test/fixtures/completion-packages/orderless.el") nil t t)
(defun selfgate-obarray-empty (n)
  (dotimes (_ n)
    (setq selfgate-sink (all-completions "" obarray #'commandp)))
  (when (and (> n 0) (not (member "find-file" selfgate-sink)))
    (error "Missing command"))
  (princ "IR-ROW-COMPLETE\n"))
