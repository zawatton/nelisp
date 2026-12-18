;;; -*- lexical-binding: t; -*-
;; Exact source packages and empty-input operation from slowcensus1 rows.el.
(load (expand-file-name "test/fixtures/completion-packages/orderless.el") nil t t)
(load (expand-file-name "test/fixtures/completion-packages/vertico.el") nil t t)
(defun selfgate-vertico-empty (n)
  (dotimes (_ n)
    (setq selfgate-sink
          (let ((minibuffer-completion-table obarray)
                (minibuffer-completion-predicate #'commandp)
                (minibuffer-completion-confirm nil)
                (completion-styles '(orderless basic))
                (vertico--input nil) (vertico--candidates nil)
                (vertico--index -1) (vertico--total 0))
            (vertico--recompute 0 ""))))
  (princ "IR-ROW-COMPLETE\n"))
