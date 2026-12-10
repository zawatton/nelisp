;;; par-commandp-live-cell.el --- Recognize the live function cell -*- lexical-binding: t; -*-

(let* ((target (make-symbol "par-commandp-live-target"))
       (alias (make-symbol "par-commandp-live-alias"))
       (unbound (commandp target))
       (interactive (make-byte-code 0 "\300\207" [nil] 1 nil nil))
       (plain (make-byte-code 0 "\300\207" [nil] 1)))
  (fset target interactive)
  (fset alias target)
  (let ((initial (commandp alias)))
    (fset target plain)
    (let ((changed (commandp alias)))
      (fset target "macro")
      (prin1 (list unbound initial changed
                   (commandp interactive) (commandp plain)
                   (commandp alias) (commandp alias t)
                   (progn (fmakunbound target) (commandp alias))))
      (terpri))))
