;;; par-regexp-native-dispatch.el --- Warm string-match entry parity -*- lexical-binding: t; -*-

(let ((pattern "\\`foo[0-9]+\\(bar\\)")
      (extensions '(("\\.py\\'" . 1) ("\\.org\\'" . 2) ("\\.el\\'" . 3))))
  (dolist (fold '(t nil))
    (let ((case-fold-search fold))
      (dotimes (_ 4)
        (assoc-default "init.el" extensions #'string-match)
        (string-match pattern "foo123bar"))
      (let* ((baseline (match-data t))
             (predicate-hit (string-match-p pattern "foo9BAR"))
             (predicate-miss (string-match-p pattern "foo9"))
             (after-predicate (match-data t))
             (inhibited (let ((inhibit-changing-match-data t))
                          (string-match pattern "foo9bar")))
             (after-inhibited (match-data t))
             (ordinary (string-match pattern "foo9BAR"))
             (after-ordinary (match-data t))
             (extension (assoc-default "init.el" extensions #'string-match)))
        (prin1 (list fold baseline predicate-hit predicate-miss after-predicate
                     inhibited after-inhibited ordinary after-ordinary
                     extension (match-data t)))
        (terpri)))))
