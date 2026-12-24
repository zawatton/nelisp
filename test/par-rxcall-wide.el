;;; par-rxcall-wide.el --- Wide regexp class cache invalidation -*- lexical-binding: t; -*-

(defun rxcall-wide-result (label operation)
  (goto-char (point-min))
  (set-match-data nil)
  (prin1 (list label (funcall operation) (point) (match-string 0)))
  (terpri))

(defun rxcall-wide-search (regexp)
  (re-search-forward regexp nil t))

(byte-compile 'rxcall-wide-search)

(with-temp-buffer
  (insert "@日本語 @混在 word")
  (let ((case-fold-search nil)
        (regexp (copy-sequence "\\w+"))
        (first (copy-syntax-table))
        (second (copy-syntax-table)))
    (modify-syntax-entry ?@ "w" first)
    (modify-syntax-entry ?@ "." second)
    (set-syntax-table first)
    (rxcall-wide-search regexp)
    (rxcall-wide-result 'word-in-first (lambda () (rxcall-wide-search regexp)))
    (set-syntax-table second)
    (rxcall-wide-result 'word-in-second (lambda () (rxcall-wide-search regexp)))
    (aset regexp 1 ?W)
    (rxcall-wide-result 'mutated-pattern (lambda () (rxcall-wide-search regexp)))
    (let ((pattern "[[:word:]]+"))
      (set-syntax-table first)
      (goto-char 1)
      (rxcall-wide-search pattern)
      (rxcall-wide-result 'bitmap-first (lambda () (rxcall-wide-search pattern)))
      (set-syntax-table second)
      (rxcall-wide-result 'bitmap-second (lambda () (rxcall-wide-search pattern))))))

;; Exercise the class-program cache before the plain-plan lookup replaces its
;; last entry. GNU supplies the expected distinction between the two plans.
(with-temp-buffer
  (let* ((word "\\w+")
         (other "\\W+")
         (folded "a\\w+")
         (folds (if (fboundp 'nlre--nat-program-cls)
                    (not (eq (car (nlre--nat-program-cls folded nil))
                             (car (nlre--nat-program-cls folded t))))
                  (not (eq (let ((case-fold-search nil))
                             (string-match-p folded "A日本"))
                           (let ((case-fold-search t))
                             (string-match-p folded "A日本"))))))
         (different (if (fboundp 'nlre--nat-program-cls)
                        (not (eq (car (nlre--nat-program-cls word nil))
                                 (car (nlre--nat-program-cls other nil))))
                      (not (eq (string-match-p word "日本")
                               (string-match-p other "日本"))))))
    (prin1 (list 'fold-programs-differ folds 'class-programs-differ different))
    (terpri)))

(defvar nlre--nat-last)
(let ((nlre--nat-last nil))
  (prin1 (list 'cold-class-program
               (if (fboundp 'nlre--nat-program-cls)
                   (and (nlre--nat-program-cls "\\w+" nil) t)
                 (and (string-match-p "\\w+" "日本") t))))
  (terpri))
