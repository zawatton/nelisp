;;; par-regexp-folded-range-image.el --- Fold intervals and live case owners -*- lexical-binding: t; -*-
(defun rxrange-print (tag)
  (let ((case-fold-search t))
    (dolist (pattern '("[一-龠]+[0-9０-９]*" "[一-龠]+x" "[ぁ-ん]+z"
                       "[Α-Ω]+" "[А-Я]+" "[Ａ-Ｚ]+" "[^Α-Ω]+"))
      (dolist (text '("あ点検ab 12 会議" "Σσς Яя Ａａ" "あいうx 漢z" "い漢k"))
        (let ((answer (string-match pattern text)))
          (prin1 (list tag pattern text answer (and answer (match-string 0 text))))
          (terpri))))))
(rxrange-print 'standard)
(let* ((original (current-buffer))
       (a (generate-new-buffer " rxrange-a"))
       (b (generate-new-buffer " rxrange-b")))
  (unwind-protect
      (progn
        (dolist (buffer (list a b))
          (with-current-buffer buffer
            (let* ((table (copy-case-table (standard-case-table)))
                   (_ready (set-case-table table))
                   (canon (copy-sequence (char-table-extra-slot table 1))))
              (aset canon ?漢 (if (eq buffer a) ?あ ?い))
              (set-char-table-extra-slot canon 2 nil)
              (set-char-table-extra-slot table 1 canon)
              (set-case-table table))))
        (with-current-buffer a (rxrange-print 'a))
        (with-current-buffer b (rxrange-print 'b))
        (with-current-buffer a
          (rxrange-print 'a-again)
          ;; Change the case owner through the public setter. GNU caches
          ;; compiled regexps by canon identity; raw canon-write semantics
          ;; are checked separately against the retained scalar reference.
          (let* ((table (copy-case-table (current-case-table)))
                 (_ready (set-case-table table))
                 (canon (copy-sequence (char-table-extra-slot table 1))))
            (aset canon ?漢 ?k)
            (set-char-table-extra-slot canon 2 nil)
            (set-char-table-extra-slot table 1 canon)
            (set-case-table table))
          (rxrange-print 'a-mutated))
        (with-current-buffer b (rxrange-print 'b-after-a-mutation))
        (with-current-buffer original (rxrange-print 'restored)))
    (kill-buffer a) (kill-buffer b)))
