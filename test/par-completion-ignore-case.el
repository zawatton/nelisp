;;; par-completion-ignore-case.el --- Folded completion parity -*- lexical-binding: t; -*-

(defun par-cic-check-table (table)
  (let ((completion-ignore-case t)
        (completion-regexp-list nil)
        (prefix "par-cic-row-")
        order seen)
    (dolist (name '("par-cic-row-Alpha" "PAR-CIC-ROW-Beta" "par-cic-row-Äpfel"
                    "par-cic-row-ärger" "par-cic-row-ſeed" "par-cid-miss"))
      (intern name table))
    (mapatoms (lambda (symbol)
                (when (string-prefix-p prefix (symbol-name symbol) t)
                  (push (symbol-name symbol) order)))
              table)
    (let* ((all (all-completions prefix table))
           (filtered
            (all-completions
             prefix table (lambda (symbol)
                            (push (list (symbol-name symbol)
                                        (eq symbol (intern-soft (symbol-name symbol) table)))
                                  seen)
                            (not (string-suffix-p "Beta" (symbol-name symbol)))))))
      (list (sort (copy-sequence all) #'string<)
            (equal all (nreverse order))
            (equal (mapcar #'car (reverse seen)) all)
            (mapcar #'cadr seen)
            (equal filtered (delete "PAR-CIC-ROW-Beta" (copy-sequence all)))
            (sort (all-completions "PAR-CIC-ROW-Ä" table) #'string<)
            (all-completions "PAR-CIC-ROW-S" table)
            (let* ((completion-ignore-case t)
                   (expected (cons (car all)
                                   (seq-filter (lambda (name) (string-prefix-p prefix name))
                                               (cdr all)))))
              (equal expected
                     (all-completions prefix table
                                      (lambda (_symbol)
                                        (setq completion-ignore-case nil)
                                        t))))
            (try-completion "PAR-CIC-ROW-AL" table)
            (test-completion "PAR-CIC-ROW-ÄPFEL" table
                             (lambda (symbol) (symbol-name symbol)))
            (list (all-completions "par-cic-row-zzz" table)
                  (try-completion "par-cic-row-zzz" table)
                  (test-completion "par-cic-row-zzz" table))))))

(let ((names '("par-cic-row-Alpha" "PAR-CIC-ROW-Beta" "par-cic-row-Äpfel"
               "par-cic-row-ärger" "par-cic-row-ſeed" "par-cid-miss")))
  (prin1 (cons 'private (par-cic-check-table (obarray-make 32))))
  (terpri)
  (unwind-protect
      (prin1 (cons 'initial (par-cic-check-table obarray)))
    (dolist (name names) (unintern name obarray)))
  (terpri))

(let* ((completion-ignore-case t)
       (alist '(("Alpha" . 1) ("ALPINE" . 2) ("other" . 3)))
       (table (make-hash-table :test 'equal))
       seen)
  (prin1 (list 'alist
               (all-completions "al" alist (lambda (entry) (push entry seen) t))
               (nreverse seen)
               (try-completion "AL" alist)
               (test-completion "alpha" alist #'cdr)))
  (terpri)
  (dolist (entry alist) (puthash (car entry) (cdr entry) table))
  (setq seen nil)
  (prin1 (list 'hash
               (all-completions "aL" table
                                (lambda (key value) (push (list key value) seen) t))
               (nreverse seen)
               (test-completion "alpha" table (lambda (_key value) value))))
  (terpri))

;; Compare with a custom case table as well.
(with-temp-buffer
  (let ((table (copy-case-table (standard-case-table)))
        (ob (obarray-make))
        (completion-ignore-case t))
    (set-char-table-range table ?X ?q)
    (dotimes (i 3) (set-char-table-extra-slot table i nil))
    (intern "par-cic-X" ob)
    (with-case-table table
      (prin1 (list 'custom (all-completions "par-cic-q" ob)))
      (terpri))))

;; Bit 5 distinguishes ASCII letter case, but also distinguishes punctuation.
(let ((completion-ignore-case t)
      (names '("par-cic-ascii-A" "par-cic-ascii-a"
               "par-cic-ascii-Z" "par-cic-ascii-z"
               "par-cic-ascii-@" "par-cic-ascii-`"
               "par-cic-ascii-[" "par-cic-ascii-{")))
  (unwind-protect
      (progn
        (dolist (name names) (intern name))
        (prin1 (cons 'ascii-boundaries
                     (mapcar (lambda (suffix)
                               (sort (all-completions (concat "par-cic-ascii-" suffix)
                                                      obarray)
                                     #'string<))
                             '("A" "Z" "@" "["))))
        (terpri))
    (dolist (name names) (unintern name obarray))))

(let ((completion-ignore-case t)
      (names '("PAR-CIC-SLOTS-First" "par-cic-slots-removed" "par-cic-slots-last"))
      matches)
  (unwind-protect
      (progn
        (dolist (name names) (intern name obarray))
        (unintern (cadr names) obarray)
        (mapatoms (lambda (symbol)
                    (when (string-prefix-p "Par-Cic-Slots-" (symbol-name symbol) t)
                      (push (symbol-name symbol) matches))))
        (let ((all (all-completions "Par-Cic-Slots-" obarray)))
          (prin1 (list 'initial-after-unintern
                       (equal all (nreverse matches))
                       (sort all #'string<)))
          (terpri)))
    (dolist (name names) (unintern name obarray))))
