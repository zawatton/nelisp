;;; -*- lexical-binding: t -*-
;; The same pattern again after everything its compiled program is kept with
;; has changed: the buffer, a function definition, the case table (another
;; one, a changed one, the standard one again) and the syntax table.
(let* ((first (get-buffer-create "renew-a")) (second (get-buffer-create "renew-b"))
       (table (copy-case-table (standard-case-table)))
       (patterns (list "[a-c]+q" "\\(q\\|z\\)a" "aq" "[[:upper:]]+" "[[:lower:]]q" "\\_<q\\w*" "[^q ]+" "é+" "q+\\'" "\\cq*Q"))
       (syntax (copy-syntax-table)))
  (dolist (b (list first second))
    (with-current-buffer b (insert "ABCQ zq aQ QA éÉ qz_a bq Zaq\n")))
  (dotimes (round 4)
    (dolist (step '(plain define other-case changed-case standard syntax))
      (cond ((eq step 'define) (defalias 'par-rx-renew-f (lambda () round)))
            ((eq step 'other-case) (with-current-buffer second (set-case-table table)))
            ((eq step 'changed-case)
             (if (= 0 (% round 2)) (set-case-syntax-pair ?Q ?z table) (set-case-syntax-pair ?Q ?q table))
             ;; GNU computes the canonical table only here.
             (with-current-buffer second (set-case-table table)))
            ((eq step 'standard) (with-current-buffer second (set-case-table (standard-case-table))))
            ((eq step 'syntax) (modify-syntax-entry ?_ (if (= 0 (% round 2)) "w" "_") syntax)
             (with-current-buffer first (set-syntax-table syntax))))
      (dolist (pattern patterns)
        ;; GNU keeps one program for a pattern under a changed case table.
        (dotimes (i 20) (string-match-p (format "x%dy" i) "ab"))
        (dolist (fold '(t nil))
          (let ((case-fold-search fold) (row nil))
            (dolist (b (list first second first))
              (with-current-buffer b
                (goto-char 1)
                (push (list (re-search-forward pattern nil t) (match-beginning 0)
                            (re-search-backward pattern nil t) (looking-at pattern)
                            (string-match pattern "xx QAq zz"))
                      row)))
            (prin1 (list round step pattern fold (nreverse row))) (terpri)))))))
