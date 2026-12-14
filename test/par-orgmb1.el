;;; par-orgmb1.el --- Japanese Org structure and regexp boundaries -*- lexical-binding: t; -*-

(load (expand-file-name "../tools/ai/selfgate/orgmb1-tree.el"
                        (file-name-directory load-file-name)) nil t)

(with-temp-buffer
  (insert "* 見出し\nSCHEDULED: <2026-01-05 Mon>\n本文 *強調* と [[https://example.com][リンク]]。\n"
          "** 次の見出し\n  締切なし。\n** 予定\n  deadline: <2026-01-06 Tue>\n")
  (delay-mode-hooks (org-mode))
  (let ((print-escape-newlines t))
    (prin1 (orgmb1-tree-normalize (org-element-parse-buffer))))
  (terpri))

(with-temp-buffer
  (insert "前\n予定\n" (make-string 75 ?日) (make-string 75 ?日) "終\n後")
  (goto-char 3)
  (let ((case-fold-search t)
        (planning "^[ \t]*\\(CLOSED\\|DEADLINE\\|SCHEDULED\\):"))
    (string-match "\\(keep\\)" "keep")
    (prin1 (list 'miss (looking-at planning) (match-data t)))
    (terpri))
  (forward-line 1)
  (prin1 (list 'backref (looking-at "\\(日\\{75\\}\\)\\1終$")
               (match-beginning 1) (match-end 0)))
  (terpri)
  (narrow-to-region (point) (+ (point) 150))
  (prin1 (list 'narrow
               (looking-at "\\`日")
               (looking-at "日+\\'")
               (match-end 0)
               (looking-at "日+終")))
  (terpri))

(with-temp-buffer
  (insert "日本語\n  ſcheduled:\nDEADLINE:\n")
  (let ((regexp "^[ \t]*\\(CLOSED\\|DEADLINE\\|SCHEDULED\\):"))
    (goto-char (point-min))
    (let ((case-fold-search t))
      (prin1 (list 'planning (looking-at regexp)
                   (progn (forward-line 1) (looking-at regexp))
                   (match-string 1)
                   (progn (forward-line 1) (looking-at regexp))
                   (match-string 1)))
      (terpri))
    (forward-line -1)
    (let ((case-fold-search nil))
      (prin1 (list 'case-sensitive (looking-at regexp)))
      (terpri))))

;; Exercise the same string from far-apart offsets in both directions.
(let* ((pattern "漢a😀ب")
       (text (apply #'concat (make-list 1600 pattern)))
       (positions '(0 6145 257 6399 4096 255 6303 256 538 0)))
  (unless (and (equal (string-search "" text 6400) 6400)
               (equal (string-search "ب" text 6399) 6399)
               (null (string-search "ب" text 6400))
               (equal (substring text 6400 6400) ""))
    (error "Multibyte lookup lost the inclusive end offset"))
  (prin1 (cons 'aref (mapcar (lambda (position) (aref text position)) positions)))
  (terpri)
  (prin1 (list 'out-of-range
               (condition-case error-data (aref text (length text))
                 (args-out-of-range (car error-data)))))
  (terpri))

(let* ((literal (copy-sequence "ab"))
       (form (list 'seq literal 'line-end))
       (grouped (rx-to-string form))
       (ungrouped (rx-to-string form t)))
  (aset grouped 0 ?x)
  (aset literal 0 ?z)
  (let ((decorated (rx-to-string
                    (list 'seq (propertize "ab" 'orgmb1-test t) 'line-end))))
    (prin1 (list 'rx ungrouped (rx-to-string form)
                 (rx-to-string '(seq "ab" line-end))
                 (text-property-any 0 (length decorated) 'orgmb1-test t decorated)))
    (terpri)))

(let ((rx-constituents '((orgmb1-atom . "one"))))
  (prin1 (list 'rx-constituents (rx-to-string 'orgmb1-atom t)))
  (terpri))
(let ((rx-constituents '((orgmb1-atom . "two"))))
  (prin1 (list 'rx-constituents (rx-to-string 'orgmb1-atom t)))
  (terpri))

(rx-define orgmb1-atom "first")
(prin1 (list 'rx-global (rx-to-string 'orgmb1-atom t)
             (rx-let-eval '((orgmb1-atom "local")) (rx-to-string 'orgmb1-atom t))))
(terpri)
(rx-define orgmb1-atom "second")
(prin1 (list 'rx-global (rx-to-string 'orgmb1-atom t)))
(terpri)

;; A dump that restores rx as data must still attach the memo to its owner.
(when (fboundp 'nlre--install-rx-cache)
  (let ((form '(seq (or line-start (any space ?-)) "*" (not space))))
    (rx-to-string form)
    (unless (and (hash-table-p nlre--rx-cache)
                 (gethash (cons form nil) nlre--rx-cache))
      (error "The restored rx translator did not cache a built-in form"))))

(when (fboundp 'nlre--window-syntax-substring)
  (with-temp-buffer
    (insert "日本")
    (put-text-property 1 2 'face 'bold)
    (when (text-properties-at 0 (nlre--window-syntax-substring 1 3))
      (error "A face property caused a regexp window to copy properties"))
    (let ((syntax (string-to-syntax "w")))
      (put-text-property 2 3 'syntax-table syntax)
      (unless (equal syntax (get-text-property 1 'syntax-table
                                               (nlre--window-syntax-substring 1 3)))
        (error "A regexp window lost a syntax property")))))
