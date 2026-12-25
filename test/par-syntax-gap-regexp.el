;;; par-syntax-gap-regexp.el --- bounded regexp after gap syntax reads -*- lexical-binding: t; -*-
(setq print-escape-newlines t)

;; Forward windows must preserve captures and the character after a bound
;; when a match ends exactly at that bound. Recheck around both window sizes.
(dolist (wide '(nil t))
  (dolist (size '(255 256 257 511 512 513 2047 2048 2049))
    (with-temp-buffer
      (when wide (insert "語"))
      (insert (make-string size ?x) "ab123\noutside")
      (let* ((extra (if wide 1 0))
             (limit (+ extra size 6))
             (regexp "\\(\\(?:ab\\|cd\\)\\)\\([0-9]+\\)$")
             (parse-sexp-lookup-properties t)
             (case-fold-search nil))
        (setq-local syntax-propertize-function nil)
        (goto-char 1) (skip-syntax-forward "w_")
        ;; Invalidate a pre-existing snapshot without changing the text.
        (goto-char 1) (insert "!") (delete-char -1)
        (let ((result (re-search-forward regexp limit t))
              (registers (match-data t)))
          (goto-char (+ extra size 1))
          (let ((anchored (looking-at "\\(?:ab\\|cd\\)[0-9]+$")))
            (goto-char 1)
            (prin1 (list 'bounded wide size result registers anchored
                         (re-search-forward regexp (- limit 2) t) (point)))
            (terpri)))))))

;; Syntax scans may visit an edit tick, but the regexp provider still owns
;; deferral and materialization. GNU has no private provider to inspect.
(let ((state '(t t t t)))
  (when (fboundp 'nlre--nat-buffer-text)
    (with-temp-buffer
      ;; No snapshot is created by a small-buffer syntax scan either.
      (insert "word text" (make-string 22000 ?x))
      (let* ((b (current-buffer))
             (first (null (nlre--nat-buffer-text b))))
        (goto-char 1) (skip-syntax-forward "w_")
        (let ((after-syntax (null (nelisp-buffer-tcache b)))
              (second (stringp (nlre--nat-buffer-text b))))
          (insert "x")
          (setq state (list first after-syntax second
                            (null (nlre--nat-buffer-text b))))))))
  (prin1 (cons 'regexp-own-deferral state)) (terpri))

;; Deferred native windows close at a real newline. Greedy alternatives may
;; be unbounded within a line; absolute bounds and cross-line atoms must not
;; acquire the window's edges as their own string bounds.
(dolist (wide '(nil t))
  (dolist (width '(31 255 256 257 2047 2048 2049))
    (with-temp-buffer
      (insert "z\n")
      (when wide (insert "語\n"))
      (dotimes (_ 80) (insert (make-string width ?x) "\n"))
      (insert "abbbb\nOUTSIDE")
      (let ((limit (save-excursion (goto-char (point-max)) (line-beginning-position)))
            (case-fold-search nil))
        (goto-char 3) (insert "!") (delete-char -1)
        (goto-char 2)
        (let ((hit (re-search-forward "\\(ab+\\)$" limit t))
              (registers (match-data t)))
          ;; Check match-data inhibition on the bounded native path. Long
          ;; lines above its budget exercise ordinary matching/captures only.
          (let ((preserved 'match-only))
            (when (< width 1024)
              (string-match "\\(keep\\)" "keep")
              (let ((saved (match-data t)))
                (goto-char 3) (insert "!") (delete-char -1)
                (goto-char 2)
                (let ((inhibit-changing-match-data t))
                  (re-search-forward "\\(ab+\\)$" limit t))
                (setq preserved (equal saved (match-data t)))))
            (prin1 (list 'line-windows wide width hit registers preserved (point)))
            (terpri)))))))

(with-temp-buffer
  (insert "x abcd z")
  (let ((pattern "\\`abcd\\|abcd\\'") (case-fold-search nil))
    (goto-char 3)
    (let ((miss (re-search-forward pattern 7 t)) (unchanged (point)))
      (goto-char 3)
      (let ((condition (condition-case e (re-search-forward pattern 7 nil)
                         (search-failed (car e)))))
        (goto-char 3)
        (prin1 (list 'bounded-absolute-anchors miss unchanged condition
                     (re-search-forward pattern 7 'move) (point)))
        (terpri)))))

(with-temp-buffer
  (insert (make-string 4096 ?x) "\na\nb\n")
  (goto-char 2)
  (let ((case-fold-search nil))
    (prin1 (list 'cross-line-fallback
                 (re-search-forward "a\nb" nil t) (match-data t)))
    (terpri)))

(let* ((patterns '("\\(?:ab+\\|[0-9]\\{2,4\\}\\)$"
                   "\\`ab\\|cd\\'" "a\nb" "[^x]+" "[[:space:]]+"
                   "\\(ab\\)\\1" "\\sw+" "[^\n]*"))
       (proofs '(t nil nil nil nil nil nil t)))
  (when (boundp 'nelisp--current-buffer)
    (unless (fboundp 'nlre--nat-line-local-node-p)
      (error "Deferred line-window proof provider is missing"))
    (let ((nlre--fold nil) (nlre--translate-table nil))
      (setq proofs (mapcar (lambda (pattern)
                            (nlre--nat-line-local-node-p
                             (aref (nlre--parse-tree pattern nil) 4)))
                          patterns))))
  (prin1 (cons 'line-window-proofs proofs)) (terpri))

(with-temp-buffer
  (dotimes (_ 1000) (insert "plain\n"))
  (let ((pattern "absent+$") (case-fold-search nil))
    (goto-char 2)
    (let ((miss (re-search-forward pattern nil t)) (unchanged (point)))
      (goto-char 3) (insert "!") (delete-char -1)
      (goto-char 2)
      (let ((condition (condition-case e (re-search-forward pattern nil nil)
                         (search-failed (car e)))))
        (goto-char 3) (insert "!") (delete-char -1)
        (goto-char 2)
        (prin1 (list 'line-window-miss miss unchanged condition
                     (re-search-forward pattern nil 'move) (point)))
        (terpri)))))

(with-temp-buffer
  (insert "z " (make-string 4096 ?x) "needle")
  (let ((case-fold-search nil))
    (string-match "\\(keep\\)" "keep")
    (let ((saved (match-data t)))
      (goto-char 2)
      (let ((inhibit-changing-match-data t))
        (re-search-forward "\\(needle\\)" nil t))
      (prin1 (list 'fixed-window-inhibit (equal saved (match-data t)) (point)))
      (terpri))))

(with-temp-buffer
  (dotimes (_ 20) (insert (make-string 300 ?x) "\n"))
  (goto-char 2)
  (let ((case-fold-search nil))
    (let ((end (re-search-forward "$" nil t)) (registers (match-data t)))
      (goto-char 3) (insert "!") (delete-char -1)
      (goto-char 2)
      (prin1 (list 'line-window-zero-width end registers
                   (re-search-forward "^" nil t) (point)))
      (terpri))))

;; A deferred short window may borrow either contiguous side of the gap.
;; Check captures and line context before, after, and across every boundary.
(dolist (gap '(0 1 2 3 5 8 10 12 15))
  (with-temp-buffer
    (insert "x\nabbb 123\nlast\n")
    (goto-char (1+ gap)) (insert "!") (delete-char -1)
    (let ((case-fold-search nil)
          (tick (buffer-chars-modified-tick)))
      (goto-char 3)
      (let ((first (re-search-forward "\\(ab+\\)\\|\\([0-9]+\\)$" 11 t))
            (captures (match-data t)))
        (goto-char 7)
        (prin1 (list 'contiguous-gap gap first captures
                     (re-search-forward "\\([0-9]+\\)$" 11 t) (match-data t)))
        (terpri)
        (unless (= tick (buffer-chars-modified-tick))
          (error "Borrowed context changed the text tick"))
        (goto-char 2) (insert "!") (delete-char -1)
        (unless (equal (buffer-substring-no-properties 1 (point-max))
                       "x\nabbb 123\nlast\n")
          (error "Borrowed context changed logical buffer text"))))))

;; A gap at logical buffer start has no preceding character. The borrowed
;; byte must give line/symbol assertions the same context as string start.
(with-temp-buffer
  (insert "abbb\nend\n")
  (goto-char 1) (insert "!") (delete-char -1)
  (let ((case-fold-search nil))
    (prin1 (list 'gap-at-buffer-start
                 (re-search-forward "x\\|^\\(ab+\\)" nil t) (match-data t)))
    (terpri)))
