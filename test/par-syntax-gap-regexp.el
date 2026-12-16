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
      ;; Keep this invariant scoped to the large-buffer direct path: small
      ;; syntax subjects intentionally prime the shared text memo.
      (insert "word text" (make-string 33000 ?x))
      (let* ((b (current-buffer))
             (first (null (nlre--nat-buffer-text b))))
        (goto-char 1) (skip-syntax-forward "w_")
        (let ((after-syntax (null (nelisp-buffer-tcache b)))
              (second (stringp (nlre--nat-buffer-text b))))
          (insert "x")
          (setq state (list first after-syntax second
                            (null (nlre--nat-buffer-text b))))))))
  (prin1 (cons 'regexp-own-deferral state)) (terpri))
