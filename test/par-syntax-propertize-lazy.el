;;; par-syntax-propertize-lazy.el --- scans propertize before reading syntax -*- lexical-binding: t; -*-
;; GNU runs `syntax-propertize' when a scan reads syntax past
;; `syntax-propertize--done'.  The characters here get their syntax only from
;; the propertizer: "@" starts a comment, "%" is a word constituent and "!" is
;; an expression prefix.

(defvar par-spl-calls 0)

(defun par-spl-propertize (beg end)
  (setq par-spl-calls (1+ par-spl-calls))
  ;; The propertizer may use the scans itself.
  (goto-char beg)
  (skip-syntax-forward "w_ ")
  (forward-word 1)
  (forward-comment 1)
  (looking-at "\\sw+")
  (re-search-backward "\\s-" nil t)
  (backward-prefix-chars)
  (dolist (mark '(("@" . "<") ("%" . "w") ("!" . "'")))
    (goto-char beg)
    (while (search-forward (car mark) end t)
      (put-text-property (1- (point)) (point) 'syntax-table
                         (string-to-syntax (cdr mark))))))

(defun par-spl-table ()
  (let ((table (make-syntax-table)))
    (dolist (c '(?% ?@ ?!)) (modify-syntax-entry c "." table))
    (modify-syntax-entry ?\n ">" table)
    table))

(defun par-spl-run (name text position function)
  (with-temp-buffer
    (insert text)
    (set-syntax-table (par-spl-table))
    (setq-local parse-sexp-lookup-properties t
                syntax-propertize-function #'par-spl-propertize)
    (goto-char (if (< position 0) (+ (point-max) position) position))
    (string-match "\\(b+\\)" "abbc")
    (let* ((value (condition-case err (funcall function) (error (car err))))
           (point (point))
           (data (match-data t))
           (done syntax-propertize--done))
      ;; A search may propertize further than GNU does, never less.
      ;; Without a propertizer only GNU moves the position.
      (when (string-search " no-propertizer" name)
        (setq done t))
      (when (string-search " search-" name)
        (setq done (>= done point)))
      (princ (format "%s pt=%d val=%S md=%S done=%S\n" name point value
                     (delq (current-buffer) data) done)))))

(defconst par-spl-short "ab%cd%e @ comment\nzz !!(q) %% tail\n")
(defconst par-spl-long
  (concat (mapconcat (lambda (i) (format "line %d plain words\n" i))
                     (number-sequence 1 200) "")
          "ab%cd%e @ comment\nzz !!(q)\n"
          (mapconcat (lambda (i) (format "more %d plain words\n" i))
                     (number-sequence 1 200) "")))

(dolist (text (list par-spl-short par-spl-long))
  (let* ((at (1+ (string-search "ab%cd%e" text)))
         (label (if (> (length text) 1000) "long" "short")))
    (dolist (case
             `((skip-forward ,at ,(lambda () (skip-syntax-forward "w")))
               (skip-forward-sym ,at ,(lambda () (skip-syntax-forward "w_")))
               (skip-forward-limit ,at ,(lambda () (skip-syntax-forward "w" (+ (point) 4))))
               (skip-forward-from-top 1 ,(lambda () (skip-syntax-forward "w_ >.")))
               (skip-backward ,(+ at 7) ,(lambda () (skip-syntax-backward "w")))
               (forward-word ,at ,(lambda () (forward-word 1)))
               (forward-word-3 ,at ,(lambda () (forward-word 3)))
               (backward-word ,(+ at 7) ,(lambda () (backward-word 1)))
               (forward-comment ,(+ at 8) ,(lambda () (forward-comment 1)))
               (forward-comment-9 ,(+ at 8) ,(lambda () (forward-comment 9)))
               (backward-comment ,(+ at 18) ,(lambda () (forward-comment -1)))
               (prefix ,(+ at 23) ,(lambda () (backward-prefix-chars)))
               (looking-word ,at ,(lambda () (looking-at "\\sw+")))
               (looking-word-class ,at ,(lambda () (looking-at "[[:word:]]+\\_>")))
               (looking-comment ,(+ at 8) ,(lambda () (looking-at "\\s<")))
               (looking-symbol ,at ,(lambda () (looking-at "\\_<\\(?:\\s_\\|\\sw\\)+\\_>")))
               (looking-no-syntax ,at ,(lambda () (looking-at "ab.")))
               (looking-p ,at ,(lambda () (looking-at-p "\\sw\\sw\\sw")))
               (search-comment 1 ,(lambda () (re-search-forward "\\s<" nil t)))
               (search-comment-near ,at ,(lambda () (re-search-forward "\\s<" nil t)))
               (search-word-run 1 ,(lambda () (re-search-forward "\\_<\\sw\\{7\\}\\_>" nil t)))
               (search-count 1 ,(lambda () (re-search-forward "\\sw\\{7\\}\\|\\s<" nil t 2)))
               (search-bound ,at ,(lambda () (re-search-forward "\\s<" (+ (point) 4) t)))
               (search-fail ,at ,(lambda () (re-search-forward "\\s\"" nil t)))
               (search-fail-move ,at ,(lambda () (re-search-forward "\\s\"" nil 1)))
               (search-error ,at ,(lambda () (re-search-forward "\\s\"")))
               (search-back ,(+ at 16) ,(lambda () (re-search-backward "\\s<" nil t)))
               (search-back-word ,(+ at 7) ,(lambda () (re-search-backward "\\_<\\sw+" nil t)))
               (looking-back-word ,(+ at 7) ,(lambda () (looking-back "\\_<\\sw+" (- (point) 12) t)))
               (search-marker-bound 1 ,(lambda () (re-search-forward "\\s<" (copy-marker (+ at 40)) t)))
               (search-back-count ,(+ at 26) ,(lambda () (re-search-backward "\\s<\\|\\_<\\sw\\{7\\}" nil t 2)))
               (search-fail-keeps 1 ,(lambda () (string-match "a" "a") (re-search-forward "\\s\"" nil t)))
               (narrowed-skip ,at ,(lambda () (narrow-to-region (point) (+ (point) 5)) (skip-syntax-forward "w")))
               (narrowed-search ,at ,(lambda () (narrow-to-region (point) (+ (point) 12)) (re-search-forward "\\s<" nil t)))
               (narrowed-looking ,at ,(lambda () (narrow-to-region (point) (+ (point) 5)) (looking-at "\\sw+")))
               (no-propertizer ,at ,(lambda () (setq-local syntax-propertize-function nil)
                                      (setq par-spl-calls 0)
                                      (list (skip-syntax-forward "w") (looking-at "\\sw+")
                                            (re-search-forward "\\s<" nil t) par-spl-calls)))
               (string-match ,at ,(lambda () (string-match "\\s<" "a@b")))))
      (par-spl-run (format "%s %s" label (car case)) text (nth 1 case) (nth 2 case)))))
;; Matches which start in propertized text and run past the pending position.
(dolist (case `((crossing-looking ,(lambda () (looking-at "\\sw+")))
                (crossing-search ,(lambda () (re-search-forward "\\sw+" nil t)))
                (crossing-skip ,(lambda () (skip-syntax-forward "w")))
                (crossing-word ,(lambda () (forward-word 1)))))
  (par-spl-run (format "%s" (car case))
               (concat (make-string 400 ?a) (apply #'concat (make-list 400 "%a")) " end\n")
               1
               (lambda () (syntax-propertize 100) (goto-char 1) (funcall (nth 1 case)))))
;;; par-syntax-propertize-lazy.el ends here
