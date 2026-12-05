;;; par-regexp-wide-native.el --- Multibyte regexp classes -*- lexical-binding: t; -*-

(defun journal-wide-regexp-string-hits (regexp text)
  (let ((start 0) hits)
    (while (and (<= start (length text)) (string-match regexp text start))
      (let ((beg (match-beginning 0)) (end (match-end 0)))
        (push (cons beg end) hits)
        (setq start (if (= beg end) (1+ end) end))))
    (nreverse hits)))

(defun journal-wide-regexp-buffer-hits (regexp)
  (goto-char (point-min))
  (let ((base (point-min)) hits done)
    (while (and (not done) (re-search-forward regexp nil t))
      (let ((beg (match-beginning 0)) (end (match-end 0)))
        (push (cons (- beg base) (- end base)) hits)
        (when (= beg end)
          (if (= end (point-max)) (setq done t) (forward-char 1)))))
    (nreverse hits)))

(defun journal-wide-regexp-native (regexp payload)
  (if (not (fboundp 'nelisp--rx-exec))
      t
    (let* ((fold (and case-fold-search t))
           (entry (or (nlre--nat-program-cls regexp fold)
                      (nlre--nat-program-syn regexp fold))))
      (and entry (nlre--nat-entry-ready entry)
           (not (eq t (nlre--nat-run entry payload 0 (length payload)
                                      nil (length payload))))))))

(defun journal-wide-regexp-native-at (regexp payload position)
  (if (not (fboundp 'nelisp--rx-exec))
      (eql position (string-match-p regexp payload position))
    (let ((entry (nlre--nat-anchored-program regexp (and case-fold-search t))))
      (if (and entry (nlre--nat-entry-ready entry))
          (let ((answer (nlre--nat-run entry payload position
                                      (length payload) t (length payload))))
            (if (eq answer t) 'declined (and answer t)))
        'declined))))


(let ((payload " Café日本　中文 link 日本link link日本 ९9 Ⅳ́ _ 🦊 aé #\tſK\n")
      (table (copy-syntax-table (standard-syntax-table)))
      (classes '("alnum" "alpha" "ascii" "blank" "cntrl" "digit" "graph"
                 "lower" "multibyte" "nonascii" "print" "punct" "space"
                 "unibyte" "upper" "word" "xdigit"))
      (patterns '("\\<" "\\>" "\\b" "\\B" "\\w+" "\\W+" "\\s-+" "\\S-+" "\\sw" "\\Sw"
                  "[^+[:space:][:alnum:]]+" "[[:space:]_]+" "[A-Zé]" "[^日本]")))
  (dolist (class classes)
    (push (concat "[[:" class ":]]+") patterns)
    (push (concat "[^[:" class ":]]+") patterns))
  (dolist (case-fold-search '(nil t))
    (dolist (pattern patterns)
      (let ((plain (with-syntax-table table
                     (journal-wide-regexp-string-hits pattern payload)))
            (buffer (with-temp-buffer
                      (set-syntax-table table)
                      (insert payload)
                      (journal-wide-regexp-buffer-hits pattern)))
            (narrowed (with-temp-buffer
                        (set-syntax-table table)
                        (insert "BEGV" payload "ZV")
                        (narrow-to-region 5 (+ 5 (length payload)))
                        (journal-wide-regexp-buffer-hits pattern))))
        (prin1 (list case-fold-search pattern plain
                     (if (equal plain buffer) 'same buffer)
                     (if (equal plain narrowed) 'same narrowed)))
        (terpri))))

  ;; Run the private entry as well so a portable fallback cannot satisfy
  ;; the positive native control. The second table changes a Latin-1 space
  ;; and a CJK word constituent to check that the matcher reads live syntax.
  (let ((case-fold-search nil))
    (dolist (pattern '("[[:space:]]+" "[^[:space:]]+" "[[:word:]]+" "[[:alnum:]]+"
                       "[[:alpha:]]+" "[[:blank:]]+" "\\<link" "link\\>" "\\b" "\\B"
                       "\\w+" "\\W+" "\\s-+" "\\S-+"))
      (prin1 (list 'native pattern (journal-wide-regexp-native pattern payload)))
      (terpri)))
  (with-temp-buffer
    (let ((table (copy-syntax-table))
          (case-fold-search nil))
      (modify-syntax-entry ?日 "_" table)
      (modify-syntax-entry ?é " " table)
      (set-syntax-table table)
      (insert payload)
      (dolist (pattern '("[[:space:]]+" "[[:word:]]+" "\\w+" "\\s_+" "\\<"))
        (prin1 (list 'changed-syntax pattern
                     (journal-wide-regexp-string-hits pattern payload)
                     (journal-wide-regexp-buffer-hits pattern)))
        (terpri)))))

(let ((case-fold-search nil))
  (dolist (payload '("日本" "aé" "日a" "a日" "🦊日" "日🦊"))
    (prin1 (cons payload
                 (mapcar (lambda (pattern)
                           (journal-wide-regexp-native-at pattern payload 1))
                         '("\\<" "\\>" "\\b" "\\B" "\\w" "\\W" "\\sw" "\\S-"))))
    (terpri)))
