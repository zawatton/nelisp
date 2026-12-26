;;; par-orgspeed-regexp-line.el --- searches of patterns that begin with .*? -*- lexical-binding: t; -*-

(defvar rl-patterns
  '(".*?\\(\\[#\\([A-C]\\|[0-9]\\)\\] ?\\)" ".*?x" ".*?x$" ".*?\\'" ".*?$" ".*?\\(?:^b\\)" ".*?\nb"
    ".*?b\\(.\\)\\1" ".*?\\<b" ".*?\\bb\\b" ".*?\\=b" ".*?\\`b" ".*?[^a]b" ".*?a*b" ".*?\\(?:b\\|\n\\)c"
    ".*?é" ".*?B" ".*?x\\|b" ".*?" ".*?\\(.*?\\)b" ".*x" "\\(.*?\\)x"))

(defvar rl-subjects
  '("" "a" "x" "ab" "aaaa" "[#A] t" "* TODO [#B] head" "no priority here\nbut [#C] here\n[#1]"
    "aaa\nbbb\nxx" "\n\n\n" "a\nb" "abbbc\n" "é\néé b" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\nzz[#A]x\n"
    "bXxB\nB" "cc\nbc\n c"))

(defun rl-data ()
  (mapcar (lambda (n) (and (integerp n) n)) (match-data t)))

(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (re rl-patterns)
      (let ((i 0))
        (dolist (s rl-subjects)
          (setq i (1+ i))
          (dolist (start '(0 1 5 -3))
            (when (<= (abs start) (length s))
              (princ (format "s %S %S %d %d %S\n" fold re i start
                             (and (string-match re s start) (rl-data))))))
          (with-temp-buffer
            (insert s)
            (dolist (gap (list (point-min) (/ (+ (point-min) (point-max)) 2) (point-max)))
              ;; Move the gap without changing the text.
              (goto-char gap) (insert "q") (delete-char -1)
              (dolist (from (list (point-min) (min (point-max) (+ (point-min) 3))))
                (goto-char from)
                (let (hits (n 0))
                  (while (and (< n 6) (re-search-forward re nil t))
                    (push (rl-data) hits)
                    (setq n (1+ n))
                    (when (= (match-beginning 0) (match-end 0))
                      (if (eobp) (setq n 9) (forward-char 1))))
                  (princ (format "b %S %S %d %d %d %S\n" fold re i gap from (nreverse hits))))
                (goto-char from)
                (princ (format "l %S %S\n" (and (looking-at re) (rl-data))
                               (progn (goto-char (point-max))
                                      (and (re-search-backward re nil t) (rl-data)))))
                )
              (goto-char (point-min))
              (let ((bound (max (point-min) (- (point-max) 4))))
                (princ (format "n %S\n" (and (re-search-forward re bound t) (rl-data))))))))))))
