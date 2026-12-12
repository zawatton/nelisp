;;; par-mule-skk.el --- Binary search of the synthetic UTF-8 SKK dictionary -*- lexical-binding: t; -*-

(defun par-mule-skk-make-jisyo (file)
  "Reproduce the sorted, 3008-entry regression dictionary in FILE."
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert ";; -*- coding: utf-8 -*-\n;; okuri-ari entries.\n;; okuri-nasi entries.\n"
              "かんじ /漢字/幹事/感じ/\nせってい /設定/\n")
      (dotimes (last 80)
        (dotimes (first 38)
          (let ((index (+ (* first 80) last)))
            (when (< index 3000)
              (insert (format "てすと%c%c /試験%d/\n" (+ #x3042 last)
                              (+ #x3042 first) index))))))
      (insert "とうきょう /東京/\nにほんご /日本語/\nひらがな /平仮名/\n"
              "ぶんしょう /文章/\nへんかん /変換/\nほぞん /保存/\n"))))

(defun par-mule-skk-search-jisyo-file (file key)
  "Search the okuri-nasi part of (FILE . CODING) as DDSKK does.
Use the default 10000-character threshold for the final linear search."
  (with-temp-buffer
    (let ((coding-system-for-read (cdr file))
          (case-fold-search nil))
      (insert-file-contents (car file))
      (goto-char (point-min))
      (search-forward ";; okuri-nasi entries.\n")
      (let ((lo (point))
            (hi (point-max))
            (comparisons 0))
        (while (> (- hi lo) 10000)
          (goto-char (+ lo (/ (- hi lo) 2)))
          (beginning-of-line)
          (let* ((start (point))
                 (mid (buffer-substring-no-properties start (1- (search-forward " ")))))
            (setq comparisons (1+ comparisons))
            (if (string< (encode-coding-string key 'emacs-mule)
                         (encode-coding-string mid 'emacs-mule))
                (setq hi start)
              (setq lo start))))
        (unless (> comparisons 0)
          (error "SKK fixture did not exercise bisection"))
        (goto-char (1- lo))
        (when (search-forward (concat "\n" key " /") hi t)
          (split-string (buffer-substring-no-properties (point) (line-end-position)) "/" t))))))

(set-language-environment "Japanese")
(let ((fixture (expand-file-name "par-mule-jisyo.utf8" temporary-file-directory)))
  (unwind-protect
      (progn
        (par-mule-skk-make-jisyo fixture)
        (prin1 (par-mule-skk-search-jisyo-file (cons fixture 'utf-8) "かんじ"))
        (terpri))
    (when (file-exists-p fixture) (delete-file fixture))))
