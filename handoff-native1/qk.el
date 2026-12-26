;; -*- lexical-binding: t -*-
(defmacro ti (tag f) `(let ((t0 (float-time)) (n 0)) (while (< (- (float-time) t0) 0.2) ,f (setq n (1+ n))) (princ (format "%-34s %9.3f ms\n" ,tag (/ (* 1000 (- (float-time) t0)) n)))))
(let* ((raw (encode-coding-string (apply #'concat (make-list 15000 "日本語のテキスト、カタカナ混じり。\n")) 'utf-8)) (txt (decode-coding-string raw 'utf-8)))
 (ti "search ED" (string-search "\355" raw)) (ti "match ED" (string-match-p "\355" raw)) (ti "match ED range" (string-match-p "\355[\240-\277]" raw)) (ti "surrogates decoded" (string-match-p "[\ud800-\udfff]" txt))
 (ti "match ctl" (string-match-p "[\0\e\016\017]" raw)) (ti "utf8p" (nelisp--load-external-utf8-p raw)) (ti "coding" (string-search "coding" raw)) (ti "head cookies" (files--file-read-coding "/tmp/x.txt" raw)) (ti "odd" (string-match-p "[^[:ascii:]]" raw)) (ti "eol" (files--detect-eol txt)) (ti "NUL" (string-search "\0" raw)) (ti "babyl" (string-match-p "\\`\\(\xEF\xBB\xBF\\|;ELC\\)" raw))
 (dolist (e auto-coding-regexp-alist) (ti (format "re %S" (car e)) (string-match-p (car e) raw))))
