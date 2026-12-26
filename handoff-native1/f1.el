;; -*- lexical-binding: t -*-
(princ (format "%S %S %S\n" current-language-environment locale-coding-system (coding-system-priority-list)))
(dolist (cs '(euc-jp shift_jis cp932 iso-2022-jp utf-8 utf-16 utf-16le latin-1))
 (let ((f (make-temp-file "x")) (coding-system-for-write 'no-conversion))
  (dolist (s (if (eq cs 'latin-1) '("caf\351 \340 la\n") '("日本語のテキスト\nカタカナ" "漢字\r\n" "ｶﾅ\n")))
  (let ((b (if (eq cs 'latin-1) s (encode-coding-string s cs)))) (write-region b nil f nil 0)
  (with-temp-buffer (insert-file-contents f) (princ (format "%s %S %S\n" cs (buffer-string) last-coding-system-used)))))
 (delete-file f)))
