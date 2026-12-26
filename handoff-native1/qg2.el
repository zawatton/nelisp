;; -*- lexical-binding: t -*-
(setq print-escape-newlines t print-escape-control-characters t)
(dolist (s '("a\343\201\202\r\n" "\n\343\201\202\r\n" "\r\n\343\201\202\r\n" "\343\201\202\r\na\n" "a\r\343\201\202\n" "abc\n\343\201\202"))
 (let ((f (make-temp-file "x"))) (let ((coding-system-for-write 'no-conversion)) (write-region s nil f nil 0)) (with-temp-buffer (let ((coding-system-for-read 'utf-8-auto)) (insert-file-contents f)) (princ (format "%S %S %S\n" s (buffer-string) last-coding-system-used)))))
