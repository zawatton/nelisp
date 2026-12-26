;; -*- lexical-binding: t -*-
(defvar f "/tmp/w/codf.dat")
(dolist (pri '(nil (utf-8-auto) (iso-latin-1) (sjis) (utf-8-with-signature)))
 (with-coding-priority pri
  (dolist (bytes (list "a\303\251\n" "a\303\251\377\n" "a\303\251\200\n" "\303\251 \303\n" "\351t\351\n" "\200\201\n" "\351\200\n" "\303\251\303\251\303\251\240\n" "\357\273\277\303\251\r\n" "\357\273\277" "\0\303\251" "abc\r\n" "abc\0\n" "\e$B\"\e(B\n" "\244\242\217\253\261\n" (apply #'unibyte-string (number-sequence 0 255)) (apply #'unibyte-string (number-sequence 1 255)) (apply #'unibyte-string (number-sequence 128 255)) "\202\240\202\242\r" "\302\200\n" "\360\237\230\200\n" "\364\220\200\200\n" "\355\240\200\n" "\300\200\n" ""))
   (let ((coding-system-for-write 'no-conversion)) (write-region bytes nil f nil 0))
   (dolist (rd '(nil undecided utf-8-auto prefer-utf-8 utf-8 raw-text undecided-dos))
    (let ((coding-system-for-read rd))
     (princ (format "%S\n" (list pri (if (> (length bytes) 20) (aref bytes 0) bytes) rd (with-temp-buffer (insert-file-contents f) (list buffer-file-coding-system (md5 (buffer-string) nil nil 'utf-8-emacs) (point-max)))
      (condition-case e (let ((s (decode-coding-string bytes rd))) (list last-coding-system-used (md5 s nil nil 'utf-8-emacs))) (error e))))))))))
