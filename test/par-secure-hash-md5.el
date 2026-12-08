;;; par-secure-hash-md5.el --- MD5 string and buffer bytes -*- lexical-binding: t; -*-

(defun par-secure-hash-md5-values (object start end)
  (let ((coding-system-for-write (and enable-multibyte-characters 'utf-8-unix)))
    (list (md5 object start end 'utf-8-unix)
          (secure-hash 'md5 object start end)
          (append (secure-hash 'md5 object start end t) nil))))

(dolist (text (list "" (make-string 55 ?x) (make-string 56 ?x)
                    (make-string 64 ?x)
                    (unibyte-string 0 128 192 255 10)
                    "café 日本語 😃"
                    (concat "café" (string (unibyte-char-to-multibyte 255)) "字")))
  (prin1 (par-secure-hash-md5-values text nil nil))
  (terpri)
  (with-temp-buffer
    (set-buffer-multibyte (multibyte-string-p text))
    (insert "prefix" text " suffix")
    (let ((start 7) (end (+ 7 (length text))))
      (prin1 (par-secure-hash-md5-values (current-buffer) start end))
      (terpri))))
