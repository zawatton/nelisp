;; -*- lexical-binding: t -*-
(setq print-escape-control-characters t print-escape-newlines t)
(let ((f (make-temp-file "x")) (coding-system-for-write 'iso-2022-jp))
 (dolist (s '("あ" "日本" "aあ" "あa" "あ\nい" "éあ" "éあい" "\351あ"))
  (dolist (str '(nil t)) (with-temp-buffer (insert s) (if str (write-region s nil f nil 0) (write-region (point-min) (point-max) f nil 0)) 
   (princ (format "%S %S %S\n" s str (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally f) (buffer-string))))))))
