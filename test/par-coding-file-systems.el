;;; par-coding-file-systems.el --- File coding conversions -*- lexical-binding: t; -*-

(defun par-coding-file-result (coding bytes)
  (let* ((decoded (decode-coding-string bytes coding))
         (used last-coding-system-used))
    (list (string-to-list decoded) (multibyte-string-p decoded) used
          (mapcar (lambda (pos) (get-text-property pos 'charset decoded))
                  (number-sequence 0 (1- (length decoded))))
          (string-to-list (encode-coding-string decoded coding)))))

(dolist (row '((utf-8-with-signature "a日本😀")
               (utf-16 "a日本😀") (utf-16le "a日本😀") (utf-16be "a日本😀")
               (euc-jis-2004 "a日本é") (iso-2022-jp-2 "a日本é한 ")
               (euc-kr "a日本한") (gb2312 "a中文é")
               (big5 "a臺灣") (cp950 "a臺灣")
               (raw-text "a日本") (emacs-internal "a日本") (no-conversion "a日本")
               (euc-jp "a日本é") (iso-2022-jp "a日本") (shift_jis "a日本")))
  (let* ((coding (car row))
         (text (concat (cadr row) "z\n"))
         (signature
          (cond ((eq coding 'utf-16le) (unibyte-string #xff #xfe))
                ((memq coding '(utf-16 utf-16be)) (unibyte-string #xfe #xff))
                (t (unibyte-string #xef #xbb #xbf)))))
    (condition-case err
        (let* ((encoded (encode-coding-string text coding))
               (without (if (string-prefix-p signature encoded)
                            (substring encoded (length signature)) encoded)))
          (prin1 (list coding (string-to-list encoded)
                       (par-coding-file-result coding without)
                       (par-coding-file-result coding (concat signature without)))))
      (error (prin1 (list coding (car err) (cdr err)))))
    (terpri)))
