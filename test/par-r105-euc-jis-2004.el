;;; -*- lexical-binding: t; -*-

;; Plane 1 (JIS X 0208 and JIS X 0213), plane 2 and SS2.
(dolist (octets '((164 162 176 161 207 212 143 161 161 142 182)
                  (142 224 161) (142 254 164) (143 161)
                  (164 162 164) (65 66)))
  (let* ((coding 'euc-jis-2004)
         (decoded (decode-coding-string (apply #'unibyte-string octets) coding)))
    (prin1 (list (coding-system-p coding)
                 (string-to-list decoded)
                 (let (charsets)
                   (dotimes (index (length decoded))
                     (push (get-text-property index 'charset decoded) charsets))
                   (nreverse charsets))
                 (string-to-list (encode-coding-string decoded coding))))
    (terpri)))

;; Model a UTF-8 dictionary opened with DDSKK's EUC-JIS-2004 fallback.
(let ((file (make-temp-file "par-r105-jisyo-")))
  (unwind-protect
      (progn
        (let ((coding-system-for-write 'utf-8-unix))
          (write-region ";; -*- coding: utf-8 -*-\nあい /愛/\nかんじ /漢字/\n"
                        nil file nil 'silent))
        (let ((coding-system-for-read 'euc-jis-2004))
          (with-temp-buffer
            (insert-file-contents file)
            (let ((text (buffer-string)))
              (prin1 (list (length text)
                           (string-to-list (substring text 26 30))))
              (terpri)))))
    (delete-file file)))
