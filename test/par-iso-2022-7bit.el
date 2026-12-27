;;; par-iso-2022-7bit.el --- ASCII and Japanese parts of iso-2022-7bit -*- lexical-binding: t; -*-

(prin1 (decode-coding-string "a\nb" 'iso-2022-7bit))
(terpri)
(prin1 (append (decode-coding-string "\e$B$\"$$\e(Bz\r\n" 'iso-2022-7bit-dos) nil))
(terpri)
(prin1 (append (encode-coding-string "a\nb" 'iso-2022-7bit-dos) nil))
(terpri)
(prin1 (with-temp-buffer
         (let ((file (make-temp-file "par-iso7")))
           (unwind-protect
               (progn
                 (let ((coding-system-for-write 'iso-2022-7bit))
                   (write-region "one\ntwo\n" nil file nil 'silent))
                 (let ((coding-system-for-read 'iso-2022-7bit))
                   (insert-file-contents file))
                 (buffer-string))
             (delete-file file)))))
(terpri)
