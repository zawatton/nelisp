;;; par-cxdef2-iso-2022-partial.el --- ISO-2022 decode parity -*- lexical-binding: t; -*-

(prin1 (list (decode-coding-string "\\e-Ai" (intern "iso-2022-7bit"))
             (decode-coding-string (unibyte-string 27 45 65 161)
                               (intern "iso-2022-7bit"))
             (decode-coding-string (unibyte-string 27 45 66 161)
                                   (intern "iso-2022-7bit"))
             (decode-coding-string (unibyte-string 27 36 66 36 34)
                                   (intern "iso-2022-7bit"))))
(terpri)
(prin1 (condition-case err
           (decode-coding-string "x" (intern "no-such-coding"))
         (error (list (car err) (cdr err)))))
(terpri)
