;; -*- lexical-binding: t -*-
(defvar jt (let ((s "日本語のテキスト、カタカナ混じり。ASCII text も少し。漢字かな交じり文\n") (r "")) (dotimes (_ 280) (setq r (concat r s))) r))
(defmacro ti (tag f) `(let ((t0 (float-time)) (n 0)) (while (< (- (float-time) t0) 0.4) ,f (setq n (1+ n))) (princ (format "%-28s %8.2f ms\n" ,tag (/ (* 1000 (- (float-time) t0)) n)))))
(dolist (cs '(euc-jp shift_jis iso-2022-jp cp932 utf-16 big5 gb18030 euc-kr utf-8))
 (let ((e (encode-coding-string jt cs))) 
  (ti (format "enc %s" cs) (encode-coding-string jt cs)) (ti (format "dec %s" cs) (decode-coding-string e cs)) (ti (format "undecided %s" cs) (decode-coding-string e 'undecided)) (ti (format "detect %s" cs) (detect-coding-string e))))
(let ((e (make-string 28000 ?a))) (ti "ascii undecided" (decode-coding-string e 'undecided)) (ti "ascii detect" (detect-coding-string e)) (ti "ascii enc euc" (encode-coding-string e 'euc-jp)) (ti "ascii dec euc" (decode-coding-string e 'euc-jp)))
