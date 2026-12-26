;;; par-coding-cjk.el --- CJK coding systems both ways -*- lexical-binding: t; -*-

(setq print-escape-newlines t print-escape-nonascii nil print-escape-control-characters t)
(dolist (cs '(euc-jp iso-2022-jp shift_jis cp932 iso-2022-jp-2 iso-2022-jp-3 iso-2022-7bit iso-2022-7bit-ss2 iso-2022-7bit-lock iso-2022-8bit-ss2 euc-jis-2004 shift_jis-2004 iso-2022-kr euc-kr korean-cp949 johab big5 cp950 big5-hkscs gb2312 gbk gb18030 iso-2022-cn iso-2022-cn-ext chinese-hz euc-tw eucjp-ms japanese-iso-7bit-1978-irv iso-2022-jp-1978-irv ctext compound-text-with-extensions utf-7 utf-7-imap viqr x-ctext iso-8859-1))
  (dolist (eol (if (memq cs '(euc-jp iso-2022-jp shift_jis big5 utf-7)) '(nil -unix -dos -mac) '(nil)))
   (let ((c (if eol (intern (format "%s%s" cs eol)) cs)))
    (dolist (s (list (string #x3fffe9 32 233) "日本語 ABC" "カタカナ\nabc\n" "ｱｲｳ半角" "€é中文简体\n한국어" "\t~\\¥‾" "" "abc" "a\nb"  "①②髙﨑" "Tiếng Việt" "𠀋𡈽" "漢\r\n字\r"))
      (let* ((last-coding-system-used 'x)
             (e (condition-case err (encode-coding-string s c) (error err)))
             (l1 last-coding-system-used)
             (d (and (stringp e) (condition-case err (decode-coding-string e c) (error err)))))
        (princ (format "%S %S %S %S %S %S\n" c s e l1 d last-coding-system-used)))))))

;; emacs-mule composition sequences, old and new.
(dolist (bytes (list "\200\241\351\240\341" "a\200\241\351\241\350z" "\200\362\244\242\201\351\201\350z" "\200\377\241\351\261\241\350z"
                     "\200\363\246\242\201\351\201\350\201\351\201\350" "\200\364\246\241\201\351\201\350z" "\200\365\247\241\201\351\261\261\201\350z"
                     "\200" "\200a" "\200\362" "\200\241\351\200\241\350" "\200\241\351\240\341z" "\200\241\351\241\350z" "\200\241\351\240\341\n"
                     "\200\241\351z" "\200\241\351\241\350" "a\200\241\351\241\350" "\200\362\244\242\201\351\201\350" "\200\362\244\242\201\351"
                     "\200\362\244\242\201\351z" "\200\377\241\351\261\241\350" "\200\377\240\341\261\240\342z" "\200\364\246\241\201\351\201\350"
                     "\200\365\251\241\201\351\041\041\201\350z" "\201\351\200\362\244\242\201\351\201\350\201\351"))
  (let ((s (decode-coding-string (string-as-unibyte bytes) 'emacs-mule)) (i 0) (runs nil))
    (while (< i (length s))
      (let ((n (or (next-property-change i s) (length s))))
        (push (list i n (text-properties-at i s)) runs) (setq i n)))
    (princ (format "mule-composition %S %S %S\n" (append bytes nil) (append s nil) (nreverse runs)))))

;; The decoder ends a `charset' run where its work area is full.
(dolist (s (list "¥～¥漢a" "アaＡ漢～①" "¥㈱Ａ～Ａ aa" "Ａ
¥漢 ～㈱漢～①¥
アアaＡＡあ¥～a¥" "① ¥¥～ あ①①
ｱあ漢" "アｱ①ｱ
ｱｱ①～
①～あ①¥①あ ～" "
 ｱ㈱①aあｱ漢Ａア～¥Ａaア" "ｱaあア～あ
a漢Ａ¥a①アa " "～ｱ漢Ａ㈱漢～Ａ①ｱア
①㈱Ａ漢aあ" "漢あｱaあa" "¥ア①ｱ①漢あ㈱Ａ" "①漢 
漢①① ㈱①" "ア㈱
漢あaＡ～あＡアあ aア" "漢㈱㈱①漢 ～aＡ ～ｱ

" "¥ ¥ア～ｱ Ａ¥a a" "
～～a ｱアｱ¥①①アア漢ｱ㈱～①漢" "～¥①㈱ アｱ
漢Ａ～ｱ～ｱ漢 漢a①¥ｱ" "～～アアｱｱ
①㈱アアＡ ア漢あＡ" "漢①¥

あ 漢漢漢あ～ 漢アｱｱ
～ ア¥漢ア" "ｱa①ｱa～アあ  ¥" "ｱ漢①ｱアアＡ aｱ
①

①ｱ漢あ～あ㈱aＡ" "①ｱaあ
①ア¥Ａ 漢
 ㈱ ｱ¥ ¥ア
" "㈱㈱

漢アaa
漢¥漢" "～あｱＡ漢¥ア～
あ㈱aｱ～㈱Ａ㈱①㈱漢Ａ" "ｱ～aa ｱ～ＡあＡ㈱漢あ
①a漢¥¥㈱Ａあ" "Ａ漢ｱ～" "ｱｱ㈱㈱aaアＡa～
あ漢㈱あ～㈱" "～¥aアa
あアあｱ～～¥¥
①アＡ～㈱ｱ
aＡ" "①①あｱ
" "アＡ
あ漢ｱ¥
" " ①aア漢漢¥ｱ漢アア～Ａｱ" "a①㈱Ａ～ 漢  ①ア漢a" "ｱ
ｱＡ ¥aＡ㈱" "あ①¥漢" "①アあ
Ａア㈱¥a
あア" "①" " 漢aア" "①¥ ～" "㈱㈱¥¥①Ａ漢①①Ａa漢aＡ㈱あ" "a ア～①㈱あ～¥ア漢㈱～アあ①" "¥¥ ア" "¥あｱ ～①ｱ～" " ㈱①ｱa¥ｱあ①漢①ア
¥" "Ａaｱ①あa漢ア" "Ａア漢
" "
a①ｱa¥ ①①あ～あ " "a㈱" "漢aa ア～
あアＡＡア㈱～" "漢あ" "Ａｱ①

 
" "漢a～
ｱ漢Ａ
あアa" "¥㈱漢㈱①ｱｱＡ" "～Ａ㈱漢aあ
¥
①" "ｱｱＡ" "①～㈱
～ア" " ¥
   ア～～ア" "ｱアＡ¥アaああ" "ア①¥漢aaあ①aＡ①①¥①" " 
 a" "¥アa Ａアｱ漢～ aaa㈱Ａ①
あ¥①¥"))
  (let ((b (encode-coding-string s 'cp932)) (i 0))
    (princ (format "cp932-runs %S %S\n" (object-intervals (decode-coding-string b 'cp932))
                   (with-temp-buffer (insert (string-to-multibyte b)) (decode-coding-region (point-min) (point-max) 'cp932) (object-intervals (buffer-string)))))))

;; Malformed `emacs-mule': the leading code 0 and the components 1 and 2 after
;; #xA0, the work area of the decoder, short four-byte sequences and a rule
;; composition whose last rule is invalid.
(dolist (l '((128 160 128 242 160 161) (128 160 128 242 160 161 98) (128 160 128 129 233 160 176 128)
             (128 160 129 128 97 177) (128 160 129 161 177 129) (128 160 129 242 245 255)
             (128 160 130 225 129 177) (128 160 130 160 130 146 129) (128 160 13 10 129 241 160 247)
             (130 162 13 10 129 246 247) (129 255 146 246 245 243) (246 129 255 13 97 146 176 161 246 245 243)
             (157 129 225) (156 129 160) (128 255 241 162 160 160 233 129 245 246) (128 255 255 233 160 128 242)))
  (dolist (coding '(emacs-mule emacs-mule-dos))
    (let ((s (decode-coding-string (apply #'unibyte-string l) coding)))
      (princ (format "mule-bad %S %S %S %S\n" coding l (append s nil)
                     ;; Runs of equal properties, however they are split.
                     (let ((i 0) (out nil))
                       (while (< i (length s))
                         (let ((n (or (next-property-change i s) (length s)))
                               (plist (text-properties-at i s)))
                           (if (and out (equal (nth 2 (car out)) plist))
                               (setcar (cdr (car out)) n)
                             (push (list i n plist) out))
                           (setq i n)))
                       (nreverse out)))))))
