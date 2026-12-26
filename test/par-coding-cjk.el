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
