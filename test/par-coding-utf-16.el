;;; par-coding-utf-16.el --- UTF-16 with and without signatures -*- lexical-binding: t; -*-

(setq print-escape-newlines t print-escape-control-characters t)
(dolist (cs '(utf-16 utf-16le utf-16be utf-16le-with-signature utf-16be-with-signature utf-16le-dos utf-16-dos utf-16be-mac utf-16-unix))
 (dolist (s (list "a\nb" "日𠀋" "" (string #x3fff80 #x110000 #xd800 97) ))
  (let ((e (encode-coding-string s cs)))
    (princ (format "%S %S %S %S\n" cs s e last-coding-system-used))
    (princ (format "%S %S\n" (decode-coding-string e cs) last-coding-system-used))))
 (dolist (s (list "\377\376a\0" "\376\377\0a" "\377\376a\0b" "\0a\0" "a\0\r\0\n\0\r\0" "\0a\0\r\0\n\0\r" "\0a\0\r\0" "a\0\r\0b" "\330\0a" "\330\0\0a" "\0\330a\0" "\0\330\0\330\0\334" "\334\0\0a" "\330\0" "a" (string #x3fffff #x3ffffe #x3042 97 0) (string 97 #x3042 97 97) (string #x3fff80 #x3042)))
    (princ (format "%S %S %S %S\n" cs s (append (decode-coding-string s cs) nil) last-coding-system-used))))
