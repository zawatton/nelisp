;;; par-intl2-detect.el --- coding system detection -*- lexical-binding: t; -*-

;; See par-intl2-coding.el for PAR_INTL2_DUMP.

(defvar par-intl2-dump (getenv "PAR_INTL2_DUMP"))

(defvar par-intl2-seed 1)
(defun par-intl2-random (n)
  (setq par-intl2-seed (logand (+ (* par-intl2-seed 1103515245) 12345) #x7fffffff))
  (% (ash par-intl2-seed -8) n))

(defun par-intl2-result (function)
  (condition-case err (funcall function) (error (list 'error (car err)))))

(defun par-intl2-emit (system kind items)
  (let ((key (format "%s %s" system kind))
        (print-escape-newlines t)
        (print-escape-control-characters t))
    (if (equal key par-intl2-dump)
        (dolist (item items) (princ (format "%S\n" item)))
      (princ (format "%s %s\n" key (substring (md5 (format "%S" items)) 0 12))))))

;; Byte sequences with valid and broken multibyte and escape sequences.
(defvar par-intl2-pieces
  ["a" "b" " " "\n" "\r\n" "\r" "\t" "0" "!" "~" "\177" "\200" "\216" "\217"
   "\241" "\260\241" "\264\301" "\301\242" "\377" "\351" "\343\201\202" "\343\201"
   "\357\273\277" "\376\377" "\033(B" "\033(J" "\033$B" "\033$@" "\033$(D"
   "\033$)C" "\033$)A" "\033$A" "\033(I" "\033-A" "\033.A" "\033N" "\033O"
   "\033n" "\033o" "\016" "\017" "\033%G" "\033%@" "\033" "\033$" "\033(" "0l"
   "!!" "~{" "~}" "~~" "~\n" "+AOk-" "+-" "+" "&AOk-" "&-" "&" "a'" "a`" "\\"
   "\201\100" "\210\237" "\201" "\240" "\244\100" "\244\241" "\216\241\241\241"
   "\217\242\243" "\233" "\233[" "\0330" "\0331"])

(defun par-intl2-sample ()
  (let ((n (+ 1 (par-intl2-random 8))) l)
    (dotimes (_ n)
      (push (string-as-unibyte
             (aref par-intl2-pieces (par-intl2-random (length par-intl2-pieces))))
            l))
    (apply #'concat l)))


(defun par-intl2-detect (string)
  (list (par-intl2-result (lambda () (detect-coding-string string)))
        (par-intl2-result (lambda () (detect-coding-string string t)))))

(defvar par-intl2-texts
  '("" "plain ascii\n" "plain ascii\r\n" "plain\r" "café naïve\n" "日本語テキスト\n"
    "中文测试一下\r\n" "한글 텍스트\n" "Ελληνικά\n" "Привет мир\n" "שלום עולם\n"
    "ไทย ภาษา\n" "ｱｲｳｴｵ\n" "a\nb\r\nc\r"))

;; Texts written by each coding system.
(dolist (system '(utf-8 utf-8-with-signature utf-16le-with-signature utf-16be-with-signature
                  utf-16le utf-16be iso-latin-1 koi8-r windows-1251 iso-2022-7bit
                  iso-2022-jp iso-2022-kr iso-2022-cn euc-jp euc-kr gb2312 big5
                  japanese-shift-jis emacs-mule utf-7 chinese-hz))
  (let (items)
    (dolist (s par-intl2-texts)
      (let ((bytes (par-intl2-result (lambda () (encode-coding-string s system)))))
        (push (if (stringp bytes) (list s (par-intl2-detect bytes)) bytes) items)))
    (par-intl2-emit system 'written (nreverse items))))

(dolist (priority '(nil utf-8 iso-latin-1 japanese-shift-jis euc-jp chinese-big5 utf-16le iso-2022-7bit))
  (with-coding-priority (if priority (list priority) nil)
    (let (items)
      (setq par-intl2-seed 7)
      (dotimes (_ 200)
        (let ((s (par-intl2-sample)))
          (push (list s (par-intl2-detect s)) items)))
      (dotimes (i 256)
        (let ((s (unibyte-string 97 i 98)))
          (push (list s (par-intl2-detect s)) items)))
      (dotimes (i 128)
        (dolist (second '(#x40 #xa1 #x80))
          (let ((s (unibyte-string (+ i 128) second 10)))
            (push (list s (par-intl2-detect s)) items))))
      (par-intl2-emit (or priority 'default) 'priority (nreverse items)))))

(dolist (s par-intl2-texts)
  (with-temp-buffer
    (insert s)
    (par-intl2-emit (format "%S" s) 'region
                    (list (par-intl2-result (lambda () (detect-coding-region (point-min) (point-max))))
                          (par-intl2-result (lambda () (detect-coding-region (point-min) (point-max) t)))
                          (par-intl2-result (lambda () (find-coding-systems-region (point-min) (point-max))))
                          (par-intl2-result (lambda () (find-coding-systems-string s)))
                          (par-intl2-result (lambda () (find-charset-string s)))))))

;;; par-intl2-detect.el ends here
