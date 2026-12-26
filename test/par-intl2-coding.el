;;; par-intl2-coding.el --- every coding system, decode and encode -*- lexical-binding: t; -*-

;; One line per coding system and kind of input, holding a hash of all
;; results.  To see the results behind a differing line, run with
;; PAR_INTL2_DUMP="SYSTEM KIND" in the environment (or set the variable
;; `par-intl2-dump' to that string) and compare the printed items.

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

(defvar par-intl2-bytes
  (let (l) (dotimes (i 256) (push i l)) (apply #'unibyte-string (nreverse l))))

(defvar par-intl2-chars
  (let (l)
    (dotimes (i #x500) (push i l))
    (let ((i #x500))
      (while (< i #x30000)
        (unless (and (>= i #xd800) (< i #xe000)) (push i l))
        (setq i (+ i 97))))
    (dolist (c '(#xd7ff #xe000 #xfeff #xfffd #xfffe #xffff #x10000 #xfffff
                 #x10ffff #x110000 #x3fff7f #x3fff80 #x3fffff #x3000 #xff0d
                 #xff5e #x2015 #x2014 #x301c #xa5 #x203e #x5c #x7e #x4e00
                 #x3042 #x30a2 #xac00 #x0e01 #x05d0 #x0627 #x0905 #x0f40))
      (push c l))
    (nreverse l)))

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

(defun par-intl2-decode (string system)
  (par-intl2-result
   (lambda () (list (append (decode-coding-string string system) nil)
                    last-coding-system-used))))

(defun par-intl2-encode (string system)
  (par-intl2-result
   (lambda () (append (encode-coding-string string system) nil))))

(dolist (system (coding-system-list t))
  (par-intl2-emit system 'bytes (list (par-intl2-decode par-intl2-bytes system)))
  (let (items)
    (dolist (c par-intl2-chars)
      (push (par-intl2-encode (string c) system) items))
    (par-intl2-emit system 'chars (nreverse items)))
  (let ((items nil))
    (setq par-intl2-seed 1)
    (dotimes (_ 150)
      (let ((s (par-intl2-sample)))
        (push (list s (par-intl2-decode s system)) items)))
    (par-intl2-emit system 'samples (nreverse items)))
  (let ((items nil))
    (dolist (s '("" "a\nb\r\nc\rd\n" "é\nß" "abc λ я 中 日本語 한글 ﾊﾝｶｸ €\n"
                 "a€b中c" "+-&~{\\" "áàâãäå"))
      (let ((encoded (par-intl2-result (lambda () (encode-coding-string s system)))))
        (push (if (stringp encoded)
                  (list (append encoded nil) (par-intl2-decode encoded system))
                encoded)
              items)))
    (par-intl2-emit system 'text (nreverse items))))

;;; par-intl2-coding.el ends here
