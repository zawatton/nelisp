;;; par-intl2-file.el --- file and region I/O with every coding system -*- lexical-binding: t; -*-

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

;; The runtime starts with a nil default (GNU: utf-8-unix).
(setq-default buffer-file-coding-system (quote utf-8-unix))
(defvar par-intl2-file (make-temp-file "par-intl2-"))

(defun par-intl2-bytes-of-file ()
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion))
      (insert-file-contents-literally par-intl2-file))
    (append (buffer-string) nil)))

(defun par-intl2-write (text system)
  (par-intl2-result
   (lambda ()
     (let ((coding-system-for-write system))
       (write-region text nil par-intl2-file nil 'silent))
     (list (par-intl2-bytes-of-file) last-coding-system-used))))

(defun par-intl2-read (bytes system)
  (par-intl2-result
   (lambda ()
     (let ((coding-system-for-write 'no-conversion))
       (write-region bytes nil par-intl2-file nil 'silent))
     (with-temp-buffer
       (let* ((coding-system-for-read system)
              (result (insert-file-contents par-intl2-file)))
         (list (cadr result) (append (buffer-string) nil) (point)
               last-coding-system-used buffer-file-coding-system))))))

(defun par-intl2-region (bytes system)
  (par-intl2-result
   (lambda ()
     (with-temp-buffer
       (insert (string-to-multibyte bytes))
       (decode-coding-region (point-min) (point-max) system)
       (let ((decoded (append (buffer-string) nil))
             (used last-coding-system-used))
         (encode-coding-region (point-min) (point-max) system)
         (list decoded used (append (buffer-string) nil)
               last-coding-system-used))))))

(defvar par-intl2-texts
  '("" "a\n" "a\nb\nc\n" "one\r\ntwo\n" "cr\rlf\n" "é λ я\n" "日本語 한글\n" "a€b\n"))

(defvar par-intl2-inputs
  (mapcar #'string-as-unibyte
          '("" "a\nb\n" "a\r\nb\r\n" "a\rb\r" "a\r\nb\n" "a\n\rb" "\r" "\r\n"
            "\303\251\r\n\316\273\r\n" "\357\273\277a\r\n" "\351t\351\r\n"
            "\033$B$\"\033(B\r\n" "\377\376a\0\r\0\n\0" "\201\100\r\n")))

(dolist (system (coding-system-list t))
  (par-intl2-emit system 'write
                  (mapcar (lambda (s) (par-intl2-write s system)) par-intl2-texts))
  (par-intl2-emit system 'read
                  (mapcar (lambda (s) (list s (par-intl2-read s system)))
                          par-intl2-inputs))
  (par-intl2-emit system 'region
                  (mapcar (lambda (s) (list s (par-intl2-region s system)))
                          par-intl2-inputs)))

(dolist (eol '(unix dos mac))
  (dolist (base '(undecided utf-8 utf-8-emacs raw-text no-conversion latin-1
                            prefer-utf-8 utf-8-auto utf-8-with-signature utf-16
                            iso-2022-jp sjis big5 euc-jp emacs-mule))
    (let ((system (intern-soft (format "%s-%s" base eol))))
      (when (and system (coding-system-p system))
        (par-intl2-emit system 'write
                        (mapcar (lambda (s) (par-intl2-write s system))
                                par-intl2-texts))
        (par-intl2-emit system 'read
                        (mapcar (lambda (s) (list s (par-intl2-read s system)))
                                par-intl2-inputs))
        (par-intl2-emit system 'region
                        (mapcar (lambda (s) (list s (par-intl2-region s system)))
                                par-intl2-inputs))))))

;; Detection while visiting.
(dolist (system '(nil undecided utf-8 prefer-utf-8))
  (let (items)
    (setq par-intl2-seed 7)
    (dotimes (_ 200)
      (let ((s (par-intl2-sample)))
        (push (list s (par-intl2-read s system)) items)))
    (par-intl2-emit system 'auto (nreverse items))))

(delete-file par-intl2-file)

;;; par-intl2-file.el ends here
