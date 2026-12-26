;;; par-intl2-dates.el --- time formatting, parsing and arithmetic -*- lexical-binding: t; -*-

(require 'parse-time)
(require 'iso8601)
(require 'time-date)

(defun par-intl2-hash (x) (substring (md5 (format "%S" x)) 0 10))
(defun par-intl2-try (f)
  (condition-case e (funcall f) (error (list 'error (car e)))))
(defun par-intl2-out (label items)
  (princ (format "%s %s %S\n" label (par-intl2-hash items) (seq-take items 3))))

(defvar par-intl2-seed 3)
(defun par-intl2-random (n)
  (setq par-intl2-seed (logand (+ (* par-intl2-seed 1103515245) 12345) #x7fffffff))
  (% (ash par-intl2-seed -8) n))

(defvar par-intl2-times
  (append
   (list 0 1 -1 59 3600 86399 86400 -86400 1000000000 1700000000 2147483647 2147483648
         -2147483649 4102444800 951782399 951782400 1711846799 1711846800 1729990800
         -62135596800 -62167219200 -62198755200 253402300799 253402300800 1234567890.5
         '(1 . 1000) '(-1 . 1000) '(26000 12345 678901 234000) '(1700000000123456789 . 1000000000))
   (let (l)
     (dotimes (_ 150)
       (push (- (* (par-intl2-random 1000000) (par-intl2-random 20000)) 8000000000) l))
     (nreverse l))))

(defvar par-intl2-zones
  (list nil t 0 3600 -3600 19800 -16200 '(3600 "ABC") "UTC0" "EST5EDT" "JST-9"
        "CET-1CEST,M3.5.0,M10.5.0/3" "Europe/Paris" "America/New_York" "Asia/Kolkata"
        "Australia/Lord_Howe" "Pacific/Apia" "America/St_Johns" 'wall))

;; Every conversion with every flag and width.
(defvar par-intl2-formats
  (let (l)
    (dolist (c (string-to-list "aAbBcCdDeFgGhHIjklmMnNpPqrRsStTuUVwWxXyYzZ%+"))
      (dolist (flag '("" "-" "_" "0" "^" "#" "+"))
        (dolist (width '("" "1" "3" "12"))
          (push (concat "%" flag width (string c)) l))))
    (dolist (s '("%E" "%Ec" "%EC" "%Ex" "%EX" "%Ey" "%EY" "%Od" "%Oe" "%OH" "%OI" "%Om" "%OM"
                 "%OS" "%Ou" "%OU" "%OV" "%Ow" "%OW" "%Oy" "%:z" "%::z" "%:::z" "%::::z"
                 "%3N" "%6N" "%9N" "%12N" "%-N" "%_3N" "%f" "%i" "%J" "%K" "%L" "%o" "%Q" "%v" "%"
                 "a%" "%-" "%10" "%Ea" "%Oa" "plain é中 text"))
      (push s l))
    (nreverse l)))

;; One hash per time and block of formats; PAR_INTL2_DUMP="I BLOCK" prints
;; the block.
(let ((i 0))
  (dolist (time (list 0 1700000000 -62198755200 253402300800
                      '(1700000000123456789 . 1000000000)))
    (let ((rest par-intl2-formats) (block 0))
      (while rest
        (let (rows)
          (dotimes (_ 28)
            (when rest
              (let ((f (pop rest)))
                ;; GNU 31.1 itself crashes on `%_F' and others for a
                ;; negative year, and on `%_1z' for any.
                (unless (or (and (= i 2) (string-prefix-p "%_" f))
                            (string-match-p "\\`%_[13]z" f))
                  (push (list f (par-intl2-try
                                 (lambda () (format-time-string f time t))))
                        rows)))))
          (setq rows (nreverse rows))
          (if (equal (getenv "PAR_INTL2_DUMP") (format "%d %d" i block))
              (dolist (row rows) (princ (format "%S\n" row)))
            (princ (format "F %d %d %S %s\n" i block (car (car rows))
                           (par-intl2-hash rows)))))
        (setq block (1+ block))))
    (setq i (1+ i))))

(dolist (zone par-intl2-zones)
  (par-intl2-out
   (format "Z %S format" zone)
   (mapcar (lambda (time)
             (par-intl2-try
              (lambda () (format-time-string "%F %T %a %j %U %V %G %z %Z %:z %s %N" time zone))))
           par-intl2-times))
  (par-intl2-out
   (format "Z %S decode" zone)
   (mapcar (lambda (time) (par-intl2-try (lambda () (decode-time time zone))))
           par-intl2-times))
  (par-intl2-out
   (format "Z %S decode-int" zone)
   (mapcar (lambda (time) (par-intl2-try (lambda () (decode-time time zone 'integer))))
           par-intl2-times))
  (par-intl2-out
   (format "Z %S string" zone)
   (mapcar (lambda (time)
             (par-intl2-try (lambda () (list (current-time-string time zone)
                                             (current-time-zone time zone)))))
           par-intl2-times))
  ;; encode-time of the decoded value, and out of range fields.
  (par-intl2-out
   (format "Z %S encode" zone)
   (mapcar (lambda (time)
             (par-intl2-try (lambda () (time-convert (encode-time (decode-time time zone))
                                                     'integer))))
           par-intl2-times))
  (par-intl2-out
   (format "Z %S fields" zone)
   (let (l)
     (dolist (year '(-5 0 1 1582 1899 1969 1970 2024 2038 2100 10000 3000000))
       (dolist (f '((0 0 0 1 1) (59 59 23 31 12) (60 60 24 32 13) (-1 -1 -1 0 0)
                    (0 30 2 31 3) (0 30 2 27 10) (0 0 0 29 2) (0 0 0 400 1)))
         (push (par-intl2-try
                (lambda ()
                  (time-convert (encode-time (append f (list year nil -1 zone))) 'integer)))
               l)
         (push (par-intl2-try
                (lambda ()
                  (time-convert (apply #'encode-time (append f (list year zone))) 'integer)))
               l)))
     (nreverse l))))

(princ (format "%S\n" (list (par-intl2-try (lambda () (encode-time '(1.5 0 0 1 1 2000 nil nil 0))))
                            (par-intl2-try (lambda () (encode-time '((1500 . 1000) 0 0 1 1 2000 nil nil 0))))
                            (par-intl2-try (lambda () (encode-time '(0 0 0 1 1))))
                            (par-intl2-try (lambda () (decode-time "x")))
                            (par-intl2-try (lambda () (format-time-string 5)))
                            (par-intl2-try (lambda () (float-time '(1 . 0))))
                            (par-intl2-try (lambda () (time-add 1.5 '(1 . 3))))
                            (par-intl2-try (lambda () (time-subtract '(100 . 10) 3)))
                            (par-intl2-try (lambda () (time-less-p 1 '(3 . 2))))
                            (par-intl2-try (lambda () (time-equal-p 1 1.0)))
                            (par-intl2-try (lambda () (mapcar (lambda (f) (time-convert 1.25 f))
                                                              '(nil t list integer 1000)))))))

;; Parsing.
(defvar par-intl2-strings
  '("2024-03-15T10:20:30Z" "2024-03-15 10:20:30" "Fri, 15 Mar 2024 10:20:30 +0900"
    "15 Mar 24 10:20 EST" "Mar 15 2024" "March 15, 2024 11:59 pm" "10:20:30.5" "2024-075"
    "2024-W11-5" "20240315T102030+0530" "Thu Jan  1 00:00:00 1970" "1970-01-01T00:00:00.123-08:00"
    "yesterday" "" "12/03/2024" "24:00:00" "2024-02-30" "--03-15" "---15" "-2024" "+002024-03"
    "20241" "2024-3-5" "T10" "T1020" "10h" "P1Y2M3DT4H5M6S" "P3W" "P0001-02-03T04:05:06"
    "2024-01-01/2024-02-01" "2024-01-01/P1D" "P1D/2024-01-01" "Z" "+09" "-05:30"
    "5 May 2000 midnight" "Sunday 3rd of June 1990 GMT"))

(dolist (s par-intl2-strings)
  (princ (format "%S\n" s))
  (dolist (f (list (cons "parse" #'parse-time-string)
                   (cons "tok" #'parse-time-tokenize)
                   (cons "d2t" #'date-to-time)
                   (cons "d2d" (lambda (s) (date-to-day s)))
                   (cons "iso" #'iso8601-parse)
                   (cons "date" #'iso8601-parse-date)
                   (cons "time" #'iso8601-parse-time)
                   (cons "zone" #'iso8601-parse-zone)
                   (cons "dur" #'iso8601-parse-duration)
                   (cons "int" #'iso8601-parse-interval)
                   (cons "valid" #'iso8601-valid-p)))
    (princ (format " %s %S\n" (car f) (par-intl2-try (lambda () (funcall (cdr f) s)))))))

;; Arithmetic on dates.
(dolist (time '(0 951782400 1700000000 -1000000000))
  (let ((d (decode-time time t)))
    (princ (format "%S\n" (list (time-to-days time) (time-to-day-in-year time)
                                (date-leap-year-p (nth 5 d))
                                (seconds-to-time time)
                                (days-between "2024-03-01" "2020-01-31")
                                (format-seconds "%y %d %h %m %s %z" (abs time))
                                (format-seconds "%Y, %D, %H, %M, %S%%" (abs time))
                                (format-seconds "%.2h:%.2m:%.2s" (mod time 86400))
                                (seconds-to-string (abs time))
                                (decoded-time-add d (make-decoded-time :month 1))
                                (decoded-time-add d (make-decoded-time :year -1 :day 40 :second 100))
                                (date-ordinal-to-time (nth 5 d) 60))))))

;;; par-intl2-dates.el ends here
