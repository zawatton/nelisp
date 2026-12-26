;;; par-intl2-calendar.el --- calendar conversions, holidays and number formats -*- lexical-binding: t; -*-

(require 'calendar)
(require 'holidays)
(dolist (f '(cal-bahai cal-coptic cal-french cal-hebrew cal-islam cal-iso cal-julian
             cal-mayan cal-persia cal-china cal-dst cal-move solar lunar))
  (require f))

(defun par-intl2-hash (x) (substring (md5 (format "%S" x)) 0 10))
(defun par-intl2-try (f)
  (condition-case e (funcall f) (error (list 'error (car e)))))

(defvar par-intl2-dates
  (let (l)
    (dolist (d '((1 1 1) (10 4 1582) (10 15 1582) (2 28 1900) (2 29 2000) (1 1 1970)
                 (3 20 2024) (12 31 2099) (7 16 622) (9 22 1792) (1 1 9999) (8 13 -3113)))
      (push d l))
    (let ((n 1))
      (while (< n 800000)
        (push (calendar-gregorian-from-absolute n) l)
        (setq n (+ n 2731))))
    (nreverse l)))

(dolist (kind '((iso calendar-iso-date-string calendar-iso-from-absolute)
                (julian calendar-julian-date-string calendar-julian-from-absolute)
                (hebrew calendar-hebrew-date-string calendar-hebrew-from-absolute)
                (islamic calendar-islamic-date-string calendar-islamic-from-absolute)
                (persian calendar-persian-date-string calendar-persian-from-absolute)
                (bahai calendar-bahai-date-string calendar-bahai-from-absolute)
                (coptic calendar-coptic-date-string calendar-coptic-from-absolute)
                (ethiopic calendar-ethiopic-date-string calendar-ethiopic-from-absolute)
                (french calendar-french-date-string calendar-french-from-absolute)
                (mayan calendar-mayan-date-string calendar-mayan-long-count-from-absolute)
                (chinese calendar-chinese-date-string nil)
                (astro calendar-astro-date-string calendar-astro-from-absolute)
                (greg calendar-date-string calendar-gregorian-from-absolute)))
  (let (strings values)
    (dolist (d par-intl2-dates)
      (push (par-intl2-try (lambda () (funcall (nth 1 kind) d))) strings)
      (when (nth 2 kind)
        (push (par-intl2-try
               (lambda () (funcall (nth 2 kind) (calendar-absolute-from-gregorian d))))
              values)))
    (setq strings (nreverse strings) values (nreverse values))
    (princ (format "%s %s %S %S %s\n" (car kind) (par-intl2-hash strings)
                   (nth 2 strings) (nth 4 values) (par-intl2-hash values)))))

(dolist (year '(1 1752 1900 2000 2024 2025 2100))
  (let ((calendar-daylight-savings-starts nil))
    (princ (format "%d %S\n" year
                   (par-intl2-try
                    (lambda ()
                      (list (calendar-day-of-week (list 1 1 year))
                            (calendar-day-number (list 12 31 year))
                            (calendar-week-end-day)
                            (calendar-last-day-of-month 2 year)
                            (calendar-nth-named-day -1 1 5 year)
                            (calendar-nth-named-day 2 0 3 year)
                            (calendar-gregorian-from-absolute
                             (calendar-absolute-from-gregorian (list 3 1 year))))))))))

;; Holidays of every list, month by month.
(dolist (list '(holiday-general-holidays holiday-local-holidays holiday-christian-holidays
                holiday-hebrew-holidays holiday-islamic-holidays holiday-bahai-holidays
                holiday-oriental-holidays holiday-solar-holidays holiday-other-holidays))
  (let ((calendar-holidays (symbol-value list))
        (calendar-time-zone 0) (calendar-standard-time-zone-name "UTC")
        (calendar-daylight-time-zone-name "UTC") (calendar-daylight-savings-starts nil)
        (calendar-daylight-savings-ends nil) (calendar-daylight-time-offset 0)
        all)
    (dolist (year '(1999 2024 2030))
      (let (holidays)
        (setq holidays (par-intl2-try (lambda () (holiday-in-range
                                                  (calendar-absolute-from-gregorian (list 1 1 year))
                                                  (calendar-absolute-from-gregorian (list 12 31 year))))))
        (push holidays all)))
    (princ (format "%s %s %S\n" list (par-intl2-hash all) (seq-take (car all) 3)))))

;; Astronomy, at a fixed place.
(let ((calendar-latitude 51.5) (calendar-longitude -0.13) (calendar-location-name "L")
      (calendar-time-zone 0) (calendar-standard-time-zone-name "UTC")
      (calendar-daylight-time-zone-name "UTC") (calendar-daylight-savings-starts nil)
      (calendar-daylight-savings-ends nil) (calendar-daylight-time-offset 0))
  (dolist (d '((1 1 2024) (3 20 2024) (6 21 2025) (12 21 1999)))
    (princ (format "%S %S\n" d (par-intl2-try (lambda () (solar-sunrise-sunset-string d))))))
  (dolist (y '(2000 2024))
    (princ (format "%S\n" (par-intl2-try (lambda () (lunar-phase-list 3 y)))))
    (dotimes (k 4)
      (princ (format "%S\n" (par-intl2-try (lambda () (solar-equinoxes/solstices k y))))))))

;; A calendar buffer.
(dolist (my '((1 2024) (2 2000) (12 1999)))
  (with-temp-buffer
    (calendar-generate (car my) (cadr my))
    (princ (buffer-string))
    (terpri)))

;; Number formatting.
(dolist (fmt '("%d" "%5d" "%-5d|" "%05d" "%+d" "% d" "%x" "%X" "%#x" "%o" "%#o" "%b" "%#B"
               "%e" "%.0e" "%#.0e" "%f" "%.20f" "%#.0f" "%g" "%#g" "%.3g" "%10.4g" "%-+010.3f|"
               "%c" "%s" "%S" "%%" "%.3s" "%1$d %1$x" "%i" "%E" "%G" "%F" "%a"))
  (princ (format "%S %s\n" fmt
                 (par-intl2-hash
                  (mapcar (lambda (n) (par-intl2-try (lambda () (format fmt n))))
                          (list 0 1 -1 255 -255 1234567 most-positive-fixnum (expt 2 100)
                                (- (expt 10 30)) 0.0 -0.0 0.5 1.5 2.5 1e21 1e-7 123456.789
                                100.0 1.0e+INF -1.0e+INF 0.0e+NaN -0.0e+NaN 5e-324 1.7976931348623157e308))))))
(dolist (n '(0 1 999 1000 1023 1024 1500 1000000 1048576 123456789 -5 1.5e12 1e30))
  (princ (format "%S %S\n" n
                 (list (par-intl2-try (lambda () (file-size-human-readable n)))
                       (par-intl2-try (lambda () (file-size-human-readable n 'si)))
                       (par-intl2-try (lambda () (file-size-human-readable n 'iec " " "B")))
                       (par-intl2-try (lambda () (number-to-string n)))
                       (par-intl2-try (lambda () (format "%S" (float n))))))))
(dolist (s '("0" "1." "1.0" "+5" "-0" "#x1f" "1e3" "1.5e+NaN" "1e+INF" " 42 " "42abc" "" "-.5" "0x10" "١٢"))
  (princ (format "%S %S %S %S\n" s (string-to-number s) (string-to-number s 16)
                 (string-to-number s 2))))

;;; par-intl2-calendar.el ends here
