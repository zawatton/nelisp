;;; par-ops1-time-current.el --- current-time-string padding and cache edges -*- lexical-binding: t; -*-

(defun par-ops1-time-current-row (label time zone)
  (prin1 (list label zone (current-time-string time zone)))
  (terpri))

(let ((process-environment (copy-sequence process-environment)))
  ;; Exercise the default-zone path and explicit UTC at both ends of the
  ;; cached year range, as well as single- and double-digit days.
  (setenv "TZ" "UTC0")
  (dolist (case '((day-1 1 1 2024)
                  (day-9 9 1 2024)
                  (day-10 10 1 2024)
                  (year-999 1 1 999)
                  (year-1000 1 1 1000)
                  (year-9999 1 1 9999)
                  (year-10000 1 1 10000)))
    (let* ((label (car case))
           (time (encode-time 0 0 0 (nth 1 case) (nth 2 case) (nth 3 case))))
      (par-ops1-time-current-row label time nil)
      (par-ops1-time-current-row label time t))))

(let* ((time (encode-time 0 0 0 1 1 2024))
       (first (current-time-string time t))
       (second (current-time-string time t)))
  (prin1 (list 'fresh-string (equal first second) (eq first second)))
  (terpri))

(fset 'par-ops1-time-current-call
      (byte-compile '(lambda (time zone) (current-time-string time zone))))
(unless (byte-code-function-p (symbol-function 'par-ops1-time-current-call))
  (error "Expected byte-compiled current-time-string caller"))

(let* ((time (encode-time 0 0 0 1 1 2024))
       (before (par-ops1-time-current-call time t))
       (original (symbol-function 'current-time-string)))
  (unwind-protect
      (progn
        (fset 'current-time-string (lambda (_time _zone) "redefined"))
        (prin1 (list 'redefinition before
                     (par-ops1-time-current-call time t)))
        (terpri))
    (fset 'current-time-string original)))

(dolist (multibyte '(nil t))
  (with-temp-buffer
    (set-buffer-multibyte multibyte)
    (let ((result (current-time-string (encode-time 0 0 0 1 1 2024) t)))
      (prin1 (list 'buffer-multibyte multibyte
                   (multibyte-string-p result) result))
      (terpri))))
