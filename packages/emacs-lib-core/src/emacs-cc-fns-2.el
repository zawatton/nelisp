;;; emacs-cc-fns-2.el --- GNU fns.c primitives, unit 2  -*- lexical-binding: t; -*-

;;; Code:

(defun emacs-cc-fns-2--hash-string (string)
  "Return a deterministic integer hash of STRING."
  (let ((h 5381) (i 0))
    (while (< i (length string))
      (setq h (logand 2147483647 (+ (* h 33) (aref string i)))
            i (1+ i)))
    h))

(defun emacs-cc-fns-2--load-average-values (text use-floats)
  "Read the first three fields of Linux load average TEXT."
  (let ((offset 0)
        (values nil))
    (dotimes (_ 3)
      (let* ((field (read-from-string text offset))
             (value (car field)))
        (unless (and (numberp value) (>= value 0))
          (error "Invalid load average field"))
        (setq offset (cdr field))
        (push (if use-floats (float value) (truncate (* value 100.0)))
              values)))
    (nreverse values)))

(unless (fboundp 'load-average)
  (defun load-average (&optional use-floats)
    "Return the one, five and fifteen minute system load averages.
Each value is multiplied by 100 and truncated to an integer.
When USE-FLOATS is non-nil, return the unscaled floats."
    (or (if (eq system-type 'darwin)
            (progn
              (require 'emacs-darwin-info)
              (let ((loads (emacs-darwin-info-load-average)))
                (if use-floats loads
                  (mapcar (lambda (x) (truncate (* x 100.0))) loads))))
          (and (fboundp 'rdf)
               (condition-case nil
                   (let ((text (rdf "/proc/loadavg")))
                     (when text
                       (emacs-cc-fns-2--load-average-values text use-floats)))
                 (error nil))))
        (error "load-average not implemented for this operating system"))))

(unless (fboundp 'locale-info)
  (defun locale-info (item)
    "Access locale data ITEM when available."
    (cond
      ((eq item 'codeset) (or (and (boundp 'locale-coding-system)
                         (symbolp locale-coding-system)
                         (symbol-name locale-coding-system)) "UTF-8"))
      ((eq item 'days) ["Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"])
      ((eq item 'months) ["January" "February" "March" "April" "May" "June"
                          "July" "August" "September" "October" "November" "December"])
      (t nil))))

(unless (fboundp 'secure-hash-algorithms)
  (defun secure-hash-algorithms ()
    "Return the algorithms supported by `secure-hash'."
    '(md5 sha1 sha224 sha256 sha384 sha512)))

(unless (fboundp 'sxhash-equal-including-properties)
  (defun sxhash-equal-including-properties (obj)
    "Return an integer hash code for OBJ suitable for equal-including-properties."
    (if (and (fboundp 'sxhash-equal) (not (stringp obj)))
        (sxhash-equal obj)
      (let ((text (if (stringp obj)
                      (concat (prin1-to-string (substring-no-properties obj))
                              (prin1-to-string
                               (let ((i 0) (props nil))
                                 (while (< i (length obj))
                                   (push (text-properties-at i obj) props)
                                   (setq i (1+ i)))
                                 (nreverse props))))
                    (prin1-to-string obj))))
        (if (fboundp 'sxhash-equal)
            (sxhash-equal text)
          (emacs-cc-fns-2--hash-string text))))))

(provide 'emacs-cc-fns-2)
;;; emacs-cc-fns-2.el ends here
