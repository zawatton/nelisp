;;; -*- lexical-binding: t; -*-

(defun par-coding-region-string (function coding text &optional inhibit)
  (with-temp-buffer
    (insert text)
    (put-text-property 1 2 'par-property t)
    (let ((last-coding-system-used 'previous)
          (inhibit-eol-conversion inhibit))
      (let ((result (funcall function (point-max) (point-min) coding t)))
        (list function coding inhibit (string-to-list result)
              (multibyte-string-p result) (get-text-property 0 'par-property result)
              (get-text-property 1 'par-property) last-coding-system-used)))))

(define-coding-system-alias 'par-coding-region-utf8 'utf-8)
(dolist (example '((decode-coding-region utf-8 "abc")
                   (decode-coding-region par-coding-region-utf8 "abc")
                   (decode-coding-region par-coding-region-utf8 "a\nb")
                   (decode-coding-region par-coding-region-utf8 "a\r\nb\rc")
                   (decode-coding-region par-coding-region-utf8 "a\nb\r\nc")
                   (decode-coding-region par-coding-region-utf8 "a\rb")
                   (decode-coding-region par-coding-region-utf8-unix "a\rb")
                   (decode-coding-region utf-8-dos "a\r\nb" t)
                   (encode-coding-region par-coding-region-utf8 "a\nb")
                   (encode-coding-region utf-8-dos "a\nb")
                   (encode-coding-region utf-8-mac "a\nb")))
  (prin1 (apply #'par-coding-region-string example))
  (terpri))

(dolist (function '(decode-coding-region encode-coding-region))
  (with-temp-buffer
    (insert (unibyte-string #xc3 #xa9 #xff))
    (let ((result (funcall function 1 (point-max) 'utf-8 t)))
      (prin1 (list 'bytes function (string-to-list result)
                   (multibyte-string-p result) last-coding-system-used)))
    (terpri)))

(with-temp-buffer
  (insert "a\r\nb")
  (let* ((observed nil)
         (last-coding-system-used 'previous)
         (after-change-functions
          (list (lambda (&rest _) (setq observed last-coding-system-used))))
         (length (decode-coding-region 1 (point-max) 'utf-8)))
    (prin1 (list 'in-place length (string-to-list (buffer-string))
                 observed last-coding-system-used)))
  (terpri))

(dolist (function '(decode-coding-region encode-coding-region))
  (with-temp-buffer
    (insert "abc")
    (let ((destination (generate-new-buffer " *par-coding-destination*"))
          events)
      (unwind-protect
          (progn
            (with-current-buffer destination
              (insert "xy")
              (goto-char 2)
              (setq before-change-functions
                    (list (lambda (&rest args) (push (list 'before (point) args) events)))
                    after-change-functions
                    (list (lambda (&rest args) (push (list 'after (point) args) events)))))
            (let ((length (funcall function 1 4 'utf-8 destination)))
              (prin1 (list 'destination function length (buffer-string)
                           (with-current-buffer destination (list (point) (buffer-string)))
                           (nreverse events))))
            (terpri))
        (kill-buffer destination)))))
