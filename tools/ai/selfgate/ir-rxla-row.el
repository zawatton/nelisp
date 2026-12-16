;;; ir-rxla-row.el --- Warmed Org heading regexp -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-rxla (n)
  "Match a warmed heading regexp at the beginning of a buffer N times."
  (with-temp-buffer
    (insert "** Heading\nSome text\n")
    (goto-char (point-min))
    (let ((run (byte-compile
                '(lambda (n regexp)
                   (dotimes (_ n)
                     (setq selfgate-sink (looking-at regexp))))))
          (regexp "^\\*+"))
      (buffer-string)
      (funcall run 20 regexp)
      (unless (and selfgate-sink (= (match-end 0) 3))
        (error "Unexpected warm heading match"))
      (funcall run n regexp)
      (unless (and selfgate-sink (= (match-end 0) 3) (= (point) 1))
        (error "Unexpected heading match"))))
  (princ "IR-ROW-COMPLETE\n"))
