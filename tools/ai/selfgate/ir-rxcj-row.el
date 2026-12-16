;;; ir-rxcj-row.el --- Lone category string matches -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-rxcj (n)
  "Find a Japanese-category character in N short strings."
  (let ((run (byte-compile
              '(lambda (n strings regexp)
                 (dotimes (i n)
                   (setq selfgate-sink
                         (string-match-p regexp (aref strings (logand i 3))))))))
        (strings ["word" "wordあ" "カナ" "a漢"])
        (regexp "\\cj"))
    (dotimes (i 4)
      (unless (equal (string-match-p regexp (aref strings i))
                     (aref [nil 4 0 1] i))
        (error "Unexpected category match for input %d" i)))
    (funcall run n strings regexp)
    (when (> n 0)
      (unless (equal selfgate-sink (aref [nil 4 0 1] (logand (1- n) 3)))
        (error "Unexpected category match"))))
  (princ "IR-ROW-COMPLETE\n"))
