;;; ir-rxsb-row.el --- Warmed symbol-boundary buffer search -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-rxsb (n)
  "Search a synthetic Lisp buffer with a symbol-boundary regexp N times."
  (with-temp-buffer
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (dotimes (_ 100)
      (insert "(defun sample-name (arg) (+ arg 42)) ; an example\n"))
    (let ((scan (byte-compile
                 '(lambda (regexp)
                    (goto-char (point-min))
                    (let ((count 0))
                      (while (re-search-forward regexp nil t)
                        (setq count (1+ count)))
                      count))))
          (regexp "\\_<[a-z-]+\\_>"))
      (unless (= (funcall scan regexp) 600)
        (error "Unexpected warm symbol match count"))
      (dotimes (_ n)
        (setq selfgate-sink (funcall scan regexp)))
      (when (and (> n 0) (/= selfgate-sink 600))
        (error "Unexpected symbol match count"))))
  (princ "IR-ROW-COMPLETE\n"))
