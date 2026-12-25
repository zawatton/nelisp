;;; ir-sbk-row.el --- backward list scans and sexps over long symbols -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-sbk (iterations)
  "Measure ITERATIONS rounds of backward and symbol scans in an Emacs Lisp buffer."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun sample (alpha beta)\n  \"Doc string (with parens).\"\n  (let ((total 0))\n"
            "    (dolist (item alpha) (setq total (+ total (length item))))\n"
            "    (list total 'very-long-symbol-name-for-the-backward-scan-test ?\\( beta)))\n")
    (let ((end (point-max)) (sum 0))
      (dotimes (_ iterations)
        (setq sum (+ sum (scan-lists end -1 0) (scan-sexps end -1)
                     (scan-sexps (- end 3) -1) (scan-sexps (- end 20) -1)
                     (scan-sexps 60 1) (scan-sexps 114 1))))
      (setq selfgate-sink sum))
    (princ "IR-ROW-COMPLETE\n")))
