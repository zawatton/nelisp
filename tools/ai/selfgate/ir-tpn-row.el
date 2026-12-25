;;; ir-tpn-row.el --- text-property-not-all over a string of 1,000 intervals -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-tpn-string ()
  "A 2,000-character string with 1,000 intervals, none with `syntax-table'."
  (let ((s (make-string 2000 ?a)))
    (dotimes (i 1000)
      (put-text-property (* 2 i) (+ (* 2 i) 2) (if (= 0 (% i 2)) 'face 'font-lock-face) i s))
    s))

(defun selfgate-tpn (iterations)
  "The call `nlre--boundary-properties-p' makes: it finds nothing, so every interval is read."
  (let* ((s (selfgate-tpn-string))
         (len (length s))
         (step (byte-compile (lambda () (text-property-not-all 0 len 'syntax-table nil s)))))
    (unless (byte-code-function-p step)
      (error "Expected a byte-compiled text-property-not-all step"))
    (dotimes (_ iterations)
      (setq selfgate-sink (funcall step)))
    (when (and (> iterations 0) selfgate-sink)
      (error "text-property-not-all found a syntax-table property"))
    (princ "IR-ROW-COMPLETE\n")))
