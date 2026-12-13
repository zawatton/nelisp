;;; ir-tpf-row.el --- text-property-heavy font-lock row -*- lexical-binding: t; -*-

(defun selfgate-tpf (n)
  "Fontify a bounded Emacs Lisp JIT-lock region N times."
  (with-temp-buffer
    (dotimes (i 8)
      (insert (format "(defun selfgate-fixture-%02d (value)\n" i)
              "  ;; repeated identifiers and comments exercise font-lock properties\n"
              "  (let ((text \"needle value\"))\n"
              "    (when value (message \"%s\" text))))\n"))
    (emacs-lisp-mode)
    (let ((noninteractive nil))
      (font-lock-set-defaults)
      (jit-lock-register #'font-lock-fontify-region))
    (dotimes (_ n)
      (font-lock-flush (point-min) (point-max))
      (jit-lock-fontify-now (point-min) (point-max)))
    (when (> n 0)
      (unless (text-property-not-all (point-min) (point-max) 'face nil)
        (error "Font-lock did not produce expected face properties")))
    (princ "IR-ROW-COMPLETE\n")))
