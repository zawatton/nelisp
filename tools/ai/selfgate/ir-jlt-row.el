;;; ir-jlt-row.el --- JIT fontification of Japanese plain text -*- lexical-binding: t; -*-

(defun selfgate-jlt-prepare ()
  (dotimes (_ 160)
    (insert "東京の小さな書店では、朝から近所の人が本を読んでいる。\n"
            "雨がやんだ午後、駅前の通りには買い物客が行き交った。\n"
            "庭の桜が咲くころに、新しい季節の知らせが届きました。\n"))
  (text-mode)
  ;; Plain text has no default keyword rules. Enable the same syntax-only
  ;; fontification that a caller explicitly using Font Lock would receive.
  (setq-local font-lock-defaults '(nil))
  (let ((noninteractive nil))
    (font-lock-set-defaults)
    (jit-lock-register #'font-lock-fontify-region)))

(defun selfgate-jlt (n)
  "Measure N passes of five 1500-character JIT chunks."
  (with-temp-buffer
    (selfgate-jlt-prepare)
    (pcf-ir-request 0)
    (dotimes (_ n)
      (dotimes (chunk 5)
        (let ((start (+ (point-min) (* chunk 1500))))
          (jit-lock-fontify-now start (+ start 1500))))
      (when (> n 1)
        (jit-lock-refontify)))
    (pcf-ir-request 1)
    (when (= n 1)
      (unless (and (not (text-property-not-all 1 7501 'fontified t))
                   (not (text-property-not-all 1 7501 'face nil)))
        (error "Japanese text was not fontified as plain text")))
    (princ "IR-ROW-COMPLETE\n")))
