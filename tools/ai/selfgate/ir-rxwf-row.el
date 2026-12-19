;;; ir-rxwf-row.el --- Case-insensitive search of a caseless wide literal -*- lexical-binding: t; -*-

(defun selfgate-rxwf (n)
  "Search generated Japanese text for a caseless literal with case folding, N times."
  (let ((case-fold-search t))
    (with-temp-buffer
      (dotimes (_ 400)
        (insert "本日は設備の状態を確認しました。数値は正常 voltage 101 V です。\n"))
      (goto-char (point-max))
      (insert "点検 報告書\n")
      (text-mode)
      (dotimes (_ n)
        (goto-char (point-min))
        (let ((hits 0))
          (while (re-search-forward "点検" nil t) (setq hits (1+ hits)))
          (unless (= hits 1) (error "Unexpected hit count %d" hits))))))
  (princ "IR-ROW-COMPLETE\n"))
