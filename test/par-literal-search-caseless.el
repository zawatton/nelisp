;;; par-literal-search-caseless.el --- literal search of caseless scripts -*- lexical-binding: t; -*-

;; Kana and ideographs with and without case folding, both ways, with the gap
;; at several places, repeated, with a bound, and with a custom case table.

(defun par-lsc-run (string back count bound)
  (let ((search (if back #'search-backward #'search-forward)))
    (set-match-data '(1 2))
    (let ((value (funcall search string bound t count)))
      (list value (point) (match-data t)))))

(let ((custom (copy-case-table (standard-case-table)))
      (text (concat "かな /仮名/\nカナ kana KANA\nかなかな/仮名遣い/\nÉcole école かな É\n"
                    "ｋａｎａ ＫＡＮＡ 仮\n" (make-string 40 ?か) "な終\n")))
  (set-case-syntax-pair ?カ ?か custom)
  (dolist (table (list nil custom))
    (dolist (fold '(nil t))
      (dolist (gap '(1 4 20 60 100))
        (with-temp-buffer
          (insert text)
          (when table (set-case-table table))
          (goto-char gap) (insert "x") (delete-char -1)
          (setq case-fold-search fold)
          (dolist (string '("かな" "\nかな" "かな/" "仮名" "名遣" "カナ" "カナ k" "カナ K" "école" "É"
                            "ｋａ" "かかな" "な終\n" "終x" "か" "/仮" "ゝ"))
            (dolist (count '(nil 2 -1))
              (goto-char (point-min))
              (prin1 (list string count (par-lsc-run string nil count nil)))
              (goto-char (point-max))
              (prin1 (par-lsc-run string t count nil))
              (goto-char 5)
              (prin1 (par-lsc-run string nil count (if (eql count -1) 2 30)))
              (terpri))))))))

;;; par-literal-search-caseless.el ends here
