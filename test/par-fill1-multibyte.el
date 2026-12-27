;;; par-fill1-multibyte.el --- Character indices and regexp subjects -*- lexical-binding: t; -*-

(let* ((text (copy-sequence "aあéかな🙂z"))
       (pattern "\\([ぁ-ん]+\\)\\(🙂\\)")
       (index (1- (length text))))
  (prin1 (list (aref text index) (aref text 1) (aref text 5)
               (substring text 1 -1) (substring text index)))
  (terpri)
  (aset text 0 ?b)
  (garbage-collect)
  (prin1 (list (aref text 0) (substring text 0 3)
               (string-match pattern text 2) (match-data)
               (match-string 1 text) (match-string 2 text)))
  (terpri))

(let ((syntax (make-syntax-table)))
  (modify-syntax-entry ?@ "w" syntax)
  (dolist (gap '(1 5 11 24))
    (with-temp-buffer
      (insert "外側\n@あいΩ\n次。  @うえ\n外側")
      (goto-char (min gap (point-max)))
      (insert "隙")
      (delete-char -1)
      (narrow-to-region 4 (- (point-max) 2))
      (with-syntax-table syntax
        (let ((case-fold-search t))
          (dolist (pattern '("^\\(\\w[ぁ-ん]+ω\\)$"
                             "[。！？][ \t]+\\|[ぁ-ん]+"
                             "\\(\\cj+\\)\\|[ぁ-ん]+$"))
            (let* ((bound (and (memq gap '(5 11)) (copy-marker (point-max) t)))
                   (hit (progn
                          (goto-char (point-min))
                          (re-search-forward pattern bound t)
                          (goto-char (point-min))
                          (re-search-forward pattern bound t))))
              (prin1 (list hit (point)
                           (and hit (butlast (match-data t)))
                           (and hit (match-string-no-properties 0))))
              (terpri))))))))
