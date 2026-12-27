;;; par-rx-unibyte.el --- multibyte regexps on unibyte text -*- lexical-binding: t; -*-

(defconst par-rxu-subject
  (unibyte-string ?a #xE6 #x97 #xA5 ?b #x80 #xFF ?\n ?x #xE6 #x97 #xA5 ?b #xFF))

(defconst par-rxu-regexps
  (list (string #x65E5 #x3fff80) "[^\u65E5]" (concat "[\u65E5" (string #x3fff80) "-" (string #x3fffff) "]")
        (string-to-multibyte ".") (concat "\u65E5\\|" (string #x3fffff)) "\\(\u65E5\\)*b"
        "\u65E5" (concat "\u65E5*" (string #x3fffff))))

(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (regexp par-rxu-regexps)
      (dolist (start '(nil 2 -4))
        (let ((result (string-match regexp par-rxu-subject start)))
          (prin1 (list 's fold regexp start result (and result (match-data t))))
          (terpri)))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert par-rxu-subject)
        (goto-char 1)
        (let (hits)
          (while (and (< (point) (point-max)) (re-search-forward regexp nil t))
            (push (list (match-beginning 0) (match-end 0)) hits)
            (when (= (match-beginning 0) (match-end 0)) (forward-char 1)))
          (prin1 (list 'f fold regexp (nreverse hits))) (terpri))
        (goto-char (point-max))
        (let (hits)
          (while (and (> (point) 1) (re-search-backward regexp nil t))
            (push (list (match-beginning 0) (match-end 0)) hits))
          (prin1 (list 'b fold regexp (nreverse hits))) (terpri))
        (goto-char 6)
        (prin1 (list 'l fold regexp (looking-at regexp))) (terpri)))))
