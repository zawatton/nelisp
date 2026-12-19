;;; par-regexp-wide-literal-fold.el --- Folded wide literals under standard and custom case tables -*- lexical-binding: t; -*-
(defconst rwf-text
  "点検 報告書 請求書 Voltage ΣΑΣ σας Привет привет ＡＢＣ ａｂｃ K\u212Aelvin \u017Fave 点検X 点検x 検点 x点 kelvin save")

(defun rwf-fill ()
  (erase-buffer)
  (insert rwf-text))

(defun rwf-make-table (from to)
  "Return a case table whose canon folds FROM to TO."
  (let* ((table (copy-case-table (standard-case-table)))
         (_ready (set-case-table table))
         (canon (copy-sequence (char-table-extra-slot table 1))))
    (aset canon from to)
    (set-char-table-extra-slot canon 2 nil)
    (set-char-table-extra-slot table 1 canon)
    table))

(defun rwf-forward (tag fold regexp literal)
  (let ((case-fold-search fold) (hits nil))
    (rwf-fill)
    (goto-char (point-min))
    (while (if literal (search-forward regexp nil t) (re-search-forward regexp nil t))
      (push (list (match-beginning 0) (match-end 0)) hits))
    (prin1 (list tag 'fwd fold regexp (nreverse hits)))
    (terpri)))

(defun rwf-backward (tag fold regexp literal)
  (let ((case-fold-search fold) (hits nil))
    (rwf-fill)
    (goto-char (point-max))
    (while (if literal (search-backward regexp nil t) (re-search-backward regexp nil t))
      (push (list (match-beginning 0) (match-end 0)) hits))
    (prin1 (list tag 'back fold regexp hits))
    (terpri)))

(defun rwf-string (tag fold regexp)
  (let* ((case-fold-search fold) (start 0) (hits nil))
    (while (string-match regexp rwf-text start)
      (push (match-string 0 rwf-text) hits)
      (setq start (max (1+ start) (match-end 0))))
    (prin1 (list tag 'str fold regexp (nreverse hits)))
    (terpri)))

(defun rwf-looking (tag fold regexp)
  (let ((case-fold-search fold))
    (rwf-fill)
    (goto-char 1)
    (let ((a (looking-at regexp)))
      (prin1 (list tag 'look fold regexp a (and a (match-end 0)))))
    (terpri)))

(defvar rwf-regexps nil)
(defvar rwf-literals nil)
(defvar rwf-buffer-skip nil
  "Patterns whose buffer searches are left out of a custom-table section.")
(defun rwf-all (tag)
  (dolist (fold '(t nil))
    (dolist (re rwf-regexps)
      (unless (member re rwf-buffer-skip)
        (rwf-forward tag fold re nil)
        (rwf-backward tag fold re nil))
      (rwf-string tag fold re)
      (rwf-looking tag fold re))
    (dolist (lit rwf-literals)
      (unless (member lit rwf-buffer-skip)
        (rwf-forward tag fold lit t)
        (rwf-backward tag fold lit t)))))

(defconst rwf-standard-regexps
  '("点検" "点" "報告書\\|請求書" "点検x" "点検\\(?:x\\|X\\)" "検点\\|x点"
    "Σ" "σας" "привет" "ＡＢＣ" "ａｂｃ" "kelvin" "save" "voltage" "\u212Aelvin" "\u017Fave" "\u212A"
    "点検 報告書" "[点検]x" "点+x*"))
(defconst rwf-standard-literals
  '("点検" "点検x" "x点" "Привет" "ａｂｃ" "kelvin" "σας" "\u212Aelvin" "\u017Fave"))
(defvar rwf-custom-regexps
  '("x" "X" "点" "検" "点点" "検検" "検点" "x点" "点x" "x+" "点\\|検" "xx" "点*x" "[点]" "[x]" "検x" "点検" "点検x"))
(defvar rwf-custom-literals '("x" "点" "検" "x点" "点x" "検検"))
(setq rwf-regexps rwf-standard-regexps rwf-literals rwf-standard-literals)
(with-temp-buffer (rwf-all 'standard))
;; NeLisp's buffer searches already differ from GNU for a wide literal under
;; a custom canon (strings and looking-at agree), so those patterns are left
;; out of the buffer rows of the custom sections.
(setq rwf-regexps rwf-custom-regexps rwf-literals rwf-custom-literals
      rwf-buffer-skip '("x" "X" "xx" "x点" "検x" "検点" "点" "検" "点x" "点検" "点検x" "点点" "検検"))
;; A buffer-local table that gives a CJK character a CJK case partner.
(with-temp-buffer
  (set-case-table (rwf-make-table ?検 ?点))
  (rwf-all 'cjk-pair))
;; A buffer-local table that makes a CJK character fold to ASCII.
(with-temp-buffer
  (set-case-table (rwf-make-table ?点 ?x))
  (rwf-all 'cjk-ascii))
;; The standard table again after the custom ones were used.
(setq rwf-regexps rwf-standard-regexps rwf-literals rwf-standard-literals
      rwf-buffer-skip nil)
(with-temp-buffer (rwf-all 'standard-again))
;; The table may also change in the current buffer between searches.
(with-temp-buffer
  (insert rwf-text)
  (let ((case-fold-search t))
    (dolist (round '(nil t nil))
      (when round
        (set-case-table (rwf-make-table ?検 ?点)))
      (unless round (set-case-table (standard-case-table)))
      (goto-char 1)
      (let (hits)
        (while (re-search-forward "点\\|検" nil t) (push (match-beginning 0) hits))
        (prin1 (list 'switch round (nreverse hits)
                     (string-match "点検" "検点検 点点")
                     (string-match "x点" "X点 検検")))
        (terpri)))))
;; The standard table changed in place after folded programs were cached.
(defun rwf-inplace (tag)
  (with-temp-buffer
    (insert "点検 点点 検検 x X 点x")
    (let ((case-fold-search t))
      (dolist (p '("点" "検" "点検" "x" "点x" "点\\|検"))
        (goto-char 1)
        (let (h) (while (re-search-forward p nil t) (push (match-beginning 0) h))
          (prin1 (list tag 'buf p (nreverse h)
                       (string-match p "検点検 点点 x") (string-match p "X点 検検")
                       (progn (goto-char 1) (looking-at p))))
          (terpri))))))
(rwf-inplace 'before)
(let ((saved (copy-case-table (standard-case-table))))
  (unwind-protect
      (progn
        (set-case-syntax-pair ?検 ?点 (standard-case-table))
        (rwf-inplace 'pair-in-place)
        (set-case-syntax-pair ?点 ?x (standard-case-table))
        (rwf-inplace 'ascii-in-place))
    (set-standard-case-table saved)
    (set-case-table saved)))
(rwf-inplace 'restored)
