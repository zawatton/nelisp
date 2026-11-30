;;; par-regexp-org-native.el --- Native Org regexp constructs -*- lexical-binding: t; -*-

(defun regexp-org-native-row (regexp)
  (when (fboundp 'nelisp-buffer-string) (nelisp-buffer-string))
  (let ((matched (looking-at regexp)))
    (prin1 (list matched (and matched (butlast (match-data t)))
                 (if (fboundp 'nelisp--rx-exec)
                     (eq (nlre--nat-looking-at regexp) 'yes)
                   matched)))
    (terpri)))

(with-temp-buffer
  (insert "[[日本語][資料]]")
  (goto-char (point-min))
  (let ((case-fold-search t))
    (regexp-org-native-row "\\[\\[\\([^][]+?\\)\\]\\[\\([^z-a]+?\\)\\]\\]")))

(with-temp-buffer
  (insert "  #+begin_SRC_ 日本語")
  (goto-char (point-min))
  (set-syntax-table (copy-syntax-table))
  (let ((case-fold-search t)
        (parse-sexp-lookup-properties t)
        (syntax-propertize-function nil)
        (pattern "^[ \t]*#\\+BEGIN_\\(\\S-+\\)\\s-"))
    (regexp-org-native-row pattern)
    (modify-syntax-entry ?_ " ")
    (regexp-org-native-row pattern)
    (let ((saved (match-data t)))
      (prin1 (list (looking-at-p "#") (equal saved (match-data t))))
      (terpri))))

(with-temp-buffer
  (insert "a[[日本語]]z")
  (narrow-to-region 2 9)
  (goto-char (point-min))
  (regexp-org-native-row "\\`\\[\\[\\([^][]+?\\)\\]\\]\\'"))

(with-temp-buffer
  (insert "  - 日本語 :: 資料\n次")
  (goto-char (point-min))
  (regexp-org-native-row "^[ \t]*-[ \t]+\\(.*\\)[ \t]+::")
  (regexp-org-native-row "^[ \t]*-[ \t]+\\(.*?\\) ::.*$"))
