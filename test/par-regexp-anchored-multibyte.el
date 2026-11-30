;;; par-regexp-anchored-multibyte.el --- Anchored multibyte regexp paths -*- lexical-binding: t; -*-

(with-temp-buffer
  (insert (make-string 8192 ?日) "\n#BEGIN_資料\n")
  (when (fboundp 'nelisp-buffer-string)
    (nelisp-buffer-string))
  (goto-char 8194)
  (when (fboundp 'nelisp--rx-exec)
    ;; Begin with a known cursor far from point.
    (aset nelisp--current-buffer 19 0)
    (aset nelisp--current-buffer 20 0))
  (let* ((case-fold-search t)
         (found (looking-at "^#begin_\\(資料\\)$"))
         (data (and found (butlast (match-data t)))))
    (prin1 (list 'anchored data (point)
                 (if (fboundp 'nelisp--rx-exec)
                     (= (aref nelisp--current-buffer 19) (1- (point)))
                   found)))
    (terpri)
    (let ((saved (match-data t)))
      (prin1 (list 'preserves-match
                   (looking-at-p "#BEGIN_")
                   (equal saved (match-data t))))
      (terpri)
      (let ((inhibit-changing-match-data t))
        (prin1 (list 'inhibit-match
                     (looking-at "#BEGIN_")
                     (equal saved (match-data t)))))
      (terpri))))

(with-temp-buffer
  (insert "日本語\n[資料]\n")
  (when (fboundp 'nelisp-buffer-string)
    (nelisp-buffer-string))
  (goto-char (point-min))
  (let ((case-fold-search t)
        (pattern "\\<https?://\\|\\[資料\\]"))
    (prin1 (list 'multibyte-starter
                 (if (fboundp 'nelisp--rx-exec)
                     (null (nlre--nat-looking-at "\\<https?://\\|\\[a\\]"))
                   (not (looking-at "\\<https?://\\|\\[a\\]")))
                 (re-search-forward pattern nil t)
                 (match-beginning 0))))
  (terpri))

(with-temp-buffer
  (insert "日httpx\nhttps://例\n")
  (when (fboundp 'nelisp-buffer-string)
    (nelisp-buffer-string))
  (goto-char 2)
  (let ((pattern "\\<\\(https?\\|file\\):")
        (case-fold-search t))
    (prin1 (list 'bounded-literal
                 (if (fboundp 'nelisp--rx-exec)
                     (null (nlre--nat-looking-at pattern))
                   (not (looking-at pattern)))
                 (re-search-forward pattern nil t)
                 (butlast (match-data t)))))
  (terpri))
