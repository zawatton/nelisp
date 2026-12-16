;;; par-regexp-category-cache-boundary.el --- bounded category cache -*- lexical-binding: t; -*-
(with-temp-buffer
  (let ((table (make-category-table)) (case-fold-search nil))
    (define-category ?q "Cache boundary" table)
    (set-category-table table)
    (dolist (character '(#x9fff #xa000 #xd7af #xffff #x10000 #x3fff80))
      (aset table character (make-category-set "q"))
      (erase-buffer)
      (insert (concat "a" (string character character) "x"))
      ;; Leave a live gap inside the subject, then check both scanners.
      (goto-char 3)
      (insert "z")
      (delete-char -1)
      (goto-char 1)
      (let ((end (re-search-forward "\\cq+" nil t)))
        (prin1 (list character 'run end (and end (list (match-beginning 0) (match-end 0))))) (terpri))
      (prin1 (list character 'mixed
                   (string-match "a\\cq+x" (buffer-string))
                   (match-data t))) (terpri)
      (when (fboundp 'nlre--category-run-native)
        (let ((result (nlre--category-run-native
                       (nlre--category-run-program ?q nil nil)
                       nelisp--current-buffer nelisp--current-buffer
                       1 (point-max) table (nlre--category-bmp-sets table))))
          (unless (and (integerp result) (= (logand result #x7fffffff) 3))
            (error "Native category scanner declined at %x: %S" character result))))
      ;; Category-only compiler state must preserve wide literals on either
      ;; side, including when the native byte matcher must decline byte8.
      (dolist (regexp '("あ\\cq" "\\cqあ" "[あ-い]\\cq" "\\cq[あ-い]"
                        "あ\\Cq" "\\Cqあ"
                        "\\(\\cq\\)\\{0\\}あ" "あ\\(\\cq\\)\\{0,1\\}"))
        (dolist (subject (list (concat "あ" (string character) "あ")
                              (string-as-unibyte "あxあ")))
          (let ((answer (string-match regexp subject)))
            (prin1 (list character regexp (multibyte-string-p subject)
                         answer (and answer (match-data t)))) (terpri))))
      ;; Cache entries retain set objects; raw writes must remain visible.
      (aset (aref table character) ?q nil)
      (goto-char 1)
      (prin1 (list character 'raw-write
                   (re-search-forward "\\cq+" nil t)
                   (string-match-p "a\\cq+x" (buffer-string)))) (terpri))))
