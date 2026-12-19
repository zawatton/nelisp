;;; test-multibyte.el --- GNU/native/reference multibyte corpus -*- lexical-binding: t; -*-
;; Run from the repository root with -L lisp. Default: GNU oracle.
;; RX_MB_REF=1: reference VM; RX_MB_NATIVE=1: standalone native VM.
;; Compare MB lines, and require the completion marker and zero declines.
(let ((root (expand-file-name "../../.." (file-name-directory load-file-name))))
  (when (getenv "RX_MB_REF")
    (load (expand-file-name "tools/ai/rxnative/host-shim.el" root) nil t)
    (load (expand-file-name "packages/emacs-lib-core/src/emacs-word-boundary-data.el" root) nil t))
  (when (and (getenv "RX_MB_NATIVE") (not (fboundp 'nlre--nat-compile)))
    (load (expand-file-name "lisp/nelisp-stdlib-regexp.el" root) nil t))
  (when (or (getenv "RX_MB_REF") (getenv "RX_MB_NATIVE"))
    (require 'nelisp-stdlib-unicode)))
(defvar mb-count 0)
(defvar mb-declines 0)
(defvar mb-compiles 0)
(defvar mb-programs (make-hash-table :test 'equal))
(defun mb-answer (pattern text fold start &optional buffer)
  (let ((case-fold-search fold))
    (if (or (getenv "RX_MB_REF") (getenv "RX_MB_NATIVE"))
        (let* ((nlre--nat-allow-syn t) (nlre--nat-allow-cls t)
               (key (list pattern fold (syntax-table)))
               (program (or (gethash key mb-programs)
                            (progn (setq mb-compiles (1+ mb-compiles))
                              (puthash key (nlre--nat-compile pattern fold) mb-programs)))))
          (if (not program) (progn (setq mb-declines (1+ mb-declines)) 'compiler-decline)
            (nlre--nat-cls-fill)
            (let ((r (if buffer
                         (let ((b (funcall nlre--current-buffer-function)))
                           (nlre--nat-run-buffer (cons program (aref program 4)) b b start (length text) nil))
                       (nlre--nat-run (cons program (aref program 4)) text start (length text) nil (length text)))))
              (cond ((eq r t) (setq mb-declines (1+ mb-declines)) 'vm-decline)
                    ((null r) nil)
                    (t (let ((i 0) (md nil))
                         (while (< i (* 2 (aref program 4)))
                           (push (let ((c (aref nlre--nat-caps i))) (and (>= c 0) c)) md)
                           (setq i (1+ i)))
                         (nreverse md)))))))
      (when (string-match pattern text start) (match-data)))))
(dolist (pattern '("foo" "a0b" "KSK" "[A-Za-z]+" "あ+" "あ*い" "k+" "S+" "\\(Ä\\)\\1" "\\(Σ\\)\\1" "\\(.\\)\\1" "\\(\\w\\)\\1" "[ぁ-ん]+" "[^[:ascii:]]+"
                   "[[:alpha:]]+" "[[:alnum:]]+" "[[:word:]]+"
                   "[[:upper:]]+" "[[:lower:]]+" "[[:space:]]+" "[[:punct:]]+"
                   "[[:multibyte:]]+" "[[:nonascii:]]+" "[[:graph:]]+" "[[:print:]]+"
                   "Ä+" "Σ+" "[ÄΣ]+" "\\w+" "\\W+" "\\sw+" "\\s-+"
                   "\\<あ\\>" "\\_<あ\\_>" "\\bあ" "あ\\B" "\\cj+" "\\Cj+"
                   "\\(あ+\\)い" "[[:alpha:]]+ [[:alpha:]]+$"))
  (dolist (text '("xx foo yy a0b KSK 日本語" "ああいう xyz" "aあb" "Ää" "Σσς" "é" "　\tあ、。" "é123" "“Kſ”kS" "Ⱥⱥ" "ⱥȺ"))
    (dolist (fold '(nil t))
      (dolist (start '(0 1))
        (prin1 (list 'MB mb-count (mb-answer pattern text fold start))) (terpri)
        (setq mb-count (1+ mb-count))))))
;; A non-standard syntax table must be read for wide characters as well.
(with-syntax-table (copy-syntax-table)
  (modify-syntax-entry ?あ "_")
  (when (fboundp 'nlre-clear-syntax-cache) (nlre-clear-syntax-cache))
  (dolist (pattern '("\\w+" "\\s_+" "\\_<あ\\_>" "[[:word:]]+" "[[:punct:]]+"))
    (prin1 (list 'MB mb-count (mb-answer pattern "ああい" nil 0))) (terpri)
    (setq mb-count (1+ mb-count))))
(dolist (text (list (concat "あ" (string-to-multibyte (unibyte-string 128)) "い")
                    (string #x200000)
                    (concat "Ä" (string-to-multibyte (unibyte-string 255)) "ä")))
  (dolist (pattern '("." ".+" "[^[:ascii:]]+" "[[:nonascii:]]+"
                     "[[:multibyte:]]+" "[[:alpha:]]+" "\\w+" "\\W+"))
    (dolist (fold '(nil t))
      (prin1 (list 'MB mb-count (mb-answer pattern text fold 0))) (terpri)
      (setq mb-count (1+ mb-count)))))
;; Keep the string corpus's compile-cache check independent of buffer syntax.
(when (or (getenv "RX_MB_REF") (getenv "RX_MB_NATIVE"))
  (unless (= mb-compiles 89) (error "Unexpected string compile count: %S" mb-compiles)))
(with-temp-buffer
  (let ((table (make-category-table)))
    (define-category ?q "Byte8 translated prefix" table)
    (dolist (c '(?A #x3fff80 #x3fffff)) (aset table c (make-category-set "q")))
    (set-category-table table)
    (dolist (fold '(nil t))
      (dolist (text (list (unibyte-string 128) (unibyte-string 255)))
        (prin1 (list 'MB mb-count (mb-answer "\\(\\cq\\|[[:alpha:]]\\)" text fold 0)))
        (terpri) (setq mb-count (1+ mb-count))))))
(load (expand-file-name "../selfgate/ir-rxos-row.el" (file-name-directory load-file-name)) nil t)
(dolist (fold '(nil t))
  (let ((text (selfgate-rxos-body)))
    (prin1 (list 'MB mb-count (mb-answer selfgate-rxos-regexp text fold 0)))
    (terpri) (setq mb-count (1+ mb-count))))
;; Cached syntax maps must not freeze buffer/category or pair-list context.
(defun mb-word-context (text)
  (prin1 (list 'MB mb-count (mb-answer (concat (substring text 0 1) "\\b" (substring text 1)) text nil 0)))
  (terpri) (setq mb-count (1+ mb-count)))
(with-temp-buffer
  (let ((standard (category-table)) (empty (make-category-table)))
    (dolist (table (list standard empty standard))
      (set-category-table table) (mb-word-context "漢あ"))
    (let ((word-combining-categories nil)) (mb-word-context "漢あ"))
    (mb-word-context "漢あ")
    (define-category ?q "left" empty) (define-category ?r "right" empty)
    (modify-category-entry ?漢 ?q empty) (modify-category-entry ?字 ?r empty)
    (set-category-table empty)
    (mb-word-context "漢字")
    (let ((word-separating-categories '((?q . ?r)))) (mb-word-context "漢字"))
    (mb-word-context "漢字")
    (let ((other (generate-new-buffer " mb-word-context")))
      (unwind-protect
          (progn
            (with-current-buffer other (set-category-table standard) (mb-word-context "漢あ"))
            (mb-word-context "漢あ")
            (with-current-buffer other (mb-word-context "漢あ")))
        (kill-buffer other)))))
(let ((text "日本Ääあ é Σσς Ⱥⱥ"))
  (dolist (gap (list 0 1 2 (1- (length text)) (length text)))
    (with-temp-buffer
      (insert text) (goto-char (1+ gap)) (insert "!") (delete-char -1)
      (dolist (pattern '(".+" "\\w+" "[[:alpha:]]+" "[ぁ-ん]+" "[^[:ascii:]]+"
                         "\\cj+" "\\(Ä\\)\\1" "\\bあ" "\\(Ⱥ\\)\\1"))
        (dolist (fold '(nil t))
          (prin1 (list 'MB mb-count (mb-answer pattern text fold 0
                                    (and (getenv "RX_MB_NATIVE") t)))) (terpri)
          (setq mb-count (1+ mb-count)))))))
;; Raw syntax-table edits must also affect an already compiled wide class.
(with-syntax-table (copy-syntax-table)
  (dotimes (changed 2)
    (when (= changed 1) (aset (syntax-table) ?あ (string-to-syntax " ")))
    (dolist (pattern '("\\`[[:word:]]\\'" "\\`[[:space:]]\\'" "\\`[[:punct:]]\\'"))
      (prin1 (list 'MB mb-count (mb-answer pattern "あ" nil 0))) (terpri)
      (setq mb-count (1+ mb-count)))))
;; Sparse fold images/preimages must retain all members of an equivalence class.
(dolist (pattern '("[Ä-Ö]+" "[^Ä-Ö]+" "[Σ-σ]+" "[ς]+" "[Ⱥⱥ]+" "[AÄς]+"
                   "[A-Ö]+" "[Ɓ-Ɗ]+" "[、。]+" "[^ぁ-ん]+" "[ﬀ-ﬆ]+" "[Ā-ſ]+"))
  (dolist (text (list "ÄäÖöØø" "Σσς" "Ⱥⱥ" "AazÄς" "ƁɓƇƈƉɖ" "あいんゔ"
                     "、。日本" "ﬀﬁﬂ" "ĀāĴĵſSKK" "abc" "é" ""
                     (string #x200000)
                     (concat "ä" (string-to-multibyte (unibyte-string 128)))))
    (dolist (fold '(nil t))
      (prin1 (list 'MB mb-count (mb-answer pattern text fold 0))) (terpri)
      (setq mb-count (1+ mb-count)))))
;; Emacs internal characters include surrogate/five-byte codes and byte8.
(defvar mb-internal-glyphs
  (list (string #xd800) (string #x110000) (string #x200000)
        (string-to-multibyte (unibyte-string 128))
        (string-to-multibyte (unibyte-string 255)) (unibyte-string 128)))
(dolist (glyph mb-internal-glyphs)
  (dolist (suffix '("" "+"))
    (dolist (text (append mb-internal-glyphs
                          (list (concat "a" glyph glyph) "ascii" (string #x80))))
      (dolist (fold '(nil t))
        (prin1 (list 'MB mb-count (mb-answer (concat glyph suffix) text fold 0)))
        (terpri) (setq mb-count (1+ mb-count))))))
;; GNU POSIX predicates use the syntax table, not syntax-table text props.
;; Protect the distinction from actual syntax opcodes in both emission orders.
(when (or (getenv "RX_MB_REF") (getenv "RX_MB_NATIVE"))
  (dolist (pattern '("\\w[[:word:]]" "[[:word:]]\\w" "\\b[[:word:]]" "[[:word:]]\\b"))
    (let* ((nlre--nat-allow-syn t) (nlre--nat-allow-cls t)
           (program (nlre--nat-compile pattern nil)))
      (when (or (null program) (nlre--nat-property-independent-p program))
        (error "Missing syntax-property dependency: %S" pattern)))))
(dolist (c '(?a ?あ ?\s #x3000))
  (dolist (narrow '(nil t))
    (with-temp-buffer
      (if narrow (progn (insert "x" (string c) "x") (narrow-to-region 2 3))
        (insert (string c)))
      (let ((parse-sexp-lookup-properties t))
        (dolist (code '(2 0 1))
          (put-text-property (point-min) (point-max) 'syntax-table (list code))
          (dolist (pattern '("[[:word:]]" "[[:space:]]" "[[:punct:]]" "[[:upper:]]" "[[:lower:]]"))
            (dolist (fold '(nil t))
              (when (or (getenv "RX_MB_REF") (getenv "RX_MB_NATIVE"))
                (let* ((nlre--nat-allow-syn t) (nlre--nat-allow-cls t)
                       (program (nlre--nat-compile pattern fold)))
                  (unless (and program (nlre--nat-property-independent-p program)
                               (or (not (getenv "RX_MB_NATIVE"))
                                   (nlre--nat-class-properties-safe-p program)))
                    (error "POSIX property independence lost: %S" pattern))))
              (prin1
               (list 'MB mb-count
                     (if (getenv "RX_MB_REF")
                         (mb-answer pattern (buffer-string) fold 0)
                       (let ((case-fold-search fold))
                         (goto-char (point-min))
                         (when (re-search-forward pattern nil t)
                           (let ((offset (point-min)))
                             (mapcar (lambda (p) (and p (- p offset))) (match-data))))))))
              (terpri) (setq mb-count (1+ mb-count)))))))))
;; Table-only context also covers nullable and optional Unicode classes.
(dolist (pattern '("[[:word:]]*" "[[:space:]]*" "[[:punct:]]*" "[[:word:]]?"
                   "[[:space:]]?" "[[:word:]]*a" "[[:space:]]*あ" "[[:word:]]+\\w"))
  (dolist (text '("" "あa " "　 " "Äあ" "aあ"))
    (dolist (fold '(nil t))
      (prin1 (list 'MB mb-count (mb-answer pattern text fold 0))) (terpri)
      (setq mb-count (1+ mb-count)))))
;; A mandatory caseless category suffix cannot occur in unibyte text.
(dolist (text (list "" "abc" (unibyte-string 128)))
  (dolist (fold '(nil t))
    (prin1 (list 'MB mb-count (mb-answer "\\cj+日本語" text fold 0))) (terpri)
    (setq mb-count (1+ mb-count))))
;; Non-syntax POSIX predicates must remain available without class routing.
(when (or (getenv "RX_MB_REF") (getenv "RX_MB_NATIVE"))
  (let ((nlre--nat-allow-syn nil) (nlre--nat-allow-cls nil))
    (dolist (name '("alpha" "alnum" "upper" "lower" "multibyte" "graph" "print"))
      (dolist (fold '(nil t))
        (unless (nlre--nat-compile (concat "[[:" name ":]]+") fold)
          (error "Non-syntax POSIX class needs routing context: %S" name))))))
;; A table-only class proof must avoid traversing unrelated text properties.
(when (getenv "RX_MB_NATIVE")
  (with-temp-buffer
    (insert "a") (put-text-property 1 2 'face 'bold)
    (let* ((parse-sexp-lookup-properties t) (syntax-propertize-function nil)
           (nlre--nat-allow-syn t) (nlre--nat-allow-cls t)
           (program (nlre--nat-compile "[[:word:]]" nil)))
      (cl-letf (((symbol-function 'text-property-not-all)
                 (lambda (&rest _) (error "Table-only proof traversed properties"))))
        (unless (nlre--nat-class-properties-safe-p program)
          (error "Missing table-only class proof"))))))
;; Proof-only header bits must not initialize the category prefix scratch.
(when (getenv "RX_MB_NATIVE")
  (let ((pattern "[\200-\377]") (text "(defun foo (x)"))
    (mb-answer pattern text t 0)
    (dolist (offset (list nelisp-rx-scratch-prefix-visits-offset
                          nelisp-rx-scratch-prefix-classes-offset
                          nelisp-rx-scratch-prefix-stamp-offset))
      (aset nlre--nat-scratch offset 77))
    (mb-answer pattern text t 0)
    (dolist (offset (list nelisp-rx-scratch-prefix-visits-offset
                          nelisp-rx-scratch-prefix-classes-offset
                          nelisp-rx-scratch-prefix-stamp-offset))
      (unless (= (aref nlre--nat-scratch offset) 77)
        (error "Compiler proof requested category scratch setup: %S" offset))
      (aset nlre--nat-scratch offset 0))))
(princ (format "MB-COMPLETE cases=%d declines=%d\n" mb-count mb-declines))
(when (> mb-declines 0) (kill-emacs 1))
