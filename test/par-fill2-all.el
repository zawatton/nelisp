;;; par-fill2-all.el --- Filling: every entry over many texts and settings -*- lexical-binding: t; -*-

;; One row per combination: buffer text as a checksum with its size, point,
;; the markers and overlay around the text, the undo list's length class, the
;; text property runs and the value.  A signal prints its data.

(require 'newcomment)

(defun par-fill2-runs ()
  "Property runs of the accessible part, as (START END PLIST)."
  (let ((p (point-min)) runs)
    (while (< p (point-max))
      (let ((q (next-property-change p nil (point-max)))
            (plist (text-properties-at p)))
        (when plist (push (list p q plist) runs))
        (setq p q)))
    (nreverse runs)))

(defun par-fill2-row (label setup call &optional full)
  "Print what CALL does to the buffer SETUP makes."
  (with-temp-buffer
    (text-mode)
    (setq indent-tabs-mode nil)
    (funcall setup)
    (set-buffer-modified-p nil)
    (let* ((m1 (copy-marker (+ (point-min) (/ (- (point-max) (point-min)) 3))))
           (m2 (copy-marker (+ (point-min) (/ (* 2 (- (point-max) (point-min))) 3)) t))
           (ov (make-overlay m1 m2))
           (value (condition-case err (list 'ok (funcall call))
                    (error (list 'error err))))
           (text (buffer-substring-no-properties (point-min) (point-max))))
      (overlay-put ov 'par-fill2 t)
      (prin1 (list label (point) (buffer-size)
                   (if full text (md5 (encode-coding-string text 'utf-8)))
                   (marker-position m1) (marker-position m2)
                   (overlay-start ov) (overlay-end ov)
                   (buffer-modified-p) (point-min) (point-max)
                   (md5 (prin1-to-string (par-fill2-runs)))
                   value))
      (terpri))))

(defvar par-fill2-texts
  `((plain . "The quick brown fox jumps over the lazy dog near the river bank.  Pack my box
with five dozen liquor jugs, said the wizard to the crowd.  Then he left.
Nobody spoke for a while; the rest is a very long line that no width in this test leaves alone at all, never.

A second paragraph.  It has two sentences.
")
    (single . "One. Two. Three words here. And e.g. this one? Yes! \"Quoted.\" (Paren.) End.
More text. Another sentence that runs on. Short.")
    (spaces . "Words   with    many  spaces.   And   more.    Two
   lines   that    start    with   blanks.  \n  trailing blanks here   \nend")
    (tabs . "\tFirst line after a tab and\ta tab inside the line\there.
\tSecond line after a tab.\tMore\twords after\ttabs, enough to need a break.
")
    (quoted . "> Quoted text that is long enough to need a second line at any width.
> More of the same quote, with words.
> > Nested quote here.
")
    (hanging . "   * An item whose first line is indented less than the others, as in a list.
     The rest of it is here and goes on for a while.
     And here.
")
    (longword . "a supercalifragilisticexpialidocioussupercalifragilisticexpialidocious b
x--------------------------------------------------------------------y z
")
    (hyphen . "well-known state-of-the-art words-with-hyphens and self-evident twenty-one-year-old things here-and-there
")
    (kinsoku . "日本語の文章です。「括弧」の前後で改行しない、という規則があります。長い行を折り返すときに使います。
次の行。ｶﾅも混ぜる（例）。English words と日本語が混在する行も、ここにあります！終わり
")
    (hangul . "한국어 문장입니다. 낱말 사이에는 빈칸이 있습니다. 긴 줄을 나누는 데 씁니다.
다음 줄입니다.
")
    (accents . "Élan vital naïve façade coöperate — an em dash… “curly quotes” and ‘single’ ones.
Ελληνικά γράμματα και κείμενο που συνεχίζει. Ünïcödé.
")
    (combining . "e\u0301lan u\u0308ber n\u0303andu\u0301 a\u200bb zero\u200bwidth 👩‍👩‍👧 family and 🙂 emoji words here
")
    (nbsp . "Figure\u00a01 shows Mr.\u00a0Smith and 10\u00a0km of road with\u00a0nobreak words all\u00a0over the line.
")
    (blank . "\n\n   \n")
    (empty . "")
    (oneword . "word")
    (ctrl . "text with \x01 control \x7f chars and a \^L form feed inside it and more words here\n")
    (many . "One paragraph here with some words in it.\n\n  Indented one, also with some words in it.\n  Its second line.\n\n\n- dash list item goes here and is long\n- another\n")))

(defvar par-fill2-entries
  `((paragraph . ,(lambda () (goto-char (point-min)) (fill-paragraph nil)))
    (paragraph-end . ,(lambda () (goto-char (point-max)) (fill-paragraph nil)))
    (paragraph-full . ,(lambda () (goto-char (/ (+ (point-min) (point-max)) 2))
                         (fill-paragraph 'full)))
    (region . ,(lambda () (fill-region (point-min) (point-max))))
    (region-full . ,(lambda () (fill-region (point-min) (point-max) 'full t)))
    (as-paragraph . ,(lambda () (fill-region-as-paragraph (point-min) (point-max))))
    (as-nosqueeze . ,(lambda () (fill-region-as-paragraph (point-min) (point-max) nil t)))
    (individual . ,(lambda () (fill-individual-paragraphs (point-min) (point-max))))
    (nonuniform . ,(lambda () (fill-nonuniform-paragraphs (point-min) (point-max) nil)))))

;; Every text, entry and width.
(dolist (text par-fill2-texts)
  (dolist (entry par-fill2-entries)
    (dolist (width '(20 41 70))
      (par-fill2-row (list (car text) (car entry) width)
                     (lambda () (insert (cdr text)) (setq fill-column width))
                     (cdr entry) (and (= width 41) (eq (car entry) 'paragraph))))))

;; Settings.
(dolist (setting
         `((double-off (sentence-end-double-space . nil))
           (without-period (sentence-end-without-period . t))
           (without-space (sentence-end-without-space . "。．？！"))
           (colon (colon-double-space . t))
           (prefix (fill-prefix . "  >> "))
           (prefix-quote (fill-prefix . "> "))
           (prefix-tab (fill-prefix . "\t"))
           (prefix-long (fill-prefix . "a prefix wider than the width: "))
           (prefix-regexp (fill-individual-varying-indent . t))
           (no-adaptive (adaptive-fill-mode . nil))
           (adaptive-function (adaptive-fill-function . ,(lambda () "## ")))
           (tab-3 (tab-width . 3) (indent-tabs-mode . t))
           (tabs (indent-tabs-mode . t))
           (no-kinsoku (enable-kinsoku . nil))
           (margin (left-margin . 6))
           (default-full (default-justification . full))
           (default-center (default-justification . center))
           (default-right (default-justification . right))
           (default-none (default-justification . none))
           (hard (use-hard-newlines . t))
           (nobreak (fill-nobreak-predicate fill-single-word-nobreak-p fill-french-nobreak-p))
           (nobreak-char (fill-nobreak-predicate fill-single-char-nobreak-p))
           (nobreak-invisible (fill-nobreak-invisible . t))
           (invisible (buffer-invisibility-spec . t))
           (separator (fill-separate-heterogeneous-words-with-space . t))
           (ctl (ctl-arrow . nil))
           (inhibit (inhibit-read-only . t) (buffer-read-only . t))
           (read-only (buffer-read-only . t))
           (hidden-mod (inhibit-modification-hooks . t))
           (undo (buffer-undo-list . nil))))
  (dolist (text '(plain single spaces tabs quoted hanging hyphen kinsoku accents many))
    (dolist (entry '(paragraph region individual))
      (par-fill2-row (list (car setting) text entry)
                     (lambda ()
                       (insert (cdr (assq text par-fill2-texts)))
                       (setq fill-column 41)
                       (dolist (pair (cdr setting))
                         (set (make-local-variable (car pair)) (cdr pair))))
                     (cdr (assq entry par-fill2-entries))))))

;; Text properties: the runs move with the words, and the spaces fill adds
;; or the newlines it takes away inherit or lose them as GNU has it.
(dolist (props '((face bold) (invisible t) (intangible-x 1) (fill-space "@")
                 (display "D") (justification full) (left-margin 4)
                 (fill-column 30) (rear-nonsticky t face italic)
                 (front-sticky t face italic) (read-only t) (hard t) (field f)
                 (composition-x 2) (category par-fill2-category)))
  (dolist (span '((1 . 40) (30 . 90) (60 . 85)))
    (dolist (text '(plain spaces tabs kinsoku))
      (dolist (entry '(paragraph region region-full))
        (par-fill2-row (list props span text entry)
                       (lambda ()
                         (insert (cdr (assq text par-fill2-texts)))
                         (setq fill-column 41 buffer-invisibility-spec t)
                         (add-text-properties
                          (min (car span) (point-max)) (min (cdr span) (point-max))
                          props))
                       (cdr (assq entry par-fill2-entries)))))))

;; Narrowed, unibyte and a gap left in several places.
(dolist (text '(plain spaces tabs quoted kinsoku accents))
  (dolist (entry par-fill2-entries)
    (dolist (gap '(1 20 60))
      (par-fill2-row (list 'narrow text (car entry) gap)
                     (lambda ()
                       (insert (cdr (assq text par-fill2-texts)))
                       (setq fill-column 33)
                       (goto-char gap) (insert "gap ") (delete-char -2)
                       (narrow-to-region 9 (- (point-max) 7)))
                     (cdr entry)))
    (par-fill2-row (list 'unibyte text (car entry))
                   (lambda ()
                     (set-buffer-multibyte nil)
                     (insert (encode-coding-string
                              (cdr (assq text par-fill2-texts)) 'utf-8))
                     (setq fill-column 33))
                   (cdr entry))))

;; Lines: justification, spacing, prefixes and columns on their own.
(dolist (text par-fill2-texts)
  (dolist (how '(left full center right none))
    (par-fill2-row (list 'justify (car text) how)
                   (lambda () (insert (cdr text)) (goto-char (point-min))
                     (setq fill-column 90))
                   (lambda () (justify-current-line how nil t) (current-column))))
  (par-fill2-row (list 'space (car text))
                 (lambda () (insert (cdr text)))
                 (lambda () (canonically-space-region (point-min) (point-max))))
  (par-fill2-row (list 'context (car text))
                 (lambda () (insert (cdr text)))
                 (lambda () (fill-context-prefix (point-min) (point-max))))
  (dolist (width '(5 20 41))
    (par-fill2-row (list 'break (car text) width)
                   (lambda () (insert (cdr text)) (goto-char (point-min)))
                   (lambda ()
                     (move-to-column width)
                     (fill-move-to-break-point (line-beginning-position))
                     (list (point) (fill-nobreak-p) (current-column))))))

;; Auto fill: as typed, and one call at the end of a long line.
(dolist (text par-fill2-texts)
  (dolist (width '(20 41))
    (dolist (prefix '(nil "> "))
      (par-fill2-row (list 'auto (car text) width prefix)
                     (lambda ()
                       (setq fill-column width fill-prefix prefix)
                       (auto-fill-mode 1)
                       (insert (subst-char-in-string ?\n ?\s (cdr text))))
                     (lambda () (funcall auto-fill-function)))
      (par-fill2-row (list 'typed (car text) width prefix)
                     (lambda ()
                       (setq fill-column width fill-prefix prefix)
                       (auto-fill-mode 1))
                     (lambda ()
                       (mapc (lambda (c)
                               (let ((last-command-event c))
                                 (self-insert-command 1 c)))
                             (subst-char-in-string ?\n ?\s (cdr text)))
                       nil)))))

;; Comments.
(dolist (style '((";; " ";+ *" "" "\n") ("# " "#+ *" "" "\n")
                 ("/* " "/\\*+ *" " */" " *\\*+/")))
  (dolist (width '(24 41))
    (dolist (indent '("" "    " "\t" "(code) "))
      (dolist (entry '(paragraph auto line))
        (par-fill2-row
         (list 'comment (car style) width indent entry)
         (lambda ()
           (with-syntax-table (syntax-table) nil)
           (setq-local comment-start (nth 0 style) comment-start-skip (nth 1 style)
                       comment-end (nth 2 style) comment-end-skip (nth 3 style)
                       fill-column width)
           (cond ((equal comment-end "")
                  (modify-syntax-entry (aref comment-start 0) "<")
                  (modify-syntax-entry ?\n ">"))
                 (t (modify-syntax-entry ?/ ". 14")
                    (modify-syntax-entry ?* ". 23")))
           (setq-local parse-sexp-ignore-comments t comment-use-syntax t)
           (comment-normalize-vars t)
           (insert "(code before)\n" indent comment-start
                   "A comment with enough words in it to need more lines than it has now, twice.")
           (when (and (eq entry 'paragraph) (equal comment-end ""))
             (insert "\n" (if (equal indent "(code) ") "" indent) comment-start
                     "Its second line is short.  And ends."))
           (insert comment-end "\n(code after)\n")
           (goto-char (point-min)) (forward-line 1)
           (search-forward "enough"))
         (lambda ()
           (cond ((eq entry 'paragraph) (fill-comment-paragraph))
                 ((eq entry 'line) (comment-indent-new-line))
                 (t (end-of-line) (setq-local comment-auto-fill-only-comments t)
                    (do-auto-fill))))
         (= width 41))))))

(dolist (width '(30 60))
  (par-fill2-row (list 'lisp width)
                 (lambda ()
                   (emacs-lisp-mode)
                   (setq fill-column width indent-tabs-mode nil)
                   (insert "(defun f (x)\n  \"Return X.  This doc string is long enough to be filled at\nevery width of the test.\n\nSecond paragraph of it, `like' this one.\"\n  ;; A comment in the body that is too long for the line it is on.\n  ;; More.\n  x)\n")
                   (goto-char (point-min)) (search-forward "body"))
                 (lambda () (fill-paragraph nil) (goto-char (point-min))
                   (search-forward "long") (fill-paragraph nil))
                 t))

;; Change hooks and undo see the same changes.
(dolist (text '(plain spaces tabs kinsoku accents))
  (dolist (entry '(paragraph region region-full as-paragraph))
    (let (log)
      (par-fill2-row (list 'hooks text entry)
                     (lambda ()
                       (insert (cdr (assq text par-fill2-texts)))
                       (setq fill-column 41)
                       (add-hook 'before-change-functions
                                 (lambda (b e) (push (list 'b b e) log)) nil t)
                       (add-hook 'after-change-functions
                                 (lambda (b e l) (push (list 'a b e l) log)) nil t))
                     (cdr (assq entry par-fill2-entries)))
      (prin1 (nreverse log)) (terpri))
    (with-temp-buffer
      (text-mode)
      (insert (cdr (assq text par-fill2-texts)))
      (setq fill-column 41 buffer-undo-list nil)
      (funcall (cdr (assq entry par-fill2-entries)))
      (prin1 (list 'undo text entry buffer-undo-list)) (terpri)
      (let ((after (buffer-string)))
        (undo-boundary)
        (primitive-undo 1 (cdr buffer-undo-list))
        (prin1 (list 'undone (equal (buffer-string) (cdr (assq text par-fill2-texts)))
                     (equal after (buffer-string)))))
      (terpri))))

;; The primitives the filling code leans on, at their edges.
(dolist (text '("" "a" "ab\ncd\n" "é\nü日\t\n" "\t \x01x\n\n" "a\u200bb\u0301c"))
  (with-temp-buffer
    (insert text)
    (dolist (from (number-sequence (point-min) (point-max)))
      (dolist (arg '(nil 0 1 -1 2 -2 100 -100))
        (prin1 (list text from arg
                     (progn (goto-char from) (list (forward-line arg) (point)))
                     (progn (goto-char from) (beginning-of-line arg) (point))
                     (progn (goto-char from) (end-of-line arg) (point))
                     (progn (goto-char from) (list (pos-bol arg) (pos-eol arg)
                                                   (line-beginning-position arg)
                                                   (line-end-position arg)))))
        (terpri))
      (goto-char from)
      (prin1 (list text from (current-column) (current-indentation)
                   (bolp) (eolp) (bobp) (eobp) (char-after) (char-before)
                   (following-char) (preceding-char)
                   (looking-at "[ \t]*$") (match-end 0) (looking-at "\\w") (looking-at "")
                   (progn (list (skip-chars-backward " \t") (point)))
                   (progn (list (skip-chars-forward "^\n") (point)))))
      (terpri))))

(dolist (form '((subst-char-in-region 1 5 ?a ?b) (subst-char-in-region 5 1 ?a ?b)
                (subst-char-in-region 1 5 ?a ?é) (subst-char-in-region 1 5 ?é ?a)
                (subst-char-in-region 1 99 ?a ?b) (subst-char-in-region 1 5 "a" ?b)
                (subst-char-in-region 1 5 ?a ?b t) (subst-char-in-region 'x 5 ?a ?b)
                (subst-char-in-region 1 5 ?a -1) (subst-char-in-region 3 3 ?a ?b)
                (subst-char-in-region 1 9 ?\n ?\s) (subst-char-in-region 1 9 ?é ?ü)
                (delete-region 1 99) (delete-region 5 2) (delete-region 'a 2)
                (delete-region nil 2) (delete-region 2 2)
                (insert-and-inherit " ") (insert-and-inherit ?a 'b) (insert-and-inherit)
                (indent-to 12) (indent-to 12 3) (indent-to -1) (indent-to 'a)
                (move-to-column 3 t) (move-to-column 99 t) (move-to-column -1)
                (forward-line 'a) (forward-line 1.0) (skip-chars-forward 3)
                (skip-chars-forward " a" 'z) (looking-at 3) (looking-at "\\(")
                (next-single-property-change 1 'face nil 5)
                (next-single-property-change 0 'face) (text-properties-at 99)
                (get-text-property 0 'face) (get-char-property 99 'face)
                (next-single-char-property-change 1 'face nil 4)
                (previous-single-char-property-change 9 'face nil 2)
                (text-property-not-all 1 9 'hard nil) (text-property-any 1 9 'face 'bold)
                (remove-text-properties 1 5 '(face nil)) (remove-text-properties 5 1 '(face nil))
                (aref (char-category-set ?a) ?a) (char-category-set 'x)
                (current-left-margin) (current-fill-column) (current-justification)
                (delete-horizontal-space) (delete-horizontal-space t) (just-one-space)
                (newline 1) (insert-before-markers-and-inherit "x" 32)))
  (dolist (multibyte '(t nil))
    (with-temp-buffer
      (insert "aba\tn a\n  ca \nzz")
      (when multibyte (goto-char 6) (insert "é") )
      (unless multibyte (set-buffer-multibyte nil))
      (put-text-property 3 7 'face 'bold)
      (set-buffer-modified-p nil)
      (goto-char 4)
      (let* ((m (copy-marker 6)) (n (copy-marker 6 t))
             (value (condition-case err (list 'ok (eval form t)) (error (list 'error err)))))
        (prin1 (list form multibyte value (buffer-string) (point) (marker-position m)
                     (marker-position n) (buffer-modified-p)))
        (terpri)))))
