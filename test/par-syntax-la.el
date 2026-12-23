;;; par-syntax-la.el --- looking-at with a regexp which reads syntax  -*- lexical-binding: t; -*-

;; `looking-at' may answer natively, from state shared with earlier calls.
;; Each row asks, changes one thing that the answer depends on, and asks
;; again; the sensitive question comes first after the change.

(require 'cl-lib)

(defvar sl-text "ab-cd@ef gh_ij q héllo-wörld 日本-x (foo) Qz")

(defun sl-at (pos regexp)
  "The match of REGEXP at POS, or nil."
  (goto-char pos)
  (and (looking-at regexp) (match-data t)))

;; The native route serves compiled callers.
(byte-compile 'sl-at)

(defun sl-inhibit ()
  "What calls which leave the match data alone answer, and the match data."
  (string-match "b+" "abbbc")
  (let ((inhibit-changing-match-data t))
    (goto-char 1)
    (sl-say 'inhibit (looking-at "\\sw+") (looking-at "\\s.") (match-data)))
  (sl-say 'looking-at-p (looking-at-p "\\sw+") (match-data))
  (sl-say 'miss (looking-at "\\s.") (match-data)))
(byte-compile 'sl-inhibit)

(defun sl-num (data)
  (mapcar (lambda (x) (if (markerp x) (marker-position x) x))
          (cl-remove-if #'bufferp data)))

(defun sl-q (pos regexp)
  "`sl-at' asked twice, so that the second call can use what the first left."
  (let ((a (sl-num (sl-at pos regexp)))
        (b (sl-num (sl-at pos regexp))))
    (if (equal a b) a (list 'unstable a b))))

(defun sl-say (tag &rest values)
  (princ (format "%S %S\n" tag values)))

(defun sl-table (&rest entries)
  (let ((table (make-syntax-table text-mode-syntax-table)))
    (modify-syntax-entry ?- "_" table)
    (modify-syntax-entry ?@ "." table)
    (while entries
      (modify-syntax-entry (pop entries) (pop entries) table))
    table))

(defmacro sl-buffer (&rest body)
  "Run BODY in a fresh buffer holding `sl-text'."
  `(let ((buffer (generate-new-buffer " sl")))
     (unwind-protect
         (with-current-buffer buffer
           (insert sl-text)
           (set-syntax-table (sl-table))
           ,@body)
       (kill-buffer buffer))))

(defconst sl-res
  '("\\sw+" "\\_<[a-z@]+\\_>" "\\<q\\>" "\\S-+\\s-" "[a-z]\\b" "\\s(\\sw*"
    "\\(\\sw+\\)\\(\\s_\\)?" "\\s_*\\_>" "q\\sw*"))

(defun sl-all (&rest positions)
  (mapcar (lambda (re) (mapcar (lambda (p) (sl-q p re)) positions)) sl-res))

;; Plain: both ends, groups, folding.
(sl-buffer
  (sl-say 'ends (sl-all (point-min) (point-max) (1- (point-max))))
  (sl-say 'mid (sl-all 4 6 10 16 18 26))
  (let ((case-fold-search t)) (sl-say 'fold (sl-q 41 "q\\sw+") (sl-q 16 "Q\\>")))
  (let ((case-fold-search nil)) (sl-say 'nofold (sl-q 41 "q\\sw+") (sl-q 41 "Q\\sw+"))))

;; Changed table between two calls.
(sl-buffer
  (sl-say 'switch-before (sl-q 1 "\\sw+"))
  (set-syntax-table (sl-table ?- "w"))
  (sl-say 'switch-after (sl-q 1 "\\sw+"))
  (set-syntax-table (sl-table ?- "." ?@ "w"))
  (sl-say 'switch-again (sl-q 4 "\\sw+") (sl-q 1 "\\sw+")))

(sl-buffer
  (sl-say 'modify-before (sl-q 1 "\\sw+"))
  (modify-syntax-entry ?- "w")
  (sl-say 'modify-after (sl-q 1 "\\sw+")))

(sl-buffer
  (sl-say 'aset-before (sl-q 1 "\\sw+"))
  (aset (syntax-table) ?- (string-to-syntax "w"))
  (sl-say 'aset-after (sl-q 1 "\\sw+"))
  (set-char-table-range (syntax-table) '(?@ . ?@) (string-to-syntax "w"))
  (sl-say 'range-after (sl-q 1 "\\sw+")))

(sl-buffer
  (let ((parent (make-syntax-table)))
    (set-char-table-parent (syntax-table) parent)
    (aset (syntax-table) ?- nil)
    (sl-say 'parent-before (sl-q 1 "\\sw+"))
    (aset parent ?- (string-to-syntax "w"))
    (sl-say 'parent-write (sl-q 1 "\\sw+"))
    (set-char-table-parent (syntax-table) (sl-table))
    (sl-say 'parent-switch (sl-q 1 "\\sw+"))))

;; Two tables made beforehand, so that only the table itself differs.
(sl-buffer
  (let ((one (sl-table)) (two (sl-table ?- "w")))
    (set-syntax-table one)
    (sl-say 'tables-first (sl-q 1 "\\sw+"))
    (set-syntax-table two)
    (sl-say 'tables-second (sl-q 1 "\\sw+"))
    (set-syntax-table one)
    (sl-say 'tables-back (sl-q 1 "\\sw+"))))

;; The write is noticed by someone else first, who does not fill the maps.
(sl-buffer
  (sl-say 'sync-before (sl-q 1 "\\sw+"))
  (aset (syntax-table) ?- (string-to-syntax "w"))
  (when (fboundp 'nlre--ct-epoch-sync) (nlre--ct-epoch-sync))
  (sl-say 'sync-after (sl-q 1 "\\sw+")))

;; A replaced `modify-syntax-entry'.
(sl-buffer
  (let ((original (symbol-function 'modify-syntax-entry)))
    (sl-say 'redefine-before (sl-q 1 "\\sw+"))
    (unwind-protect
        (progn
          (defalias 'modify-syntax-entry
            (lambda (char entry &optional table)
              (funcall original char (if (eq char ?-) "w" entry) table)))
          (modify-syntax-entry ?- ".")
          (sl-say 'redefine-after (sl-q 1 "\\sw+")))
      (defalias 'modify-syntax-entry original))))

;; Properties added and removed; the buffer starts without any.
(sl-buffer
  (setq-local parse-sexp-lookup-properties t)
  (sl-say 'prop-none (sl-q 1 "\\sw+"))
  (put-text-property 3 4 'syntax-table (string-to-syntax "w"))
  (sl-say 'prop-added (sl-q 1 "\\sw+"))
  (put-text-property 6 7 'syntax-table (string-to-syntax "w"))
  (sl-say 'prop-more (sl-q 1 "\\sw+") (sl-q 3 "\\sw+") (sl-q 6 "\\<"))
  (remove-text-properties 3 4 '(syntax-table nil))
  (sl-say 'prop-removed (sl-q 1 "\\sw+") (sl-q 4 "\\sw+"))
  (setq parse-sexp-lookup-properties nil)
  (sl-say 'lookup-off (sl-q 4 "\\sw+"))
  (setq parse-sexp-lookup-properties t)
  (sl-say 'lookup-on (sl-q 4 "\\sw+"))
  (put-text-property 1 (point-max) 'syntax-table (string-to-syntax "."))
  (sl-say 'all-punct (sl-q 1 "\\sw+") (sl-q 1 "\\s.+") (sl-q (point-max) "\\s.*"))
  (set-text-properties 1 (point-max) nil)
  (sl-say 'cleared (sl-q 1 "\\sw+")))

;; A category symbol's plist.
(put 'sl-cat 'syntax-table (string-to-syntax "w"))
(sl-buffer
  (setq-local parse-sexp-lookup-properties t)
  (put-text-property 3 4 'category 'sl-cat)
  (sl-say 'category-before (sl-q 1 "\\sw+"))
  (put 'sl-cat 'syntax-table (string-to-syntax "."))
  (sl-say 'category-after (sl-q 1 "\\sw+"))
  (put 'sl-cat 'syntax-table nil)
  (sl-say 'category-gone (sl-q 1 "\\sw+"))
  (put 'sl-cat 'syntax-table (string-to-syntax "w")))

;; A propertizer which has not reached the text a match reads.
(defun sl-propertize (start end)
  (goto-char start)
  (while (re-search-forward "[-@]" end t)
    (put-text-property (1- (point)) (point) 'syntax-table (string-to-syntax "w"))))

(defun sl-reset ()
  (setq syntax-propertize--done -1)
  (remove-text-properties (point-min) (point-max) '(syntax-table nil)))

(sl-buffer
  (setq-local parse-sexp-lookup-properties t)
  (setq-local syntax-propertize-function #'sl-propertize)
  (setq-local syntax-propertize-chunk-size 3)
  (sl-say 'pending-warm (sl-q 1 "\\sw+"))
  (sl-reset)
  (sl-say 'pending-first (sl-num (sl-at 1 "\\sw+")))
  (sl-reset)
  (sl-say 'pending-bound (sl-num (sl-at 1 "ab-c\\_>")) (sl-num (sl-at 1 "ab-cd\\sw")))
  (sl-reset)
  (syntax-propertize 4)
  (sl-say 'pending-half (sl-num (sl-at 1 "\\sw+")))
  (sl-reset)
  (sl-say 'pending-far (sl-num (sl-at 26 "\\sw+")) (sl-num (sl-at 1 "\\sw+")))
  (sl-say 'pending-after (sl-q 1 "\\sw+") (sl-q 26 "\\sw+"))
  (sl-reset)
  (sl-say 'pending-all (sl-all 1 4 26)))

;; Narrowing.
(sl-buffer
  (setq-local parse-sexp-lookup-properties t)
  (put-text-property 3 4 'syntax-table (string-to-syntax "w"))
  (sl-say 'wide (sl-q 1 "\\sw+"))
  (narrow-to-region 1 5)
  (sl-say 'narrow (sl-q 1 "\\sw+") (sl-q 5 "\\sw*") (sl-all 1 4 5))
  (widen)
  (narrow-to-region 2 (point-max))
  (sl-say 'narrow-start (sl-q 2 "\\<") (sl-q 2 "\\_<") (sl-q 2 "\\b\\sw+"))
  (widen)
  (sl-say 'widened (sl-q 2 "\\<") (sl-q 1 "\\sw+")))

;; Overlays do not give syntax.
(sl-buffer
  (setq-local parse-sexp-lookup-properties t)
  (sl-say 'overlay-before (sl-q 1 "\\sw+"))
  (let ((o (make-overlay 3 4)))
    (overlay-put o 'syntax-table (string-to-syntax "w"))
    (sl-say 'overlay (sl-q 1 "\\sw+"))
    (put-text-property 6 7 'syntax-table (string-to-syntax "w"))
    (sl-say 'overlay-prop (sl-q 4 "\\sw+") (sl-q 1 "\\sw+"))
    (delete-overlay o)
    (sl-say 'overlay-gone (sl-q 4 "\\sw+"))))

;; Aliases and defaults change what the `syntax-table' property is.
(sl-buffer
  (setq-local parse-sexp-lookup-properties t)
  (put-text-property 3 4 'sl-alias (string-to-syntax "w"))
  ;; NeLisp heeds aliases and defaults only once the buffer has a
  ;; `syntax-table' property somewhere, so put one out of the way.
  (put-text-property 30 31 'syntax-table (string-to-syntax "."))
  (sl-say 'alias-off (sl-q 1 "\\sw+"))
  (setq-local char-property-alias-alist '((syntax-table sl-alias)))
  (sl-say 'alias-on (sl-q 1 "\\sw+"))
  (kill-local-variable 'char-property-alias-alist)
  (sl-say 'alias-gone (sl-q 1 "\\sw+")))

(sl-buffer
  (setq-local parse-sexp-lookup-properties t)
  (put-text-property 30 31 'syntax-table (string-to-syntax "."))
  (sl-say 'default-off (sl-q 1 "\\sw+"))
  (let ((default-text-properties (list 'syntax-table (string-to-syntax "w"))))
    (sl-say 'default-on (sl-q 1 "\\sw+"))
    (put-text-property 9 10 'face 'bold)
    (sl-say 'default-tree (sl-q 1 "\\sw+")))
  (sl-say 'default-gone (sl-q 1 "\\sw+")))

;; Another buffer asking the same regexp.
(sl-buffer
  (let ((first (current-buffer)))
    (setq-local parse-sexp-lookup-properties t)
    (put-text-property 3 4 'syntax-table (string-to-syntax "w"))
    (sl-say 'one (sl-q 1 "\\sw+"))
    (sl-buffer
      (sl-say 'two (sl-q 1 "\\sw+"))
      (set-syntax-table (sl-table ?- "w" ?@ "w"))
      (sl-say 'two-table (sl-q 1 "\\sw+"))
      (with-current-buffer first
        (sl-say 'one-again (sl-q 1 "\\sw+")))
      (sl-say 'two-again (sl-q 1 "\\sw+")))))

;; The match data of an inhibited call.
(sl-buffer
  (sl-q 1 "\\sw+")
  (sl-inhibit))

;; Multibyte text with the gap before, at and after point.
(sl-buffer
  (setq-local parse-sexp-lookup-properties t)
  (put-text-property 23 24 'syntax-table (string-to-syntax "w"))
  (dolist (gap (list 1 10 18 22 23 24 26 31 (point-max)))
    (goto-char gap)
    (insert "zz")
    (delete-char -2)
    (sl-say (list 'gap gap) (sl-q 18 "\\sw+") (sl-q 22 "\\sw+") (sl-q 23 "\\s_*\\sw")
            (sl-q 24 "\\<\\sw+") (sl-q 30 "\\sw+\\_>")))
  (goto-char 1) (insert "é") (goto-char 20)
  (sl-say 'edited (sl-q 19 "\\sw+")))

;; Indirect buffer and a regexp string mutated in place.
(sl-buffer
  (setq-local parse-sexp-lookup-properties t)
  (sl-say 'base-before (sl-q 1 "\\sw+"))
  (let ((indirect (make-indirect-buffer (current-buffer) " sl-ind" t)))
    (unwind-protect
        (progn
          (with-current-buffer indirect
            (put-text-property 3 4 'syntax-table (string-to-syntax "w"))
            (sl-say 'indirect (sl-q 1 "\\sw+")))
          (sl-say 'base (sl-q 1 "\\sw+")))
      (kill-buffer indirect))))

(sl-buffer
  (let ((re (copy-sequence "\\sw+")))
    (sl-say 'mutate-1 (sl-q 1 re))
    (aset re 2 ?_)
    (sl-say 'mutate-2 (sl-q 1 re) (sl-q 3 re))
    (aset re 0 ?a) (aset re 1 ?b) (aset re 2 ?-)
    (sl-say 'mutate-3 (sl-q 1 re))))

;; Without overlays such a question is answered natively; with them it goes
;; to the Lisp definition.  No answer depends on that (overlays give no
;; syntax), so the route itself is looked at; (t t) where there is one route.
(defvar sl-lisp-calls 0)

(defun sl-asks-lisp (overlay)
  "How many of two calls reach Lisp, in a buffer with OVERLAY or without."
  (sl-buffer
    (setq-local parse-sexp-lookup-properties t)
    (setq-local case-fold-search nil)
    (put-text-property 6 7 'syntax-table (string-to-syntax "w"))
    (when overlay (make-overlay 3 4))
    (sl-q 1 "\\sw+")
    ;; The Lisp route under overlays need not ready the class maps.
    (nlre--nat-cls-fill)
    (setq sl-lisp-calls 0)
    (sl-q 1 "\\sw+")
    sl-lisp-calls))

(defun sl-route ()
  (if (not (fboundp 'nelisp--looking-at-reference))
      '(t t)
    (let ((reference (symbol-function 'nelisp--looking-at-reference))
          (noting (symbol-function 'nlre--la-call)))
      (unwind-protect
          (progn
            (defalias 'nelisp--looking-at-reference
              (lambda (&rest args)
                (setq sl-lisp-calls (1+ sl-lisp-calls))
                (apply reference args)))
            (defalias 'nlre--la-call
              (lambda (&rest args)
                (setq sl-lisp-calls (1+ sl-lisp-calls))
                (apply noting args)))
            (list (= (sl-asks-lisp nil) 0) (= (sl-asks-lisp t) 2)))
        (defalias 'nelisp--looking-at-reference reference)
        (defalias 'nlre--la-call noting)))))

(sl-say 'route (sl-route))
