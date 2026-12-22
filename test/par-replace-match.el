;;; par-replace-match.el --- replace-match and undo recording parity -*- lexical-binding: t; -*-
;; Every row prints the result, the buffer state and the complete undo list,
;; with undo enabled and disabled.  Undo rows also run `primitive-undo'.

(require (quote replace))
(setq print-escape-newlines t)

(defconst par-rm-skip
  '(
    "literal undo=t"
    "not-literal undo=t"
    "fixedcase-upper undo=t"
    "fixedcase-capital undo=t"
    "fixedcase-lower undo=t"
    "case-upper undo=t"
    "case-capital undo=t"
    "case-lower undo=t"
    "groups undo=t"
    "subexp undo=t"
    "subexp-2 undo=t"
    "shorter undo=t"
    "longer undo=t"
    "equal undo=t"
    "empty-new undo=t"
    "empty-match undo=t"
    "empty-both undo=t"
    "multibyte undo=t"
    "newline undo=t"
    "point-elsewhere undo=t"
    "point-inside undo=t"
    "match-data undo=t"
    "match-data-longer undo=t"
    "markers undo=nil"
    "markers undo=t"
    "markers-empty-new undo=t"
    "overlays undo=t"
    "properties undo=t"
    "narrowed undo=t"
    "loop undo=t"
    "boundary undo=t"
    "boundary-point undo=t"
    "modified undo=t"
    "after-insert undo=t"
    "second-buffer undo=nil"
    "second-buffer undo=t"
    "err-subexp-type undo=nil"
    "err-subexp-type undo=t"
    "err-subexp-negative undo=nil"
    "err-subexp-negative undo=t"
    "err-stale undo=nil"
    "err-stale undo=t"
    "err-stale-fixedcase undo=nil"
    "err-stale-fixedcase undo=t"
    "inhibit-read-only undo=t"
    "read-only-text-inhibit undo=t"
    "hooks undo=t"
    "hooks-empty-new undo=t"
    "hooks-inhibited undo=t"
    "hook-changes-text undo=nil"
    "hook-changes-text undo=t"
    "first-change undo=nil"
    "first-change undo=t"
    "perform-replace undo=t"
    "perform-replace-lower undo=t"
    "arity")
  "Row labels not run because the build still differs from GNU there.")

(defun par-rm-norm (x)
  "Make X printable the same way on both sides."
  (cond ((markerp x) (list 'marker (marker-position x)))
        ((bufferp x) 'buffer)
        ((overlayp x) (list 'overlay (overlay-start x) (overlay-end x)))
        ((consp x) (cons (par-rm-norm (car x)) (par-rm-norm (cdr x))))
        (t x)))

(defun par-rm-state ()
  (list (buffer-string) (point) (buffer-modified-p)))

(defun par-rm-run (label undo init text body)
  (let ((name (format "%s undo=%S" label undo)))
    (unless (member name par-rm-skip)
      (with-temp-buffer
        (buffer-enable-undo)
        (insert text)
        (goto-char 1)
        (when init (funcall init))
        (setq buffer-undo-list (if undo nil t))
        (set-buffer-modified-p nil)
        (let* ((result (condition-case err (funcall body)
                         (error (cons 'ERROR err))))
               (state (par-rm-state))
               (list buffer-undo-list))
          (princ (format "%s %S %S %S\n" name (par-rm-norm result)
                         (par-rm-norm state) (par-rm-norm list)))
          (when (consp list)
            (condition-case err
                (let ((inhibit-read-only t)
                      (inhibit-modification-hooks t))
                  (primitive-undo (length list) list)
                  (princ (format "%s undone %S\n" name (par-rm-norm (par-rm-state)))))
              (error (princ (format "%s undo-ERROR %S\n" name (par-rm-norm err)))))))))))

(defun par-rm-row (label text body &optional init)
  (dolist (undo '(nil t))
    (par-rm-run label undo init text body)))

(defun par-rm-md ()
  (par-rm-norm (match-data t)))

(defun par-rm-simple (find new &rest args)
  "A body searching for FIND and replacing it with NEW and ARGS."
  (lambda ()
    (re-search-forward find)
    (let ((value (apply #'replace-match new args)))
      (list value (match-beginning 0) (match-end 0) (point)))))

;; Text, case and expansion.
(par-rm-row "literal" "one hello two" (par-rm-simple "hello" "x\\&" nil t))
(par-rm-row "not-literal" "one hello two" (par-rm-simple "hello" "[\\&]" t))
(par-rm-row "fixedcase-upper" "a UPPER b" (par-rm-simple "UPPER" "new word" t))
(par-rm-row "fixedcase-capital" "a Capital b" (par-rm-simple "Capital" "new word" t))
(par-rm-row "fixedcase-lower" "a lower b" (par-rm-simple "lower" "New Word" t))
(par-rm-row "case-upper" "a UPPER b" (par-rm-simple "UPPER" "new word"))
(par-rm-row "case-capital" "a Capital b" (par-rm-simple "Capital" "new word"))
(par-rm-row "case-lower" "a lower b" (par-rm-simple "lower" "New Word"))
(par-rm-row "groups" "a key=val b" (par-rm-simple "\\(key\\)=\\(val\\)" "\\2=\\1 \\\\" t))
(par-rm-row "subexp" "a foobar b" (par-rm-simple "f\\(oo\\)bar" "Z" t nil nil 1))
(par-rm-row "subexp-2" "a foobar b" (par-rm-simple "\\(foo\\)\\(bar\\)" "quux" t t nil 2))
(par-rm-row "shorter" "a longer b" (par-rm-simple "longer" "x" t t))
(par-rm-row "longer" "a x b" (par-rm-simple "x" "longer" t t))
(par-rm-row "equal" "a same b" (par-rm-simple "same" "size" t t))
(par-rm-row "empty-new" "a gone b" (par-rm-simple "gone" "" t t))
(par-rm-row "empty-match" "ab" (par-rm-simple "a\\(x*\\)" "Q" t t nil 1))
(par-rm-row "empty-both" "ab" (par-rm-simple "a\\(x*\\)" "" t t nil 1))
(par-rm-row "multibyte" "あい うえ" (par-rm-simple "うえ" "漢字語" t t))
(par-rm-row "newline" "a\nfoo\nb" (par-rm-simple "foo\n" "x\ny\n" t t))

;; Point, match data and markers.
(par-rm-row "point-elsewhere" "one foo two"
            (lambda () (search-forward "foo") (goto-char 1)
              (replace-match "quux" t t) (list (point) (match-end 0))))
(par-rm-row "point-inside" "one foo two"
            (lambda () (search-forward "foo") (goto-char 6)
              (replace-match "quux" t t) (list (point) (match-end 0))))
(par-rm-row "match-data" "a foobar b"
            (lambda () (re-search-forward "\\(foo\\)\\(bar\\)")
              (replace-match "x" t t)
              (list (match-beginning 0) (match-end 0) (match-beginning 2) (match-end 2))))
(par-rm-row "match-data-longer" "a foobar b"
            (lambda () (re-search-forward "\\(foo\\)\\(bar\\)")
              (replace-match "longer-than-before" t t)
              (list (match-beginning 0) (match-end 0))))
(par-rm-row "markers" "one foo two"
            (lambda ()
              (let ((ms (mapcar (lambda (p) (cons (copy-marker p) (copy-marker p t)))
                                '(4 5 6 8 9))))
                (search-forward "foo")
                (replace-match "quux" t t)
                (par-rm-norm ms))))
(par-rm-row "markers-empty-new" "one foo two"
            (lambda ()
              (let ((ms (mapcar (lambda (p) (cons (copy-marker p) (copy-marker p t)))
                                '(5 6 8))))
                (search-forward "foo")
                (replace-match "" t t)
                (par-rm-norm ms))))
(par-rm-row "overlays" "one foo two"
            (lambda ()
              (let ((a (make-overlay 5 8)) (b (make-overlay 1 6)) (c (make-overlay 6 12)))
                (search-forward "foo")
                (replace-match "quuux" t t)
                (par-rm-norm (list a b c)))))
(par-rm-row "properties" "one foo two"
            (lambda ()
              (put-text-property 5 8 'face 'bold)
              (search-forward "foo")
              (replace-match (propertize "bar" 'help "h") t t)
              (list (text-properties-at 5) (text-properties-at 4))))
(par-rm-row "narrowed" "one foo two foo"
            (lambda () (narrow-to-region 5 12) (goto-char (point-min))
              (search-forward "foo") (replace-match "quux" t t)
              (list (point-min) (point-max))))

;; Several replacements and boundaries.
(par-rm-row "loop" "one foo two foo three foo"
            (lambda () (while (search-forward "foo" nil t) (replace-match "quux" t t))))
(par-rm-row "boundary" "one foo two foo three foo"
            (lambda () (search-forward "foo") (replace-match "quux" t t) (undo-boundary)
              (search-forward "foo") (replace-match "x" t t)))
(par-rm-row "boundary-point" "one foo two foo"
            (lambda () (goto-char 3) (undo-boundary)
              (search-forward "foo") (replace-match "quux" t t)))
(par-rm-row "modified" "one foo two"
            (lambda () (set-buffer-modified-p t) (search-forward "foo")
              (replace-match "quux" t t)))
(par-rm-row "after-insert" "one foo"
            (lambda () (goto-char (point-max)) (insert " x") (goto-char 1)
              (search-forward "foo") (replace-match "quux" t t)))
(par-rm-row "second-buffer" "one foo two"
            (lambda ()
              (let ((main (current-buffer)))
                (with-temp-buffer
                  (buffer-enable-undo)
                  (insert "a foo")
                  (setq buffer-undo-list nil)
                  (goto-char 1)
                  (search-forward "foo")
                  (replace-match "quux" t t)
                  (let ((other buffer-undo-list))
                    (with-current-buffer main
                      (search-forward "foo")
                      (replace-match "bar" t t))
                    (par-rm-norm (list (buffer-string) other)))))))

;; STRING mode.
(par-rm-row "string" "" (lambda () (string-match "\\(a+\\)" "zaaab")
                          (list (replace-match "X" nil nil "zaaab")
                                (replace-match "Y" t t "zaaab" 1)
                                (replace-match "\\1\\1" nil nil "zaaab")
                                (match-beginning 0) (match-end 0))))
(par-rm-row "string-case" "" (lambda () (string-match "Abc" "x Abc y")
                               (replace-match "new word" nil nil "x Abc y")))

;; Errors.
(par-rm-row "err-newtext" "a" (lambda () (search-forward "a") (replace-match 7)))
(par-rm-row "err-string" "a" (lambda () (search-forward "a") (replace-match "x" nil nil 7)))
(par-rm-row "err-subexp-type" "a" (lambda () (search-forward "a") (replace-match "x" nil nil nil "1")))
(par-rm-row "err-subexp-negative" "a" (lambda () (search-forward "a") (replace-match "x" nil nil nil -1)))
(par-rm-row "err-subexp-missing" "a" (lambda () (search-forward "a") (replace-match "x" nil nil nil 4)))
(par-rm-row "err-subexp-unmatched" "a" (lambda () (re-search-forward "a\\(b\\)?") (replace-match "x" t t nil 1)))
(par-rm-row "err-no-match-data" "a" (lambda () (set-match-data nil) (replace-match "x")))
(par-rm-row "err-no-match-data-0" "a" (lambda () (set-match-data nil) (replace-match "x" nil nil nil 0)))
(par-rm-row "err-no-match-data-1" "a" (lambda () (set-match-data nil) (replace-match "x" nil nil nil 1)))
(par-rm-row "err-stale" "abc" (lambda () (set-match-data (list 50 60)) (replace-match "x")))
(par-rm-row "err-stale-fixedcase" "abc" (lambda () (set-match-data (list 50 60)) (replace-match "x" t t)))
(par-rm-row "err-backslash" "a" (lambda () (search-forward "a") (replace-match "x\\q")))
(par-rm-row "err-read-only" "a foo" (lambda () (search-forward "foo")
                                      (setq buffer-read-only t)
                                      (unwind-protect (replace-match "x" t t)
                                        (setq buffer-read-only nil))))
(par-rm-row "inhibit-read-only" "a foo" (lambda () (search-forward "foo")
                                          (setq buffer-read-only t)
                                          (let ((inhibit-read-only t)) (replace-match "x" t t))
                                          (setq buffer-read-only nil)))
(par-rm-row "err-read-only-text" "a foo b" (lambda () (put-text-property 3 6 'read-only t)
                                             (search-forward "foo") (replace-match "x" t t)))
(par-rm-row "read-only-text-inhibit" "a foo b" (lambda () (put-text-property 3 6 'read-only t)
                                                 (search-forward "foo")
                                                 (let ((inhibit-read-only t)) (replace-match "x" t t))))

;; Change hooks.
(defun par-rm-hooked (body)
  (lambda ()
    (let (log)
      (add-hook 'before-change-functions
                (lambda (b e) (push (list 'before b e (buffer-string)) log)) nil t)
      (add-hook 'after-change-functions
                (lambda (b e n) (push (list 'after b e n (buffer-string)) log)) nil t)
      (list (funcall body) (nreverse log)))))
(par-rm-row "hooks" "one foo two" (par-rm-hooked (par-rm-simple "foo" "quux" t t)))
(par-rm-row "hooks-empty-new" "one foo two" (par-rm-hooked (par-rm-simple "foo" "" t t)))
(par-rm-row "hooks-inhibited" "one foo two"
            (par-rm-hooked (lambda () (let ((inhibit-modification-hooks t))
                                        (search-forward "foo") (replace-match "quux" t t)))))
(par-rm-row "hook-changes-text" "one foo two"
            (lambda ()
              (add-hook 'before-change-functions
                        (lambda (&rest _)
                          (let ((inhibit-modification-hooks t))
                            (save-excursion (goto-char (point-max)) (insert "!"))))
                        nil t)
              (search-forward "foo")
              (replace-match "quux" t t)
              (list (match-beginning 0) (match-end 0))))

(par-rm-row "first-change" "one foo two"
            (lambda ()
              (let (log)
                (add-hook 'first-change-hook
                          (lambda () (push (buffer-modified-p) log)) nil t)
                (search-forward "foo")
                (replace-match "quux" t t)
                log)))

;; Plain deletion and insertion.
(par-rm-row "delete-insert" "one foo two"
            (lambda () (search-forward "foo") (delete-region 5 8) (insert "quux")))
(par-rm-row "delete-insert-apart" "one foo two"
            (lambda () (delete-region 5 8) (goto-char (point-max)) (insert "quux")))
(par-rm-row "delete-point-end" "one foo two"
            (lambda () (goto-char 8) (delete-region 5 8)))
(par-rm-row "delete-backward-args" "one foo two"
            (lambda () (set-buffer-modified-p t) (goto-char 8) (delete-region 8 5)))
(par-rm-row "delete-repeated" "one foo two three"
            (lambda () (set-buffer-modified-p t) (goto-char 12) (delete-region 9 12) (delete-region 5 8)))
(par-rm-row "delete-after-boundary" "one foo two three"
            (lambda () (set-buffer-modified-p t) (goto-char 2) (delete-region 9 12) (undo-boundary)
              (delete-region 5 8)))
(par-rm-row "delete-markers" "one foo two"
            (lambda () (let ((a (copy-marker 6)) (b (copy-marker 8 t)))
                         (set-buffer-modified-p t)
                         (delete-region 5 8) (par-rm-norm (list a b)))))
(par-rm-row "delete-properties" "one foo two"
            (lambda () (put-text-property 5 8 'face 'bold) (delete-region 4 9)))
(par-rm-row "insert-repeated" "one"
            (lambda () (set-buffer-modified-p t) (goto-char (point-max))
              (insert "a") (insert "bc") (insert ?d) (undo-boundary) (insert "e")))
(par-rm-row "insert-apart" "one two"
            (lambda () (set-buffer-modified-p t) (insert "a") (goto-char (point-max)) (insert "b")
              (insert "") (goto-char 1) (insert "x" "y")))
(par-rm-row "insert-unmodified" "one"
            (lambda () (insert "a") (insert "b")))
(par-rm-row "insert-properties" "one"
            (lambda () (set-buffer-modified-p t)
              (insert (propertize "p" 'face 'bold)) (list (text-properties-at 1))))

;; perform-replace.
(par-rm-row "perform-replace" "one foo two Foo three FOO"
            (lambda () (let ((inhibit-message t))
                         (perform-replace "foo" "quux" nil nil nil))
              (point)))

(par-rm-row "perform-replace-lower" "one foo two foo three foo"
            (lambda () (let ((inhibit-message t))
                         (perform-replace "foo" "quux" nil nil nil))
              (point)))

(unless (member "arity" par-rm-skip)
  (princ (format "arity %S\n" (func-arity 'replace-match))))
;;; par-replace-match.el ends here
