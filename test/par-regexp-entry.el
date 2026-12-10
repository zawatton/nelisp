;;; par-regexp-entry.el --- Regexp entry and match-state parity -*- lexical-binding: t; -*-

(defun par-regexp-entry-print (row &rest values)
  (prin1 (cons row values))
  (terpri))

(with-temp-buffer
  (let ((case-fold-search t)
        (standard (standard-case-table))
        (custom (make-char-table 'case-table)))
    (aset custom ?Q ?z)
    (aset custom ?z ?z)
    (let ((pattern (copy-sequence "z")))
      (set-case-table standard)
      (let ((standard-first (string-match-p pattern "Q")))
        (set-case-table custom)
        (insert "Q")
        (goto-char (point-min))
        (par-regexp-entry-print 'buffer-case
                                (looking-at pattern)
                                (let ((case-fold-search nil)) (looking-at pattern)))
        (let ((custom-hit (string-match-p pattern "Q")))
          (set-case-table standard)
          (par-regexp-entry-print 'translate-switch standard-first custom-hit
                                  (string-match-p pattern "Q")))))))

(with-temp-buffer
  (let ((case-fold-search t)
        (table (copy-case-table (current-case-table)))
        (regexp "\\`[[:alnum:]]"))
    (set-case-syntax-pair ?! ?a table)
    (par-regexp-entry-print
     'anchored-class-case-table
     (string-match-p regexp "!a")
     (progn (set-case-table table) (string-match-p regexp "!a"))
     (progn (set-case-table (standard-case-table)) (string-match-p regexp "!a")))))

(let ((pattern (copy-sequence "[a]"))
      (case-fold-search nil))
  (par-regexp-entry-print 'mutated-pattern
                          (string-match pattern "ab")
                          (string-match pattern "ab")
                          (progn (aset pattern 1 ?b) (string-match pattern "ab"))
                          (string-match "[a]" "ab")
                          (string-match pattern "ab")))

(let ((case-fold-search nil)
      (pattern "\\(.\\)x")
      (unibyte (unibyte-string #xe9 ?x))
      (multibyte "界éx"))
  (par-regexp-entry-print 'subject-kind
                          (string-match pattern unibyte) (match-data t)
                          (string-match pattern multibyte) (match-data t)
                          (string-match pattern unibyte) (match-data t)
                          (string-match-p pattern multibyte 1)
                          (string-match-p pattern unibyte 1)))

(with-temp-buffer
  (insert "abc")
  (goto-char (point-min))
  (looking-at "\\(a\\)")
  (let ((before (match-data t)))
    (par-regexp-entry-print 'failed-looking-at
                            (looking-at "z")
                            (equal before (match-data t)))
    (par-regexp-entry-print 'failed-string-match
                            (string-match "z" "abc")
                            (match-data t)
                            (bufferp (car (last before))))))

(with-temp-buffer
  (insert "abc")
  (goto-char (point-min))
  (looking-at "\\(a\\)")
  (let ((before (match-data t)))
    (par-regexp-entry-print 'inhibited
                            (string-match-p "b" "abc")
                            (string-match-p "z" "abc")
                            (let ((inhibit-changing-match-data t))
                              (string-match "c" "abc"))
                            (looking-at "a" t)
                            (equal before (match-data t)))))

(with-temp-buffer
  (insert "xabz")
  (narrow-to-region 2 4)
  (goto-char (point-min))
  (par-regexp-entry-print 'narrowed
                          (looking-at "\\\`ab\\'") (match-beginning 0) (match-end 0)
                          (looking-at "x")
                          (progn (goto-char (point-max)) (looking-at "\\'"))
                          (match-beginning 0) (match-end 0)
                          (looking-at ".")))

(let ((pattern "a b")
      (search-spaces-regexp nil))
  (par-regexp-entry-print 'space-expansion
                          (string-match-p pattern "a---b")
                          (let ((search-spaces-regexp "-+"))
                            (string-match pattern "a---b"))
                          (match-data t)
                          (string-match-p pattern "a---b")))

(par-regexp-entry-print
 'looking-at-type
 (condition-case err (looking-at 42) (error err)))

(let ((start (1+ most-positive-fixnum)))
  (par-regexp-entry-print
   'start-type
   (condition-case err (string-match "a" "abc" start)
     (error (list (car err) (cadr err))))))

;; A successful predicate search must not export the matcher's scratch captures.
;; The ordinary search in the same run establishes that the program used them.
(defvar nlre--nat-caps)
(let* ((native (fboundp 'nelisp--rx-exec))
       (case-fold-search nil)
       (pattern "b")
       (text "ab"))
  (string-match pattern text)
  (let ((before (match-data t)))
    (when native
      (aset nlre--nat-caps 0 -1)
      (aset nlre--nat-caps 1 -1))
    (par-regexp-entry-print
     'native-predicate-registers
     (string-match-p pattern text)
     (or (not native)
         (and (= (aref nlre--nat-caps 0) -1)
              (= (aref nlre--nat-caps 1) -1)))
     (equal before (match-data t))
     (string-match pattern text)
     (or (not native)
         (and (= (aref nlre--nat-caps 0) 1)
              (= (aref nlre--nat-caps 1) 2))))))

(let ((search-spaces-regexp "-+"))
  (string-match "b" "abc")
  (let ((before (match-data t)))
    (par-regexp-entry-print 'inhibited-fallback
                            (string-match-p "a b" "a--b")
                            (equal before (match-data t)))))

(with-temp-buffer
  (insert "abc")
  (goto-char (point-min))
  (looking-at "a")
  (save-match-data
    (insert "X")
    (string-match "z" "zz"))
  (par-regexp-entry-print 'saved-markers
                          (match-beginning 0) (match-end 0)
                          (eq (car (last (match-data t))) (current-buffer))))

(let* ((mark (make-marker))
       (reuse (list mark t t t))
       (tail (cddr reuse)))
  (string-match "b" "ab")
  (par-regexp-entry-print 'reuse-registers
                          (eq (match-data t reuse t) reuse)
                          reuse (eq (cddr reuse) tail)
                          (marker-position mark)))

(let* ((mark (make-marker))
       (data (list mark mark -1 12)))
  (set-match-data data t)
  (par-regexp-entry-print 'detached-registers
                          (match-data t) data
                          (match-beginning 1) (match-end 1)))

(let ((file-name-handler-alist '(("b" . par-regexp-entry-handler)))
      (native (fboundp 'nlre--handler-match)))
  (set-match-data '(9 10))
  (when native (aset nlre--nat-caps 0 -1))
  (par-regexp-entry-print
   'handler-registers
   (find-file-name-handler "ab" 'file-exists-p)
   (match-data t)
   (or (not native) (= (aref nlre--nat-caps 0) -1))))
