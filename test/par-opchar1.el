;;; par-opchar1.el --- Character and short-string operation parity -*- lexical-binding: t; -*-

(require 'bytecomp)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(set-default 'lexical-binding t)

(defun par-opchar1-capture (thunk)
  (condition-case err
      (list :value (funcall thunk))
    (error (list :error err))))

(defun par-opchar1-emit (label result)
  (prin1 (list label result))
  (terpri))

(defun par-opchar1-print (label thunk)
  (par-opchar1-emit label (par-opchar1-capture thunk)))

(defun par-opchar1-call (label fn &rest args)
  (par-opchar1-print label (lambda () (apply fn args))))

(defun par-opchar1-override (&rest args)
  (list :override args))

(with-temp-buffer
  (insert "foo bar baz foo bar baz foo bar\n")
  (dolist (row '((upcase 97) (downcase 65) (char-equal 97 65)
                 (char-width 97) (string-width "hello")
                 (upcase-initials "hello") (capitalize "hello world")
                 (string-replace "a" "b" "cab") (string 97 98)
                 (string-prefix-p "ab" "abc") (string-to-number "123")
                 (char-to-string 97) (number-to-string 123)
                 (compare-strings "abc" 0 3 "abd" 0 3)
                 (string-trim " a ") (make-string 5 97)
                 (buffer-substring-no-properties 5 25) (assoc-string "b" ("a" "b"))
                 (substring-no-properties "abcdef" 1 3)
                 (string-suffix-p "bc" "abc") (split-string "a b c")
                 (string-join ("a" "b") ",")))
    (let* ((fn (car row))
           (args (cdr row))
           (vars (mapcar (lambda (_) (make-symbol "argument")) args))
           (caller (byte-compile `(lambda ,vars (,fn ,@vars))))
           (provider (symbol-function fn)))
      (apply #'par-opchar1-call (list fn :ordinary) caller args)
      (apply #'par-opchar1-call (list fn :nil) fn nil (cdr args))
      (apply #'par-opchar1-call (list fn :wrong-type) fn '(wrong type) (cdr args))
      (par-opchar1-call (list fn :no-arguments) fn)
      (apply #'par-opchar1-call (list fn :extra-arguments)
             fn (append args '(1 2 3 4 5 6 7 8)))
      ;; Restore the provider before printing, since the printer also calls
      ;; some of these functions.
      (let ((advised
             (unwind-protect
                 (progn
                   (advice-add fn :override #'par-opchar1-override)
                   (list (par-opchar1-capture (lambda () (apply fn args)))
                         (par-opchar1-capture (lambda () (apply caller args)))))
               (advice-remove fn #'par-opchar1-override)))
            (redefined
             (unwind-protect
                 (progn
                   (fset fn #'par-opchar1-override)
                   (list (par-opchar1-capture (lambda () (apply fn args)))
                         (par-opchar1-capture (lambda () (apply caller args)))))
               (fset fn provider))))
        (par-opchar1-emit (list fn :advised-symbol) (car advised))
        (par-opchar1-emit (list fn :advised-bytecode) (cadr advised))
        (par-opchar1-emit (list fn :redefined-symbol) (car redefined))
        (par-opchar1-emit (list fn :redefined-bytecode) (cadr redefined))))))

(with-temp-buffer
  (let ((case-fold-search nil))
    (par-opchar1-call :dynamic-sensitive #'char-equal ?a ?A)
    (par-opchar1-call :dynamic-prefix #'string-prefix-p "É" "éclair" t))
  (setq-local case-fold-search nil)
  (par-opchar1-call :local-sensitive #'char-equal ?a ?A)
  (let ((case-fold-search t))
    (par-opchar1-call :dynamic-local-fold #'char-equal ?a ?A))
  (let ((table (copy-case-table (current-case-table))))
    (set-case-table table)
    (set-case-syntax-pair ?@ ?a table)
    (par-opchar1-call :custom-upcase #'upcase ?a)
    (par-opchar1-call :custom-downcase #'downcase ?@)
    (par-opchar1-call :custom-case-equal #'char-equal ?a ?@))
  (let ((syntax (copy-syntax-table)))
    (modify-syntax-entry ?- "w" syntax)
    (with-syntax-table syntax
      (par-opchar1-call :custom-word-syntax #'capitalize "abc-def")
      (par-opchar1-call :custom-initial-syntax #'upcase-initials "abc-def")))
  (dolist (text (list "élan 日本語 Σ" (unibyte-string ?a #xe9 ?B)
                      (propertize "hello world" 'face 'bold)
                      (propertize "élan Σ" 'face 'italic)))
    (dolist (fn '(upcase downcase capitalize upcase-initials
                  string-width substring-no-properties))
      (par-opchar1-print
       (list fn (multibyte-string-p text) (text-properties-at 0 text))
       (lambda ()
         (let ((result (funcall fn text)))
           (if (stringp result)
               (list result (multibyte-string-p result) (text-properties-at 0 result))
             result))))))
  (par-opchar1-call :float-parse #'string-to-number "1.5")
  (par-opchar1-call :float-print #'number-to-string 1.5)
  (par-opchar1-call :split-explicit #'split-string " a, b,,c " "," t " ")
  (par-opchar1-print :trim-match-data
    (lambda ()
      (string-match "x" "ax")
      (list (string-trim " a ") (match-data t))))
  (par-opchar1-print :split-match-data
    (lambda ()
      (string-match "x" "ax")
      (list (split-string "a b c") (match-data t))))
  (par-opchar1-call :replace-properties #'string-replace "e" (propertize "É" 'face 'italic)
                    (propertize "hello" 'face 'bold))
  (par-opchar1-call :width-range #'string-width "a日本語b" 1 -1)
  (par-opchar1-call :width-bad-range #'string-width "a日本語b" 1 9)
  (setq-local tab-width 5)
  (par-opchar1-call :local-tab #'string-width "a\tb")
  (let ((tab-width 3))
    (par-opchar1-call :dynamic-tab #'char-width ?\t))
  (let ((ctl-arrow nil))
    (par-opchar1-call :control-arrow #'char-width 1))
  (setq-local buffer-display-table (make-display-table))
  (aset buffer-display-table ?a [?x ?y ?z])
  (par-opchar1-call :buffer-display-table #'string-width "aa")
  (save-window-excursion
    (set-window-buffer (selected-window) (current-buffer))
    (let ((table (make-display-table))
          (original (window-display-table))
          (buffer-display-table nil))
      (aset table ?a [?x ?y])
      (unwind-protect
          (progn
            (set-window-display-table (selected-window) table)
            (par-opchar1-call :window-display-table #'char-width ?a))
        (set-window-display-table (selected-window) original))))
  (insert (propertize "ab日本語cd" 'face 'bold))
  (let ((start (copy-marker 3)) (end (copy-marker 6))
        (dead (with-temp-buffer (point-marker))))
    (narrow-to-region 3 6)
    (par-opchar1-call :narrowed-markers #'buffer-substring-no-properties start end)
    (par-opchar1-call :narrowed-reversed #'buffer-substring-no-properties end start)
    (par-opchar1-call :outside-narrowing #'buffer-substring-no-properties 1 end)
    (par-opchar1-call :dead-marker #'buffer-substring-no-properties dead end)
    (let ((foreign (generate-new-buffer " *opchar1-foreign*")))
      (unwind-protect
          (par-opchar1-call :live-foreign-marker #'buffer-substring-no-properties
                            (with-current-buffer foreign (point-marker)) end)
        (kill-buffer foreign)))
    (par-opchar1-print :dead-buffer
      (lambda ()
        (let ((buffer (generate-new-buffer " *opchar1-dead*")))
          (kill-buffer buffer)
          (with-current-buffer buffer
            (buffer-substring-no-properties 1 1)))))))

(with-temp-buffer
  (set-buffer-multibyte nil)
  (par-opchar1-call :unibyte-buffer-upcase #'upcase #xe9)
  (par-opchar1-call :unibyte-buffer-downcase #'downcase #xc9)
  (par-opchar1-call :unibyte-buffer-char-equal #'char-equal #xe9 #xc9))
