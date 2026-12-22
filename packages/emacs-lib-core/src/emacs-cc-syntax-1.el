;;; emacs-cc-syntax-1.el --- Syntax C primitives -*- lexical-binding: t; -*-

(defun emacs-cc-syntax-1--class-name (n)
  (nth n '("whitespace" "punctuation" "word" "symbol" "open" "close"
           "quote" "string" "paired delimiter" "escape" "character quote"
           "comment-start" "comment-end" "inherit" "prefix" "postfix")))

(unless (fboundp 'syntax-class-to-char)
  (defun syntax-class-to-char (syntax)
    "Return the syntax char of CLASS, described by an integer.
For example, if SYNTAX is word constituent (the integer 2), the
character `w' (119) is returned."
    (unless (integerp syntax) (signal 'wrong-type-argument (list 'fixnump syntax)))
    (unless (<= 0 syntax 15) (signal 'args-out-of-range (list 15 syntax)))
    (nth syntax '(32 46 119 95 40 41 39 34 36 92 47 60 62 64 33 124))))

(unless (fboundp 'matching-paren)
  (defun matching-paren (character)
    "Return the matching parenthesis of CHARACTER, or nil if none."
    (unless (and (integerp character) (<= 0 character 1114111))
      (signal 'wrong-type-argument (list 'characterp character)))
    (cond ((= character 40) 41) ((= character 41) 40)
          ((= character 91) 93) ((= character 93) 91)
          ((= character 123) 125) ((= character 125) 123))))

(unless (fboundp 'internal-describe-syntax-value)
  (defun internal-describe-syntax-value (syntax)
    "Insert a description of the internal syntax description SYNTAX at point."
    (cond
     ((null syntax) (insert "default"))
     ((and (consp syntax) (integerp (car syntax)) (<= 0 (car syntax) 15))
      (let* ((class (car syntax)) (match (cdr syntax))
             (ch (syntax-class-to-char class))
             (name (emacs-cc-syntax-1--class-name class)))
        (insert (char-to-string ch))
        (when (integerp match) (insert (char-to-string match)))
        (insert (if (integerp match) "\twhich means: "
                  " \twhich means: ") name)
        (when (integerp match)
          (insert ", matches " (char-to-string match)))))
     (t (insert "invalid")))))

(declare-function emacs-syntax-table--quoted-at-p "emacs-syntax-table" (pos))

;; The reader's bootstrap binding scans its scratch buffer.  Install the
;; editor-buffer implementation once this provider is loaded in NeLisp.
(when (or (not (fboundp 'backward-prefix-chars)) (fboundp 'nelisp--repr))
  (defun backward-prefix-chars ()
    "Move point backward across unquoted expression prefixes.
An expression prefix has quote syntax or the prefix syntax flag."
    (when (and (< syntax-propertize--done (point-max))
               (bound-and-true-p parse-sexp-lookup-properties)
               (fboundp 'nelisp--syntax-ready-before))
      (nelisp--syntax-ready-before (point)))
    (let ((pos (1- (point))))
      (while (and (>= pos (point-min))
                  (let ((entry (car (syntax-after pos))))
                    (and entry
                         (or (= (logand entry #xFF) 6)
                             (/= 0 (logand entry #x100000)))))
                  (not (emacs-syntax-table--quoted-at-p pos)))
        (setq pos (1- pos)))
      (goto-char (1+ pos)))
    nil))

(provide 'emacs-cc-syntax-1)
