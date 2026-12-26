;;; emacs-cc-syntax-1.el --- Syntax C primitives -*- lexical-binding: t; -*-

(defun emacs-cc-syntax-1--class-name (n)
  (nth n '("whitespace" "punctuation" "word" "symbol" "open" "close"
           "quote" "string" "paired delimiter" "escape" "character quote"
           "comment-start" "comment-end" "inherit" "prefix" "postfix")))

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
  (defun backward-prefix-chars (&rest args)
    "Move point backward across unquoted expression prefixes.
An expression prefix has quote syntax or the prefix syntax flag."
    (unless (null args)
      (signal 'wrong-number-of-arguments (list 'backward-prefix-chars (length args))))
    (when (and (bound-and-true-p parse-sexp-lookup-properties)

               (< syntax-propertize--done (point-max))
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
