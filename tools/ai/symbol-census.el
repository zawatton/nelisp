;;; symbol-census.el --- GNU symbol definition census -*- lexical-binding: t; -*-
;; Run with: emacs -Q --batch -l tools/ai/symbol-census.el
(require 'json)
(require 'cl-lib)

(defun ai-symbol-census--print (value &optional limit)
  "Return bounded readable representation of VALUE."
  (let ((print-length 40) (print-level 8) (print-circle t))
    (let* ((bounded (cond ((stringp value)
                           (if (> (length value) 300)
                               (concat (substring value 0 300) "…") value))
                          ((hash-table-p value)
                           (format "#<hash-table:%s>" (hash-table-count value)))
                          (t value)))
           (text (condition-case nil
                     (prin1-to-string bounded)
                   (error "#<unprintable>")))
           (max-chars (or limit 240)))
      (if (> (length text) max-chars)
          (concat (substring text 0 max-chars) "…")
        text))))

;; Freeze this startup default before the census printer touches display tables.
(defvar ai-symbol-census--startup-display-table
  (and (boundp (intern "standard-display-table"))
       (default-value (intern "standard-display-table"))))

(defvar ai-symbol-census--startup-last-coding-system-used
  (and (boundp (intern "last-coding-system-used"))
       (default-value (intern "last-coding-system-used"))))

(defun ai-symbol-census--default-value (symbol)
  (cond ((eq symbol (intern "standard-display-table"))
         ai-symbol-census--startup-display-table)
        ((eq symbol (intern "last-coding-system-used"))
         ai-symbol-census--startup-last-coding-system-used)
        (t (default-value symbol))))

(defun ai-symbol-census--autoload-file (symbol)
  (let ((definition (and (fboundp symbol) (symbol-function symbol))))
    (when (autoloadp definition) (nth 1 definition))))

(defun ai-symbol-census--interactive (symbol definition)
  (let ((target (condition-case nil (indirect-function symbol t) (error definition))))
    (cond ((autoloadp target) (ai-symbol-census--print (nth 3 target)))
          ((condition-case nil (commandp target) (error nil))
           (ai-symbol-census--print
            (condition-case nil (interactive-form target) (error "#<unavailable>"))))
          (t json-null))))

(defun ai-symbol-census--entry (symbol)
  (let* ((name (symbol-name symbol))
         (functionp (fboundp symbol))
         (definition (and functionp (symbol-function symbol)))
         (plist (symbol-plist symbol))
         (keys (let (out)
                 (while plist
                   (push (symbol-name (car plist)) out)
                   (setq plist (cddr plist)))
                 (sort (nreverse out) (function string<))))
         (valuep (boundp symbol))
         (props '(custom-type risky-local-variable safe-local-variable
                  permanent-local local-variable-if-set-p
                  advertised-calling-convention byte-obsolete-info obsolete)))
    (list
     (cons "name" name)
     (cons "fboundp" (if functionp t json-false))
     (cons "kind" (cond ((and functionp (macrop symbol)) "macro")
                        ((and functionp (special-form-p symbol)) "special-form")
                        ((and functionp (commandp symbol)) "command")
                        (functionp "function") (t json-null)))
     (cons "func-arity" (if functionp
                            (ai-symbol-census--print
                             (condition-case nil (func-arity symbol) (error nil)))
                          json-null))
     (cons "interactive-form"
           (if functionp (ai-symbol-census--interactive symbol definition) json-null))
     (cons "autoload" (or (ai-symbol-census--autoload-file symbol) json-null))
     (cons "boundp" (if valuep t json-false))
     (cons "special-variable-p" (if (special-variable-p symbol) t json-false))
     (cons "default-value" (if valuep
                               (ai-symbol-census--print
                                (condition-case nil (ai-symbol-census--default-value symbol)
                                  (error "#<void-default>")) 320)
                             json-null))
     (cons "local-variable-if-set-p"
           (if (local-variable-if-set-p symbol) t json-false))
     (cons "permanent-local" (if (get symbol 'permanent-local) t json-false))
     (cons "custom-type" (ai-symbol-census--print (get symbol 'custom-type)))
     (cons "risky-local-variable" (ai-symbol-census--print (get symbol 'risky-local-variable)))
     (cons "safe-local-variable" (ai-symbol-census--print (get symbol 'safe-local-variable)))
     (cons "obsolete" (ai-symbol-census--print
                       (or (get symbol 'byte-obsolete-info) (get symbol 'obsolete))))
     (cons "advertised-calling-convention"
           (ai-symbol-census--print (get symbol 'advertised-calling-convention)))
     (cons "plist-keys" (vconcat keys))
     (cons "gnu-c-loadup-keys"
           (vconcat (cl-remove-if-not
                     (lambda (key)
                       (member key '("variable-documentation" "function-documentation"
                                     "custom-type" "standard-value" "risky-local-variable"
                                     "safe-local-variable" "permanent-local"
                                     "advertised-calling-convention" "obsolete"
                                     "byte-obsolete-info" "interactive-form")))
                     keys))))))

(let (symbols)
  (mapatoms (lambda (symbol) (push symbol symbols)))
  (dolist (symbol (sort symbols (lambda (a b) (string< (symbol-name a)
                                                        (symbol-name b)))))
    (let ((json (json-encode (ai-symbol-census--entry symbol))))
      (princ (mapconcat (lambda (char)
                          (if (> char 127) (format "\\u%04x" char)
                            (char-to-string char)))
                        (string-to-list json) "")))
    (princ "\n")))
