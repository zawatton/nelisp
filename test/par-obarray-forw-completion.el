;;; par-obarray-forw-completion.el --- Regexp-filtered command candidates -*- lexical-binding: t; coding: utf-8 -*-

;; Load the same public definitions on both engines. In a bare GNU image
;; text-property-search-forward is a noninteractive autoload, and
;; widget-forward has no function definition yet.
(require 'text-property-search)
(require 'wid-edit)

(let* ((file (expand-file-name "par-obarray-command-set.names"
                               (file-name-directory load-file-name)))
       (shared (make-hash-table :test 'equal))
       (command (byte-compile (lambda () (interactive))))
       (non-command (byte-compile (lambda () nil)))
       (fixtures (list (cons "par-obarray-λ-prefix-forw" command)
                       (cons "par-obarray-λ-prefix-FORW" command)
                       (cons (propertize "par-obarray-prefix-forw-face" 'face 'bold) command)
                       (cons "par-obarray-prefix-forw-plain" non-command)
                       (cons "par-obarray-unmatched-command" command)))
       symbols)
  (with-temp-buffer
    (insert-file-contents-literally file)
    (dolist (name (split-string (buffer-string) "\n" t))
      (puthash name t shared)))
  (unwind-protect
      (progn
        (dolist (entry fixtures)
          (let ((symbol (intern (car entry))))
            (push symbol symbols)
            (fset symbol (cdr entry))
            (puthash (substring-no-properties (car entry)) t shared)))
        (let* ((completion-regexp-list nil)
               (completion-ignore-case nil)
               (candidates (all-completions "" obarray #'commandp)))
          (prin1 (list 'unfiltered-commandp
                       (and (member "par-obarray-λ-prefix-forw" candidates) t)
                       (and (member "par-obarray-prefix-forw-plain" candidates) t)))
          (terpri))
        (dolist (entry '((literal . "forw") (group . "\\(forw\\)")))
          (dolist (fold '(nil t))
            (let* ((completion-regexp-list (list (cdr entry)))
                   (completion-ignore-case fold))
              (dolist (predicate (list #'commandp
                                       (lambda (symbol)
                                         (and (commandp symbol)
                                              (command-completion-default-include-p
                                               symbol (current-buffer))))))
                (let (names)
                  (dolist (candidate (all-completions "" obarray predicate))
                    (let ((name (substring-no-properties candidate)))
                      (when (gethash name shared) (push name names))))
                  (prin1 (list (if (eq predicate 'commandp) 'direct 'include)
                               (car entry) fold (sort names #'string<)))
                  (terpri))))))
        (let ((completion-regexp-list '("forw"))
              (completion-ignore-case nil))
          (prin1 (list 'literal-prefix
                       (all-completions "par-obarray-λ-" obarray #'commandp)))
          (terpri)))
    (dolist (symbol symbols) (unintern symbol obarray))))

(let* ((name (intern "par-obarray-commandp-forw"))
       (commandp-binding (symbol-function 'commandp))
       (completion-regexp-list '("\\`par-obarray-commandp-\\(forw\\)\\'"))
       (completion-ignore-case nil))
  (fset name (lambda () (interactive)))
  (unwind-protect
      (progn
        (fset 'commandp (lambda (&rest _) nil))
        (prin1 (list 'direct-commandp
                     (all-completions "" obarray #'commandp)
                     (try-completion "par-obarray-commandp-" obarray #'commandp)
                     (all-completions "" obarray (lambda (symbol) (commandp symbol)))))
        (terpri))
    (fset 'commandp commandp-binding)
    (unintern name obarray)))

(let* ((name (intern "par-obarray-regexp-forw"))
       (matcher (symbol-function 'string-match-p))
       (completion-regexp-list '("\\`PAR-OBARRAY-REGEXP-\\(FORW\\)\\'"))
       (completion-ignore-case t)
       (case-fold-search nil))
  (fset name (lambda () (interactive)))
  (unwind-protect
      (progn
        (string-match "\\(se\\)\\(ed\\)" "__seed__")
        (let ((before (match-data)))
          (fset 'string-match-p (lambda (&rest _) nil))
          (prin1 (list 'direct-regexp
                       (all-completions "" obarray #'commandp)
                       (try-completion "par-obarray-regexp-" obarray #'commandp)
                       (equal before (match-data))))
          (terpri)))
    (fset 'string-match-p matcher)
    (unintern name obarray)))
