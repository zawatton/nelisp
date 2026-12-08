;;; par-language-environment.el --- language environment and assoc-string -*- lexical-binding: t; -*-

;; Simple uppercase folding can equate two distinct lowercase characters.
(let* ((first (cons "ς" 'first))
       (later (cons "σ" 'later)))
  (prin1 (list 'assoc-string
               (eq (assoc-string "σ" (list 9 first later) t) first)
               (eq (assoc-string (intern "Σ") (list first later) t) first)
               (assoc-string "ßs" '("sß") t)
               (assoc-string "name" '((1 . ignored) name . tail) t)
               (assoc-string (unibyte-string 233) '("é") t)
               (and (assoc-string (unibyte-string 233)
                                  (list (string (unibyte-char-to-multibyte 233))) t)
                    t)))
  (terpri))

(with-temp-buffer
  (let* ((table (copy-sequence (current-case-table)))
         (upper (copy-sequence (char-table-extra-slot table 0))))
    (set-char-table-extra-slot table 0 upper)
    (set-case-table table)
    (aset upper ?a ?Z)
    (prin1 (list 'case-table (assoc-string "a" '("A" "Z") t)))
    (terpri)))

;; A case-folded name is resolved against the live language alist. Use a
;; character whose simple uppercase and lowercase comparisons differ.
(let ((language-info-alist
       (cons '("ς" (input-method . "rfc1345")) language-info-alist)))
  (prin1 (list 'custom-language (get-language-info "σ" 'input-method)))
  (terpri))

(defun par-language-environment-state ()
  (list current-language-environment current-iso639-language
        (default-value 'buffer-file-coding-system)
        default-sendmail-coding-system default-file-name-coding-system
        default-terminal-coding-system default-keyboard-coding-system
        default-process-coding-system default-input-method input-method-history
        (seq-take (coding-system-priority-list) 7)
        (seq-take (charset-priority-list) 4)
        (and (char-table-parent char-width-table) t)))

(require 'seq)
(let ((default-process-coding-system '(undecided-dos . utf-8-mac))
      (input-method-history '("fixture"))
      (history-delete-duplicates t)
      (exit-language-environment-hook nil)
      (set-language-environment-hook nil)
      (events nil))
  (set-language-environment "UTF-8")
  (let ((exit-language-environment-hook
         (list (lambda () (push (list 'exit current-language-environment
                                      (and (char-table-parent char-width-table) t))
                                events))))
        (set-language-environment-hook
         (list (lambda () (push (list 'set (par-language-environment-state)) events)))))
    (dolist (language '(japanese "utf-8" "JAPANESE" "UTF-8"))
      (set-language-environment language)))
  (dolist (event (nreverse events))
    (prin1 event)
    (terpri)))

;; A matching nil entry ends the search.
(prin1 (list 'nil-entry (assoc-string "nil" '(nil "nil") t)))
(terpri)
