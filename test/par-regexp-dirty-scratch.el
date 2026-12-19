;;; par-regexp-dirty-scratch.el --- Matching never reads unwritten scratch -*- lexical-binding: t; -*-

;; The native matcher keeps its registers and per-call tables in one reused
;; scratch string.  A program must not read a word that this call did not
;; write.  Fill the scratch with a word that is no valid object before every
;; search, so a missing setup shows on any runtime image, not only on an
;; unlucky one.  (Folded non-ASCII literals once read a stale case table.)
(defun par-dirty-scratch ()
  (when (and (boundp 'nlre--nat-scratch) (stringp (symbol-value 'nlre--nat-scratch)))
    (set 'nlre--nat-scratch
         (make-string (length (symbol-value 'nlre--nat-scratch)) 6))))

(defun par-dirty-span ()
  (let (span)
    (dolist (x (match-data t)) (when (integerp x) (push x span)))
    (nreverse span)))

(defun par-dirty-row (regexp text)
  (dolist (fold '(t nil))
    (let ((case-fold-search fold) buffer gap string back looking)
      (with-temp-buffer
        (insert text)
        (goto-char (point-min))
        (par-dirty-scratch)
        (setq buffer (and (re-search-forward regexp nil t) (par-dirty-span)))
        ;; Move the gap into the middle of the text.
        (goto-char (/ (+ (point-min) (point-max)) 2))
        (insert "-")
        (delete-char -1)
        (goto-char (point-min))
        (par-dirty-scratch)
        (setq gap (and (re-search-forward regexp nil t) (par-dirty-span)))
        (goto-char (point-max))
        (par-dirty-scratch)
        (setq back (and (re-search-backward regexp nil t) (par-dirty-span)))
        (goto-char (point-min))
        (par-dirty-scratch)
        (setq looking (and (looking-at regexp) (par-dirty-span))))
      (par-dirty-scratch)
      (setq string (and (string-match regexp text) (par-dirty-span)))
      (prin1 (list regexp fold buffer gap back looking string))
      (terpri))))

(dolist (row '(("^σ" "Σ") ("σ" "ab Σς") ("я+" "xЯяЯ") ("ß" "aẞb") ("ı" "aIı")
               ("日本" "x日本語") ("é\\|ö" "xÖÉ") ("\\(σ\\)x\\1" "ΣXς σxσ")
               ("[σя]+" "xΣЯ") ("[^σ]" "Σa") ("[[:upper:]]σ" "AΣ")
               ("\\cg+" "abΣσ") ("\\cjσ" "日Σ") ("\\wσ\\b" "aΣ b")
               ("\\_<σ" " Σ") ("\\sw+σ" "abΣ") ("σ*?x" "ΣσX") ("k" "xK")
               ("abc" "xABC") ("\\(a\\)\\1" "xAa")
               ;; Characters whose case partner is ASCII, and the reverse.
               ("k" "x\u212A") ("\u212A" "xk") ("s" "x\u017F") ("\u017F" "xS")
               ("[k]" "x\u212A") ("[[:lower:]]+" "\u212AΣ") ("\\(?:σ\\|x\\)y" "aXY ΣY")
               ("\\(?:é\\|k\\)+z" "\u212AÉZ") ("σ?b" "ΣB") ("\\(?:σ\\)*c" "ΣσC")
               ("[[:word:]]ſ" "aS") ("[[:alpha:]]я" "ΣЯ") ("[[:space:]]σ" "\u3000Σ")
               ("\\bσ" "a Σ") ("σ\\>" "aΣ b") ("\\s-я" " Я") ("\\S-я" "bЯ")
               ("\\cgσ\\|z" "ΣΣ") ("\\Cgσ" "aΣ") ("^[^a-z]σ$" "ΣΣ") ("日\\|σ" "xΣ日")))
  (par-dirty-row (car row) (cadr row)))
