;;; par-regexp-syntax-memo.el --- a remembered "no syntax-table key" answer -*- lexical-binding: t; -*-
;; Every path that can add a syntax-table key after a search has run must change
;; the next search.  Only the search results are compared.
(defvar psm-res '("\\_<[a-z]+\\_>" "\\sw+" "\\s.+" "[[:word:]]+\\s-"))
(defun psm-q (label)
  (let ((case-fold-search nil) (parse-sexp-lookup-properties t)
        (syntax-propertize-function nil))
    (dolist (re psm-res)
      (goto-char 1)
      (let ((r (re-search-forward re nil t)))
        (prin1 (list label re r (and r (match-data t))))
        (terpri))
      (goto-char (point-max))
      (let ((r (re-search-backward re nil t)))
        (prin1 (list label 'back re r (and r (match-data t))))
        (terpri)))))
(defmacro psm-with (text &rest body)
  `(with-temp-buffer (insert ,text) (put-text-property (point-max) (1- (point-max)) 'face 'bold) ,@body))
(defvar psm-punct (string-to-syntax "."))

;; Face writes in between must not change anything.
(psm-with "ab cd ef"
  (psm-q 'plain) (put-text-property 1 3 'face 'bold) (psm-q 'face)
  (add-face-text-property 4 6 'italic) (psm-q 'add-face)
  (put-text-property 2 3 'syntax-table psm-punct) (psm-q 'put-after-memo)
  (remove-text-properties 2 3 '(syntax-table nil)) (psm-q 'removed)
  (put-text-property 2 3 'syntax-table psm-punct) (psm-q 'put-again))
;; set-text-properties and add-text-properties with a plist variable.
(psm-with "ab cd ef"
  (psm-q 'plain) (let ((pl (list 'face 'bold 'syntax-table psm-punct)))
                   (set-text-properties 2 3 pl)) (psm-q 'set-plist-var))
(psm-with "ab cd ef"
  (psm-q 'plain) (let ((pl (list 'syntax-table psm-punct)))
                   (add-text-properties 5 6 pl)) (psm-q 'add-plist-var))
;; Insertion of propertized text, and inheritance.
(psm-with "ab cd ef"
  (psm-q 'plain) (goto-char 3) (insert (propertize "x" 'syntax-table psm-punct)) (psm-q 'insert-propertized))
(psm-with "ab cd ef"
  (psm-q 'plain) (goto-char 3) (insert-and-inherit (propertize "x" 'syntax-table psm-punct)) (psm-q 'insert-inherit))
(psm-with "ab cd ef"
  (put-text-property 1 3 'face 'bold) (psm-q 'plain)
  (goto-char 3) (insert-and-inherit "zz") (psm-q 'inherit-face))
;; insert-buffer-substring from a buffer holding the key.
(let ((src (generate-new-buffer " psm-src")))
  (with-current-buffer src (insert "xyz abc") (put-text-property 2 3 'syntax-table psm-punct))
  (psm-with "ab cd ef"
    (psm-q 'plain) (insert-buffer-substring src) (psm-q 'insert-buffer-substring))
  (psm-with "ab cd ef"
    (psm-q 'plain) (replace-buffer-contents src) (psm-q 'replace-buffer-contents))
  (kill-buffer src))
;; buffer-swap-text.
(let ((a (generate-new-buffer " psm-a")) (b (generate-new-buffer " psm-b")))
  (with-current-buffer a (insert "ab cd ef") (put-text-property 1 2 'face 'bold) (psm-q 'swap-a-before))
  (with-current-buffer b (insert "gh ij kl") (put-text-property 1 2 'face 'bold) (put-text-property 2 3 'syntax-table psm-punct) (psm-q 'swap-b-before))
  (with-current-buffer a (buffer-swap-text b) (psm-q 'swap-a-after))
  (with-current-buffer b (psm-q 'swap-b-after))
  (kill-buffer a) (kill-buffer b))
;; Indirect buffer: the key arrives through the other buffer of the family.
(let ((base (generate-new-buffer " psm-base")))
  (with-current-buffer base (insert "ab cd ef") (put-text-property 1 2 'face 'bold) (psm-q 'base-before))
  (let ((ind (make-indirect-buffer base " psm-ind")))
    (with-current-buffer ind (psm-q 'ind-before) (put-text-property 2 3 'syntax-table psm-punct))
    (with-current-buffer base (psm-q 'base-after))
    (with-current-buffer ind (psm-q 'ind-after))
    (with-current-buffer base (remove-text-properties 1 9 '(syntax-table nil)) (psm-q 'base-removed))
    (with-current-buffer ind (psm-q 'ind-removed))
    (kill-buffer ind))
  (kill-buffer base))
;; Undo of a property change, and of a deletion that held the key.
(psm-with "ab cd ef"
  (buffer-enable-undo) (setq buffer-undo-list nil)
  (put-text-property 2 3 'syntax-table psm-punct) (psm-q 'undo-put)
  (remove-text-properties 2 3 '(syntax-table nil)) (psm-q 'undo-removed)
  (let ((inhibit-read-only t)) (primitive-undo 1 buffer-undo-list)) (psm-q 'undo-undone))
(psm-with "ab cd ef"
  (put-text-property 2 3 'syntax-table psm-punct) (buffer-enable-undo) (setq buffer-undo-list nil)
  (delete-region 1 5) (psm-q 'undo-deleted)
  (primitive-undo 1 buffer-undo-list) (psm-q 'undo-reinserted))
;; Category symbols: the key arrives through the symbol's plist.
(put 'psm-cat 'face 'bold)
(psm-with "ab cd ef"
  (put-text-property 2 3 'category 'psm-cat) (psm-q 'cat-no-syntax)
  (put 'psm-cat 'syntax-table psm-punct) (psm-q 'cat-put-syntax)
  (setplist 'psm-cat '(face bold)) (psm-q 'cat-setplist-clear)
  (setplist 'psm-cat (list 'syntax-table psm-punct)) (psm-q 'cat-setplist-syntax))
(psm-with "ab cd ef"
  (psm-q 'plain) (put 'psm-cat2 'syntax-table psm-punct)
  (put-text-property 2 3 'category 'psm-cat2) (psm-q 'cat-later))
;; A plist handed out by text-properties-at and edited in place.
(psm-with "ab cd ef"
  (put-text-property 1 9 'face 'bold) (psm-q 'plain)
  (nconc (text-properties-at 2) (list 'syntax-table psm-punct)) (psm-q 'nconc-key)
  )
(psm-with "ab cd ef"
  (put-text-property 1 9 'face 'bold) (psm-q 'plain)
  (let ((pl (text-properties-at 2))) (plist-put pl 'syntax-table psm-punct)) (psm-q 'plist-put-key))
;; Narrowing: the key lies outside the accessible text, then inside it.
(psm-with "ab cd ef"
  (psm-q 'plain) (put-text-property 8 9 'syntax-table psm-punct)
  (narrow-to-region 1 5) (psm-q 'narrow-outside) (widen) (psm-q 'widened))
;; Two large buffers searched alternately.
(let ((a (generate-new-buffer " psm-a")) (b (generate-new-buffer " psm-b")))
  (dolist (x (list a b)) (with-current-buffer x (dotimes (_ 50) (insert "ab cd ef\n")) (put-text-property 1 2 'face 'bold) (psm-q 'alt-start)))
  (with-current-buffer b (put-text-property 2 3 'syntax-table psm-punct))
  (dotimes (_ 2) (dolist (x (list a b)) (with-current-buffer x (psm-q (if (eq x a) 'alt-a 'alt-b)))))
  (kill-buffer a) (kill-buffer b))
