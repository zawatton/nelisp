;;; par-syntax-key-ranges.el --- Syntax-key memo ranges vs text properties -*- lexical-binding: t; -*-

;; Every case searches (so the memo is built), changes the text properties,
;; and searches again.  `\\s.' matches a letter only when a `syntax-table'
;; property (or a category supplying one) makes it punctuation.

(defvar sk--punct (string-to-syntax "."))

(defun sk--find (&optional bound)
  "Position after the first punctuation match from point-min, or nil."
  (goto-char (point-min))
  (and (re-search-forward "\\s." bound t) (point)))

(defun sk--at (pos)
  "Whether `looking-at' sees punctuation at POS."
  (goto-char pos)
  (and (looking-at "\\s.") t))

(defmacro sk--case (name &rest body)
  `(with-temp-buffer
     (insert (make-string 400 ?a))
     (setq-local parse-sexp-lookup-properties t)
     (dotimes (i 30) (put-text-property (+ 1 (* i 10)) (+ 5 (* i 10)) 'face 'bold))
     (let ((results (progn ,@body)))
       (prin1 (cons ',name results))
       (terpri))))

(sk--case no-key
  (list (sk--find) (progn (put-text-property 7 9 'face 'italic) (sk--find))
        (progn (put-text-property 50 51 'syntax-table sk--punct) (sk--find))))

(sk--case key-elsewhere
  (progn
    (put-text-property 300 301 'syntax-table sk--punct)
    (list (sk--find 100) (sk--find) (sk--at 300) (sk--at 299)
          (progn (put-text-property 20 25 'face 'italic) (sk--find 100))
          (progn (put-text-property 60 61 'syntax-table sk--punct) (sk--find 100)))))

(sk--case key-in-text
  (progn
    (put-text-property 30 31 'syntax-table sk--punct)
    (list (sk--find) (sk--at 30) (sk--find 31) (sk--find 30)
          (progn (put-text-property 29 32 'face 'italic) (sk--find)))))

(sk--case category-without-syntax
  (progn
    (put 'sk--cat-plain 'face 'bold)
    (put-text-property 10 20 'category 'sk--cat-plain)
    (list (sk--find) (sk--at 12)
          (progn (put-text-property 40 41 'face 'italic) (sk--find))
          (progn (put 'sk--cat-plain 'syntax-table sk--punct) (list (sk--find) (sk--at 12)))
          (progn (put-text-property 70 71 'syntax-table sk--punct) (sk--find)))))

(sk--case category-with-syntax
  (progn
    (put 'sk--cat-syn 'syntax-table sk--punct)
    (put-text-property 200 210 'category 'sk--cat-syn)
    (list (sk--find 100) (sk--find) (sk--at 205)
          (progn (put 'sk--cat-syn 'syntax-table nil) (sk--find))
          (progn (put-text-property 20 21 'syntax-table sk--punct) (sk--find)))))

(sk--case narrowing
  (progn
    (put-text-property 50 51 'syntax-table sk--punct)
    (list (sk--find)
          (save-restriction (narrow-to-region 100 300) (sk--find))
          (progn (put-text-property 150 151 'syntax-table sk--punct)
                 (save-restriction (narrow-to-region 100 300) (sk--find)))
          (save-restriction (narrow-to-region 60 140) (sk--find))
          (sk--find))))

(sk--case indirect-buffer
  (let* ((base (current-buffer))
         (indirect (make-indirect-buffer base " sk-indirect")))
    (prog1
        (list (sk--find)
              (with-current-buffer indirect
                (setq-local parse-sexp-lookup-properties t)
                (sk--find))
              (progn (put-text-property 250 251 'syntax-table sk--punct)
                     (with-current-buffer indirect (sk--find)))
              (progn (with-current-buffer indirect (put-text-property 90 91 'syntax-table sk--punct))
                     (sk--find)))
      (kill-buffer indirect))))

(sk--case destructive-plist
  (let ((plist (progn (put-text-property 5 9 'face 'bold) (text-properties-at 6))))
    (list (sk--find)
          (progn (nconc plist (list 'syntax-table sk--punct)) (sk--find))
          (progn (put-text-property 6 7 'face 'italic) (sk--find))
          (progn (insert "bb") (goto-char 1) (sk--find))
          (progn (setcdr (cdr plist) nil) (put-text-property 3 12 'face 'underline) (sk--find)))))

(sk--case insert-propertied
  (list (sk--find)
        (progn (goto-char 100) (insert (propertize "x" 'syntax-table sk--punct)) (sk--find))
        (progn (goto-char 200) (insert (propertize "yy" 'category 'sk--cat-ins)) (sk--find))
        (progn (put 'sk--cat-ins 'syntax-table sk--punct) (sk--find))))

(sk--case undo-key
  (progn
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (list (sk--find)
          (progn (undo-boundary) (put-text-property 80 81 'syntax-table sk--punct) (sk--find))
          (progn (undo-boundary) (primitive-undo 1 buffer-undo-list) (sk--find))
          (progn (put-text-property 90 91 'syntax-table sk--punct) (sk--find)))))

(sk--case remove-key
  (progn
    (put-text-property 120 121 'syntax-table sk--punct)
    (list (sk--find)
          (progn (remove-text-properties 120 121 '(syntax-table nil)) (sk--find))
          (progn (put-text-property 130 131 'syntax-table sk--punct) (sk--find))
          (progn (set-text-properties 125 135 nil) (sk--find))
          (progn (put-text-property 5 6 'syntax-table sk--punct) (sk--find)))))
