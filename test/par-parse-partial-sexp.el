;;; par-parse-partial-sexp.el --- Full syntax parser states -*- lexical-binding: t; -*-

(defmacro par-pps-case (name text &rest body)
  `(with-temp-buffer
     (emacs-lisp-mode)
     (setq-local syntax-propertize-function nil)
     (set-syntax-table (copy-syntax-table))
     (insert ,text)
     (prin1 (list ',name (progn ,@body)))
     (terpri)))

(defun par-pps-at (end &optional from targetdepth stopbefore state commentstop)
  (let ((result (parse-partial-sexp (or from (point-min)) end targetdepth
                                   stopbefore state commentstop)))
    (list (point) result)))

(defun par-pps-samples (&rest positions)
  (mapcar #'par-pps-at positions))

(par-pps-case strings "(a \"x\\\"y\" z)"
  (par-pps-samples 5 7 8 10 (point-max)))

(par-pps-case generic-string "(a |x\\|y| z)"
  (modify-syntax-entry ?| "|")
  (par-pps-samples 5 7 8 10 (point-max)))

(par-pps-case nested-style-a "<a <b> c> tail"
  (modify-syntax-entry ?< "< n")
  (modify-syntax-entry ?> "> n")
  (par-pps-samples 2 5 7 10 (point-max)))

(par-pps-case comment-styles "<a> {b} [c] tail"
  (modify-syntax-entry ?< "<")
  (modify-syntax-entry ?> ">")
  (modify-syntax-entry ?{ "< b")
  (modify-syntax-entry ?} "> b")
  (modify-syntax-entry ?\[ "< c")
  (modify-syntax-entry ?\] "> c")
  (par-pps-samples 3 7 11 (point-max)))

(par-pps-case c-comments "/*x*/ //y\nz"
  (modify-syntax-entry ?/ ". 124b")
  (modify-syntax-entry ?* ". 23")
  (modify-syntax-entry ?\n "> b")
  (let ((half (cadr (par-pps-at 2))))
    (list (par-pps-samples 2 3 5 6 8 9 11 (point-max))
          (par-pps-at 3 2 nil nil half)
          (par-pps-at 3 2))))

(par-pps-case prefix "'foo @bar (x)"
  (modify-syntax-entry ?@ "w p")
  (list (par-pps-samples 2 4 7 9 12 (point-max))
        (par-pps-at 10 6 nil t)))

(par-pps-case resume "(foo (\"x\\\"y\" z) tail)"
  (let ((state (cadr (par-pps-at 10))))
    (list state
          (par-pps-at 14 10 nil nil state)
          (par-pps-at (point-max) 10 nil nil state)
          (par-pps-at (point-max) 10))))

(par-pps-case stopping "  (x (y)) ; z\n \"s\""
  (modify-syntax-entry ?\; "<")
  (modify-syntax-entry ?\n ">")
  (let* ((start (par-pps-at (point-max) 1 nil nil nil t))
         (end (par-pps-at (point-max) (car start) nil nil (cadr start)
                          'syntax-table)))
    (list (par-pps-at (point-max) 1 2)
          (par-pps-at (point-max) 1 nil t)
          start end
          (par-pps-at (point-max) (car end) nil nil (cadr end) 'syntax-table))))

(par-pps-case property "(a X b)"
  (put-text-property 4 5 'syntax-table (string-to-syntax "\""))
  (mapcar (lambda (lookup)
            (let ((parse-sexp-lookup-properties lookup))
              (par-pps-at (point-max))))
          '(nil t)))

(par-pps-case property-runs "a <<語>> z"
  (let ((fence (string-to-syntax "|"))
        (parse-sexp-lookup-properties t))
    (put-text-property 3 4 'syntax-table fence)
    (put-text-property 4 6 'face 'bold)
    (put-text-property 7 8 'syntax-table fence)
    (par-pps-samples 2 4 7 8 (point-max))))

(par-pps-case multibyte "(日本語 \"λ😀\" é)"
  (par-pps-samples 4 9 10 (point-max)))

(par-pps-case ascii-runs "(alpha_beta@tail語 \"plain abc\" next)"
  (modify-syntax-entry ?@ "'")
  (let ((boundary (save-excursion (goto-char (point-max)) (search-backward "\""))))
    (put-text-property boundary (1+ boundary) 'syntax-table (string-to-syntax "w"))
    (mapcar (lambda (lookup)
              (let ((parse-sexp-lookup-properties lookup))
                (par-pps-samples 8 14 17 boundary (1+ boundary) (point-max))))
            '(nil t))))

(par-pps-case nested-pair "#|x #|y|# z|# (a)"
  (modify-syntax-entry ?# ". 14")
  (modify-syntax-entry ?| ". 23n")
  (let ((state (cadr (par-pps-at 8))))
    (list (par-pps-samples 2 3 6 7 9 10 14 (point-max))
          (par-pps-at (point-max) 8 nil nil state))))

(par-pps-case property-index-edits "ab @ c"
  (let ((parse-sexp-lookup-properties t)
        (fence (string-to-syntax "|")))
    (put-text-property 4 5 'face fence)
    (let ((before (par-pps-at (point-max)))
          (plist (text-properties-at 4)))
      ;; GNU exposes a live plist. A cached absence must not hide this edit.
      (setcar plist 'syntax-table)
      (let ((changed (par-pps-at (point-max))))
        (goto-char 2)
        (insert "λ")
        (let ((shifted (par-pps-at (point-max)))
              (narrowed (save-restriction
                          (narrow-to-region 2 5)
                          (par-pps-at (point-max)))))
          (remove-text-properties 5 6 '(syntax-table nil))
          (list before changed shifted narrowed (par-pps-at (point-max))))))))

(par-pps-case stopping-window ""
  (modify-syntax-entry ?/ ". 124b")
  (modify-syntax-entry ?* ". 23")
  ;; The two characters of the comment opener straddle a scanner window.
  (insert (make-string 511 ?\s) "/* λ */ (a)")
  (let ((start (par-pps-at (point-max) 1 nil nil nil t)))
    (list start (par-pps-at (point-max) (car start) nil nil (cadr start)
                            'syntax-table))))
