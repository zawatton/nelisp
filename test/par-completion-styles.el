;;; par-completion-styles.el --- GNU completion styles -*- lexical-binding: t; -*-

(defun par-completion-style-result (style input table)
  (let ((completion-styles (list style))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignore-case nil))
    (let ((all (completion-all-completions input table nil (length input)))
          (matches nil))
      ;; The final cdr is the base size. Record properties by character so
      ;; equivalent property intervals print identically on both runtimes.
      (while (consp all)
        (let ((candidate (car all))
              (properties nil))
          (dotimes (i (length candidate))
            (push (mapcar (lambda (key) (get-text-property i key candidate))
                          '(face completion-score flex-cost flex-matches))
                  properties))
          (push (list (substring-no-properties candidate) (nreverse properties))
                matches))
        (setq all (cdr all)))
      (list style input all (nreverse matches)))))

(let ((table (list (propertize "foo-bar" 'completion-score 0.5 'face 'bold)
                   (propertize "foo-alpine-bar" 'face '(:weight bold))
                   "forest-briar" "fzzfbr" "foobaz"
                   "frame-buffer" "fbr" "foo-bar" "far-boat")))
  (dolist (case '((basic "foo")
                  (basic "xyz")
                  (partial-completion "f-b")
                  (partial-completion "f-z")
                  (flex "fbr")
                  (flex "rbf")
                  (flex "zzz")))
    (prin1 (par-completion-style-result (car case) (cadr case) table))
    (terpri)))

(let ((completion-ignore-case t))
  (dolist (case '(("fbr" "fzzfbr") ("fbr" "far-boat")
                  ("FBR" "foo-Bar") ("āx" "Āax") ("" "fbr")))
    (prin1 (list 'gotoh case (apply #'completion--flex-cost-gotoh case)))
    (terpri)))

(let ((completion-ignore-case nil))
  (prin1 (list 'byte-prefilter (completion--flex-cost-gotoh "a" "日a")))
  (terpri)
  (prin1 (list 'matrix-limit (completion--flex-cost-gotoh
                             (make-string 255 ?a) (make-string 256 ?a))))
  (terpri))
