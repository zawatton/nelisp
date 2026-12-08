;;; par-loadpath-directory-files.el --- directory MATCH semantics -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-loadpath-list-" t))
       (default-directory (file-name-as-directory directory))
       (file-name-handler-alist nil)
       (case-fold-search t)
       (print-escape-newlines t)
       (match "\\.el\\'"))
  (unwind-protect
      (progn
        (dolist (name '("z.el" "é.el" "a.EL" ".el" "line\nbreak.el" "end.el\n"
                        "x.elc" "first.el" "double-double.el"))
          (write-region "" nil (concat default-directory name) nil 'silent))
        (string-match "\\(b\\)" "abc")
        (let* ((sorted (directory-files "." nil match))
               (unsorted (directory-files "." nil match t))
               (limited (directory-files "." nil match t 3))
               (full (directory-files "." t match nil 3)))
          (prin1 (list 'match sorted
                       (equal limited (nthcdr (- (length unsorted) 3) unsorted))
                       (equal full
                              (mapcar (lambda (name) (concat default-directory name))
                                      (sort (copy-sequence limited) #'string-lessp)))
                       (directory-files "." nil match t 0)
                       (match-data)))
          (terpri))
        (let* ((pattern (copy-sequence match))
               (before (length (directory-files "." nil pattern))))
          (aset pattern 2 ?E)
          (aset pattern 3 ?L)
          (prin1 (list 'mutable-match before (directory-files "." nil pattern)))
          (terpri))
        (let ((search-spaces-regexp "[- ]+")
              (ascii (concat default-directory "ascii/")))
          (make-directory ascii)
          (dolist (name '("foo-bar.el" "foo bar.el"))
            (write-region "" nil (concat ascii name) nil 'silent))
          (prin1 (list 'spaces (directory-files ascii nil "\\`foo bar\\.el\\'")))
          (terpri))
        (prin1 (list 'backreference (directory-files "." nil "\\`\\(double\\)-\\1\\.el\\'")))
        (terpri)
        (prin1 (list 'invalid
                     (condition-case err
                         (directory-files "." nil "[" t 0)
                       (invalid-regexp (car err)))
                     (condition-case err
                         (directory-files "." nil match t (1+ most-positive-fixnum))
                       (wrong-type-argument (cadr err)))))
        (terpri)
        (let ((original (symbol-function 'string-match-p)))
          (unwind-protect
              (progn
                (fset 'string-match-p (lambda (&rest _) (error "Public matcher called")))
                (prin1 (list 'internal-matcher
                             (condition-case err
                                 (directory-files "." nil match)
                               (error (car err)))))
                (terpri))
            (fset 'string-match-p original))))
    (delete-directory directory t)))

(defun par-loadpath-directory-handler (operation &rest args)
  (cons operation args))

(put 'par-loadpath-directory-handler 'operations '(directory-files))
(let ((file-name-handler-alist '(("\\`/virtual:" . par-loadpath-directory-handler))))
  (prin1 (list 'directory-handler (directory-files "/virtual:dir" t 42 t -1)))
  (terpri))
