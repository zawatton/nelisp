;;; par-regexp-compile.el --- first-use regexp results -*- lexical-binding: t; -*-

(let* ((fixture (expand-file-name "../tools/ai/selfgate/regexp-auto-mode-patterns.sexp"
                                  (file-name-directory load-file-name)))
       (patterns (with-temp-buffer
                   (insert-file-contents fixture)
                   (read (current-buffer))))
       (files '("a.xyz" "init.el" "INIT.EL" "a.ZQ" "foo.cpp" "README.md"
                "Makefile" "a.html.pl" "/tmp/.git/config" "paper.TeX"
                "module.d.ts" "file.org" "arquivo.é" "src/a.py"
                "a.svgz" "a.txt~" "bin/README" "x/CMakeLists.txt"))
       (cases '(("[[:alpha:][:digit:]]+" "--Ab12" "---")
                ("\\([[:alpha:]]+\\)-\\1\\'" "abc-ABC" "abc-def")
                ("\\_<foo\\_>" "x foo bar" "x foobar")
                ("\\sw+\\s-\\sw+" "ab cd" "ab!cd")
                ("\\.\\(xq1\\|yq1\\|zq\\)\\'" "a.ZQ" "a.zqx"))))
  (with-temp-buffer
    (let ((table (make-syntax-table)))
      (modify-syntax-entry ?_ "_" table)
      (set-syntax-table table))
    (dolist (fold '(nil t))
      (let ((case-fold-search fold) (i 0))
        (dolist (pattern patterns)
          (let (matches)
            (dolist (file files)
              (set-match-data nil)
              (let* ((pos (string-match pattern file))
                     (data (match-data)))
                (when (or pos data)
                  (push (list file pos data) matches))))
            (prin1 (list 'auto-mode fold i (nreverse matches)))
            (terpri))
          (setq i (1+ i)))
        (dolist (entry cases)
          (dolist (text (cdr entry))
            (set-match-data nil)
            (let ((pos (string-match (car entry) text)))
              (prin1 (list 'control fold (car entry) text pos (match-data)))
              (terpri))))))))
