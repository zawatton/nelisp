;;; par-syntax-entry-backward-scan.el --- Backward syntax across comment terminators -*- lexical-binding: t; -*-

(dolist (fixture '((multiline-string "\"start\n; fake\nend\"\n; real\n" 15)
                   (escaped-quote "\"one\n; two \\\" end\nthree\"\n; real\n" 19)
                   (line-comment "(first)\n  ; comment\n(second)\n" 21)))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert (nth 1 fixture))
    (let ((parse-sexp-ignore-comments t)
          (from (nth 2 fixture)))
      (goto-char from)
      (dolist (count '(-1 -2))
        (prin1 (list (car fixture) count
                     (condition-case condition
                         (scan-sexps from count)
                       (scan-error (car condition)))
                     (point)))
        (terpri)))))
