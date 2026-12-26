;;; standalone-inf-nan-compile-smoke.el --- INF and NaN constants compile -*- lexical-binding: t; -*-
;; Expected rows were executed on GNU Emacs, not computed by this runtime.
;; The source is read the way the byte compiler reads it, with symbol
;; positions, and the compiled function goes through a file and `load'.

(require 'bytecomp)

(let ((failures 0)
      (file (expand-file-name "target/inf-nan-compile-smoke.elc"))
      (source "(lambda () (list 1.0e+INF -1.0e+INF 0.0e+NaN -0.0e+NaN 1.0e+NaN
  '(1.0e+INF -1.0e+INF 0.0e+NaN -0.0e+NaN 1.0e+NaN)
  [1.0e+INF -1.0e+INF 0.0e+NaN -0.0e+NaN 1.0e+NaN]))"))
  (let ((function (let ((symbols-with-pos-enabled t))
                    (byte-compile
                     (with-temp-buffer
                       (insert source)
                       (goto-char (point-min))
                       (read-positioning-symbols (current-buffer)))))))
    (with-temp-file file
      ;; The header GNU requires of an .elc file.
      (insert ";ELC" 31 0 0 0 "\n;;; in Emacs version\n")
      (prin1 (list 'defalias ''inf-nan-smoke-f function) (current-buffer)))
    (load file nil t t)
    (let ((got (condition-case err (prin1-to-string (inf-nan-smoke-f)) (error err)))
          (want "(1.0e+INF -1.0e+INF 0.0e+NaN -0.0e+NaN 1.0e+NaN (1.0e+INF -1.0e+INF 0.0e+NaN -0.0e+NaN 1.0e+NaN) [1.0e+INF -1.0e+INF 0.0e+NaN -0.0e+NaN 1.0e+NaN])"))
      (unless (equal got want)
        (setq failures (1+ failures))
        (princ (format "COMPILED-MISMATCH %S\n" got)))))
  ;; NAME, `string-to-number' result, printed form of the symbol NAME.
  (dolist (row '(("1.0e+INF" "1.0e+INF" "\\1.0e+INF")
                 ("-1.0e+INF" "-1.0e+INF" "\\-1.0e+INF")
                 ("0.0e+NaN" "0.0e+NaN" "\\0.0e+NaN")
                 ("-0.0e+NaN" "-0.0e+NaN" "\\-0.0e+NaN")
                 ("1.0e+NaN" "1.0e+NaN" "\\1.0e+NaN")
                 (".e+INF" "0" ".e+INF")
                 ("1.0e-INF" "1.0" "1.0e-INF")))
    (let ((number (prin1-to-string (string-to-number (car row))))
          (symbol (prin1-to-string (intern (car row)))))
      (unless (and (equal number (nth 1 row))
                   (equal symbol (nth 2 row)))
        (setq failures (1+ failures))
        (princ (format "SPELLING-MISMATCH %S %s %s\n" (car row) number symbol)))))
  (delete-file file)
  (princ (format "INF-NAN-COMPILE-SMOKE mismatches=%d\n" failures)))
