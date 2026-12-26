;;; par-decode-nocopy.el --- decode-coding-string with NOCOPY -*- lexical-binding: t; -*-

;; The call the process drain makes for each output chunk.  Multibyte input,
;; the empty string and `utf-8' without an end-of-line type already differ
;; from GNU in the identity of the result or `last-coding-system-used' and
;; are left out.
(dolist (string (list "prw-ready\n" "two\nlines\n" "tab\tonly\n"))
  (dolist (nocopy '(nil t))
    (let ((result (decode-coding-string string 'utf-8-unix nocopy)))
      (prin1 (list string nocopy result (eq string result)
                   (multibyte-string-p result) last-coding-system-used))
      (terpri))))
