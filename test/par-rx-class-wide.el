;;; par-rx-class-wide.el --- sets of classes and wide members -*- lexical-binding: t; -*-
(defun cw-c (n) (if (fboundp 'nelisp--debug-switch) (nelisp--debug-switch n) 0))
(let ((case-fold-search nil))
(dolist (re (list "[[:unibyte:]A日]+" "[[:unibyte:]日]" "[[:unibyte:]]" "[[:ascii:]日]" "[[:nonascii:]日]" "[[:nonascii:]]" "[[:multibyte:]日]" "[^[:nonascii:]é]" "[^[:unibyte:]é]" "[[:digit:]日]" "[[:cntrl:]日]" "[[:xdigit:]日]" "[^[:ascii:]日]" "[^[:multibyte:]日]"))
 (let ((a (cw-c 87)) (b (cw-c 88)) (r nil))
  (dolist (c (list ?a ?é #xff #x80 ?ā ?日 ?本 #x3fff80 #x3fffff)) (push (if (string-match re (string c)) 1 0) r))
  (dolist (c '(?a #x80 #xe9 #xff)) (push (if (string-match re (unibyte-string c)) 1 0) r))
  (with-temp-buffer (insert "aé日" (string #x3fff80 #x3fffff)) (goto-char (point-max)) (push (re-search-backward re nil t) r))
  (with-temp-buffer (set-buffer-multibyte nil) (insert (unibyte-string ?a #x80 #xe9 #xff)) (goto-char (point-max)) (push (re-search-backward re nil t) r))
  (prin1 (list re (nreverse r) )) (princ (format " %s" (list (- (cw-c 87) a) (- (cw-c 88) b)))) (terpri))))
t
