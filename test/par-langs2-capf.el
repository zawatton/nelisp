;;; par-langs2-capf.el --- completion-at-point and eldoc -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(require 'eldoc)

(defun pl2-zz-sample (first &optional second &rest more)
  "Sample function for the eldoc rows.
Return FIRST."
  (ignore second more)
  first)

(defvar pl2-zz-variable 7
  "Sample variable for the eldoc rows.")

(defun pl2-complete (mode text)
  (with-temp-buffer
    (let ((inhibit-message t))
      (funcall mode))
    (insert text)
    (pl2-try text
      (let ((data (run-hook-wrapped
                   'completion-at-point-functions
                   #'completion--capf-wrapper 'all)))
        (if (not (consp data))
            (pl2-say "%S %S none" mode text)
          (let* ((fun (car data))
                 (res (cdr data)))
            (if (not (consp res))
                (pl2-say "%S %S hook %S" mode text (and res t))
              (let* ((beg (nth 0 res))
                     (end (nth 1 res))
                     (table (nth 2 res))
                     (all (all-completions
                           (buffer-substring beg end) table
                           (plist-get (nthcdr 3 res) :predicate))))
                (setq all (sort (copy-sequence all) #'string<))
                (pl2-say "%S %S %S %d %d %d %S" mode text fun beg end (length all)
                         (seq-take (mapcar #'substring-no-properties all) 8))))))))
    (pl2-try text
      (let ((tab-always-indent 'complete)
            (inhibit-message t))
        (completion-at-point))
      (pl2-say "after %S" (buffer-substring-no-properties (point-min) (point-max))))))

(pl2-complete 'emacs-lisp-mode "(pl2-zz-sam")
(pl2-complete 'emacs-lisp-mode "(setq pl2-zz-var")
(pl2-complete 'emacs-lisp-mode "(with-current-buf")
(pl2-complete 'emacs-lisp-mode "(let ((abc-def 1)) abc-")
(pl2-complete 'emacs-lisp-mode "(mapcar #'pl2-zz")
(pl2-complete 'emacs-lisp-mode "(defun x () (string-pref")
(pl2-complete 'lisp-interaction-mode "(save-excur")
(pl2-complete 'css-mode "a { colo")
(pl2-complete 'css-mode "a { color: re")
(pl2-complete 'css-mode "a:hov")
(pl2-complete 'sh-mode "#!/bin/sh\nfoobar=1\necho $foo")
(pl2-complete 'sql-mode "SELE")
(pl2-complete 'nxml-mode "<a></")
(pl2-complete 'mhtml-mode "<div></")
(pl2-complete 'html-mode "<di")
(pl2-complete 'c-mode "int x = ab")

(defun pl2-eldoc (text)
  (with-temp-buffer
    (let ((inhibit-message t))
      (emacs-lisp-mode))
    (insert text)
    (pl2-try text
      (let (acc)
        (run-hook-wrapped
         'eldoc-documentation-functions
         (lambda (f)
           (let ((r (funcall f (lambda (doc &rest plist)
                                 (push (list (and doc (substring-no-properties doc))
                                             (plist-get plist :thing))
                                       acc)))))
             (when (stringp r) (push (list (substring-no-properties r)) acc)))
           nil))
        (pl2-say "eldoc %S %S" text (nreverse acc))))))

(dolist (text '("(pl2-zz-sample " "(pl2-zz-sample 1 " "(pl2-zz-sample 1 2 3 "
                "(car " "(setq pl2-zz-variable" "pl2-zz-variable"
                "(if t " "(let ((x 1)) (format \"%s\" " "(funcall 'pl2-zz-sample "
                "(defun name (a b) (pl2-zz-sample a "))
  (pl2-eldoc text))
