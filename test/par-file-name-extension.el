;;; par-file-name-extension.el --- File suffix operations -*- lexical-binding: t; -*-

(dolist (name '(".emacs" "/a/.emacs" "/a/.emacs.el" "/a.b/folder/" "/a/b/foo.tar.gz"
                "/a.b/README" "README" "foo." ".." ""
                "foo.txt~" "foo.txt.~42~" "README~"
                "/日本/élève.資料"))
  (prin1 (list name
               (file-name-extension name)
               (file-name-extension name t)
               (file-name-sans-extension name)
               (file-name-base name)
               (condition-case err
                   (file-name-with-extension name ".new")
                 (error err))))
  (terpri))

(string-match "\\(keep\\)" "keep")
(let ((before (match-data)))
  (file-name-extension "foo.tar.gz")
  (file-name-sans-extension "foo.tar.gz")
  (prin1 (list 'match-data-preserved (equal before (match-data))))
  (terpri))

(with-temp-buffer
  (insert " keep ")
  (goto-char (point-min))
  (re-search-forward "\\(keep\\)")
  (let ((before (match-data t)))
    (file-name-extension "foo.tar.gz")
    (file-name-sans-extension "foo.tar.gz")
    (prin1 (list 'buffer-match-data-preserved (equal before (match-data t))))
    (terpri)))

(defun par-file-name-extension--handler (operation &rest args)
  (ignore args)
  (string-match "\\(handler\\)" "handler")
  (pcase operation
    ('file-name-nondirectory "foo.local")
    ('file-name-directory "/virtual:/")
    ('file-name-sans-versions "versionless.x")))
(unwind-protect
    (progn
      (put 'par-file-name-extension--handler 'operations
           '(file-name-nondirectory file-name-directory file-name-sans-versions))
      (let ((file-name-handler-alist
             '(("\\(?:^/virtual:\\|foo[.]local\\)" . par-file-name-extension--handler))))
        (string-match "\\(original\\)" "original")
        (let ((before (match-data t)))
          (prin1 (list (file-name-extension "/virtual:/a.foo")
                       (file-name-sans-extension "/virtual:/a.foo")
                       (equal before (match-data t))))
          (terpri))))
  (put 'par-file-name-extension--handler 'operations nil))
