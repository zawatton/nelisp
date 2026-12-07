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
