;;; ir-oxh-row.el --- Reduced Org HTML export workload -*- lexical-binding: t; -*-
(require 'ox-html)

(defconst selfgate-oxh-fixture
  "#+TITLE: Export fixture\n#+OPTIONS: toc:nil num:nil\n\n* Overview\n:PROPERTIES:\n:CUSTOM_ID: overview\n:END:\nA short paragraph with [[https://example.invalid/reference][a reference]], [[#details][a section link]], [[*Generated heading][a generated heading link]] and *emphasis*.\n\n** Details\n:PROPERTIES:\n:CUSTOM_ID: details\n:END:\n- first item\n- second item with [[https://example.invalid/other][another link]]\n\n| Name | Value |\n|------+-------|\n| alpha | 1 |\n| beta | 2 |\n\n*** Generated heading\nThis heading receives an exporter-generated anchor.\n\n#+begin_src emacs-lisp\n(+ 1 2)\n#+end_src\n"
  "Small stable fixture covering headings, lists, links, a table and source.")

(defun selfgate-oxh-export ()
  "Export the fixed fixture once and return full HTML document text."
  (let ((user-full-name "Fixture Author")
        (user-mail-address "fixture@example.invalid")
        (org-export-time-stamp-file nil)
        (org-html-validation-link nil)
        (org-html-head-include-default-style nil)
        (org-export-with-broken-links t))
    (with-temp-buffer
      (insert selfgate-oxh-fixture)
      (org-mode)
      (org-export-as 'html))))

(defun selfgate-oxh (n)
  "Export a reduced Org HTML fixture N times."
  (dotimes (_ n)
    (setq selfgate-sink (selfgate-oxh-export)))
  (when (> n 0)
    (unless (and (string-match-p "<h2" selfgate-sink)
                 (string-match-p "<table" selfgate-sink)
                 (string-match-p "<pre" selfgate-sink)
                 (string-match-p "#details" selfgate-sink)
                 (string-match-p "href=\"#org[0-9a-f]" selfgate-sink)
                 (string-match-p "id=\"org[0-9a-f]" selfgate-sink))
      (error "Org HTML export fixture was incomplete")))
  (princ "IR-ROW-COMPLETE\n"))

(provide 'ir-oxh-row)
