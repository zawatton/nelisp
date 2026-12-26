;;; par-org2-export.el --- source blocks, tangle, export backends, links and ids -*- lexical-binding: t; -*-
;; Pin the environment GNU reads so the golden does not depend on the caller.
;; The author name is the login name of whoever runs it.
(setq user-full-name "root")
(setenv "LC_ALL" "C.UTF-8")
(setenv "TZ" "UTC")
(setq system-time-locale "C")
(set-default-file-modes #o755)

(load (expand-file-name "org2-common.el" (file-name-directory load-file-name)) nil t t)
(require 'org) (require 'ob) (require 'ob-shell) (require 'ob-emacs-lisp) (require 'ob-tangle) (require 'org-id)
(require 'ox-html) (require 'ox-latex) (require 'ox-ascii) (require 'ox-md) (require 'ox-icalendar) (require 'ox-org)
(setq text-quoting-style 'grave org-confirm-babel-evaluate nil org-export-time-stamp-file nil org-html-head-include-default-style nil org-html-postamble nil make-backup-files nil)
(org2-frozen
 (let* ((d (org2-dir)) (f (concat d "a.org")) (default-directory d))
   (org2-write f "#+TITLE: 出力 Test
#+AUTHOR: me
#+OPTIONS: toc:2 ^:{}
* TODO Heading 日本語 :t1:
SCHEDULED: <2026-12-28 Mon 10:00>
:PROPERTIES:
:ID: 11111111-aaaa-bbbb-cccc-000000000001
:END:
Some *bold* /italic/ =verb= ~code~ +strike+ _under_ \\alpha x^{2} a_{i}.
A link [[https://orgmode.org][Org]] and [[*Sub][to sub]] and [[id:11111111-aaaa-bbbb-cccc-000000000001][self]] and <<target>> [[target]].
Footnote[fn:1]. Timestamp [2026-12-26 Sat] and <2026-12-27 Sun 09:00-10:00>.
** Sub
- one
- two :: desc
  1. nested
| a | 値 |
|---+----|
| 1 | 甲 |
#+BEGIN_SRC emacs-lisp :tangle out.el :results value
  (+ 1 2) ; 日本
#+END_SRC

#+BEGIN_SRC sh :results output :exports both :tangle out.sh :shebang \"#!/bin/sh\"
  echo hello
  echo 世界
#+END_SRC

#+NAME: tbl
#+BEGIN_SRC emacs-lisp :results table :exports results
  '((a 1) (b 2))
#+END_SRC

#+BEGIN_EXAMPLE
  verbatim <x> & y
#+END_EXAMPLE
#+BEGIN_QUOTE
quoted 引用
#+END_QUOTE
[fn:1] footnote body 注.
")
   (find-file f)
   (org2-try 'exec (goto-char (point-min)) (org-babel-execute-buffer) t)
   (save-buffer)
   (org2-dump "after exec" f)
   (org2-try 'tangle (org-babel-tangle) )
   (org2-dump "out.el" (concat d "out.el"))
   (org2-dump "out.sh" (concat d "out.sh"))
   (org2-show 'mode (file-modes (concat d "out.sh")))
   (dolist (b '((html . "a.html") (latex . "a.tex") (ascii . "a.txt") (md . "a.md") (org . "a.exp.org") (icalendar . "a.ics")))
     (let ((out (concat d (cdr b))))
       (org2-try (car b)
         (let ((org-export-coding-system 'utf-8-unix) (org-icalendar-include-todo t) (org-icalendar-store-UID t)) (org-export-to-file (car b) out))
         t)
       (org2-dump (cdr b) out)))
   (org2-try 'link (goto-char (point-min)) (search-forward "to sub") (backward-char) (org-open-at-point) (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
   (org2-try 'store (goto-char (point-min)) (search-forward "Sub") (org-store-link nil t) (car (car org-stored-links)))
   (org2-try 'idfind (setq org-id-locations-file (concat d "ids") org-id-track-globally t) (org-id-update-id-locations (list f)) (goto-char (org-id-find "11111111-aaaa-bbbb-cccc-000000000001" 'marker)) (org-get-heading t t t t))
   (org2-try 'newid (goto-char (point-min)) (search-forward "** Sub") (stringp (org-id-get-create)))
   (org2-try 'ts (goto-char (point-min)) (search-forward "<2026-12-27") (org-timestamp-change 1 'day) (org-timestamp-change 1 'month) (buffer-substring-no-properties (line-beginning-position) (line-end-position)))))
