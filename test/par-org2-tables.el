;;; par-org2-tables.el --- table formulas, column view, properties, footnotes, lists, sparse trees -*- lexical-binding: t; -*-

(load (expand-file-name "org2-common.el" (file-name-directory load-file-name)) nil t t)
(require 'org) (require 'org-table) (require 'org-colview) (require 'org-footnote) (require 'org-list)
(setq text-quoting-style 'grave)
(org2-frozen
 (let* ((d (org2-dir)) (f (concat d "t.org")))
   (org2-write f "* tables
| item | qty | price | total | 日本語の列 |
|------+-----+-------+-------+------------|
| りんご | 3 | 120.5 |  | ａｂｃ |
| バナナ | 12 | 33 |  | x |
| kiwi | 7 | 1000000 |  |  |
|------+-----+-------+-------+------------|
| sum  |     |       |       |  |
#+TBLFM: $4=$2*$3;%.2f::@>$4=vsum(@I..@II)::@>$2=vmean(@I..@II);N::@>$3='(format \"%s\" (length (list @I..@II)));L

| n | sq | lisp | cond | date |
|---+----+------+------+------|
| 1 | | | | <2026-12-01 Tue> |
| 2 | | | | <2027-01-15 Fri> |
| 30 | | | | <2028-02-29 Tue> |
#+TBLFM: $2=$1^2::$3='(concat \"n\" $1)::$4=if($1>2, string(\"big\"), string(\"small\"))::$5=date($5)-date(<2026-01-01 Thu>);N

| <8> | <r> | <c5> |
|---------+-------+-------|
| long long cell text | 1 | a |
| /x/ | 22 | 全角文字ｗ |
")
   (find-file f)
   (org2-try 'recalc (goto-char (point-min)) (while (re-search-forward "^#\\+TBLFM" nil t) (forward-line -1) (org-table-recalculate 'all) (forward-line 2)) t)
   (org2-try 'align (goto-char (point-min)) (while (re-search-forward "^| <8>" nil t) (org-table-align) (forward-line 6)) t)
   (org2-try 'sort (goto-char (point-min)) (search-forward "| qty") (forward-line 2) (org-table-sort-lines nil ?n) t)
   (org2-try 'insertcol (goto-char (point-min)) (search-forward "| n |") (org-table-insert-column) (org-table-move-column-right) (org-table-delete-column) t)
   (org2-try 'sumcmd (goto-char (point-min)) (search-forward "| qty") (forward-line 2) (org-table-sum) t)
   (org2-try 'transpose (goto-char (point-min)) (search-forward "| n |") (org-table-transpose-table-at-point) t)
   (save-buffer)
   (org2-dump "tables" f)
   (let ((c (concat d "c.org")))
     (org2-write c "#+COLUMNS: %25ITEM %TODO %3PRIORITY %TAGS %Effort{:} %CLOCKSUM
* TODO [#A] 親 :w:
:PROPERTIES:
:Effort: 1:00
:END:
** DONE child 日本
:PROPERTIES:
:Effort: 0:30
:END:
CLOCK: [2026-12-25 Fri 09:00]--[2026-12-25 Fri 10:10] =>  1:10
** WAIT c2
:PROPERTIES:
:Effort: 2:15
:OWNER: me
:END:
* other
#+BEGIN: columnview :id global :hlines 1
#+END:
")
     (find-file c)
     (org2-try 'colview (goto-char (point-min)) (org-columns)
               (let (r) (dolist (o (overlays-in (point-min) (point-max))) (when (overlay-get o 'org-columns-value) (push (list (line-number-at-pos (overlay-start o)) (overlay-start o) (overlay-get o 'org-columns-key) (overlay-get o 'org-columns-value-modified) (let ((s (overlay-get o 'display))) (and s (substring-no-properties s)))) r)))
                    (setq r (sort r (lambda (a b) (< (cadr a) (cadr b))))) (dolist (x r) (princ (format "%S\n" x))) (org-columns-quit) t))
     (org2-try 'dblock (goto-char (point-min)) (re-search-forward "^#\\+BEGIN: columnview") (org-ctrl-c-ctrl-c) t)
     (save-buffer)
     (org2-dump "cols" c))
   (let ((p (concat d "p.org")))
     (org2-write p "#+PROPERTY: header-args :x 1
#+PROPERTY: Foo_ALL a b c
* top :inherit:
:PROPERTIES:
:CATEGORY: cat
:Foo: a
:Bar+: one
:END:
** sub
:PROPERTIES:
:Bar+: two
:END:
text[fn:1] and[fn:abc:inline 注] more[fn:2].
- [ ] parent [/] [%]
  - [ ] a
  - [X] 日本
  1. one
  2. two
     - deep
[fn:1] first
[fn:2] second 二
")
     (find-file p)
     (org2-try 'props (goto-char (point-min)) (search-forward "** sub") (list (org-entry-get nil "Foo" t) (org-entry-get nil "Bar" t) (org-entry-get nil "CATEGORY" t) (org-get-tags) (org-entry-properties nil 'standard)))
     (org2-try 'setprop (org-entry-put nil "New" "値") (org-property-next-allowed-value) t)
     (org2-try 'fnnorm (goto-char (point-min)) (org-footnote-normalize) t)
     (org2-try 'fnsort (org-footnote-sort) (org-footnote-renumber-fn:N) t)
     (org2-try 'fnnew (goto-char (point-min)) (search-forward "text") (org-footnote-new) t)
     (org2-try 'fndel (goto-char (point-min)) (search-forward "more") (forward-char 1) (org-footnote-delete) t)
     (org2-try 'check (goto-char (point-min)) (search-forward "[ ] a") (org-toggle-checkbox) (org-update-checkbox-count 'all) t)
     (org2-try 'list (goto-char (point-min)) (search-forward "  1. one") (org-move-item-down) (org-indent-item-tree) (org-outdent-item-tree) (org-insert-item) (insert "new") (org-ctrl-c-minus) t)
     (org2-try 'cycle-bullet (goto-char (point-min)) (search-forward "- [ ] parent") (beginning-of-line) (org-cycle-list-bullet) (org-list-repair) t)
     (save-buffer)
     (org2-dump "props" p))
   (let ((s (concat d "s.org")))
     (org2-write s "* TODO alpha :a:\n** beta\ntext 日本 here\n* DONE gamma :b:\n** delta\n* TODO [#B] eps\nSCHEDULED: <2026-12-20 Sun>\n")
     (find-file s)
     (dolist (c '((todo . (org-show-todo-tree nil)) (tags . (org-match-sparse-tree nil "a")) (occur . (org-occur "日本")) (dead . (org-check-deadlines 30)) (before . (org-check-before-date "2026-12-31"))))
       (org2-try (car c) (org-show-all) (org-remove-occur-highlights) (eval (cdr c) t)
                 (let (r (p (point-min))) (save-excursion (goto-char p) (while (not (eobp)) (unless (org-invisible-p (point)) (push (buffer-substring-no-properties (point) (line-end-position)) r)) (forward-line 1))) (nreverse r)))))))
