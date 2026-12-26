;;; par-org2-agenda.el --- agenda views, repeaters, habits, sexp entries, clock report -*- lexical-binding: t; -*-
;; Pin the environment GNU reads so the golden does not depend on the caller.
(setenv "LC_ALL" "C.UTF-8")
(setenv "TZ" "UTC0")
(setq system-time-locale "C")
(set-default-file-modes #o755)

(load (expand-file-name "org2-common.el" (file-name-directory load-file-name)) nil t t)
(require 'org) (require 'org-agenda) (require 'org-habit) (require 'org-clock)
(setq text-quoting-style 'grave)
(org2-frozen
 (let* ((d (org2-dir)) (f (concat d "a.org")))
   (org2-write f "#+CATEGORY: work
* TODO [#A] 締め切り report :work:
DEADLINE: <2026-12-28 Mon -5d>
* TODO repeat weekly
SCHEDULED: <2026-12-21 Mon +1w>
* TODO repeat catchup
SCHEDULED: <2026-12-01 Tue ++3d>
* TODO repeat from done
SCHEDULED: <2026-12-20 Sun .+2d/4d>
* TODO habit
SCHEDULED: <2026-12-26 Sat .+2d/4d>
:PROPERTIES:
:STYLE: habit
:END:
:LOGBOOK:
- State \"DONE\"       from \"TODO\"       [2026-12-24 Thu 09:00]
- State \"DONE\"       from \"TODO\"       [2026-12-22 Tue 09:00]
- State \"DONE\"       from \"TODO\"       [2026-12-19 Sat 09:00]
:END:
* sexp entries
%%(org-anniversary 1990 12 26) Alice %d years
%%(diary-float 12 6 4) float sat
%%(org-block 12 27 2026 12 28 2026) x
<%%(memq (calendar-day-of-week date) '(1 3))> monwed
* TODO 会議の準備 :家:
SCHEDULED: <2026-12-26 Sat 14:00-15:30>
* timed
<2026-12-27 Sun 09:15>
* range
<2026-12-25 Fri>--<2026-12-29 Tue>
* TODO clocked
:LOGBOOK:
CLOCK: [2026-12-25 Fri 09:00]--[2026-12-25 Fri 11:30] =>  2:30
CLOCK: [2026-12-23 Wed 13:00]--[2026-12-23 Wed 13:45] =>  0:45
:END:
* DONE finished
CLOSED: [2026-12-22 Tue 12:00]
")
   (setq org-agenda-files (list f)
         org-agenda-window-setup 'current-window
         org-agenda-custom-commands
         '(("x" "custom" ((agenda "" ((org-agenda-span 'day))) (tags-todo "work") (todo "DONE")))
           ("y" "tree" tags "+work|+家")))
   (dolist (c '((day . (org-agenda-list nil nil 'day))
                (week . (org-agenda-list nil nil 'week))
                (todo . (org-todo-list))
                (tags . (org-tags-view nil "work"))
                (custom . (org-agenda nil "x"))
                (treecmd . (org-agenda nil "y"))
                (search . (org-search-view nil "report"))
                (clockrep . (let ((org-agenda-start-with-clockreport-mode t)) (org-agenda-list nil nil 'week)))
                (logmode . (let ((org-agenda-start-with-log-mode t)) (org-agenda-list nil nil 'week)))))
     (progn (message "view %s %s" (car c) (float-time)) t)
     (org2-try (car c)
       (eval (cdr c) t)
       (org2-buffer (car c) org-agenda-buffer-name)
       (org-agenda-quit)))))
