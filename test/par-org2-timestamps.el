;;; par-org2-timestamps.el --- timestamps in other languages -*- lexical-binding: t; -*-
;; Pin the environment GNU reads so the golden does not depend on the caller.
;; The author name is the login name of whoever runs it.
(setq user-full-name "root")
(setenv "LC_ALL" "C.UTF-8")
(setenv "TZ" "UTC")
(set-default-file-modes #o755)

(load (expand-file-name "org2-common.el" (file-name-directory load-file-name)) nil t t)
(require 'org) (require 'org-agenda) (require 'ox-ascii) (require 'ox-html) (require 'cal-japanese nil t)
(setq text-quoting-style 'grave org-export-time-stamp-file nil)
(org2-frozen
 (let* ((d (org2-dir)) (f (concat d "j.org")))
   (org2-write f "#+LANGUAGE: ja\n#+TITLE: 予定\n* TODO 会議 <2026-12-28 月 10:00>\n* 金曜 <2027-01-01 金>\nDEADLINE: <2027-01-05 火 +1w>\n* French <2026-12-30 mer.>\n* German [2026-12-31 Do 23:59]\n* plain <2027-01-02>\n* range <2027-01-03 日>--<2027-01-04 月>\n")
   (find-file f)
   (org2-try 'parse (let (r) (goto-char (point-min)) (while (re-search-forward org-ts-regexp-both nil t) (push (list (match-string 0) (format-time-string "%F %R %a" (org-time-string-to-time (match-string 0)))) r)) (nreverse r)))
   (org2-try 'shift (goto-char (point-min)) (search-forward "<2026-12-28") (org-timestamp-up-day) (buffer-substring (line-beginning-position) (line-end-position)))
   (org2-try 'sched (goto-char (point-min)) (search-forward "会議") (org-schedule nil "2027-01-10") (buffer-substring (line-beginning-position 2) (line-end-position 2)))
   (org2-try 'abbrev (list (let ((system-time-locale "C")) (format-time-string "%a %A %b %B %p" org2-now)) system-time-locale (org-timestamp-translate (org-timestamp-from-string "<2027-01-01 金 10:00-11:30>"))))
   (org2-try 'custom (let ((org-time-stamp-custom-formats '("%Y年%m月%d日(%a)" . "%Y年%m月%d日 %H:%M")) (org-display-custom-times t)) (list (org-timestamp-translate (org-timestamp-from-string "<2027-01-01 金 10:00>")) (org-format-time-string "%Y年%-m月%-d日" org2-now))))
   (save-buffer)
   (org2-dump "j" f)
   (setq org-agenda-files (list f) org-agenda-window-setup 'current-window)
   (org2-try 'agenda (org-agenda-list nil "2026-12-27" 'week) (org2-buffer "agenda" org-agenda-buffer-name) (org-agenda-quit) t)
   (let ((calendar-day-name-array ["日" "月" "火" "水" "木" "金" "土"]) (org-agenda-format-date "%Y年%m月%d日 (%a)"))
     (org2-try 'agendaj (org-agenda-list nil "2026-12-27" 'week) (org2-buffer "agendaj" org-agenda-buffer-name) (org-agenda-quit) t))
   (dolist (b '((ascii . "j.txt") (html . "j.html")))
     (let ((out (concat d (cdr b)))) (org2-try (car b) (let ((org-export-coding-system 'utf-8-unix) (org-html-head-include-default-style nil) (org-html-postamble nil)) (org-export-to-file (car b) out)) t) (org2-dump (cdr b) out)))))
