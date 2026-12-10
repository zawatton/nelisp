;;; org-agenda-fixture.el --- Small stable Org agenda input -*- lexical-binding: t; -*-

(require 'cl-lib)

(defconst org-agenda-fixture--files '("agenda-a.org" "agenda-b.org"))

(defun org-agenda-fixture-create (directory)
  "Write the two-file, 24-heading agenda fixture in DIRECTORY.
Return its absolute file names."
  (make-directory directory t)
  (let ((files nil))
    (cl-loop for file in org-agenda-fixture--files
             for file-index from 0 do
             (let ((path (expand-file-name file directory)))
               (with-temp-file path
                 (insert (format "#+TITLE: Agenda fixture %c\n#+CATEGORY: agenda-%c\n\n"
                                 (+ ?A file-index) (+ ?a file-index)))
                 (dotimes (index 12)
                   (let* ((n (1+ index))
                          (tag (if (= (% (+ n file-index) 2) 0) "work" "home"))
                          (todo (if (memq (% n 3) '(0 1)) "TODO" "DONE")))
                     (insert (format "* %s task %02d :%s:\n" todo n tag))
                     (cond
                      ((= n 1)
                       (insert "SCHEDULED: <2026-06-15 Mon 09:30 +1w>\n"))
                      ((= n 2)
                       (insert "DEADLINE: <2026-06-16 Tue -2d>\n"))
                      ((= n 3)
                       (insert "SCHEDULED: <2026-06-17 Wed 14:00>\n")))
                     (insert (format ":PROPERTIES:\n:ID: agenda-%c-%02d\n:OWNER: owner-%d\n:END:\n"
                                     (+ ?A file-index) n (1+ (% (+ n file-index) 3))))
                     (insert (format "Plain fixture note %02d in %c.\n\n"
                                     n (+ ?A file-index))))))
               (push path files)))
    (nreverse files)))

(defun org-agenda-fixture-view (files &optional tags)
  "Build a fixed seven-day agenda or work TAGS view from FILES.
Return the actual agenda buffer text without text properties."
  (require 'org-agenda)
  (let* ((org-agenda-files files)
         (org-agenda-window-setup 'current-window)
         (org-agenda-show-all-dates nil)
         (org-agenda-show-current-time-in-grid nil)
         (org-agenda-include-diary nil)
         (org-agenda-start-on-weekday nil)
         (org-agenda-span 'week)
         (org-agenda-start-day "2026-06-15")
         (org-agenda-prefix-format '((agenda . " %c %t %s") (todo . " %c %i ")
                                     (tags . " %c %i ") (search . " %c %i ")))
         (fixed-time (encode-time 0 0 12 15 6 2026))
         (org-today (time-to-days fixed-time)))
    (cl-letf (((symbol-function 'current-time) (lambda () fixed-time))
              ((symbol-function 'org-today) (lambda () org-today)))
      (if tags
          (org-tags-view nil "work")
        (org-agenda-list))
      (prog1 (buffer-substring-no-properties (point-min) (point-max))
        (org-agenda-quit)))))

(defun org-agenda-fixture-output (directory)
  "Return the agenda and tag-view text for fixtures made in DIRECTORY."
  (let ((files (org-agenda-fixture-create directory)))
    (list (org-agenda-fixture-view files)
          (org-agenda-fixture-view files t))))

(provide 'org-agenda-fixture)
