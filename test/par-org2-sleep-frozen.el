;;; par-org2-sleep-frozen.el --- waits end while the clock is redefined -*- lexical-binding: t; -*-

(load (expand-file-name "org2-common.el" (file-name-directory load-file-name)) nil t t)
(require 'org-agenda)
(setq text-quoting-style 'grave)

(org2-frozen
  (org2-show 'sleep (sleep-for 0.2))
  (org2-show 'sit (sit-for 0.1 t))
  ;; A broken diary sexp makes the agenda `sleep-for' 2 seconds.
  (let* ((d (org2-dir)) (f (concat d "a.org")))
    (org2-write f "* sexp\n%%(org-block 27 12 2026) x\n* TODO t\nSCHEDULED: <2026-12-26 Sat>\n")
    (setq org-agenda-files (list f) org-agenda-window-setup 'current-window)
    ;; Name the day: org-today does not see the frozen clock.
    (org-agenda-list nil "2026-12-26" 'day)
    (with-current-buffer org-agenda-buffer-name
      (princ (buffer-substring-no-properties (point-min) (point-max))))))
