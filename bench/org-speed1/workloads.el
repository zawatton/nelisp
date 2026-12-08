;;; workloads.el --- Synthetic Org parse and agenda census -*- lexical-binding: t; -*-

(defvar org-speed-workload (getenv "ORG_SPEED_WORKLOAD"))
(defvar org-speed-dir (file-name-as-directory (getenv "ORG_SPEED_DIR")))
(defvar org-speed-result)
(defvar org-speed-parse-buffer nil)

(require 'org)
(setq org-persist-directory (expand-file-name "persist/" org-speed-dir))

(defun org-speed-parse-setup ()
  (setq org-speed-parse-buffer (get-buffer-create "po"))
  (with-current-buffer org-speed-parse-buffer
    (erase-buffer)
    (org-mode)
    (dotimes (i 20)
      (insert (format "* TODO H%d :t:\nSCHEDULED: <2026-12-08 Tue>\ntext here\n** sub\n- item\n" i)))))

(defun org-speed-agenda-setup ()
  (require 'org-agenda)
  (setq org-agenda-files
        (mapcar (lambda (i) (expand-file-name (format "agenda-%d.org" i) org-speed-dir))
                '(0 1 2 3 4))
        org-agenda-start-day "2026-12-08"
        org-agenda-span 1
        org-agenda-window-setup 'current-window)
  (let ((heading 0))
    (dolist (file org-agenda-files)
      (unless (file-exists-p file)
        (with-temp-file file
          (dotimes (_ 40)
            (insert (format "* TODO Item %03d :t:\nSCHEDULED: <2026-12-08 Tue>\ntext here\n"
                            heading))
            (setq heading (1+ heading)))))
      (find-file-noselect file))))

(defun org-speed-agenda-count ()
  (with-current-buffer org-agenda-buffer-name
    (save-excursion
      (goto-char (point-min))
      (let ((count 0))
        (while (re-search-forward "TODO Item [0-9][0-9][0-9]" nil t)
          (setq count (1+ count)))
        count))))

(defvar org-speed-step
  (pcase org-speed-workload
    ("parse" (org-speed-parse-setup)
     (byte-compile '(lambda () (length (org-element-contents (org-element-parse-buffer))))))
    ("agenda" (org-speed-agenda-setup)
     (byte-compile '(lambda () (org-agenda nil "a"))))
    (_ (error "Expected parse or agenda in ORG_SPEED_WORKLOAD"))))

(defun org-speed-run (n)
  (let ((start (current-time)))
    (save-current-buffer
      (when org-speed-parse-buffer (set-buffer org-speed-parse-buffer))
      (dotimes (_ n)
        (setq org-speed-result (funcall org-speed-step))))
    (float-time (time-subtract (current-time) start))))

(defun org-speed-verify ()
  (let ((count (if (equal org-speed-workload "parse") org-speed-result
                 (org-speed-agenda-count)))
        (expected (if (equal org-speed-workload "parse") 20 200)))
    (unless (eql count expected)
      (error "Workload yielded %S, expected %S" count expected))
    count))

(defun org-speed-main ()
  (org-speed-run 1)
  (org-speed-verify)
  (let ((profiler (getenv "ORG_SPEED_PROFILE")))
    (when profiler (load profiler nil t t)))
  (let* ((n (string-to-number (or (getenv "ORG_SPEED_N") "1")))
         (elapsed (org-speed-run n)))
    (when (fboundp 'org-speed-profile-finish) (org-speed-profile-finish))
    (princ (format "ORG-SPEED\t%s\t%d\t%.9f\t%d\n"
                   org-speed-workload n elapsed (org-speed-verify)))))
