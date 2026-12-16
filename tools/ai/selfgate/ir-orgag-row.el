;;; ir-orgag-row.el --- five-file Org agenda workload -*- lexical-binding: t; -*-

(require 'org-agenda)

(defvar selfgate-sink)
(defvar selfgate-orgag-root nil)
(defvar selfgate-orgag-files nil)
(defconst selfgate-orgag-gnu-signature
  '(255 "9c5678cc51192adb4bcddab8342f0752")
  "GNU Emacs 31.1 signature for the deterministic 5-file fixture.")

(defun selfgate-orgag-fixture ()
  "Create five deterministic agenda files with 80 scheduled tasks each."
  (let ((root (make-temp-file "nelisp-orgag-" t)) files)
    (dotimes (file 5)
      (let ((path (expand-file-name (format "ag%d.org" file) root)))
        (with-temp-file path
          (insert (format "#+TITLE: Org agenda fixture %d\n\n" file))
          (dotimes (i 80)
            (let* ((day (+ 2 (% i 20)))
                   (date (encode-time 0 0 0 day 12 2026 t))
                   (stamp (format-time-string "%Y-%m-%d %a" date t))
                   (todo (nth (% (+ file i) 4) '("" "TODO" "NEXT" "DONE"))))
              (insert (format "* %sHeading %d-%02d :tag%d:\nSCHEDULED: <%s>\n"
                              (if (equal todo "") "" (concat todo " "))
                              file i (% i 5) stamp)))))
        (push path files)))
    (setq selfgate-orgag-root root
          selfgate-orgag-files (nreverse files))))

(defun selfgate-orgag-signature ()
  "Return the output-checked normalized signature of the agenda buffer."
  (with-current-buffer "*Org Agenda*"
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      (list (count-lines (point-min) (point-max))
            (md5 (replace-regexp-in-string "[ \t]+" " " text))))))

(defun selfgate-orgag (n)
  "Run N agenda-list generations over five synthetic Org files."
  (unless (>= n 0) (error "orgag requires a nonnegative iteration count"))
  (selfgate-orgag-fixture)
  (let ((org-agenda-files selfgate-orgag-files)
        (org-agenda-span 14)
        (org-agenda-start-day "2026-12-02")
        (org-agenda-window-setup 'current-window)
        (org-agenda-restore-windows-after-quit nil)
        (org-agenda-show-all-dates t)
        (org-agenda-inhibit-startup t)
        signature)
    (unwind-protect
        (progn
          ;; Load and parse all five files before the measured window.
          (org-agenda-list nil "2026-12-02" 14)
          (unless (equal (selfgate-orgag-signature)
                         selfgate-orgag-gnu-signature)
            (error "orgag warm-up differs: %S" (selfgate-orgag-signature)))
          (setq signature (selfgate-orgag-signature))
          (when (fboundp 'pcf-ir-request) (pcf-ir-request 0))
          (dotimes (_ n)
            (org-agenda-list nil "2026-12-02" 14)
            (setq signature (selfgate-orgag-signature)))
          (when (fboundp 'pcf-ir-request) (pcf-ir-request 1))
          (setq selfgate-sink signature)
          (let ((expected (if (getenv "ORGSPD1_EXPECT")
                              (read (getenv "ORGSPD1_EXPECT"))
                            selfgate-orgag-gnu-signature)))
            (unless (equal (or signature (selfgate-orgag-signature)) expected)
              (error "orgag agenda output differs: %S" signature))))
      (when (get-buffer "*Org Agenda*") (kill-buffer "*Org Agenda*"))
      (dolist (path selfgate-orgag-files)
        (let ((buffer (get-file-buffer path)))
          (when buffer (kill-buffer buffer))))
      (when (and selfgate-orgag-root (file-directory-p selfgate-orgag-root))
        (delete-directory selfgate-orgag-root t)))
    (princ "IR-ROW-COMPLETE\n")))
