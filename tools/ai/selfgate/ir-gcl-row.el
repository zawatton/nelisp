;;; -*- lexical-binding: t; -*-

(defvar gc-growth-threshold gc-cons-threshold)
(defvar gc-growth-percentage gc-cons-percentage)

(defun gc-growth-require ()
  (dolist (feature '(org org-agenda org-element calendar))
    (require feature)))

(defun gc-growth-fill (file headings)
  (with-temp-file file
    (insert "#+title: GC Growth\n\n")
    (dotimes (i headings)
      (insert (format "* TODO Task %03d :work:\n:PROPERTIES:\n:ID: task-%03d\n:END:\n" i i))
      (insert (format "cold topic %03d, 日本語の記録。\n" i))
      (insert "- Review the draft.\n- Check the calendar.\n\n"))))

(defun gc-growth-edits (buffer iterations headings &optional report)
  (with-current-buffer buffer
    (buffer-enable-undo)
    (dotimes (i iterations)
      (goto-char (point-min))
      (unless (re-search-forward (format "\\(cold\\|warm\\) topic %03d" (% i headings)) nil t)
        (error "Missing edit target at iteration %d" i))
      (let ((replacement (if (equal (match-string 1) "cold") "warm" "cold")))
        (replace-match replacement t t nil 1))
      (unless (re-search-forward "\\cj+" nil t)
        (error "Missing Japanese text at iteration %d" i))
      (let ((tree (org-element-parse-buffer)))
        (unless (eq (org-element-type tree) 'org-data)
          (error "Unexpected Org parse at iteration %d" i)))
      (when (and report (= (% (1+ i) 80) 0))
        (funcall report (1+ i))))))

(defun gc-growth-run (iterations headings measure &optional report)
  (let ((file (make-temp-file "selfgate-gcl-" nil ".org"))
        (gc-cons-threshold gc-growth-threshold)
        (gc-cons-percentage gc-growth-percentage)
        (org-id-track-globally nil)
        (enable-local-variables nil)
        buffer)
    (unwind-protect
        (progn
          (gc-growth-fill file headings)
          (setq buffer (find-file-noselect file))
          (gc-growth-edits buffer iterations headings report)
          ;; The edits above can advance the boot watermark.  Prime the
          ;; collector after the fixture is complete so the measured window
          ;; starts with boot indexes built for that watermark.  Otherwise
          ;; Callgrind may charge the one-time index rebuild to this row.
          (garbage-collect)
          (with-current-buffer buffer (funcall measure)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-file file))))

(defun selfgate-gcl (n)
  "Measure the first full collection after 320 Org edits and parses."
  (let ((gc-cons-threshold gc-growth-threshold)
        (gc-cons-percentage gc-growth-percentage))
    (gc-growth-require)
    (dotimes (_ 3) (garbage-collect))
    (gc-growth-run 320 48
                   (lambda ()
                     (pcf-ir-request 0)
                     (dotimes (_ n) (garbage-collect))
                     (pcf-ir-request 1))))
  (princ "IR-ROW-COMPLETE\n"))
