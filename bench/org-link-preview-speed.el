;;; org-link-preview-speed.el --- Org link preview scan -*- lexical-binding: t; -*-
;; Use a fresh GNU 31.1 or reinitialized NeLisp process for each run.
;; ORG_LINK_PREVIEW_CHECK=1 prints the link scan result instead of timing it.

(require 'org)
(require 'ol)

(with-temp-buffer
  (org-mode)
  (insert "* Journal\n")
  (dotimes (i 24)
    (insert (format "\nhttps://example.org/entry/%d\n" i))
    (insert (make-string 24960 ?x) "\n"))
  (insert (make-string (- 600000 (buffer-size)) ?x))
  (goto-char (point-min))
  (if (getenv "ORG_LINK_PREVIEW_CHECK")
      (let ((case-fold-search t) spans)
        (while (re-search-forward org-link-any-re nil t)
          (push (match-data t) spans))
        (prin1 (mapcar (lambda (span) (butlast span)) (nreverse spans))))
    (let ((start (current-time)))
      (org-link-preview-region)
      (prin1 (float-time (time-subtract (current-time) start)))))
  (terpri))
