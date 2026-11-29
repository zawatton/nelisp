;;; org-journal-search.el --- Org long-alternation benchmark -*- lexical-binding: t; -*-
;; Generate a document with bench/org-journal-generate.py and pass its
;; absolute path in ORG_JOURNAL. Set ORG_JOURNAL_ROW to fold, exact, context,
;; at-point, or open. ORG_JOURNAL_CHECK prints the measured results.
;; Optionally pass the generator's --positions file in ORG_JOURNAL_POSITIONS
;; to skip the untimed link search before probing Org elements.

(require 'org)
(require 'ol)
(dolist (module '(ol-bbdb ol-bibtex ol-docview ol-doi ol-eshell
                  ol-info ol-irc ol-man ol-mhe ol-rmail ol-shell))
  (require module nil t))

(defun org-journal-positions (fold check)
  (let ((case-fold-search fold) positions)
    (goto-char (point-min))
    (while (re-search-forward org-link-any-re nil t)
      (push (if check (butlast (match-data t)) (match-beginning 0)) positions))
    (nreverse positions)))

(defun org-journal-probe-positions ()
  (let ((positions (getenv "ORG_JOURNAL_POSITIONS")))
    (if positions
        (with-temp-buffer
          (insert-file-contents positions)
          (goto-char (point-min))
          (read (current-buffer)))
      (org-journal-positions t nil))))

(defun org-journal-benchmark ()
  (let* ((path (getenv "ORG_JOURNAL"))
         (row (getenv "ORG_JOURNAL_ROW"))
         (check (getenv "ORG_JOURNAL_CHECK"))
         (start nil) result)
    (if (equal row "open")
        (progn
          (setq start (current-time))
          (with-current-buffer (find-file-noselect path)
            (setq result (list major-mode (buffer-size)))))
      (with-temp-buffer
        (insert-file-contents path)
        (org-mode)
        (cond
         ((member row '("context" "at-point"))
          (let* ((positions (org-journal-probe-positions))
                 (probe (if (equal row "context") #'org-element-context
                          #'org-element-at-point)))
            (setq start (current-time))
            (dolist (position positions)
              (goto-char position)
              (let ((element (funcall probe)))
                (when check
                  (push (list (org-element-type element)
                              (org-element-property :begin element)
                              (org-element-property :end element))
                        result))))
            (setq result (nreverse result))))
         ((member row '("fold" "exact"))
          (setq start (current-time)
                result (org-journal-positions (equal row "fold") check)))
         (t (error "Unknown ORG_JOURNAL_ROW %S" row)))))
    (prin1 (if check result (float-time (time-subtract (current-time) start))))
    (terpri)))

(org-journal-benchmark)
