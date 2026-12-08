;;; exclusive.el --- Function-cell census for the synthetic Org workloads -*- lexical-binding: t; -*-

(defvar org-speed-profile-active nil)
(defvar org-speed-profile-rows nil)
(defvar org-speed-profile-callee nil)
(defvar org-speed-profile-time nil)

(defun org-speed-profile-switch (callee)
  (let ((now (current-time)))
    (when org-speed-profile-callee
      (aset org-speed-profile-callee 2
            (+ (aref org-speed-profile-callee 2)
               (float-time (time-subtract now org-speed-profile-time)))))
    (setq org-speed-profile-time (current-time)
          org-speed-profile-callee callee)))

(defun org-speed-profile-call (row original &rest args)
  (if (not org-speed-profile-active)
      (apply original args)
    (aset row 1 (1+ (aref row 1)))
    (let ((parent org-speed-profile-callee))
      (org-speed-profile-switch row)
      (unwind-protect (apply original args)
        (org-speed-profile-switch parent)))))

(defun org-speed-profile-add (name)
  (when (and (fboundp name)
             (not (or (macrop name)
                      (special-form-p name)
                      (autoloadp (symbol-function name)))))
    (let ((row (vector name 0 0.0))
          (original (symbol-function name)))
      (fset name (if (eq name 'org-agenda-list)
                     (lambda (&optional prefix)
                       (interactive "P")
                       (org-speed-profile-call row original prefix))
                   (apply-partially #'org-speed-profile-call row original)))
      (push (cons row original) org-speed-profile-rows))))

(dolist (name '(org-element-parse-buffer org-element--deferred-resolve-force-rec
                org-element--deferred-resolve-rec org-element--deferred-resolve
                org-element--deferred-resolve-force org-element--deferred-resolve-once
                org-element--properties-mapc org-element-contents org-element--parse-elements
                org-element--headline-parse-title org-element--headline-deferred
                org-element--property-idx org-element--property org-element-property-raw
                org-element-ast-map org-element-create org-element-type org-element-type-p
                org-element-cache-map org-element--cache-find org-element-at-point org-element--parse-to
                org-element-property-inherited org-element-lineage org--property-local-values
                org-agenda org-agenda-list org-agenda-get-day-entries org-agenda-get-scheduled
                org-agenda-align-tags org-agenda-format-item org-agenda-highlight-todo
                throw get-text-property get-char-property text-properties-at
                next-single-property-change previous-single-property-change
                text-property-any text-property-not-all re-search-forward re-search-backward
                looking-at string-match buffer-substring buffer-substring-no-properties
                line-beginning-position line-end-position plist-get match-beginning match-end))
  (org-speed-profile-add name))

(defun org-speed-profile-finish ()
  (setq org-speed-profile-active nil)
  (dolist (binding org-speed-profile-rows)
    (let ((row (car binding)))
      (fset (aref row 0) (cdr binding))))
  (dolist (binding org-speed-profile-rows)
    (let ((row (car binding)))
      (when (> (aref row 1) 0)
        (princ (format "%s\t%d\t%.9f\n"
                       (aref row 0) (aref row 1) (aref row 2)))))))

(setq org-speed-profile-active t)
