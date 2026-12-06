;;; org-journal-open.el --- Open a synthetic journal -*- lexical-binding: t; -*-
;; Generate with bench/org-journal-generate.py --startup.  Set ORG_JOURNAL
;; to the absolute path, ORG_JOURNAL_ELC_DIR to the absolute path of
;; compiled GNU 31.1 Org libraries, and ORG_JOURNAL_ROW to visit, mode, phases,
;; cache, fontify, edit, whole, or whole-warm.  Use the Org directory from the GNU 31.1
;; installation.  Its sibling gnus directory supplies mm-url for ol-eww
;; when the runtime does not ship it.
;; Run each row in a fresh process.  Load this file, then call
;; (org-journal-open-run) from a separate --eval form.
;;
;; visit: find-file-noselect with mode selection deferred.
;; mode: org-mode with Org preloaded and the text already in the buffer.
;; phases: time the actual startup calls inside the mode row.  Set
;; ORG_JOURNAL_PHASE to a function name to instrument only that sub-phase.
;; cache: time 200 fixed-position parser queries after mode startup.
;; fontify: time full fontification on 300 generated sections with links,
;; emphasis, subheadings, and lists.  This row generates its own text.
;; edit: time each outermost change hook during 15 insert/delete pairs on
;; the fontification fixture, and record Linux resident memory before/after.
;; whole: ordinary find-file-noselect, including autoload and mode setup.
;; whole-warm: the same visit after requiring Org outside the timer.
;;
;; ORG_JOURNAL_CHECK=1 prints a snapshot instead of elapsed time.  In the
;; phases row use a function name as the check value, and run each checkpoint
;; separately so the parser probes cannot warm the cache for later phases.
;; Set ORG_JOURNAL_OCCURRENCE to check a later call of the same function.
;;
;; GNU: emacs-31.1 -Q --batch -l bench/org-journal-open.el \
;;         --eval '(org-journal-open-run)'
;; NeLisp: target/nelisp --cold-load-from build/nemacs-runtime.dump --eval \
;;   '(progn (nemacs-runtime-dump-reinit)
;;           (load "/absolute/path/to/bench/org-journal-open.el" nil t t)
;;           (org-journal-open-run) (kill-emacs 0))'

(defconst org-journal-open-phases
  '(org-load-modules-maybe org-element-cache-reset org-set-font-lock-defaults
    org-link-preview-region org-cycle-set-startup-visibility
    org-fold-hide-archived-subtrees org-fold--hide-drawers
    font-lock-set-defaults))

(defun org-journal-open--preview (overlay _path _link)
  ;; A real preview overlay with display data portable to both batch builds.
  ;; Ordinary file previews still follow Org's display-graphic-p check.
  (overlay-put overlay 'display '(space :width 2))
  t)

(defvar org-journal-open--visiting nil)

(defun org-journal-open--setup ()
  (setq org-startup-folded 'overview
        org-startup-with-inline-images t
        org-cycle-open-archived-trees nil
        org-cycle-hide-drawer-startup t
        org-element-cache-persistent nil)
  (add-hook 'org-mode-hook #'org-journal-open--mode-hook)
  (org-link-set-parameters "journal-preview" :preview #'org-journal-open--preview))

(defun org-journal-open--font-lock ()
  ;; Batch normally disables this mode.  Enable it without forcing redisplay
  ;; or full-buffer fontification.
  (let ((noninteractive nil))
    (font-lock-mode 1)))

(defun org-journal-open--mode-hook ()
  (unless org-journal-open--visiting
    (org-journal-open--font-lock)))

(defun org-journal-open--file-hook ()
  (when (eq major-mode 'org-mode)
    (org-journal-open--font-lock)))

(with-eval-after-load 'org (org-journal-open--setup))

(defun org-journal-open--elements ()
  (save-excursion
    (let ((span (1- (buffer-size))) elements)
      (dotimes (index 200)
        (goto-char (+ (point-min) (/ (* index span) 199)))
        (let ((element (org-element-at-point)))
          (push (list (point) (org-element-type element)
                      (org-element-property :begin element)
                      (org-element-property :end element))
                elements)))
      (nreverse elements))))

(defun org-journal-open--matches (regexp fold)
  (save-match-data
    (save-excursion
      (goto-char (point-min))
      (set-match-data (list (point-min-marker) (point-min-marker)))
      (let ((case-fold-search fold) matches)
        (while (re-search-forward regexp nil t)
          (push (butlast (match-data t)) matches))
        (list (nreverse matches) (butlast (match-data t)))))))

(defun org-journal-open--snapshot ()
  (let (headings)
    (save-match-data
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward "^\\*+ " nil t)
          (let ((start (match-beginning 0)))
            (push (list start (get-char-property start 'invisible)
                        (invisible-p start))
                  headings)))))
    (prin1
     (list
      (list 'headings (nreverse headings))
      (list 'previews
            (sort (mapcar (lambda (overlay)
                            (let ((display (overlay-get overlay 'display)))
                              (list (overlay-start overlay) (overlay-end overlay)
                                    (type-of display) (car-safe display))))
                          (and (boundp 'org-link-preview-overlays)
                               org-link-preview-overlays))
                  (lambda (a b) (< (car a) (car b)))))
      (cons 'elements (org-journal-open--elements))
      (mapcar (lambda (search)
                (list search (org-journal-open--matches (car search) (cdr search))))
              (list (cons (concat org-outline-regexp-bol ".*:" org-archive-tag ":") nil)
                    (cons org-drawer-regexp t)
                    (cons (org-re-property "VISIBILITY") t)
                    (cons org-link-any-re t)))))
    (terpri)))

(defvar org-journal-open--phase-times nil)
(defvar org-journal-open--checkpoint nil)
(defvar org-journal-open--occurrence 1)

(defun org-journal-open--phase (name original &rest args)
  (let* ((start (float-time))
         (result (apply original args))
         (elapsed (- (float-time) start)))
    (push (list name elapsed) org-journal-open--phase-times)
    (when (eq name org-journal-open--checkpoint)
      (setq org-journal-open--occurrence (1- org-journal-open--occurrence))
      (when (zerop org-journal-open--occurrence)
        (org-journal-open--snapshot)
        (org-journal-open--check-bytecode)
        (throw 'org-journal-open-checkpoint nil)))
    result))

(defun org-journal-open--check-bytecode ()
  (let ((directory (file-name-as-directory
                    (file-truename (getenv "ORG_JOURNAL_ELC_DIR")))))
    (dolist (function '(org-mode org-element-at-point org-element-type
                        org-element--cache-key org-element-property-raw))
      (let ((file (symbol-file function 'defun)))
        (unless (and file (string-suffix-p ".elc" file)
                     (equal directory (file-name-directory (file-truename file)))
                     (byte-code-function-p (symbol-function function)))
          (error "Expected Org bytecode from %s for %S, got %S"
                 directory function file))))))

(defun org-journal-open--mode (path row check)
  (require 'org)
  (let* ((phases (equal row "phases"))
         (selected (getenv "ORG_JOURNAL_PHASE"))
         (names (if selected (list (intern selected)) org-journal-open-phases))
         (org-journal-open--phase-times nil)
         (org-journal-open--checkpoint (and phases check (intern check)))
         (org-journal-open--occurrence
          (string-to-number (or (getenv "ORG_JOURNAL_OCCURRENCE") "1")))
         (wrappers nil))
    (dolist (name names)
      (unless (memq name org-journal-open-phases)
        (error "Unknown Org startup phase: %s" name)))
    (unwind-protect
        (progn
          (when phases
            (dolist (name names)
              (let ((wrapper (apply-partially #'org-journal-open--phase name)))
                (advice-add name :around wrapper)
                (push (cons name wrapper) wrappers))))
          (with-temp-buffer
            (rename-buffer "Org journal benchmark" t)
            (setq default-directory (file-name-directory path))
            (insert-file-contents path)
            (goto-char (point-min))
            (catch 'org-journal-open-checkpoint
              (let ((elapsed (let ((start (float-time)))
                               (org-mode)
                               (- (float-time) start))))
                (unless font-lock-mode (error "Font-lock did not start"))
                (org-journal-open--check-bytecode)
                (cond
                 (org-journal-open--checkpoint
                  (error "Startup did not call %s" org-journal-open--checkpoint))
                 (check (org-journal-open--snapshot))
                 (phases
                  (prin1 (nreverse org-journal-open--phase-times))
                  (terpri))
                 ((equal row "cache")
                  (let ((start (float-time)))
                    (org-journal-open--elements)
                    (org-journal-open--elapsed 'cache start)))
                 (t (prin1 (list 'mode elapsed)) (terpri)))))))
      (dolist (entry wrappers)
        (advice-remove (car entry) (cdr entry))))))

(defun org-journal-open--elapsed (row start)
  (prin1 (list row (- (float-time) start)))
  (terpri))

(defun org-journal-open--small-fixture ()
  (dotimes (index 300)
    (insert (format "* Heading %d\n[[https://example.org/%d][Link]] *bold* /italic/\n** Subheading %d\n- list item\n"
                    index index index)))
  (org-mode)
  (org-journal-open--check-bytecode))

(defun org-journal-open--fontify ()
  (require 'org)
  (let ((org-startup-folded nil)
        (org-startup-with-inline-images nil))
    (with-temp-buffer
      (org-journal-open--small-fixture)
      (let ((start (float-time)))
        (font-lock-ensure)
        (let ((elapsed (- (float-time) start)))
          (goto-char (point-min))
          (search-forward "*bold*")
          (let ((face (get-text-property (- (point) 3) 'face)))
            (unless (or (eq face 'bold) (and (listp face) (memq 'bold face)))
              (error "Font Lock did not highlight emphasis")))
          (prin1 (list 'fontify elapsed))
          (terpri))))))

(defconst org-journal-open--edit-hooks
  '(org-fold-core--fix-folded-region org-element--cache-after-change
    org-element--cache-before-change org-before-change-function jit-lock-after-change))
(defvar org-journal-open--edit-active-hook nil)

(defun org-journal-open--edit-hook (measurement function &rest args)
  (if org-journal-open--edit-active-hook
      (apply function args)
    (let ((org-journal-open--edit-active-hook t)
          (start (float-time)))
      (prog1 (apply function args)
        (aset measurement 0 (1+ (aref measurement 0)))
        (aset measurement 1 (+ (aref measurement 1) (- (float-time) start)))))))

(defun org-journal-open--edit-rss ()
  (save-match-data
    (let ((path (format "/proc/%d/status" (emacs-pid))))
      (when (file-readable-p path)
        (with-temp-buffer
          (insert-file-contents-literally path)
          (goto-char (point-min))
          (when (re-search-forward "^VmRSS:[ \t]+\\([0-9]+\\)" nil t)
            (string-to-number (match-string 1))))))))

(defun org-journal-open--edit ()
  (require 'org)
  (let ((org-startup-folded nil)
        (org-startup-with-inline-images nil))
    (with-temp-buffer
      (rename-buffer "Org journal edit benchmark" t)
      (org-journal-open--small-fixture)
      (font-lock-ensure)
      (goto-char (point-min))
      (let ((original (buffer-substring-no-properties (point-min) (point-max)))
            hooks positions)
        (dotimes (_ 15)
          (search-forward "*bold*" nil nil 20)
          (push (- (point) 3) positions))
        (unwind-protect
            (progn
              (dolist (name org-journal-open--edit-hooks)
                (let* ((measurement (vector 0 0.0))
                       (wrapper (apply-partially #'org-journal-open--edit-hook measurement)))
                  (advice-add name :around wrapper)
                  (push (list name wrapper measurement) hooks)))
              (let ((rss (org-journal-open--edit-rss))
                    (start (float-time)))
                (dolist (position (nreverse positions))
                  (goto-char position)
                  (insert "x")
                  (delete-region position (1+ position)))
                (let ((elapsed (- (float-time) start))
                      (end-rss (org-journal-open--edit-rss)))
                  (prin1 (list 'edit elapsed
                               (and rss end-rss (list 'rss-kib rss end-rss (- end-rss rss)))
                               (mapcar (lambda (entry)
                                         (cons (car entry) (append (nth 2 entry) nil)))
                                       (reverse hooks))))
                  (terpri)))
              (unless (equal original (buffer-substring-no-properties (point-min) (point-max)))
                (error "The edit pairs changed the fixture text")))
          (dolist (entry hooks)
            (advice-remove (car entry) (cadr entry))))))))

(defun org-journal-open-run ()
  (let* ((row (or (getenv "ORG_JOURNAL_ROW") "whole"))
         (path (or (getenv "ORG_JOURNAL") (member row '("fontify" "edit"))
                   (error "Set ORG_JOURNAL")))
         (check (getenv "ORG_JOURNAL_CHECK"))
         (enable-local-variables nil)
         (enable-dir-local-variables nil)
         (global-font-lock-mode nil)
         (elc-dir (getenv "ORG_JOURNAL_ELC_DIR"))
         (gnus-dir (and elc-dir
                        (expand-file-name "../gnus" (file-name-as-directory elc-dir))))
         (load-path (if elc-dir (cons elc-dir load-path) load-path)))
    (when (and gnus-dir (file-readable-p (expand-file-name "mm-url.elc" gnus-dir)))
      (setq load-path (append load-path (list gnus-dir))))
    (unless (or (equal row "visit")
                (and elc-dir (file-name-absolute-p elc-dir)
                     (file-readable-p (expand-file-name "org.elc" elc-dir))))
      (error "Set ORG_JOURNAL_ELC_DIR to the compiled Org directory"))
    (cond
     ((equal row "fontify") (org-journal-open--fontify))
     ((equal row "edit") (org-journal-open--edit))
     ((member row '("mode" "phases" "cache"))
      (org-journal-open--mode path row check))
     ((member row '("visit" "whole" "whole-warm"))
      (when (equal row "whole-warm") (require 'org))
      (let* ((visit-only (equal row "visit"))
             (auto-mode-alist (unless visit-only auto-mode-alist))
             (org-journal-open--visiting t)
             (find-file-hook (cons #'org-journal-open--file-hook find-file-hook))
             (start (float-time))
             (buffer (find-file-noselect path))
             (elapsed (- (float-time) start)))
        (with-current-buffer buffer
          (unless (eq major-mode (if visit-only 'fundamental-mode 'org-mode))
            (error "Unexpected mode for %s: %s" row major-mode))
          (when (and (eq major-mode 'org-mode) (not font-lock-mode))
            (error "Font-lock did not start"))
          (unless visit-only (org-journal-open--check-bytecode))
          (cond
           ((and check (eq major-mode 'org-mode)) (org-journal-open--snapshot))
           (check (prin1 (list major-mode (buffer-size))) (terpri))
           (t (prin1 (list (intern row) elapsed)) (terpri))))))
     (t (error "Unknown ORG_JOURNAL_ROW %S" row)))))

(provide 'org-journal-open)
;;; org-journal-open.el ends here
