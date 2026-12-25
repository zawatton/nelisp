;;; embark-mode-maps.el --- Time GNU .elc mode-map initialization -*- lexical-binding: t; -*-

;; Set TOP_LEVEL_EVAL_ELC_ROOT to the GNU Emacs 31.1 lisp directory.
;; Set EMBARK_MODE_LIBRARY to a library below and invoke
;; embark-mode-maps-run in a fresh process for each sample.
;; With a Callgrind marker provider loaded, EMBARK_MODE_IR_FORM selects
;; one initializer to bracket with pcf-ir-request.
;; Reading and explicit dependency loads are outside the reported time.

(load (expand-file-name "top-level-eval.el" (file-name-directory load-file-name))
      nil t t)

(defconst embark-mode-maps--libraries
  '(("cc-mode" "progmodes/cc-mode" c-mode-base-map
     (c-c-menu easy-menu-do-define c-c-menu))
    ("vc-dir" "vc/vc-dir" vc-dir-mode-map vc-dir-tool-bar-map)
    ("info" "info" Info-mode-map info-tool-bar-map)
    ("ibuffer" "ibuffer" ibuffer-mode-map)
    ("org-agenda" "org/org-agenda" org-agenda-mode-map
     (org-agenda-mode-map/commands org-agenda-mode-map org-agenda-undo)
     (org-agenda-mode-map/date-commands org-agenda-mode-map org-agenda-follow-mode)
     (org-agenda-mode-map/clock-commands org-agenda-mode-map org-agenda-clock-cancel)
     org-agenda-menu)))

(declare-function pcf-ir-request nil (phase))

(defun embark-mode-maps--form-name (form selectors)
  (let ((head (car-safe form)))
    (cond
     ((and (eq head 'defvar) (memq (nth 1 form) selectors)
           (consp (nth 2 form)))
      (nth 1 form))
     ((and (eq head 'easy-menu-do-define)
           (eq (car-safe (nth 1 form)) 'quote)
           (memq (cadr (nth 1 form)) selectors))
      (cadr (nth 1 form)))
     ((eq head 'byte-code)
      (let ((constants (append (nth 2 form) nil)))
        (if (and (memq 'c-mode-base-map selectors)
                 (memq 'c-mode-base-map constants)
                 (memq 'substitute-key-definition constants))
            'c-mode-base-map
          (catch 'selected
            (dolist (selector selectors)
              (when (and (consp selector)
                         (memq (nth 1 selector) constants)
                         (memq (nth 2 selector) constants))
                (throw 'selected (car selector)))))))))))

(defun embark-mode-maps-run ()
  "Evaluate a GNU byte-compiled library and time its selected keymap forms."
  (let* ((name (getenv "EMBARK_MODE_LIBRARY"))
         (entry (or (assoc name embark-mode-maps--libraries)
                    (error "Unknown EMBARK_MODE_LIBRARY")))
         (root (or (getenv "TOP_LEVEL_EVAL_ELC_ROOT")
                   (error "Set TOP_LEVEL_EVAL_ELC_ROOT")))
         (load-path (append (cons root (seq-filter
                                       #'file-directory-p
                                       (directory-files root t "\\`[^.]")))
                            load-path))
         (load-file-name (expand-file-name (concat (nth 1 entry) ".elc") root))
         (load-in-progress t)
         (current-load-list (list load-file-name))
         (gc-cons-threshold most-positive-fixnum)
         (forms (top-level-eval--read load-file-name))
         (maps (cddr entry))
         (ir-form (getenv "EMBARK_MODE_IR_FORM"))
         (index 0)
         found)
    (advice-add 'load :around #'top-level-eval--dependency)
    (advice-add 'require :around #'top-level-eval--require)
    (unwind-protect
        (dolist (form forms)
          (let ((map (embark-mode-maps--form-name form maps)))
            (if (and map
                     (not (and (eq (car form) 'defvar) (default-boundp map))))
                (let ((top-level-eval--dependency-seconds 0.0)
                      (record (equal ir-form (symbol-name map)))
                      (start (current-time)))
                  (when record (pcf-ir-request 0))
                  (eval form t)
                  (when record (pcf-ir-request 1))
                  (princ (format "%s\t%d\t%s\t%.9f\n" name index map
                                 (max 0.0 (- (top-level-eval--elapsed start)
                                             top-level-eval--dependency-seconds))))
                  (push map found))
              (eval form t)))
          (setq index (1+ index)))
      (advice-remove 'require #'top-level-eval--require)
      (advice-remove 'load #'top-level-eval--dependency))
    (dolist (selector maps)
      (let ((name (if (consp selector) (car selector) selector)))
        (unless (memq name found)
          (error "No map initializer ran for %s" name))))))

;;; embark-mode-maps.el ends here
