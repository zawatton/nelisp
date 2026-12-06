;;; embark-mode-maps.el --- Time GNU .elc mode-map initialization -*- lexical-binding: t; -*-

;; Set TOP_LEVEL_EVAL_ELC_ROOT to the GNU Emacs 31.1 lisp directory.
;; Set EMBARK_MODE_LIBRARY to cc-mode, vc-dir, info, or ibuffer and
;; invoke embark-mode-maps-run in a fresh process for each sample.
;; Reading and explicit dependency loads are outside the reported time.

(load (expand-file-name "top-level-eval.el" (file-name-directory load-file-name))
      nil t t)

(defconst embark-mode-maps--libraries
  '(("cc-mode" "progmodes/cc-mode" c-mode-base-map)
    ("vc-dir" "vc/vc-dir" vc-dir-mode-map vc-dir-tool-bar-map)
    ("info" "info" Info-mode-map info-tool-bar-map)
    ("ibuffer" "ibuffer" ibuffer-mode-map)))

(defun embark-mode-maps--form-name (form maps)
  (let ((head (car-safe form)))
    (cond
     ((and (eq head 'defvar) (memq (nth 1 form) maps)
           (consp (nth 2 form)))
      (nth 1 form))
     ((and (eq head 'byte-code) (memq 'c-mode-base-map maps)
           (let ((constants (append (nth 2 form) nil)))
             (and (memq 'c-mode-base-map constants)
                  (memq 'substitute-key-definition constants))))
      'c-mode-base-map))))

(defun embark-mode-maps-run ()
  "Evaluate a GNU byte-compiled library and time its main mode-map form."
  (let* ((name (getenv "EMBARK_MODE_LIBRARY"))
         (entry (or (assoc name embark-mode-maps--libraries)
                    (error "Set EMBARK_MODE_LIBRARY to cc-mode, vc-dir, info, or ibuffer")))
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
                      (start (current-time)))
                  (eval form t)
                  (princ (format "%s\t%d\t%s\t%.9f\n" name index map
                                 (max 0.0 (- (top-level-eval--elapsed start)
                                             top-level-eval--dependency-seconds))))
                  (push map found))
              (eval form t)))
          (setq index (1+ index)))
      (advice-remove 'require #'top-level-eval--require)
      (advice-remove 'load #'top-level-eval--dependency))
    (dolist (map maps)
      (unless (memq map found)
        (error "No map initializer ran for %s" map)))))

;;; embark-mode-maps.el ends here
