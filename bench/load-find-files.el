;;; load-find-files.el --- public installed-package lookup fixture -*- lexical-binding: t; -*-

;; Generate a fixture with tools/ai/selfgate/gen-lff-fixture.py.
;; Set LFF_FIXTURE to its directory and call lff-batch with LFF_MODE set to
;; load, locate, control, or profile.

(defun lff-read-layout (directory)
  "Return load paths and operations from the fixture in DIRECTORY."
  (let* ((root (file-name-as-directory (expand-file-name directory)))
         (layout (with-temp-buffer
                   (insert-file-contents (concat root "layout.el"))
                   (read (current-buffer)))))
    (list (mapcar (lambda (path) (concat root path)) (car layout))
          (mapcar (lambda (entry)
                    (list (nth 0 entry) (nth 1 entry)
                          (if (nth 2 entry) (concat root (nth 2 entry))
                            (nth 0 entry))))
                  (cadr layout)))))

(defun lff-run (layout locate)
  "Run the 300 operations in LAYOUT.
When LOCATE is non-nil, replay the search without evaluating any file."
  (let* ((load-path (car layout))
         ;; Compare the same Lisp suffixes on both engines. GNU also
         ;; searches loadable modules, which this fixture omits.
         (load-suffixes '(".elc" ".el"))
         (load-file-rep-suffixes '("" ".gz"))
         (load-prefer-newer nil)
         (features features)
         (suffixes (append (get-load-suffixes) load-file-rep-suffixes)))
    (dolist (entry (cadr layout))
      (let ((name (nth 0 entry)) (feature (nth 1 entry)) (file (nth 2 entry)))
        (if locate
            (unless (and (locate-file name load-path suffixes)
                         (locate-file file load-path suffixes))
              (error "Could not locate fixture library %S" name))
          (when (featurep feature)
            (error "Fixture requires a fresh feature %S" feature))
          (require feature name)
          (load file nil t))))))

(defvar lff-find-file-count 0)
(defvar lff-find-file-time 0.0)

(defun lff-time-find-file (function &rest arguments)
  "Time one invocation of the NeLisp file finder."
  (let ((start (current-time)))
    (unwind-protect (apply function arguments)
      (setq lff-find-file-count (1+ lff-find-file-count)
            lff-find-file-time
            (+ lff-find-file-time
               (float-time (time-subtract (current-time) start)))))))

(defun lff-batch ()
  "Time one run, or start an otherwise identical control process."
  (let* ((mode (getenv "LFF_MODE"))
         (layout (lff-read-layout (getenv "LFF_FIXTURE")))
         (profile (and (equal mode "profile")
                       (fboundp 'emacs-load--find-file))))
    (when profile
      (setq lff-find-file-count 0 lff-find-file-time 0.0)
      (advice-add 'emacs-load--find-file :around #'lff-time-find-file))
    (unwind-protect
        (let ((start (current-time)))
          (unless (equal mode "control")
            (lff-run layout (equal mode "locate")))
          (princ (format "lff %s %.9f\n" mode
                         (float-time (time-subtract (current-time) start)))))
      (when profile
        (advice-remove 'emacs-load--find-file #'lff-time-find-file)
        (princ (format "find-file %d %.9f\n"
                       lff-find-file-count lff-find-file-time))))))

(provide 'load-find-files)
