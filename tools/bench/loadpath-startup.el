;;; loadpath-startup.el --- Shared startup lookup benchmark -*- lexical-binding: t; -*-

(defun loadpath-startup--roots (fixture)
  (mapcar (lambda (index) (expand-file-name (format ".dotdir/sub/root-%d" index) fixture))
          '(0 1 2)))

(defun loadpath-startup--libraries ()
  (let (libraries)
    (dotimes (package 60)
      (dotimes (file (1+ (% package 8)))
        (push (list (/ package 20) (+ 4 (* 5 (% package 20))) package
                    (format "loadpath-startup-%02d-%d" package file))
              libraries)))
    (vconcat (nreverse libraries))))

(defun loadpath-startup-prepare (fixture)
  "Create the benchmark tree in FIXTURE using GNU Emacs 31.1."
  (unless (and (= emacs-major-version 31) (= emacs-minor-version 1)
               (not (fboundp 'nemacs-runtime-dump-reinit)))
    (error "Fixture preparation requires GNU Emacs 31.1"))
  (require 'bytecomp)
  (write-region lisp-directory nil (expand-file-name "gnu-lisp-directory" fixture)
                nil 'silent)
  (dolist (root (loadpath-startup--roots fixture))
    (dotimes (index 100)
      (let ((directory (expand-file-name (format "package-%03d/" index) root)))
        (make-directory directory t)
        (when (= (% index 5) 1)
          (make-directory (expand-file-name ".git" directory))
          (write-region "fixture" nil (expand-file-name "README" directory) nil 'silent)
          (write-region "P1\n1 1\n0\n" nil (expand-file-name "icon.pbm" directory) nil 'silent)))))
  (let ((roots (loadpath-startup--roots fixture)))
    (mapc (lambda (library)
            (let* ((root (nth (nth 0 library) roots))
                   (name (nth 3 library))
                   (source (expand-file-name
                            (format "package-%03d/%s.el" (nth 1 library) name) root)))
              (write-region (format ";; -*- lexical-binding: t; -*-\n(provide '%s)\n" name)
                            nil source nil 'silent)
              (unless (byte-compile-file source)
                (error "Compilation failed for %s" source))
              (when (= (% (nth 2 library) 2) 1)
                (delete-file (concat source "c")))))
          (loadpath-startup--libraries))))

(defun loadpath-startup-run (fixture)
  "Scan the package trees and run the startup require sequence."
  (let* ((roots (loadpath-startup--roots fixture))
         (load-path (append roots load-path))
         (libraries (loadpath-startup--libraries))
         (count (length libraries))
         (normal-top-level-add-subdirs-inode-list nil)
         (start (float-time)))
    (dolist (root roots)
      (let ((default-directory (file-name-as-directory root)))
        (normal-top-level-add-subdirs-to-load-path)))
    (let ((scan-time (- (float-time) start))
          (start-load (float-time)))
      (dotimes (index 580)
        ;; At most 480 files fit in 60 packages of eight files. Keep each
        ;; synthetic require cold while retaining the same load-path and
        ;; the normal feature state for the real libraries below.
        (let ((feature (intern (nth 3 (aref libraries (% (* index 137) count))))))
          (require feature)
          (setq features (delq feature features))))
      (let* ((root (with-temp-buffer
                     (insert-file-contents
                      (expand-file-name "gnu-lisp-directory" fixture))
                     (buffer-string)))
             (load-path (append
                         (mapcar (lambda (directory) (expand-file-name directory root))
                                 '("" "org" "progmodes" "emacs-lisp" "textmodes" "net"))
                         load-path)))
        (dolist (feature '(org cc-mode dired))
          (require feature)))
      (princ (format "scan_seconds=%.6f require_seconds=%.6f requires=583 libraries=%d\n"
                     scan-time (- (float-time) start-load) count)))))

;;; loadpath-startup.el ends here
