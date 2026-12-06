;;; bytecomp-speed.el --- Compare file compilation on NeLisp and GNU -*- lexical-binding: t; -*-

;; From the repository root:
;;   EMACS=emacs-31.1 NELISP=target/nelisp-dynamic \
;;     emacs-31.1 -Q --batch -l bench/bytecomp-speed.el -f bc-speed-compare
;; Set NEMACS_RUNTIME_DUMP to override build/nemacs-runtime.dump.

(require 'bytecomp)

(defun bc-speed-generate (file)
  (with-temp-file file
    (insert ";;; sample.el --- Byte compiler sample -*- lexical-binding: t; -*-\n"
            "(require 'cl-lib)\n")
    (dotimes (i 120)
      (insert (format "
(defun bc-speed-sample-%d (items threshold)
  (let (selected)
    (dolist (item items)
      (when (> item threshold) (push item selected)))
    (cl-loop for item in selected collect (+ item %d))))
" i i)))))

(defun bc-speed-compile (file)
  (let* ((start (float-time))
         (result (byte-compile-file file)))
    (princ (format "%s %.6f s %S\n"
                   (file-name-nondirectory file) (- (float-time) start) result))
    result))

(defun bc-speed-equal-files (a b)
  (when (and (file-exists-p a) (file-exists-p b))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally a)
      (let ((a-bytes (buffer-string)))
        (erase-buffer)
        (insert-file-contents-literally b)
        (equal a-bytes (buffer-string))))))

(defun bc-speed-compare ()
  (let* ((root (file-name-as-directory (expand-file-name default-directory)))
         (driver (expand-file-name "bench/bytecomp-speed.el" root))
         (emacs (or (getenv "EMACS") "emacs-31.1"))
         (nelisp (expand-file-name (or (getenv "NELISP") "target/nelisp-dynamic")))
         (dump (expand-file-name (or (getenv "NEMACS_RUNTIME_DUMP")
                                     "build/nemacs-runtime.dump")))
         (scratch (make-temp-file "bytecomp-speed-" t))
         (gnu-dir (expand-file-name "gnu" scratch))
         (nl-dir (expand-file-name "nelisp" scratch))
         (library "vendor/emacs-lisp/emacs-lisp/ring.el")
         (process-environment (cons (concat "NELISP_HOME=" (directory-file-name root))
                                    process-environment)))
    (unwind-protect
        (progn
          (unless (and (file-executable-p nelisp) (file-readable-p dump))
            (error "Build NeLisp and bake its runtime dump first"))
          (make-directory gnu-dir)
          (make-directory nl-dir)
          (bc-speed-generate (expand-file-name "sample.el" gnu-dir))
          (copy-file library (expand-file-name "ring.el" gnu-dir))
          (copy-file "test/fixtures/bytecomp/a.el" (expand-file-name "a.el" gnu-dir))
          (dolist (name '("sample.el" "ring.el" "a.el"))
            (let* ((gnu (expand-file-name name gnu-dir))
                   (nl (expand-file-name name nl-dir))
                   (gnu-form (prin1-to-string `(bc-speed-compile ,gnu)))
                   (nl-form (prin1-to-string
                             `(progn (nemacs-runtime-dump-reinit)
                                     (load ,driver nil t t)
                                     (bc-speed-compile ,nl)
                                     (kill-emacs 0)))))
              (copy-file gnu nl)
              (with-temp-buffer
                (dolist (command (list (list emacs "-Q" "--batch" "-l" driver
                                             "--eval" gnu-form)
                                       (list nelisp "--cold-load-from" dump
                                             "--eval" nl-form)))
                  (let ((status (apply #'call-process (car command) nil t nil
                                       (cdr command))))
                    (princ (format "%s %s" (car command) (buffer-string)))
                    (erase-buffer)
                    (unless (eq status 0)
                      (error "%s exited with %S" (car command) status)))))
              (princ (format "%s byte-identical: %s\n" name
                             (if (bc-speed-equal-files (concat gnu "c") (concat nl "c"))
                                 "yes" "no"))))))
      (delete-directory scratch t))))

;; After bench/bytecomp-packages-fetch.sh, call this from either editor.
;; On NeLisp, reinitialize the baked runtime before loading this driver.
(defun bc-speed-doom-modeline (&optional directory)
  "Compile Doom Modeline's segments from the downloaded release fixture."
  (require 'seq)
  (let* ((root (expand-file-name (or directory "build/bytecomp-packages")))
         (packages (seq-filter #'file-directory-p (directory-files root t "^[^.]")))
         (doom (car (file-expand-wildcards (expand-file-name "doom-modeline-v*" root))))
         (icons (car (file-expand-wildcards (expand-file-name "nerd-icons.el-*/data" root))))
         (load-path (append packages (and icons (list icons)) load-path)))
    (unless (and doom icons)
      (error "Fetch the release fixtures with bench/bytecomp-packages-fetch.sh"))
    (bc-speed-compile (expand-file-name "doom-modeline-segments.el" doom))))
