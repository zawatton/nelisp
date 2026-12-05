;;; loadpath-tree.el --- Synthetic package-tree benchmarks -*- lexical-binding: t; -*-

;; Set LOADPATH_TREE to the generator's printed path and LOADPATH_ROW to
;; one of the row names below. Run each row in a fresh batch process.
;; LOADPATH_RESULTS optionally captures every result for comparison.
;; Run GNU with emacs-31.1 -Q --batch -l bench/loadpath-tree.el.
;; Run NeLisp with the baked runtime and reinit before loading this file.
;; To use GNU's default handler configuration verbatim on both sides, run
;; GNU -Q --batch with LOADPATH_ROW=handlers and LOADPATH_RESULTS set to a
;; snapshot path. Set LOADPATH_HANDLERS to that path when running each row.
;; Use the same fixture and warm its metadata before comparing results.
;; LOADPATH_MULTIBYTE_BASE=1 exercises a multibyte walk base.
;; Set LOADPATH_PROFILE=1 on the walk row for instrumented Lisp call counts
;; and times. Native calls that bypass Lisp function cells are invisible.

(defvar normal-top-level-add-subdirs-inode-list)
(defvar loadpath-tree--multibyte-base nil)

(defun loadpath-tree--roots (fixture)
  (directory-files (concat fixture "/elpa") t "\\`root-"))

(defun loadpath-tree--packages (roots)
  (apply #'append
         (mapcar (lambda (root) (directory-files root t "\\`pkg-"))
                 roots)))

(defun loadpath-tree--walk (roots)
  (let ((normal-top-level-add-subdirs-inode-list nil))
    (dolist (root roots)
      (let* ((base (file-name-as-directory root))
             (default-directory (if loadpath-tree--multibyte-base
                                    (string-to-multibyte base)
                                  base)))
        (normal-top-level-add-subdirs-to-load-path)))))

(defun loadpath-tree--add (packages)
  (dolist (package packages)
    (add-to-list 'load-path package)))

(defun loadpath-tree--inputs (packages)
  (let (paths directories)
    (dolist (package packages)
      (push package directories)
      (dotimes (index 9)
        (let ((leaf (concat package "/lib-" (number-to-string index))))
          (push leaf directories)
          (push leaf paths)
          (dotimes (file 10)
            (push (concat leaf "/file-" (number-to-string file) ".el")
                  paths)))))
    (list (nreverse paths) (nreverse directories))))

(defvar loadpath-tree--profile-child-time 0.0)

(defun loadpath-tree--profile-wrapper (original totals)
  (lambda (&rest args)
    (let (result elapsed)
      (let ((loadpath-tree--profile-child-time 0.0)
            (start (current-time)))
        (setq result (apply original args)
              elapsed (float-time (time-subtract (current-time) start)))
        (aset totals 0 (1+ (aref totals 0)))
        (aset totals 1 (+ (aref totals 1) elapsed))
        (aset totals 2 (+ (aref totals 2)
                         (- elapsed loadpath-tree--profile-child-time))))
      (setq loadpath-tree--profile-child-time
            (+ loadpath-tree--profile-child-time elapsed))
      result)))

(defun loadpath-tree--profile (roots)
  (let (rows)
    (unwind-protect
        (progn
          (dolist (name '(normal-top-level-add-subdirs-to-load-path
                          normal-top-level-add-to-load-path
                          file-directory-p file-exists-p file-attributes
                          file-attribute-file-identifier directory-files
                          string-match expand-file-name find-file-name-handler
                          nelisp--expand-file-name-internal
                          nelisp--local-file-name-operation-p
                          nelisp--local-path-misses-remote-handlers-p
                          nlre--handler-match))
            (when (fboundp name)
              (let ((original (symbol-function name)) (totals (vector 0 0.0 0.0)))
                (push (list name original totals) rows)
                (fset name (loadpath-tree--profile-wrapper original totals)))))
          (loadpath-tree--walk roots))
      (dolist (entry rows)
        (fset (car entry) (cadr entry))))
    (princ "function\tcalls\tinclusive-s\tself-s\n")
    (dolist (entry (sort rows (lambda (a b) (> (aref (nth 2 a) 2)
                                               (aref (nth 2 b) 2)))))
      (let ((totals (nth 2 entry)))
        (princ (format "%s\t%d\t%.9f\t%.9f\n"
                       (car entry) (aref totals 0)
                       (aref totals 1) (aref totals 2)))))))

(defun loadpath-tree--write (output result)
  (with-temp-file output
    (let ((print-length nil) (print-level nil))
      (print result (current-buffer)))))

(defun loadpath-tree--handler-snapshot ()
  (cons file-name-handler-alist
        (mapcar (lambda (entry)
                  (let ((handler (cdr entry)))
                    (cons handler (get handler 'operations))))
                file-name-handler-alist)))

(defun loadpath-tree--restore-handlers (file)
  (let ((snapshot (with-temp-buffer
                    (insert-file-contents file)
                    (read (current-buffer)))))
    (setq file-name-handler-alist (car snapshot))
    (dolist (entry (cdr snapshot))
      (put (car entry) 'operations (cdr entry)))))

(defun loadpath-tree--run ()
  (let* ((fixture (expand-file-name
                   (or (getenv "LOADPATH_TREE") (error "Set LOADPATH_TREE"))))
         (loadpath-tree--multibyte-base (getenv "LOADPATH_MULTIBYTE_BASE"))
         (row (intern (or (getenv "LOADPATH_ROW") (error "Set LOADPATH_ROW"))))
         (output (getenv "LOADPATH_RESULTS"))
         (roots (loadpath-tree--roots fixture))
         (packages (loadpath-tree--packages roots))
         (inputs (loadpath-tree--inputs packages))
         (paths (car inputs))
         (directories (cadr inputs))
         ;; A common tail lets the GNU walk splice after the last root.
         (load-path (append roots (list fixture)))
         (default-directory (file-name-as-directory fixture))
         ;; Use the batch process's installed file-name-handler-alist.
         (args (pcase row
                 ('string-match (mapcar #'file-name-nondirectory paths))
                 ((or 'file-directory-p 'file-exists-p 'expand-file-name) paths)
                 ('expand-relative
                  (let ((prefix-length (length default-directory)))
                    (mapcar (lambda (path) (substring path prefix-length)) paths)))
                 ((or 'directory-files 'file-attributes) directories)))
         (calls (if args (length args) 1))
         result start elapsed)
    (when (memq row '(locate-library require))
      (loadpath-tree--add packages)
      (loadpath-tree--walk roots))
    (setq start (current-time))
    (setq result
          (pcase row
            ('walk
             (if (getenv "LOADPATH_PROFILE")
                 (loadpath-tree--profile roots)
               (loadpath-tree--walk roots))
             load-path)
            ('final (loadpath-tree--add packages)
                    (loadpath-tree--walk roots)
                    load-path)
            ('add (loadpath-tree--add packages) load-path)
            ('string-match
             (mapcar (lambda (name) (string-match "\\`[[:alnum:]]" name))
                     args))
            ('expand-relative (mapcar #'expand-file-name args))
            ('locate-library (locate-library "x"))
            ('require (require 'missing-feature nil t))
            ((or 'file-directory-p 'file-exists-p 'expand-file-name
                 'directory-files 'file-attributes)
             (mapcar row args))
            (_ (error "Unknown load-path benchmark row %S" row))))
    (setq elapsed (float-time (time-subtract (current-time) start)))
    (princ (format "%s\t%d\t%.9f\n" row calls elapsed))
    (when output (loadpath-tree--write output result))))

(if (equal (getenv "LOADPATH_ROW") "handlers")
    (loadpath-tree--write (or (getenv "LOADPATH_RESULTS")
                             (error "Set LOADPATH_RESULTS"))
                         (loadpath-tree--handler-snapshot))
  (let ((handlers (getenv "LOADPATH_HANDLERS")))
    (when handlers (loadpath-tree--restore-handlers handlers)))
  (loadpath-tree--run))
