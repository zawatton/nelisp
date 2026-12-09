;;; addsubdirs1.el --- Startup directory walk census -*- lexical-binding: t; -*-

(defvar normal-top-level-add-subdirs-inode-list)
(defvar addsubdirs-census-depth 0)

(defun addsubdirs-census-fixture (root)
  "Create the public directory-walk fixture below ROOT."
  (dotimes (index 60)
    (let ((dir (format "%spkg-%02d/" root index)))
      (make-directory (concat dir "sub") t)
      (write-region "" nil (concat dir "a.el") nil 'silent)
      (write-region "" nil (concat dir "b.el") nil 'silent)))
  root)

(defun addsubdirs-census-record (operation original hits)
  "Wrap ORIGINAL to count visible calls to OPERATION in HITS."
  (lambda (&rest args)
    (when (and (= addsubdirs-census-depth 0)
               (or (not (eq operation 'string-match))
                   (equal (car args) "\\`[[:alnum:]]")))
      (let ((key (cond ((eq operation 'directory-files)
                        (if (nth 3 args) 'directory-files-nosort 'directory-files-sort))
                       ((and (eq operation 'file-exists-p)
                             (string-suffix-p "/.nosearch" (car args)))
                        'file-exists-p-nosearch)
                       (t operation))))
        (puthash key (1+ (gethash key hits 0)) hits)))
    (let ((addsubdirs-census-depth (1+ addsubdirs-census-depth)))
      (apply original args))))

(defun addsubdirs-census-run (root iterations reuse-inodes warm)
  "Make ITERATIONS walks of ROOT, optionally preserving the visited set.
When WARM is non-nil, perform an initial walk before starting the timer."
  (let* ((normal-top-level-add-subdirs-inode-list nil)
         (step (byte-compile
                '(lambda (root)
                   (let ((default-directory root) (load-path nil))
                     (normal-top-level-add-subdirs-to-load-path)
                     (length load-path)))))
         (start (progn (when warm (funcall step root)) (current-time))))
    (dotimes (_ iterations)
      (unless reuse-inodes
        (setq normal-top-level-add-subdirs-inode-list nil))
      (unless (= (funcall step root) 0) (error "Unexpected load-path")))
    (list (length normal-top-level-add-subdirs-inode-list)
          (float-time (time-subtract (current-time) start)))))

(defun addsubdirs-census ()
  (let* ((gc-cons-threshold most-positive-fixnum)
         (root (file-name-as-directory (or (getenv "ADDSUBDIRS_ROOT")
                                          (error "Set ADDSUBDIRS_ROOT"))))
         (iterations (string-to-number (or (getenv "ADDSUBDIRS_N") "1")))
         (mode (getenv "ADDSUBDIRS_MODE"))
         (reuse-inodes (equal (getenv "ADDSUBDIRS_REUSE") "1"))
         (warm (equal (getenv "ADDSUBDIRS_WARM") "1"))
         (body (symbol-function 'normal-top-level-add-subdirs-to-load-path)))
    (when (and (equal mode "fixture") (not (file-exists-p (concat root "pkg-59"))))
      (addsubdirs-census-fixture root))
    (if (equal mode "counts")
        (let ((hits (make-hash-table :test 'eq))
              (names '(directory-files file-attributes
                       file-attribute-file-identifier string-match member
                       file-directory-p expand-file-name file-exists-p
                       nconc nreverse normal-top-level-add-to-load-path))
              originals)
          (unwind-protect
              (progn
                (dolist (name names)
                  (let ((original (symbol-function name)))
                    (push (cons name original) originals)
                    (fset name (addsubdirs-census-record name original hits))))
                (princ (format "walk %S\n" (addsubdirs-census-run root iterations reuse-inodes warm))))
            (dolist (entry originals) (fset (car entry) (cdr entry))))
          (maphash (lambda (key count) (princ (format "%s\t%d\n" key count))) hits))
      (when (equal mode "tier")
        (princ (format "bytecode=%S closure=%S native=%S\n"
                       (byte-code-function-p body) (closurep body)
                       (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p body)))))
      (if (member mode '("sort" "nosort"))
          (let ((step (byte-compile '(lambda (root nosort)
                                       (directory-files root nil nil nosort))))
                (nosort (equal mode "nosort"))
                (start (current-time))
                names)
            (dotimes (_ iterations) (setq names (funcall step root nosort)))
            (princ (format "listing %S\n"
                           (list (length names) (float-time (time-subtract (current-time) start))))))
        (princ (format "walk %S\n" (addsubdirs-census-run root iterations reuse-inodes warm)))))))

(provide 'addsubdirs1-census)
