;;; rows.el --- Custom declaration workloads -*- lexical-binding: t; -*-

(require 'custom)
(require 'cus-face)
(require 'bytecomp)

(defgroup pm-grp nil "G." :group 'emacs)
(defvar pm-i 0)
(defconst custom-rows-face-spec
  '((((class color) (background dark)) :foreground "red") (t :weight bold)))

(defun custom-rows-step (row)
  (byte-compile
   (cond
    ((eq row 'cdv)
     '(lambda ()
        (custom-declare-variable
         (intern (format "pm-cv-%d" (setq pm-i (1+ pm-i))))
         1 "Doc." :type 'integer :group 'pm-grp)))
    ((eq row 'cdr)
     '(lambda ()
        (let ((i pm-i))
          (setq pm-i (1+ pm-i))
          (custom-declare-variable
           (intern (format "pm-v-%d" i)) 1 "Doc." :type 'integer
           :group (intern (format "pm-g-%d" (/ i 20)))))))
    ((eq row 'cdf)
     '(lambda ()
        (custom-declare-face
         (intern (format "pm-face-%d" (setq pm-i (1+ pm-i))))
         custom-rows-face-spec "Doc." :group 'pm-grp)))
    ((eq row 'cdl)
     '(lambda ()
        (let ((file (expand-file-name
                     (format "custom-rows-%d.elc" (setq pm-i (1+ pm-i)))
                     (getenv "CUSTOM_ROWS_FIXTURES"))))
          (load file nil t t t))))
    (t (error "Unknown row %S" row)))))

(defun custom-rows-generate (dir count)
  "Generate COUNT independent packages under DIR and byte-compile them."
  (dotimes (index count)
    (let* ((prefix (format "custom-rows-%d" (1+ index)))
           (file (expand-file-name (concat prefix ".el") dir)))
      (with-temp-file file
        (insert ";;; Generated Custom declarations -*- lexical-binding: t; -*-\n")
        (insert (format "(defgroup %s nil \"G.\" :group 'emacs)\n" prefix))
        (dotimes (i 200)
          (insert (format "(defcustom %s-var-%d 1 \"Doc.\" :type 'integer :group '%s)\n"
                          prefix i prefix)))
        (dotimes (i 50)
          (insert (format "(defface %s-face-%d '%S \"Doc.\" :group '%s)\n"
                          prefix i custom-rows-face-spec prefix)))
        (insert (format "(provide '%s)\n" prefix)))
      (unless (byte-compile-file file)
        (error "Compilation failed for %s" file)))))

(defun custom-rows-run (row n)
  (let* ((gc-cons-threshold most-positive-fixnum)
         (step (custom-rows-step row))
         (start (float-time))
         result elapsed)
    (dotimes (_ n)
      (setq result (funcall step)))
    (setq elapsed (- (float-time) start))
    (when (> n 0)
      (unless
          (cond
           ((eq row 'cdv)
            (and (eq result (intern (format "pm-cv-%d" n)))
                 (equal (get result 'standard-value) '(1))
                 (eq (default-value result) 1)
                 (= (length (get 'pm-grp 'custom-group)) n)))
           ((eq row 'cdr)
            (let* ((i (1- n))
                   (group (intern (format "pm-g-%d" (/ i 20))))
                   (members (get group 'custom-group)))
              (and (eq result (intern (format "pm-v-%d" i)))
                   (eq (default-value result) 1)
                   (equal (get result 'standard-value) '(1))
                   (eq (get result 'custom-type) 'integer)
                   (= (length members) (1+ (% i 20)))
                   (equal (car (last members)) (list result 'custom-variable)))))
           ((eq row 'cdf)
            (and (eq result (intern (format "pm-face-%d" n)))
                 (equal (get result 'face-defface-spec) custom-rows-face-spec)
                 (= (length (get 'pm-grp 'custom-group)) n)))
           ((eq row 'cdl)
            (let ((group (intern (format "custom-rows-%d" n))))
              (and result (featurep group)
                   (= (length (get group 'custom-group)) 250)
                   (eq (default-value (intern (format "%s-var-199" group))) 1)
                   (equal (get (intern (format "%s-face-49" group))
                               'face-defface-spec)
                          custom-rows-face-spec)))))
        (error "Invalid result for %S at n=%d" row n)))
    (princ (format "CUSTOM-ROWS %s %d %.9f\n" row n elapsed))))
