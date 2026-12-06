;;; modeline-prims.el --- Measure mode-line primitives -*- lexical-binding: t; -*-

(defvar modeline-prims--small-file nil)

(defconst modeline-prims-time '(26000 1234 0 0))

(defvar-local modeline-prims-enabled nil)
(defvar-local modeline-prims-project nil)
(defvar-local modeline-prims-branch nil)
(defvar-local modeline-prims-diagnostics nil)
(defvar-local modeline-prims-cached nil)

(defun modeline-prims--label (label value)
  (when (and value (bound-and-true-p modeline-prims-enabled))
    (propertize (format " %s %s" label value)
                'face 'bold 'help-echo label)))

(defun modeline-prims--icon (icon label)
  (when (and modeline-prims-project (bound-and-true-p modeline-prims-enabled))
    (concat " " (propertize icon 'face '(:foreground "cyan" :weight bold))
            (propertize label 'face 'shadow 'help-echo modeline-prims-project))))

(defun modeline-prims--file ()
  (when (and buffer-file-name (bound-and-true-p modeline-prims-enabled))
    (modeline-prims--label "File" (file-name-nondirectory buffer-file-name))))

(defconst modeline-prims-format
  '("%b %l:%c %p"
    (:eval (modeline-prims--file))
    (:eval (modeline-prims--label "Project" modeline-prims-project))
    (:eval (modeline-prims--icon "λ" " Lisp"))
    (:eval (modeline-prims--label "Branch" (string-trim modeline-prims-branch)))
    (:eval (modeline-prims--icon "◆" " Git"))
    (:eval (modeline-prims--label "Errors" modeline-prims-diagnostics))
    (:eval (modeline-prims--icon "⚑" " Flymake"))
    (:eval (modeline-prims--label "Mode" major-mode))
    (:eval (when (and buffer-file-name (bound-and-true-p modeline-prims-enabled))
             (propertize " UTF-8" 'face 'shadow 'help-echo "File encoding")))
    (:eval (modeline-prims--label "Tab" tab-width))
    (:eval (modeline-prims--icon "↔" " Spaces"))
    (:eval modeline-prims-cached)))

(defun modeline-prims--evaluate-segments ()
  (dolist (part (cdr mode-line-format))
    (eval (cadr part))))

(defconst modeline-prims-rows
  '((control nil)
    (display-time-update (display-time-update))
    (load-average (load-average))
    (load-average-float (load-average t))
    (temp-buffer (with-temp-buffer nil))
    (small-file-insert
     (with-temp-buffer (insert-file-contents modeline-prims--small-file)))
    (display-time-file-nonempty-p
     (display-time-file-nonempty-p modeline-prims--small-file))
    (segment-eval (modeline-prims--evaluate-segments))
    (clock (format-time-string "%H:%M"))
    (date (format-time-string "%Y-%m-%d %a" modeline-prims-time))
    (epoch-utc (format-time-string "%s" modeline-prims-time t))
    (decode-time (decode-time modeline-prims-time))
    (current-time-zone (current-time-zone))
    (propertize (propertize "abc" 'face 'bold))
    (propertize-face-plist
     (propertize "abc" 'face '(:foreground "cyan" :weight bold)))
    (propertize-three
     (propertize "abc" 'face 'bold 'help-echo "x" 'mouse-face 'highlight))
    (put-string-property (put-text-property 0 3 'face 'bold (copy-sequence "abc")))
    (width-ascii (string-width "hello world"))
    (width-cjk (string-width "日本語テキスト"))
    (truncate (truncate-string-to-width (make-string 40 ?a) 10))
    (mode-line (format-mode-line "%b %l"))
    (format (format "%s %d" "buffer" 42))
    (concat (concat "buffer" " " "name"))
    (getenv-tz (getenv "TZ"))
    (getenv-present (getenv "MODELINE_PRIMS_PRESENT"))
    (getenv-absent (getenv "MODELINE_PRIMS_MISSING"))
    (getenv-internal-present (getenv-internal "MODELINE_PRIMS_PRESENT"))
    (getenv-internal-absent (getenv-internal "MODELINE_PRIMS_MISSING"))
    (char-width-ascii (char-width ?a))
    (char-width-cjk (char-width ?日))))

(defun modeline-prims--loop (fn n)
  (let ((i 0))
    (while (< i n)
      (funcall fn)
      (setq i (1+ i)))))

(defun modeline-prims--elapsed (fn n)
  (let ((start (current-time)))
    (modeline-prims--loop fn n)
    (float-time (time-subtract (current-time) start))))

(defun modeline-prims--load-clock ()
  ;; In source-loaded time.el the legacy bindings are declared with bare
  ;; defvars nested inside with-no-warnings.  Give NeLisp the same special
  ;; declarations that GNU's compiled time.el uses for its eval callbacks.
  (when (fboundp 'nelisp--repr)
    (dolist (variable '(now time load mail 24-hours hour 12-hours am-pm
                        minutes seconds time-zone day year monthname month dayname))
      (internal--define-uninitialized-variable variable)))
  (require 'time))

(defun modeline-prims-run (&optional n only)
  "Time N calls per sample, optionally restricting the run to row ONLY."
  (when (or (null only) (memq only '(display-time-update display-time-file-nonempty-p)))
    (modeline-prims--load-clock))
  (when (or (null only) (eq only 'segment-eval))
    (require 'subr-x))
  (with-temp-buffer
    (rename-buffer "modeline-prims.el" t)
    (setq-local buffer-file-name "/fixture/project/modeline-prims.el")
    (setq-local modeline-prims-enabled t)
    (setq-local modeline-prims-project "fixture")
    (setq-local modeline-prims-branch " main ")
    (setq-local modeline-prims-diagnostics 2)
    (setq-local modeline-prims-cached " 12:34")
    (setq-local mode-line-format modeline-prims-format)
    (when (or (null only) (eq only 'segment-eval))
      (dolist (part (cdr mode-line-format))
        (unless (stringp (eval (cadr part)))
          (error "Mode-line segment did not produce a string: %S" part))))
    (let ((modeline-prims--small-file
           (when (or (null only) (memq only '(small-file-insert display-time-file-nonempty-p)))
             (make-temp-file "modeline-prims-" nil nil (make-string 50 ?x)))))
      (unwind-protect
          (if (or (null only) (eq only 'display-time-update))
              (unwind-protect
                  (progn
                    (display-time-mode 1)
                    (unless (and display-time-mode (not (equal display-time-string "")))
                      (error "The display-time fixture did not initialize"))
                    (modeline-prims--measure modeline-prims-rows (or n 2000) only))
                (display-time-mode -1))
            (modeline-prims--measure modeline-prims-rows (or n 2000) only))
        (when modeline-prims--small-file
          (delete-file modeline-prims--small-file))))))

(defun modeline-prims--measure (rows n only)
  (let ((gc-cons-threshold most-positive-fixnum)
        (rows (if only (list (assq only rows)) rows)))
    (unless (and (> n 0) (car rows))
      (error "Invalid sample size or benchmark row"))
    (princ (format "Environment: %d entries, TZ=%S\n"
                   (length process-environment) (getenv "TZ")))
    (princ "Row\tMedian microseconds/call (including loop)\n")
    (dolist (row rows)
      (let ((fn (eval (list 'lambda nil (cadr row)) t))
            samples)
        (modeline-prims--loop fn 200)
        (dotimes (_ 3)
          (garbage-collect)
          (push (* 1e6 (/ (modeline-prims--elapsed fn n) n)) samples))
        (princ (format "%s\t%.3f\n" (car row) (nth 1 (sort samples #'<))))))))

;;; modeline-prims.el ends here
