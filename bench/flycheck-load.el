;;; flycheck-load.el --- Measure startup work from upstream Flycheck -*- lexical-binding: t; -*-

;; Run bench/flycheck-fetch.sh first. From the repository root:
;;   emacs-31.1 -Q --batch -l bench/flycheck-load.el
;;   target/nelisp-dynamic --cold-load-from build/nemacs-runtime.dump \
;;     --eval '(nemacs-runtime-dump-reinit)' --load bench/flycheck-load.el
;;
;; Use a fresh process per FLYCHECK_LOAD_MODE: require (default), forms,
;; callees, read-buffer, read-string, or parity. Set FLYCHECK_LOAD_DIR to
;; override the fixture directory. FLYCHECK_LOAD_NO_GC=1 raises the GC
;; threshold. FLYCHECK_LOAD_PROFILE names a NeLisp profiler report for the
;; selected workload (require and reader modes). FLYCHECK_LOAD_CALLEES is
;; an optional space-separated list of additional functions to time in callees
;; mode. Compare the parity lines from independent runs with diff.

(defconst flycheck-load--dependencies
  '(let-alist compile jka-compr pcase seq subr-x cl-lib tabulated-list
    easymenu rx help-mode find-func json ansi-color))

(defconst flycheck-load--callees
  '(custom-declare-variable custom-declare-face easy-menu-add-item
    define-key flycheck-define-command-checker flycheck-define-generic-checker))

(defun flycheck-load--seconds (kind name start &optional count)
  (princ (format "%s\t%s\t%.9f\t%s\n"
                 kind name (- (float-time) start) (or count ""))))

(defun flycheck-load--require (file)
  (when (featurep 'flycheck)
    (error "Flycheck already loaded"))
  (let ((start (float-time)))
    (require 'flycheck file)
    (flycheck-load--seconds "require" 'flycheck start)))

(defun flycheck-load--with-profile (thunk)
  (let ((report (getenv "FLYCHECK_LOAD_PROFILE")))
    (when report
      (load (expand-file-name "lisp/nelisp-profiler.el") nil t t)
      (nelisp-profiler-start))
    (unwind-protect (funcall thunk)
      (when report
        (nelisp-profiler-stop)
        (nelisp-profiler-report report)))))

(defun flycheck-load--read-buffer (file &optional evaluate)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (goto-char (point-min))
    (if evaluate
        (let ((load-file-name file)
              (load-in-progress t)
              (index 0)
              rows form)
          (while (setq form (condition-case nil (list (read (current-buffer)))
                              (end-of-file nil)))
            (let* ((value (car form))
                   (kind (if (consp value) (car value) 'byte-code))
                   (start (float-time)))
              (eval value t)
              (push (list (setq index (1+ index)) kind (- (float-time) start))
                    rows)))
          (unless (featurep 'flycheck)
            (error "Form replay did not provide flycheck"))
          (princ (format "forms\tall\t%.9f\t%d\n"
                         (apply #'+ (mapcar (lambda (row) (nth 2 row)) rows))
                         index))
          (let ((kinds (make-hash-table :test 'eq)) names)
            (dolist (row rows)
              (let* ((kind (nth 1 row))
                     (total (gethash kind kinds)))
                (unless total
                  (setq total (cons 0 0.0))
                  (puthash kind total kinds)
                  (push kind names))
                (setcar total (1+ (car total)))
                (setcdr total (+ (cdr total) (nth 2 row)))))
            (dolist (kind (sort names (lambda (a b)
                                       (string< (symbol-name a) (symbol-name b)))))
              (let ((total (gethash kind kinds)))
                (princ (format "form-kind\t%s\t%.9f\t%d\n"
                               kind (cdr total) (car total))))))
          (setq rows (sort rows (lambda (a b) (> (nth 2 a) (nth 2 b)))))
          (dotimes (_ (min 20 index))
            (let ((row (pop rows)))
              (princ (apply #'format "form\t%d\t%s\t%.9f\n" row)))))
      (flycheck-load--with-profile
       (lambda ()
         (let ((start (float-time)) (count 0))
           (condition-case nil
               (while t (read (current-buffer)) (setq count (1+ count)))
             (end-of-file (flycheck-load--seconds "read" "buffer" start count)))))))))

(defun flycheck-load--read-string (file)
  (let ((input (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally file)
                 (buffer-string))))
    (flycheck-load--with-profile
     (lambda ()
       (let ((start (float-time)) (position 0) (count 0))
         (condition-case nil
             (while t
               (setq position (cdr (read-from-string input position))
                     count (1+ count)))
           (end-of-file (flycheck-load--seconds "read" "string" start count))))))))

(defun flycheck-load--measure-callees (file)
  (let ((names (append flycheck-load--callees
                       (mapcar #'intern
                               (split-string (or (getenv "FLYCHECK_LOAD_CALLEES") "")))))
        installed)
    (unwind-protect
        (progn
          (dolist (name names)
            (let* ((stat (cons 0 0.0))
                   (wrapper
                    (lambda (function &rest args)
                      (let* ((start (float-time))
                             (result (apply function args))
                             (elapsed (- (float-time) start)))
                        (setcar stat (1+ (car stat)))
                        (setcdr stat (+ (cdr stat) elapsed))
                        result))))
              (advice-add name :around wrapper)
              (push (list name wrapper stat) installed)))
          (flycheck-load--require file)
          (dolist (entry (reverse installed))
            (let ((stat (nth 2 entry)))
              (princ (format "callee\t%s\t%.9f\t%d\n"
                             (car entry) (cdr stat) (car stat))))))
      (dolist (entry installed)
        (advice-remove (car entry) (nth 1 entry))))))

(defun flycheck-load--symbols (predicate)
  (let (symbols)
    (mapatoms (lambda (symbol)
                (when (funcall predicate symbol) (push symbol symbols))))
    (sort symbols (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(defun flycheck-load--normalize (value)
  (cond
   ((symbolp value) value)
   ((functionp value) '(:anonymous-function))
   ((consp value) (cons (flycheck-load--normalize (car value))
                        (flycheck-load--normalize (cdr value))))
   ((vectorp value) (vconcat (mapcar #'flycheck-load--normalize value)))
   (t value)))

(defun flycheck-load--emit (kind value)
  (princ "parity\t")
  (prin1 (cons kind (flycheck-load--normalize value)))
  (terpri))

(defun flycheck-load--parity (file)
  (let ((before-bound (make-hash-table :test 'eq))
        (before-fbound (make-hash-table :test 'eq))
        (print-length nil)
        (print-level nil)
        (print-quoted nil)
        (print-escape-newlines t))
    (mapatoms (lambda (symbol)
                (when (boundp symbol) (puthash symbol t before-bound))
                (when (fboundp symbol) (puthash symbol t before-fbound))))
    (flycheck-load--require file)
    (flycheck-load--emit
     'bound (flycheck-load--symbols
             (lambda (symbol) (and (boundp symbol) (not (gethash symbol before-bound))))))
    (flycheck-load--emit
     'fbound (flycheck-load--symbols
              (lambda (symbol) (and (fboundp symbol) (not (gethash symbol before-fbound))))))
    (let ((groups (flycheck-load--symbols
                   (lambda (symbol) (get symbol 'custom-group)))))
      (dolist (symbol (flycheck-load--symbols
                       (lambda (symbol) (and (get symbol 'standard-value)
                                             (not (gethash symbol before-bound))))))
        (flycheck-load--emit
         'custom (list symbol (get symbol 'custom-type) (get symbol 'standard-value)
                       (get symbol 'custom-version)
                       (delq nil (mapcar (lambda (group)
                                           (when (assq symbol (get group 'custom-group))
                                             group))
                                         groups))))))
    (flycheck-load--emit 'checkers flycheck-checkers)
    (dolist (checker (flycheck-load--symbols
                      (lambda (symbol) (get symbol 'flycheck-generic-checker-version))))
      (let ((tail (symbol-plist checker)) properties)
        (while tail
          (let ((key (pop tail)) (value (pop tail)))
            (when (string-prefix-p "flycheck-" (symbol-name key))
              (push key properties)
              (push value properties))))
        (flycheck-load--emit 'checker (cons checker (nreverse properties)))))
    (let ((tools (lookup-key global-map [menu-bar tools])) entry)
      (map-keymap (lambda (event binding)
                    (when (eq event 'Syntax\ Checking) (setq entry binding)))
                  tools)
      (unless entry (error "Flycheck entry missing from Tools"))
      (flycheck-load--emit 'menu entry))))

(let* ((directory (or (getenv "FLYCHECK_LOAD_DIR") "build/flycheck-load"))
       (file (expand-file-name "flycheck.elc" directory))
       (mode (or (getenv "FLYCHECK_LOAD_MODE") "require"))
       (gc-cons-threshold (if (or (getenv "FLYCHECK_LOAD_NO_GC")
                                  (getenv "FLYCHECK_LOAD_PROFILE"))
                              most-positive-fixnum
                            gc-cons-threshold)))
  (unless (file-readable-p file)
    (error "Run bench/flycheck-fetch.sh to prepare %s" file))
  (unless (member mode '("read-buffer" "read-string"))
    (dolist (feature flycheck-load--dependencies)
      (if (and (equal mode "require") (memq feature '(let-alist find-func)))
          (if (featurep feature)
              (princ (format "preloaded\t%s\n" feature))
            (let ((start (float-time)))
              (require feature)
              (flycheck-load--seconds "require" feature start)))
        (require feature))))
  (cond
   ((equal mode "require")
    (flycheck-load--with-profile (lambda () (flycheck-load--require file))))
   ((equal mode "forms") (flycheck-load--read-buffer file t))
   ((equal mode "callees") (flycheck-load--measure-callees file))
   ((equal mode "read-buffer") (flycheck-load--read-buffer file))
   ((equal mode "read-string") (flycheck-load--read-string file))
   ((equal mode "parity") (flycheck-load--parity file))
   (t (error "Unknown FLYCHECK_LOAD_MODE %s" mode))))
