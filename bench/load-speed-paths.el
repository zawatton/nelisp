;;; load-speed-paths.el --- Compare top-level load evaluation paths -*- lexical-binding: t; -*-

;; Set LOAD_SPEED_PATH_MODE to hybrid, incremental, defun, or eval.
;; Set LOAD_SPEED_PATH_CALLEES to 1 or 10. Use a fresh process per sample.
;; Set LOAD_SPEED_PATH_CALLGRIND if the driver has an external pcf-ir-request marker.
;; GNU: emacs -Q --batch -l bench/load-speed-paths.el -f load-speed-path-run
;; NeLisp: load after nemacs-runtime-dump-reinit, then call load-speed-path-run.

(defvar load-no-native)
(defvar load-garbage-collect-interval)
(declare-function nelisp--load-source-loader nil (source))
(declare-function load-speed-path-loop nil ())
(declare-function load-speed-path-callee-0 nil ())
(declare-function pcf-ir-request nil (mode))

(defun load-speed-path-run ()
  "Run one long loop of byte-code calls through the selected evaluator."
  (let* ((mode (or (getenv "LOAD_SPEED_PATH_MODE") "hybrid"))
         (callees (string-to-number (or (getenv "LOAD_SPEED_PATH_CALLEES") "1")))
         (iterations 10000)
         (body nil)
         (load-no-native t)
         (gc-cons-threshold most-positive-fixnum)
         (load-garbage-collect-interval nil))
    (unless (member mode '("hybrid" "incremental" "defun" "eval"))
      (error "Unknown load benchmark mode %s" mode))
    (unless (memq callees '(1 10))
      (error "Expected one or ten byte-code callees"))
    (dotimes (i callees)
      (fset (intern (format "load-speed-path-callee-%d" i))
            #[0 "\300\207" [nil] 1]))
    (dotimes (i 10)
      (push (list (intern (format "load-speed-path-callee-%d" (% i callees))))
            body))
    (let* ((form `(let ((i ,iterations))
                    (while (> i 0)
                      ,@(nreverse body)
                      (setq i (1- i)))))
           (source (concat ";;; -*- lexical-binding: t; -*-\n"
                           (if (equal mode "incremental") ";; require\n" "")
                           (prin1-to-string
                            (if (equal mode "defun")
                                `(defun load-speed-path-loop () ,form)
                              form))
                           "\n"))
           (file (make-temp-file "load-speed-path-" nil ".el"))
           (instrument (and (getenv "LOAD_SPEED_PATH_CALLGRIND")
                            (fboundp 'pcf-ir-request)))
           (path (cond ((equal mode "eval") 'eval)
                       ((equal mode "defun") 'load-speed-path-loop)
                       ((fboundp 'nelisp--load-source-loader)
                        (nelisp--load-source-loader source))))
           start elapsed)
      (unwind-protect
          (progn
            (let ((coding-system-for-write 'utf-8-unix))
              (write-region source nil file nil 'silent))
            (when (equal mode "defun")
              (load file nil t t)
              (load-speed-path-callee-0))
            (when instrument (pcf-ir-request 0))
            (setq start (float-time))
            (cond
             ((equal mode "eval") (eval form t))
             ((equal mode "defun") (load-speed-path-loop))
             (t (load file nil t t)))
            (setq elapsed (- (float-time) start))
            (when instrument (pcf-ir-request 1))
            (princ (format "LOAD-SPEED-PATH %s %d %S %.3f us/call\n"
                           mode callees path (* elapsed 10.0))))
        (delete-file file)))))
