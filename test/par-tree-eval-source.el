;;; par-tree-eval-source.el --- Source evaluator parity -*- lexical-binding: t; -*-

(defvar tree-par-special :global)
(defvar tree-par-expansions 0)

(defun tree-par-load (file body)
  ;; The require token in the fixture comment selects NeLisp's
  ;; incremental source evaluator even for these small files.
  (with-temp-file file (insert body))
  (load file nil t t))

(defun tree-par-read-special ()
  tree-par-special)

(defun tree-par-throw ()
  (throw 'tree-par-exit tree-par-special))

(defvar tree-par-frame nil)

(defun tree-par-failing-call (argument)
  (setq tree-par-frame (backtrace-frame 0 'tree-par-failing-call))
  (car argument))

(let ((file (make-temp-file "tree-eval-" nil ".el")))
  (unwind-protect
      (progn
        (dolist (mode '("nil" "t"))
          (tree-par-load
           file
           (concat ";;; -*- lexical-binding: " mode "; -*-\n;; require\n"
                   "(defun tree-par-source-reader () tree-par-local)\n"
                   "(defun tree-par-source-run ()\n"
                   "  (let ((tree-par-local :local)) (tree-par-source-reader)))\n"))
          (prin1 (condition-case failure (tree-par-source-run)
                   (void-variable failure)))
          (terpri))
        (dolist (value '(1 2))
          (eval `(defmacro tree-par-macro ()
                   (setq tree-par-expansions (1+ tree-par-expansions))
                   ,value)
                t)
          (tree-par-load
           file
           (concat ";;; -*- lexical-binding: t; -*-\n;; require\n"
                   "(progn (defun tree-par-eager () (tree-par-macro)))\n"))
          (prin1 (list tree-par-expansions (tree-par-eager) (tree-par-eager)
                       tree-par-expansions))
          (terpri)))
    (delete-file file)))

(let ((form (list 'tree-par-macro)))
  ;; The same form passed to eval is lazy even after two eager loads.
  (setq tree-par-expansions 0)
  (prin1 (list (eval form t) (eval form t) tree-par-expansions))
  (terpri))

(let ((closure (let ((captured :lexical))
                 (lambda ()
                   (let ((tree-par-special :bound))
                     (list captured (tree-par-read-special)))))))
  (prin1 (list (funcall closure) tree-par-special))
  (terpri))

(let (cleanup)
  (prin1
   (list
    (catch 'tree-par-exit
      (let ((tree-par-special :throw))
        (unwind-protect (tree-par-throw)
          (setq cleanup tree-par-special))))
    cleanup
    (condition-case failure
        (let ((tree-par-special :error))
          (unwind-protect (signal 'error '(tree-par-signal))
            (setq cleanup tree-par-special)))
      (error (list failure cleanup tree-par-special)))))
  (terpri))

(let ((environment (list (cons 'tree-par-local 10)
                         (cons 'tree-par-local 20) t)))
  (prin1 (list (eval '(setq tree-par-local (1+ tree-par-local)) environment)
               (eval 'tree-par-local environment)
               environment))
  (terpri))

(let ((debug-on-error t))
  (condition-case failure
      (tree-par-failing-call 42)
    (wrong-type-argument
     (prin1 (list tree-par-frame failure))
     (terpri))))
