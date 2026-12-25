;;; par-evaltop.el --- top-level loop evaluation parity  -*- lexical-binding: t; -*-

(defun par-evaltop-print (label value)
  (prin1 (list label value))
  (terpri))

(defvar par-evaltop-special 'outside)

(par-evaltop-print
 'bindings
 (eval '(let (seen)
          (dotimes (i 70)
            (let ((value i))
              (push (lambda () value) seen))
            (setq i -1))
          (dolist (item '(a b c))
            (push (lambda () item) seen))
          (mapcar #'funcall
                  (list (nth 0 seen) (nth 1 seen) (nth 2 seen)
                        (nth 3 seen) (nth 20 seen) (nth 72 seen))))
       t))

(par-evaltop-print
 'dotimes-capture
 (eval '(let (captured)
          (dotimes (i 70)
            (when (memq i '(0 53 69))
              (push (lambda () i) captured)))
          (mapcar #'funcall (nreverse captured)))
       t))

(par-evaltop-print
 'special
 (list (eval '(let (seen)
                (dotimes (par-evaltop-special 70)
                  (when (memq par-evaltop-special '(0 53 69))
                    (push (symbol-value 'par-evaltop-special) seen)))
                (nreverse seen))
             t)
       par-evaltop-special))

(par-evaltop-print
 'local-special
 (eval '(progn
          (defvar par-evaltop-locally-special)
          (dotimes (i 70)
            (let ((par-evaltop-locally-special i))))
          (let ((par-evaltop-locally-special 71))
            (symbol-value 'par-evaltop-locally-special)))
       t))

(let ((env (list (cons 'limit 70) (cons 'count 0))))
  (par-evaltop-print
   'explicit-env
   (list (eval '(while (< count limit) (setq count (1+ count))) env)
         (cdr (assq 'count env)))))

(par-evaltop-print
 'nonlocal-exits
 (eval '(let (trace)
          (list (catch 'done
                  (dotimes (i 70)
                    (unwind-protect
                        (condition-case err
                            (cond ((= i 55) (throw 'done i))
                                  ((= i 52) (error "loop error")))
                          (error (push (cadr err) trace)))
                      (when (>= i 50) (push i trace)))))
                trace))
       t))

(par-evaltop-print
 'quit
 (eval '(let (cleaned)
          (list (condition-case nil
                    (dotimes (i 70)
                      (unwind-protect
                          (when (= i 54) (signal 'quit nil))
                        (setq cleaned i)))
                  (quit 'quit))
                cleaned))
       t))

(defun par-evaltop-target (i) (list 'old i))
(defun par-evaltop-around (original i) (cons 'advised (funcall original i)))

(par-evaltop-print
 'function-cell
 (eval '(let (seen)
          (dotimes (i 70)
            (when (= i 53)
              (fset 'par-evaltop-target (lambda (n) (list 'new n))))
            (when (= i 54)
              (advice-add 'par-evaltop-target :around #'par-evaltop-around))
            (when (and (>= i 52) (<= i 55))
              (push (par-evaltop-target i) seen)))
          (nreverse seen))
       t))
(advice-remove 'par-evaltop-target #'par-evaltop-around)

(defmacro par-evaltop-toggle () ''old)
(par-evaltop-print
 'macro-cell
 (eval '(let (seen)
          (dotimes (i 70)
            (when (= i 53)
              (fset 'par-evaltop-toggle '(macro lambda () ''new)))
            (when (and (>= i 52) (<= i 54))
              (push (par-evaltop-toggle) seen)))
          (nreverse seen))
       t))


(dolist (lexical '(nil t))
  (let ((file (make-temp-file "par-evaltop-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (format ";; -*- lexical-binding: %S; -*-\n" lexical))
            (insert "(let (seen)\n"
                    "  (dotimes (i 70)\n"
                    "    (when (= i 60)\n"
                    "      (setq seen (list i (boundp 'i) load-in-progress\n"
                    "                       (equal load-file-name "
                    (prin1-to-string file) ")))))\n"
                    "  (par-evaltop-print 'load seen))\n"))
          (load file nil t t))
      (delete-file file))))

(require 'edebug)
(defvar par-evaltop-edebug-result nil)
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(let ((i 0)) (while (< i 70) (setq i (1+ i)))"
          " (setq par-evaltop-edebug-result i))")
  (goto-char (point-min))
  (let ((edebug-all-forms t) (edebug-initial-mode 'Go-nonstop))
    (eval (edebug-read-and-maybe-wrap-form) t)))
(par-evaltop-print 'edebug par-evaltop-edebug-result)

(defvar par-evaltop-expansions 0)
(defvar par-evaltop-load-result nil)

(defun par-evaltop-load-form (form)
  (let ((file (make-temp-file "par-evaltop-eager-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";;; -*- lexical-binding: t; -*-\n")
            (prin1 form (current-buffer)))
          (load file nil t t))
      (delete-file file))))

(par-evaltop-load-form
 '(progn
    (defmacro par-evaltop-eager-macro ()
      (setq par-evaltop-expansions (1+ par-evaltop-expansions))
      ''initial)
    (let (values)
      (dotimes (i 4)
        (push (par-evaltop-eager-macro) values)
        (when (= i 1)
          (fset 'par-evaltop-eager-macro '(macro lambda () ''redefined))))
      (setq par-evaltop-load-result (nreverse values)))))
(par-evaltop-print 'eager-load
                   (list par-evaltop-expansions par-evaltop-load-result))

(defmacro par-evaltop-eager-failure ()
  (error "round2 macro failure"))

(par-evaltop-print
 'eager-load-error
 (condition-case err
     (par-evaltop-load-form
      '(dotimes (_ 0) (par-evaltop-eager-failure)))
   (error (string-prefix-p "Eager macro-expansion failure:" (cadr err)))))

(defvar par-evaltop-events nil)
(defvar par-evaltop-watched 0)
(defun par-evaltop-watch (_symbol value operation _where)
  (push (list value operation) par-evaltop-events))

(add-variable-watcher 'par-evaltop-watched #'par-evaltop-watch)
(unwind-protect
    (progn
      (eval '(let ((par-evaltop-watched 7))) t)
      (eval '(let ((other 0) (par-evaltop-watched 8)) nil) t)
      (par-evaltop-print 'watcher (nreverse par-evaltop-events)))
  (remove-variable-watcher 'par-evaltop-watched #'par-evaltop-watch))

(defvar par-evaltop-initializers 0)
(par-evaltop-print
 'empty-let
 (list (eval '(let ((value (setq par-evaltop-initializers 1))) nil) t)
       par-evaltop-initializers))

(par-evaltop-print
 'empty-let-error
 (condition-case err
     (eval '(let ((value (error "initializer")))) t)
   (error (cdr err))))

(par-evaltop-print
 'empty-let-constants
 (mapcar (lambda (name)
           (condition-case err
               (eval `(let ((,name 42)) nil) t)
             (setting-constant (car err))))
         '(nil t :keyword)))

(par-evaltop-print
 'push-loop
 (eval '(let ((sum 0))
          (dotimes (i 10000)
            (let (l)
              (push (% (* i 7919) 10007) l)
              (setq sum (+ sum (car l)))))
          sum)
       t))

(par-evaltop-print
 'buffer-state
 (with-temp-buffer
   (insert "alpha beta gamma")
   (goto-char (point-min))
   (re-search-forward "\\(alpha\\)")
   (let ((before (match-data t)))
     (eval '(let ((count 2))
              (dotimes (_ count) (forward-word 1)))
           t)
     (list (point) (equal (match-data t) before) (match-string 1)))))
