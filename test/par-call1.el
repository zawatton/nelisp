;;; par-call1.el --- Byte-code calls and cleanup parity -*- lexical-binding: t; -*-

(require 'debug)
(require 'seq)
(require 'cl-lib)

(defvar par-call1-state 'global)
(defvar par-call1-debug nil)

(defun par-call1-report (label result)
  (prin1 (list label result))
  (terpri))

(defalias 'par-call1-fixed
  (byte-compile
   '(lambda (a b c)
      (let ((original a))
        (setq a (copy-sequence a))
        (garbage-collect)
        (let ((frame (backtrace-frame 0 'par-call1-fixed)))
          (list (eq (nth 2 frame) original) (eq a original) a b c
                par-call1-state))))))

(defalias 'par-call1-flexible
  (byte-compile '(lambda (a &optional b &rest rest) (list a b rest))))

(defalias 'par-call1-alias 'par-call1-flexible)

(let ((fixed (byte-compile '(lambda (a b c) (par-call1-fixed a b c))))
      (optional (byte-compile '(lambda (a) (par-call1-alias a))))
      (rest (byte-compile '(lambda (a b c d) (par-call1-alias a b c d))))
      (invalid (byte-compile '(lambda (f x) (funcall f x))))
      (definition (symbol-function 'par-call1-flexible)))
  (with-temp-buffer
    (setq-local par-call1-state 'buffer)
    (let ((par-call1-state 'dynamic))
      (par-call1-report 'fixed (funcall fixed (vector "root") 2 3)))
    (par-call1-report 'buffer-local par-call1-state))
  (par-call1-report 'outside par-call1-state)
  (par-call1-report 'optional (funcall optional 1))
  (par-call1-report 'rest (funcall rest 1 2 3 4))
  (par-call1-report 'optional-after-rest (funcall optional 1))
  (advice-add 'par-call1-flexible :filter-return (lambda (x) (cons 'advice x)))
  (par-call1-report 'advice (funcall optional 1))
  (fset 'par-call1-flexible (lambda (x &rest args) (cons 'replacement (cons x args))))
  (par-call1-report 'redefined (funcall rest 1 2 3 4))
  (fset 'par-call1-flexible definition)
  (par-call1-report 'restored (funcall rest 1 2 3 4))
  (par-call1-report 'wrong-arity
                    (condition-case err
                        (funcall invalid 'par-call1-fixed 1)
                      (wrong-number-of-arguments
                       (list (car err)
                             (if (byte-code-function-p (nth 1 err))
                                 'byte-code
                               (nth 1 err))
                             (nth 2 err)))))
  (par-call1-report 'void
                    (condition-case err
                        (funcall invalid 'par-call1-undefined 1)
                      (void-function err)))
  (let ((debugger (lambda (&rest reason) (setq par-call1-debug (car reason)))))
    (unwind-protect
        (progn
          (debug-on-entry 'par-call1-flexible)
          (par-call1-report 'debugger (list (funcall rest 1 2 3 4) par-call1-debug)))
      (cancel-debug-on-entry 'par-call1-flexible))))

(defalias 'par-call1-exit
  (byte-compile
   '(lambda (kind)
      (if (eq kind 'throw)
          (throw 'par-call1-exit 'payload)
        (signal 'wrong-type-argument '(integerp payload))))))

(let ((run (byte-compile
            '(lambda (kind)
               (let ((par-call1-state 'inside))
                 (save-excursion
                   (save-match-data
                     (unwind-protect
                         (progn (goto-char 2)
                                (set-match-data '(1 2))
                                (par-call1-exit kind))
                       (insert "x")))))))))
  (with-temp-buffer
    (insert "abc")
    (goto-char 1)
    (set-match-data '(0 3))
    (par-call1-report 'throw (catch 'par-call1-exit (funcall run 'throw)))
    (par-call1-report 'signal
                      (condition-case err (funcall run 'signal)
                        (wrong-type-argument err)))
    (par-call1-report 'restoration
                      (list (point) (match-data t) (buffer-string) par-call1-state))))

(defun par-call1-control-fixture (form)
  (byte-compile
   `(lambda (origin other action exit)
      (set-buffer origin)
      (condition-case err
          (catch 'par-call1-control
            ,(funcall
              form
              '(progn
                 (pcase action
                   ('move (goto-char 2))
                   ('edit (goto-char 2) (insert "x")
                          (goto-char 7) (insert "y"))
                   ('switch (set-buffer other) (goto-char 3))
                   ('kill (kill-buffer origin) (set-buffer other))
                   ('narrow (narrow-to-region 2 5))
                   ('widen (widen))
                   ('match (string-match "\\(b\\)" "abc")))
                 (garbage-collect)
                 (pcase exit
                   ('throw (throw 'par-call1-control 'thrown))
                   ('signal (signal 'wrong-type-argument '(integerp payload)))
                   (_ 'returned)))))
        (wrong-type-argument err)))))

(defun par-call1-control-state (fixture action exit &optional narrow)
  (let ((origin (generate-new-buffer " *par-call1-origin*"))
        (other (generate-new-buffer " *par-call1-other*"))
        (old-match (match-data)))
    (unwind-protect
        (progn
          (with-current-buffer origin
            (insert "abcdef")
            (when narrow (narrow-to-region 2 6))
            (goto-char 4))
          (with-current-buffer other (insert "123456") (goto-char 2))
          (set-match-data '(1 5))
          (let ((value (funcall fixture origin other action exit)))
            (list value
                  (cond ((eq (current-buffer) origin) 'origin)
                        ((eq (current-buffer) other) 'other))
                  (point) (point-min) (point-max)
                  (and (buffer-live-p origin)
                       (with-current-buffer origin (point)))
                  (save-restriction (widen) (buffer-string))
                  (match-data t))))
      (set-match-data old-match)
      (when (buffer-live-p origin) (kill-buffer origin))
      (when (buffer-live-p other) (kill-buffer other)))))

(dolist (scope '((excursion . (lambda (body)
                               `(save-excursion (save-excursion ,body))))
                 (current-buffer . (lambda (body)
                                     `(save-current-buffer
                                        (with-current-buffer origin ,body))))
                 (restriction . (lambda (body)
                                  `(save-restriction
                                     (save-restriction ,body))))
                 (match-data . (lambda (body)
                                 `(save-match-data
                                    (save-match-data ,body))))))
  (let ((fixture (par-call1-control-fixture (cdr scope))))
    (dolist (action (pcase (car scope)
                      ('excursion '(move edit switch kill))
                      ('current-buffer '(switch kill))
                      ('restriction '(narrow widen edit switch kill))
                      ('match-data '(match))))
      (dolist (exit '(normal throw signal))
        (par-call1-report
         (list (car scope) action exit)
         (par-call1-control-state fixture action exit
                                  (and (eq (car scope) 'restriction)
                                       (not (eq action 'narrow)))))))))


(defvar par-call1-cleanup-log nil)

(let ((fixture
       (byte-compile
        '(lambda (body-exit cleanup-exit)
           (catch 'par-call1-cleanup
             (condition-case err
                 (let ((par-call1-state 'outer))
                   (unwind-protect
                       (let ((par-call1-state 'inner))
                         (unwind-protect
                             (pcase body-exit
                               ('throw (throw 'par-call1-cleanup 'body-throw))
                               ('signal (signal 'wrong-type-argument '(integerp body)))
                               (_ 'returned))
                           (garbage-collect)
                           (push (list 'inner par-call1-state) par-call1-cleanup-log)
                           (pcase cleanup-exit
                             ('throw (throw 'par-call1-cleanup 'cleanup-throw))
                             ('signal (signal 'wrong-type-argument '(integerp cleanup))))))
                     (garbage-collect)
                     (push (list 'outer par-call1-state) par-call1-cleanup-log)))
               (wrong-type-argument err)))))))
  (dolist (exits '((normal normal) (throw normal) (signal normal)
                   (throw signal) (signal throw)))
    (let ((par-call1-cleanup-log nil))
      (par-call1-report (cons 'unwind exits)
                        (list (funcall fixture (car exits) (cadr exits))
                              (reverse par-call1-cleanup-log)
                              par-call1-state)))))

(defvar par-call1-advice-log nil)

(defalias 'par-call1-advice-target
  (byte-compile '(lambda (x y)
                   (push 'body par-call1-advice-log)
                   (garbage-collect)
                   (list x y))))

(let ((call (byte-compile '(lambda (fn args) (apply fn args))))
      (before (lambda (&rest args) (push (cons 'before args) par-call1-advice-log)))
      (after (lambda (&rest args) (push (cons 'after args) par-call1-advice-log)))
      (around (lambda (fn &rest args)
                (push (cons 'around args) par-call1-advice-log)
                (apply fn args)))
      (filter (lambda (result) (cons 'filter result))))
  (dolist (kind '(:before :after :around :filter-return))
    (let ((advice (pcase kind (:before before) (:after after)
                         (:around around) (:filter-return filter)))
          (par-call1-advice-log nil))
      (advice-add 'par-call1-advice-target kind advice)
      (unwind-protect
          (par-call1-report (list 'apply kind)
                            (list (funcall call 'par-call1-advice-target '(1 2))
                                  (reverse par-call1-advice-log)))
        (advice-remove 'par-call1-advice-target advice))))
  (par-call1-report 'apply-improper
                    (condition-case err
                        (funcall call 'par-call1-advice-target '(1 . 2))
                      (wrong-type-argument err))))

(let ((run (byte-compile
            '(lambda (kind input)
               (let ((seen nil)
                     (offset 10))
                 (let ((fn (lambda (x)
                             (garbage-collect)
                             (push x seen)
                             (+ offset x))))
                   (list (pcase kind
                           ('mapcar (mapcar fn input))
                           ('mapc (mapc fn input))
                           ('dolist (dolist (x input) (funcall fn x)))
                           ('seq-do (progn (seq-do fn input) nil))
                           ('cl-loop (cl-loop for x in input collect (funcall fn x))))
                         (reverse seen))))))))
  (dolist (kind '(mapcar mapc dolist seq-do cl-loop))
    (par-call1-report kind (funcall run kind '(1 2 3)))))

(let ((run (byte-compile
            '(lambda ()
               (save-match-data
                 (save-match-data
                   (goto-char (point-min))
                   (insert "x")
                   (string-match "b" "abc")
                   (garbage-collect)
                   (match-data t)))))))
  (with-temp-buffer
    (insert "abcdef")
    (goto-char 1)
    (re-search-forward "b")
    (par-call1-report 'match-data-markers (list (funcall run) (match-beginning 0)
                                               (match-end 0) (buffer-string)))))

(let ((runner (byte-compile '(lambda (xs) (mapcar 'par-call1-replacing-callback xs))))
      (replacement (lambda (x) (list 'new x))))
  (fset 'par-call1-replacing-callback
        (lambda (x)
          (fset 'par-call1-replacing-callback replacement)
          (garbage-collect)
          (list 'old x)))
  (unwind-protect
      (par-call1-report 'mapcar-redefinition (funcall runner '(1 2 3)))
    (fmakunbound 'par-call1-replacing-callback)))

(let ((apply-one (byte-compile '(lambda (fn args) (apply fn args))))
      (cycle (list 1 2)))
  (setcdr (cdr cycle) cycle)
  (par-call1-report 'apply-circular
                    (condition-case err (funcall apply-one #'+ cycle)
                      (circular-list (list (car err) (eq (cadr err) cycle)))))
  (let ((apply-leading (byte-compile '(lambda (args) (apply #'list 1 args)))))
    (par-call1-report 'apply-leading
                      (list (funcall apply-leading nil)
                            (funcall apply-leading '(2))
                            (funcall apply-leading '(2 3)))))
  (par-call1-report 'apply-empty (funcall apply-one #'list nil)))

(defun par-call1-cleanup-frame ()
  (garbage-collect)
  (let ((frame (backtrace-frame 1 'par-call1-cleanup-frame)))
    (list (car frame) (byte-code-function-p (nth 1 frame)) (cddr frame))))

(let ((run (byte-compile
            '(lambda (kind)
               (unwind-protect
                   (if (eq kind 'throw)
                       (throw 'par-call1-frame 'thrown)
                     'returned)
                 (push (par-call1-cleanup-frame) par-call1-cleanup-log))))))
  (dolist (kind '(normal throw))
    (let ((par-call1-cleanup-log nil))
      (par-call1-report
       (list 'cleanup-frame kind)
       (list (catch 'par-call1-frame (funcall run kind)) par-call1-cleanup-log)))))

(defalias 'par-call1-symbol-cleanup
  (lambda () (push 'symbol par-call1-cleanup-log)))

(dolist (cleanup '(par-call1-symbol-cleanup
                   ((push 'forms par-call1-cleanup-log))))
  (let ((par-call1-cleanup-log nil))
    ;; Constants 0/1, Bunwind-protect, Bunbind1, Breturn.
    (par-call1-report
     'legacy-cleanup
     (list (funcall (make-byte-code nil (unibyte-string 192 142 193 41 135)
                                   (vector cleanup 'returned) 1))
           par-call1-cleanup-log))))

(let ((caller (byte-compile '(lambda (fn args) (apply fn args))))
      (target (byte-compile '(lambda (&rest xs) xs))))
  (dolist (args '(nil (1) (1 2) (1 . 2) 42))
    (par-call1-report (list 'apply-spread args)
                      (condition-case err (funcall caller target args)
                        (wrong-type-argument err)))))

(defalias 'par-call1-fx-spread (eval '(lambda (target args) (apply target args)) t))
(when (fboundp 'nelisp--fx-register)
  (nelisp--fx-register 'par-call1-fx-spread)
  (let* ((closure (nelisp--closure-cons (symbol-function 'par-call1-fx-spread)))
         (record (gethash (nthcdr 3 closure) nelisp--fx-table)))
    (unless (vectorp record)
      (error "Expected FX coverage for par-call1-fx-spread"))))

(let ((target (byte-compile '(lambda (&rest xs) xs))))
  (dolist (args '((1) (1 2) (1 . 2) 42))
    (par-call1-report (list 'fx-apply-spread args)
                      (condition-case err (par-call1-fx-spread target args)
                        (wrong-type-argument err)))))


(let ((run (byte-compile
            '(lambda (input)
               (mapcar (lambda (x) (garbage-collect) x) input))))
      (input (list 'a 'b 'c)))
  (let ((output (funcall run input)))
    (garbage-collect)
    (setcar (cdr output) 'changed)
    (par-call1-report 'mapcar-fresh (list input output))))
