;;; par-closure-env.el --- interpreted closure environments -*- lexical-binding: t; -*-

(require 'oclosure)

(defun par-closure-env-row (name value)
  (princ name)
  (princ " ")
  (prin1 value)
  (terpri))

(defun par-closure-env-slot (form env)
  (aref (eval form env) 2))

(par-closure-env-row "explicit markers with local binding"
                     (par-closure-env-slot '(let ((a 1)) (lambda () a)) '(q1 q2 t)))
(par-closure-env-row "plain lexical environment"
                     (par-closure-env-slot '(let ((a 1) (b 2)) (lambda () a)) t))
(par-closure-env-row "markers only"
                     (par-closure-env-slot '(lambda () a) '(q1 q2 t)))
(par-closure-env-row "unused bindings"
                     (par-closure-env-slot '(lambda () 1) '((z . 3) q1)))
(par-closure-env-row "formal shadows explicit binding"
                     (par-closure-env-slot '(lambda (a) a) '((a . 1) q1 t)))
(let ((slot (let ((macroexpand-all-environment
                   (list (cons 'function (lambda (_) 7)))))
              (par-closure-env-slot '(let ((a 1)) (lambda () a)) '(q1 q2 t)))))
  (par-closure-env-row "local expander overrides closure analysis" slot))
(let ((env (list 'q1 'q2 t)))
  (par-closure-env-row "marker-only list identity"
                       (eq (par-closure-env-slot '(lambda () 1) env) env)))
(par-closure-env-row "nonfinal literal cannot discard captures"
                     (par-closure-env-slot '(lambda () 0 a) '((a . 1) q1 t)))
(par-closure-env-row "duplicate markers without final t"
                     (par-closure-env-slot '(lambda () 1) '(q2 q1 q2)))
(par-closure-env-row "first duplicate wins"
                     (par-closure-env-slot '(lambda () a) '((a . 1) (a . 2) q1 t)))
(par-closure-env-row "capture order"
                     (par-closure-env-slot '(lambda () (list a b))
                                           '((a . 1) (unused . 2) (b . 3) t)))

(let* ((outer (eval '(lambda (b)
                      (let ((c 3))
                        (lambda () (list a b c))))
                    '((unused . 10) q1 (a . 1) t)))
       (inner (funcall outer 2)))
  (par-closure-env-row "nested pair capture"
                       (list (aref outer 2) (aref inner 2) (funcall inner))))

(let* ((outer (eval '(lambda () (defvar par-closure-env-late) (lambda () 1))
                    '(q1 q2 q1 t)))
       (inner (funcall outer)))
  (par-closure-env-row "nested declarations kept"
                       (list (aref outer 2) (aref inner 2))))

(let ((closure
       (eval '(let ((a 4))
                (defvar par-closure-env-used)
                (defvar par-closure-env-unused)
                (lambda ()
                  (let ((par-closure-env-used a))
                    (symbol-value 'par-closure-env-used))))
             '(q1 t))))
  (par-closure-env-row "only the used declaration"
                       (list (aref closure 2) (funcall closure)
                             (boundp 'par-closure-env-used))))

(defvar par-closure-env-dynamic 1)
(let ((closure (eval '(lambda () par-closure-env-dynamic) nil)))
  (par-closure-env-row "dynamic evaluation"
                       (list closure (let ((par-closure-env-dynamic 2))
                                       (funcall closure)))))

(let ((closure (eval '(let ((a 1) (b 2))
                        (lambda () :closure-dont-trim-context a))
                     '((z . 3) q1 q1 t))))
  (par-closure-env-row "untrimmed closure" (list closure (funcall closure))))
(par-closure-env-row "untrimmed plain lexical environment"
                     (par-closure-env-slot
                      '(let ((a 1) (b 2)) (lambda () :closure-dont-trim-context a))
                      t))
(let ((closure (eval '(let ((a 1) (b 2))
                        (lambda () "Keep both bindings." (interactive)
                          :closure-dont-trim-context a))
                     t)))
  (par-closure-env-row "untrimmed after metadata"
                       (list (aref closure 1) (aref closure 2) (aref closure 4)
                             (funcall closure))))
(let ((closure (eval '(lambda () (interactive) :closure-dont-trim-context 1)
                     '(q1 t))))
  (par-closure-env-row "untrimmed marker list after interactive"
                       (list (aref closure 1) (aref closure 2) (funcall closure))))
(par-closure-env-row "literal keyword"
                     (funcall (eval '(lambda () :closure-dont-trim-context)
                                    '((z . 3) q1 t))))

(let* ((binding (list (cons 'a 1) 'q1 t))
       (read (eval '(lambda () a) binding))
       (write (eval '(lambda (n) (setq a n)) binding))
       (same (eval '(lambda () a) '((a . 5) (unused . 2) t)))
       (plain (eval '(let ((a 5)) (lambda () a)) t)))
  (funcall write 5)
  (par-closure-env-row "shared pair and equal"
                       (list (cdr (car binding)) (prin1-to-string read)
                             (equal read same) (equal read plain)
                             (eq read same))))

(defvar par-closure-env-expansions 0)
(defmacro par-closure-env-read-a ()
  (setq par-closure-env-expansions (1+ par-closure-env-expansions))
  'a)
(let ((closure (eval '(lambda () (par-closure-env-read-a))
                     '((a . 6) (unused . 9) t))))
  (par-closure-env-row "macro expanded at creation"
                       (list (aref closure 1) (aref closure 2)
                             par-closure-env-expansions
                             (funcall closure) par-closure-env-expansions)))

(let ((command (eval '(lambda (n)
                        "Capture a binding in the interactive specification."
                        (interactive (list a))
                        n)
                     '((a . 7) (unused . 9) t))))
  (par-closure-env-row "interactive capture"
                       (list (aref command 2) (aref command 5)
                             (eval (aref command 5) (aref command 2))
                             (funcall command 8))))

(oclosure-define (par-closure-env-type (:predicate par-closure-env-type-p))
  first second)
(let ((typed (eval '(oclosure-lambda
                       (par-closure-env-type (first a) (second b)) ()
                       (list second first))
                   '((a . 8) (b . 9) (unused . 10) t))))
  (par-closure-env-row "oclosure slots"
                       (list (par-closure-env-type-p typed)
                             (aref typed 2) (aref typed 4)
                             (funcall typed))))

(defvar-local par-closure-env-buffer-value 0)
(defun par-closure-env-target (n)
  (+ n par-closure-env-buffer-value))
(defun par-closure-env-advice (old n)
  (1+ (funcall old n)))
(let ((closure (eval '(lambda () (par-closure-env-target a))
                     '((a . 10) unused t))))
  (with-temp-buffer
    (setq par-closure-env-buffer-value 2)
    (insert "abc")
    (goto-char 2)
    (string-match "\\(a\\)" "ba")
    (unwind-protect
        (progn
          (advice-add 'par-closure-env-target :around #'par-closure-env-advice)
          (par-closure-env-row "live advice and buffer state"
                               (list (funcall closure) (point) (match-data t))))
      (advice-remove 'par-closure-env-target #'par-closure-env-advice)))
  (fset 'par-closure-env-target (lambda (n) (* n 2)))
  (par-closure-env-row "live redefinition" (funcall closure)))
