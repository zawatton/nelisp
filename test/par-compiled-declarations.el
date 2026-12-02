;;; par-compiled-declarations.el --- Declarations with GNU bytecode calling conventions -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'easy-mmode)
(require 'oclosure)

(defun par-compiled-declarations-row (label value)
  (prin1 (list label value))
  (terpri))

;; GNU emits calls to custom-declare-* with the name and initial forms quoted.
(defgroup par-compiled-declarations nil "Compiled declaration group." :group 'lisp)
(defcustom par-compiled-declarations-option (+ 3 4) "Compiled option."
  :type 'integer :group 'par-compiled-declarations)
(defface par-compiled-declarations-face '((t (:weight bold))) "Compiled face."
  :group 'par-compiled-declarations)
(par-compiled-declarations-row
 'custom
 (list par-compiled-declarations-option
       (get 'par-compiled-declarations-option 'custom-type)
       (get 'par-compiled-declarations 'group-documentation)
       (get 'par-compiled-declarations-face 'face-defface-spec)))

(define-minor-mode par-compiled-declarations-mode "Compiled local mode.")
(defun par-compiled-declarations-turn-on () (par-compiled-declarations-mode 1))
(define-globalized-minor-mode par-compiled-declarations-global-mode
  par-compiled-declarations-mode par-compiled-declarations-turn-on)
(par-compiled-declarations-row
 'modes
 (list (commandp 'par-compiled-declarations-global-mode)
       (with-temp-buffer
         (par-compiled-declarations-mode 1)
         (prog1 par-compiled-declarations-mode
           (par-compiled-declarations-mode -1)))
       par-compiled-declarations-mode))

(cl-defstruct par-compiled-declarations-record value)
(oclosure-define (par-compiled-declarations-closure
                  (:predicate par-compiled-declarations-closure-p)))
(let ((fn (oclosure-lambda (par-compiled-declarations-closure) (x) (1+ x))))
  (par-compiled-declarations-row
   'classes
   (list (par-compiled-declarations-record-value
          (make-par-compiled-declarations-record :value 4))
         (and (par-compiled-declarations-closure-p fn) t)
         (funcall fn 4))))

(define-obsolete-function-alias 'par-compiled-declarations-old-fn #'identity "31.1")
(defvar par-compiled-declarations-new 11)
(define-obsolete-variable-alias 'par-compiled-declarations-old
  'par-compiled-declarations-new "31.1")
(make-obsolete-variable 'par-compiled-declarations-new 'par-compiled-declarations-option "31.1")
(par-compiled-declarations-row
 'obsolete
 (list (par-compiled-declarations-old-fn 3)
       (symbol-value 'par-compiled-declarations-old)
       (car (get 'par-compiled-declarations-old-fn 'byte-obsolete-info))
       (car (get 'par-compiled-declarations-new 'byte-obsolete-variable))))

(autoload 'par-compiled-declarations-autoload "par-compiled-declarations-target"
  "Deferred function." t)
(let ((cell (symbol-function 'par-compiled-declarations-autoload)))
  (par-compiled-declarations-row
   'autoload
   (list (autoloadp cell) (nth 1 cell)
         (documentation 'par-compiled-declarations-autoload t) (nth 3 cell))))

(eval-and-compile (defvar par-compiled-declarations-phase 2))
(par-compiled-declarations-row
 'phases (+ par-compiled-declarations-phase (eval-when-compile (+ 3 4))))

(let (bad)
  (mapatoms
   (lambda (name)
     (when (and (default-boundp name)
                (get name 'standard-value)
                (eq (car-safe (default-value name)) 'funcall))
       (push name bad))))
  (par-compiled-declarations-row 'unevaluated-options (sort bad #'string<)))
