;;; prelude-order.el --- Uses before definition in the reader prelude -*- lexical-binding: t; -*-

;; The reader prelude is replayed form by form at boot.  A top-level form that
;; calls, at load, a name defined by a later form fails with void-function.
;; List every such use at once:
;;
;;   emacs --batch -Q -L lisp -L scripts -L src \
;;     -l scripts/nelisp-standalone-build.el -l tools/ai/prelude-order.el \
;;     -f prelude-order-batch
;;
;; Direct uses are certain.  "via" uses go through the bodies of prelude
;; functions on every branch, so some of them are never taken at boot.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'backquote)

(defconst prelude-order--implied '((setq-default set-default))
  "Forms which call another function by name.")

(defconst prelude-order--native
  '(and append defalias fset ignore make-hash-table prog1 require)
  "Names the reader has before the prelude although a later form redefines them.
Each was checked by a boot which passed their first use.")

(defconst prelude-order--reviewed
  '(match-beginning pcase--expand-\` help--key-description-fontified
    cconv--interactive-helper)
  "Direct uses on a branch which the boot does not take.")

(defconst prelude-order--appliers
  '(funcall apply mapcar mapc mapcan maphash mapatoms mapconcat sort)
  "Functions which call a #\='NAME argument.")

(defconst prelude-order--defining
  '(defun defmacro defsubst cl-defun cl-defmacro cl-defsubst define-inline
     cl-defgeneric cl-defmethod))

(defvar prelude-order--defs nil)     ; name -> first defining form index
(defvar prelude-order--bodies nil)   ; name -> body of the first definition

(defun prelude-order--define (name index body)
  (when (and name (symbolp name) (not (gethash name prelude-order--defs)))
    (puthash name index prelude-order--defs)
    (puthash name body prelude-order--bodies)))

(defun prelude-order--templates (body)
  "BODY with each backquoted template also given as a form to evaluate."
  (let (templates)
    (cl-labels ((scan (x)
                  (when (consp x)
                    (when (eq (car x) backquote-backquote-symbol)
                      (push (cadr x) templates))
                    (scan (car x))
                    (scan (cdr x)))))
      (scan body))
    (append body templates)))

(defun prelude-order--collect (form index)
  "Record the names FORM, top-level form INDEX, defines."
  (when (and (consp form) (proper-list-p form))
    (pcase form
      (`(,(pred (lambda (h) (memq h prelude-order--defining))) ,name . ,rest)
       (prelude-order--define
        name index
        (if (memq (car form) '(defmacro cl-defmacro))
            ;; A use of the macro runs its expansion too.
            (prelude-order--templates (cdr rest))
          (cdr rest))))
      (`(,(or 'defalias 'fset) (quote ,name) ,value . ,_)
       (prelude-order--define name index
                              (pcase value
                                (`(function (lambda ,_ . ,body)) body)
                                (`(lambda ,_ . ,body) body)
                                (_ (list (list 'funcall value))))))
      (`(,(or 'quote 'function) . ,_) nil)
      (_ (dolist (x form) (prelude-order--collect x index))))))

(defun prelude-order--calls (form acc)
  "Push onto ACC the names evaluating FORM calls.  Return ACC."
  (cond
   ((not (and (consp form) (symbolp (car form)) (proper-list-p form)))
    (when (and (consp form) (consp (car form)) (proper-list-p form))
      (dolist (x (cdr form)) (setq acc (prelude-order--calls x acc))))
    acc)
   (t
    (pcase form
      (`(quote . ,_) acc)
      ;; A bare #'NAME is only a reference.
      (`(function . ,_) acc)
      (`(,(or 'lambda 'declare 'interactive) . ,_) acc)
      (`(,(pred (lambda (h) (memq h prelude-order--defining))) . ,_) acc)
      (`(,(or 'defvar 'defconst) ,_ . ,rest)
       (if rest (prelude-order--calls (car rest) acc) acc))
      (`(,(pred (lambda (h) (eq h backquote-backquote-symbol))) ,x)
       (prelude-order--unquoted x acc))
      (`(,(or 'let 'let*) ,binds . ,body)
       (dolist (b (and (proper-list-p binds) binds))
         (when (consp b) (setq acc (prelude-order--calls (cadr b) acc))))
       (prelude-order--seq body acc))
      (`(cond . ,clauses)
       (dolist (c clauses acc) (setq acc (prelude-order--seq c acc))))
      (`(condition-case ,_ ,body . ,handlers)
       (setq acc (prelude-order--calls body acc))
       (dolist (h handlers acc)
         (setq acc (prelude-order--seq (cdr-safe h) acc))))
      (`(,head . ,args)
       (setq acc (cons head acc))
       (dolist (n (cdr (assq head prelude-order--implied))) (push n acc))
       (when (memq head prelude-order--appliers)
         (dolist (a args)
           (when (and (eq (car-safe a) 'function) (symbolp (cadr a)))
             (push (cadr a) acc))))
       (prelude-order--seq args acc))))))

(defun prelude-order--tested (form)
  "Names FORM asks `fboundp' about.  It may not call them when they are unbound."
  (let (names)
    (while (consp form)
      (if (and (eq (car form) 'fboundp) (eq (car-safe (car-safe (cdr form))) 'quote))
          (push (cadr (cadr form)) names)
        (when (consp (car form))
          (setq names (nconc (prelude-order--tested (car form)) names))))
      (setq form (cdr form)))
    names))

(defun prelude-order--seq (forms acc)
  (when (proper-list-p forms)
    (dolist (x forms) (setq acc (prelude-order--calls x acc))))
  acc)

(defun prelude-order--unquoted (x acc)
  (cond ((memq (car-safe x) (list backquote-unquote-symbol backquote-splice-symbol)) (prelude-order--calls (cadr x) acc))
        ((consp x) (prelude-order--unquoted
                    (cdr x) (prelude-order--unquoted (car x) acc)))
        (t acc)))

(defun prelude-order-find (forms builtins)
  "Return (INDEX NAME DEFINITION-INDEX PATH) for early uses in FORMS.
Names in BUILTINS exist before the prelude."
  (let ((prelude-order--defs (make-hash-table :test 'eq))
        (prelude-order--bodies (make-hash-table :test 'eq))
        (found nil) (reported (make-hash-table :test 'eq)))
    (cl-loop for form in forms for i from 0
             do (prelude-order--collect form i))
    (cl-loop
     for form in forms for i from 0
     do (let ((seen (make-hash-table :test 'eq))
              (queue (mapcar (lambda (n) (list n))
                             (delete-dups (prelude-order--calls form nil)))))
          (while queue
            (let* ((item (pop queue))
                   (name (car item))
                   (at (gethash name prelude-order--defs)))
              (unless (or (gethash name seen) (memq name builtins)
                          (memq name prelude-order--native)
                          (memq name (prelude-order--tested form)))
                (puthash name t seen)
                (cond
                 ((null at))
                 ((> at i)
                  (unless (gethash name reported)
                    (puthash name t reported)
                    (push (list i name at (reverse (cdr item))) found)))
                 (t (dolist (n (delete-dups
                                (prelude-order--seq
                                 (gethash name prelude-order--bodies) nil)))
                      (setq queue (nconc queue (list (cons n item))))))))))))
    (nreverse found)))

(defun prelude-order-batch ()
  "Print the early uses of the composed prelude.  Exit 1 on a direct one."
  (let* ((source (nelisp-standalone--reader-repl-prelude-source))
         ;; Read it back from a file, as the build writes it: inserting the
         ;; string keeps raw bytes the reader rejects.
         (file (make-temp-file "prelude-order" nil ".el" source))
         (forms (with-temp-buffer
                  (insert-file-contents file)
                  (goto-char (point-min))
                  (let (acc)
                    (condition-case nil
                        (while t (push (read (current-buffer)) acc))
                      (end-of-file (nreverse acc))))))
         (found (prelude-order-find forms nelisp-standalone--reader-builtins))
         (direct 0))
    (delete-file file)
    (dolist (f found)
      (pcase-let ((`(,i ,name ,at ,path) f))
        (unless (or path (memq name prelude-order--reviewed))
          (setq direct (1+ direct)))
        (princ (format "%s form %d uses %s, defined by form %d%s\n"
                       (if path "via   " "direct") i name at
                       (if path (format " through %s" path) "")))))
    (princ (format "prelude-order: %d forms, %d direct, %d via\n"
                   (length forms) direct (- (length found) direct)))
    (kill-emacs (if (> direct 0) 1 0))))

;;; prelude-order.el ends here
