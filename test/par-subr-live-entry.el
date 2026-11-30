;;; par-subr-live-entry.el --- Live function cells at GNU Bcall sites -*- lexical-binding: t; -*-

;; GNU 31.1 byte-compile of (lambda (k h) (gethash k h)) and of
;; (lambda (x) (vectorp x)) / (lambda (x) (arrayp x)).
(defconst par-subr-live-gethash
  (make-byte-code 514 (unibyte-string 192 2 2 34 135) [gethash] 5))
(defconst par-subr-live-vectorp
  (make-byte-code 257 (unibyte-string 192 1 33 135) [vectorp] 3))
(defconst par-subr-live-arrayp
  (make-byte-code 257 (unibyte-string 192 1 33 135) [arrayp] 3))

(defun par-subr-live-rebind (name caller arguments)
  (let* ((original (symbol-function name))
         (first (car arguments))
         (advice (lambda (next &rest args)
                   (if (eq (car args) first) 'advised (apply next args))))
         (before (apply caller arguments))
         after-fset after-alias after-advice)
    ;; Restrict the mutations to this call's input so advice and the
    ;; evaluator can keep using the primitive for their own work.
    (unwind-protect
        (progn
          (fset name (lambda (&rest args)
                       (if (eq (car args) first) 'fset (apply original args))))
          (setq after-fset (apply caller arguments))
          (fset 'par-subr-live-alias
                (lambda (&rest args)
                  (if (eq (car args) first) 'aliased (apply original args))))
          (defalias name 'par-subr-live-alias)
          (setq after-alias (apply caller arguments)))
      (fset name original))
    (unwind-protect
        (progn
          (advice-add name :around advice)
          (setq after-advice (apply caller arguments)))
      (advice-remove name advice)
      (fset name original))
    ;; Calling the saved object is a control for a stale direct entry.
    (prin1 (list name before after-fset after-alias after-advice
                 (apply caller arguments) (apply original arguments)))
    (terpri)))

(let ((key (make-symbol "par-subr-live-key"))
      (table (make-hash-table :test 'eq)))
  (puthash key 'original table)
  (par-subr-live-rebind 'gethash par-subr-live-gethash (list key table)))
(par-subr-live-rebind 'vectorp par-subr-live-vectorp (list (vector 1)))
(par-subr-live-rebind 'arrayp par-subr-live-arrayp (list (vector 1)))

;; The image baker temporarily rebinds fboundp and restores the object
;; returned by symbol-function. Exercise that representation at Bcall too.
(let* ((probe (make-symbol "par-subr-live-fboundp"))
       (caller (make-byte-code 257 (unibyte-string 192 1 33 135) [fboundp] 3)))
  (fset probe #'identity)
  (par-subr-live-rebind 'fboundp caller (list probe)))

;; Check the public function type and a truth table with GNU pseudovectors,
;; a dotted pair, and each marker insertion type.
(prin1 (mapcar (lambda (name) (subrp (symbol-function name)))
               '(arrayp sequencep bufferp markerp)))
(terpri)
(prin1
 (mapcar (lambda (x) (list (arrayp x) (sequencep x) (bufferp x) (markerp x)))
         (list nil '(a . b) 1 "text" [1] (bool-vector t nil)
               (make-char-table 'par-subr-live) (make-hash-table)
               (record 'par-subr-live 1) (current-buffer) (make-marker)
               (copy-marker (point) t))))
(terpri)

;; A native allocation through an argv entry and a wrong-arity call. Each
;; make-symbol call must return a distinct object even when the name agrees.
(let* ((caller (make-byte-code 257 (unibyte-string 192 1 33 135) [make-symbol] 3))
       (no-args (make-byte-code 0 (unibyte-string 192 32 135) [make-symbol] 2))
       (first (funcall caller "fresh"))
       (second (funcall caller "fresh")))
  (prin1 (list (symbol-name first) (eq first second)
               (condition-case err (funcall no-args)
                 (wrong-number-of-arguments (car err)))))
  (terpri))

;; A user-defined hash test must still call Lisp when the shared bytecode
;; caller reaches it after calling the same primitive on an ordinary table.
(let ((comparisons 0))
  (define-hash-table-test 'par-subr-live-comparison
    (lambda (left right)
      (setq comparisons (1+ comparisons))
      (string= left right))
    (lambda (_value) 0))
  (let ((table (make-hash-table :test 'par-subr-live-comparison)))
    (puthash (copy-sequence "key") 'value table)
    (setq comparisons 0)
    (prin1 (list (funcall par-subr-live-gethash (copy-sequence "key") table)
                 (> comparisons 0)))
    (terpri)))
