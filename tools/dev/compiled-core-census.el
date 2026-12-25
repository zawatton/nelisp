;;; compiled-core-census.el --- Runtime image function cells -*- lexical-binding: t; -*-

;; Load immediately after nemacs-runtime-dump-reinit.  Print one row per
;; fbound symbol with the function cell classification and defining file.
;; Macro cells are classified by their expanders; aliases are independent
;; cells.  Only a live negative native selector identifies a selected FXIR row.
;; A candidate may still compile on a later first call.
;; Print the raw predicates separately before advice and provenance lookups,
;; which can load additional libraries.
(let ((total 0) (interpreted 0) (bytecode 0))
  (mapatoms
   (lambda (name)
     (when (fboundp name)
       (let* ((cell (symbol-function name))
              (fn (if (eq (car-safe cell) 'macro) (cdr cell) cell)))
         (setq total (1+ total))
         (when (interpreted-function-p fn) (setq interpreted (1+ interpreted)))
         (when (byte-code-function-p fn) (setq bytecode (1+ bytecode)))))))
  (message "Function cells: total=%d interpreted-function-p=%d byte-code-function-p=%d"
           total interpreted bytecode))

(let ((rows (make-hash-table :test 'eq))
      (print-escape-newlines t)
      (print-escape-control-characters t))
  (when (boundp 'nelisp-nc--table)
    (dolist (row nelisp-nc--table)
      (unless (memq :mutant row) (puthash (car row) t rows))))
  (mapatoms
   (lambda (name)
     (when (fboundp name)
       (let* ((cell (symbol-function name))
              (fn (if (eq (car-safe cell) 'macro) (cdr cell) cell))
              (source (if (fboundp 'nelisp-nc--closure-list)
                          (nelisp-nc--closure-list fn) fn))
              (record (and (eq (car-safe source) 'closure)
                           (boundp 'nelisp--fx-table)
                           (gethash (nthcdr 3 source) nelisp--fx-table)))
              (class
               (cond
                ((and (fboundp 'advice--p)
                      ;; Some NeLisp compatibility oclosures lack a class.
                      (ignore-errors (advice--p fn)))
                 'advised)
                ((subrp fn) 'subr)
                ((byte-code-function-p fn) 'bytecode)
                ((or (interpreted-function-p fn) (eq (car-safe fn) 'lambda))
                 (cond
                  ((and (vectorp record) (integerp (aref record 1))
                        (<= (aref record 1) -16)) 'native-fxir)
                  ((and (vectorp record) (integerp (aref record 1))
                        (or (>= (aref record 1) 0)
                            (memq (aref record 1) '(-2 -3)))) 'word-vm)
                  ((gethash name rows) 'interpreted-row-candidate)
                  (t 'interpreted)))
                ((symbolp fn) 'alias)
                ((autoloadp fn) 'autoload)
                (t (type-of fn)))))
         (princ (format "%S\t%S\t%s\n" name class
                        (or (ignore-errors (symbol-file name 'defun)) "-"))))))))

;;; compiled-core-census.el ends here
