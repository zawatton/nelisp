;;; par-tramp-load1.el --- Apropos, hook and Tramp load parity -*- lexical-binding: t; -*-

(defun par-tramp-load1--row (label &rest values)
  (let ((print-escape-newlines t)) (prin1 (cons label values)))
  (terpri))

(let ((obarray (obarray-make))
      (case-fold-search t))
  (dolist (name '("par-tramp-load-z" "PAR-TRAMP-LOAD-A" "par-tramp-load-b"
                  "xpar-tramp-load-c" "x\npar-tramp-load-d"))
    (intern name))
  (fset (intern "par-tramp-load-z") #'ignore)
  (fset (intern "PAR-TRAMP-LOAD-A") #'ignore)
  (let ((prefix "\\`par-tramp-load-"))
    (par-tramp-load1--row 'apropos
                          (mapcar #'symbol-name (apropos-internal prefix)))
    (par-tramp-load1--row
     'apropos-predicate
     (mapcar #'symbol-name
             (apropos-internal prefix
                               (lambda (symbol)
                                 (and (functionp symbol)
                                      (= (match-beginning 0) 0)
                                      (= (match-end 0) 15)))))))
  (par-tramp-load1--row 'apropos-miss
                        (apropos-internal "\\`unmatched-"
                                          (lambda (_) (error "Unexpected match"))))
  (let ((case-fold-search nil))
    (par-tramp-load1--row 'apropos-sensitive
                          (mapcar #'symbol-name
                                  (apropos-internal "^par-tramp-load-")))))

;; The initial obarray is the native prefix path.  Include an ASCII case
;; variant, a non-ASCII fold equivalent and a non-prefix negative control.
(let* ((case-fold-search t)
       (upper (intern "SHARP-par-tramp-load1-z"))
       (lower (intern "sharp-par-tramp-load1-a"))
       (long-s (intern "ſharp-par-tramp-load1-m"))
       (decoy (intern "xsharp-par-tramp-load1-b"))
       (regexp "\\`sharp-par-tramp-load1-"))
  (par-tramp-load1--row
   'initial-obarray
   (mapcar (lambda (symbol)
             (cond ((eq symbol upper) 'upper)
                   ((eq symbol lower) 'lower)
                   ((eq symbol long-s) 'long-s)
                   ((eq symbol decoy) 'decoy)
                   (t (symbol-name symbol))))
           (apropos-internal regexp)))
  (let ((case-fold-search nil))
    (par-tramp-load1--row 'initial-obarray-sensitive
                          (equal (apropos-internal regexp) (list lower)))))
(with-temp-buffer
  (insert "needle")
  (goto-char (point-min))
  (re-search-forward "needle")
  (par-tramp-load1--row 'miss-match-data
                        (apropos-internal "\\`unmatched-par-tramp-load1-")
                        (match-data)))

(defvar par-tramp-load1-hook nil)
(defvar par-tramp-load1--second-hook nil)

(let* (calls
       (first (lambda () (push 'first calls) 'first-value))
       (last (lambda () (push 'last calls) 'last-value)))
  (set-default 'par-tramp-load1-hook (list first t last))
  (set-default 'par-tramp-load1--second-hook
               (lambda () (push 'second calls) 'second-value))
  (with-temp-buffer
    (setq-local par-tramp-load1-hook
                (list (lambda () (push 'before calls)) t
                      (lambda () (push 'after calls) 42)))
    (let ((result (run-hooks 'par-tramp-load1-hook 'par-tramp-load1--void
                             'par-tramp-load1--second-hook)))
      (par-tramp-load1--row 'hooks result (nreverse calls))))
  (setq calls nil)
  (let ((result (run-hooks 'par-tramp-load1--void 'par-tramp-load1--second-hook)))
    (par-tramp-load1--row 'single-hook result (nreverse calls))))

(require 'tramp)
(let ((reloaded (load "tramp" nil t)))
  (par-tramp-load1--row 'tramp reloaded
                        (mapcar #'featurep '(tramp tramp-cache tramp-compat trampver))
                        tramp-syntax tramp-prefix-format tramp-method-regexp
                        (and (boundp 'tramp--startup-hook) tramp--startup-hook)))
