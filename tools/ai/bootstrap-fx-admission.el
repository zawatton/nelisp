;;; bootstrap-fx-admission.el --- Bake-time closure admission -*- lexical-binding: t; -*-

(defun nelisp-bootstrap-fx--admission (closure &optional template)
  "Return a rejection reason, or nil if CLOSURE and nested lambdas admit.
Inspect the compiler's IR, so macro expansion and lexical capture rules
are exactly those used by FX. Never execute a user callback.
TEMPLATE uses the same captured-cell mode as prepared inner lambdas."
  (let* ((nelisp-fx-enabled t)
         (env (nth 1 closure))
         (captures (cl-count-if #'consp env))
         (body (nthcdr 3 closure))
         (nelisp--fx-want-ir t))
    (cond
     ((> captures nelisp--fx-cap-max)
      (format "FX cannot admit: captures %d > %d" captures nelisp--fx-cap-max))
     (t
      ;; Use an independent body key: a probe must not replace a live record.
      (setq closure (cons 'closure (cons env (cons (nth 2 closure) (copy-sequence body)))))
      (setq body (nthcdr 3 closure))
      (let ((nelisp--fx-template-body (and template body)))
        (nelisp--fx-register-fn nil closure t))
      (let ((record (gethash body nelisp--fx-table)))
        (if (not (and (vectorp record)
                      (nemacs-runtime-dump--fx-shape-p record closure)))
            "FX cannot admit: compiler rejected closure"
          (let* ((code (aref record 0))
                 (todo (list (gethash code nelisp--fx-ir-table)))
                 reason)
            (while (and todo (not reason))
              (let ((node (pop todo)))
                (when (consp node)
                  (if (and (eq (car node) :call)
                           (let ((site (aref code (nth 1 node))))
                             (and (vectorp site) (eq (aref site 0) 'nelisp--fx-lambda))))
                      (let* ((site (aref code (nth 1 node)))
                             (names (aref site 5))
                             (form (aref code (nth 1 (nth 3 node))))
                             (outer (aref code (nth 1 (nth 4 node))))
                             (pairs (mapcar (lambda (name) (cons name nil)) names))
                             (inner (nelisp--closure-cons (eval form (append pairs outer)))))
                        (setq reason (nelisp-bootstrap-fx--admission inner t)))
                    (dolist (part node) (when (consp part) (push part todo)))))))
            reason)))))))

(provide 'bootstrap-fx-admission)
