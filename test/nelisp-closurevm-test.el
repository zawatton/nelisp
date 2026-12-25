;;; nelisp-closurevm-test.el --- Anonymous closures on the word VM -*- lexical-binding: t; -*-
;; Phase 1 of fxvm S1.3: an anonymous lambda whose captured environment holds
;; no lexical binding is registered by its body object's identity on its second
;; call when it holds a loop, else after `nelisp--fx-anon-calls' calls (a
;; boot's small lambdas are never compiled).  A closure over a variable stays on the interpreter (the shared Cell
;; cannot be handed to the VM safely yet), and says so before any effect.
(require 'ert)
(require 'cl-lib)
(require 'macroexp)

(defconst closurevm-root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name)))))

;; Load only the FX definitions, never the prelude's bootstrap side effects.
(let ((file (or (getenv "CLOSUREVM_PRELUDE")
                (expand-file-name "scripts/nelisp-stdlib-prelude.el" closurevm-root))))
  (with-temp-buffer
    (insert-file-contents file)
    (condition-case nil
        (while t
          (let ((form (read (current-buffer))))
            ;; The closure-object accessors (`nelisp--closure-cons' & co) are
            ;; defined by the prelude's `(unless (fboundp 'nelisp--closure-p) ...)'
            ;; fallback for an older image; host Emacs takes that branch.
            (when (equal (cadr form) '(fboundp 'nelisp--closure-p))
              (eval form t))
            (when (and (memq (car-safe form) '(defun defvar defconst))
                       (symbolp (cadr form))
                       (or (string-prefix-p "nelisp--fx-" (symbol-name (cadr form)))
                           ;; The compiler's helpers and state (Doc 243 S5).
                           (string-prefix-p "nelisp--fxc-" (symbol-name (cadr form)))
                           (eq (cadr form) 'nelisp-fx-enabled)
                           ;; 06c8bdc71: first-call asks whether a loop is live.
                           (eq (cadr form) 'nelisp--live-loop-p)
                           ;; 14bfa2a7f: the local-lambda inliner's switches.
                           (memq (cadr form) '(nelisp-fx-inline-local-lambdas
                                               nelisp-fx-inline-inner-binders))))
              (eval form t))))
      (end-of-file nil))))

;; The FX code calls the closure-kind builtins `nelisp--closure-p' and
;; `nelisp--closure-cons' (02a1dccef).  Host Emacs lacks them and the load
;; filter above skips the prelude's `unless fboundp' fallback, so define the
;; cons-shaped fallback here; otherwise results depend on which earlier test
;; file happened to define them.
(unless (fboundp 'nelisp--closure-p)
  (defun nelisp--closure-p (x) (eq (car-safe x) 'closure)))
(unless (fboundp 'nelisp--closure-cons)
  (defun nelisp--closure-cons (x) (and (eq (car-safe x) 'closure) x)))

(defmacro closurevm-isolated (&rest body)
  `(let ((nelisp--fx-table (make-hash-table :test 'eq))
         (nelisp--fx-pending (make-hash-table :test 'eq))
         (nelisp--fx-pending-tries (make-hash-table :test 'eq))
         (nelisp--fx-callees (make-hash-table :test 'eq))
         (nelisp--fx-anon-callees (make-hash-table :test 'eq))
         (nelisp--fx-anon-seen (make-hash-table :test 'eq))
         (nelisp--fx-named (make-hash-table :test 'eq))
         (nelisp--fx-anon-ready t)
         (nelisp--fx-anon-calls 2)
         (nelisp--fx-waiting (make-hash-table :test 'eq))
         (nelisp--fx-retired-pending (make-hash-table :test 'eq :weakness 'key))
         (nelisp--fx-warm-names nil)
         (nelisp--fx-errored nil) (nelisp--fx-env-disabled nil)
         (nelisp-fx-enabled t))
     (cl-letf (((symbol-function 'nelisp--fx-run) #'ignore)) ,@body)))

(ert-deftest closurevm-anonymous-code-identity ()
  (closurevm-isolated
   (let ((body '((+ cv-x 1))))
     (nelisp--fx-first-call body '(t) '(a))
     (should (integerp (gethash body nelisp--fx-table))) ; Doc 243: countdown kept in the table
     (nelisp--fx-first-call body '(t) '(a))
     (should (vectorp (gethash body nelisp--fx-table)))
     (should-not (gethash (copy-tree body) nelisp--fx-table))
     (let ((record (gethash body nelisp--fx-table)))
       (nelisp--fx-first-call body '(t) '(a))
       (should (eq record (gethash body nelisp--fx-table)))))))

;; A function the prelude defined before the hooks, or a macro expander, is
;; named: its body is never compiled as an anonymous lambda.
(ert-deftest closurevm-named-body-not-compiled-anonymously ()
  (closurevm-isolated
   (let* ((body '((+ cv-x 1)))
          (fn (cons 'closure (cons '(t) (cons '(a) body)))))
     (nelisp--fx-note-named fn)
     (nelisp--fx-note-named (cons 'macro (cons 'closure (cons '(t) (cons '(a) '((* a 2)))))))
     (nelisp--fx-first-call body '(t) '(a))
     (nelisp--fx-first-call body '(t) '(a))
     ;; bfc3e6442/1e3a26c64: an unqueued body gets a bounded retry countdown
     ;; (a fixnum) instead of an immediate `none'; nothing is compiled.
     (should (integerp (gethash body nelisp--fx-table)))
     (should (= 1 (gethash body nelisp--fx-retry-tries))))))

(ert-deftest closurevm-loop-compiles-on-second-call-others-wait ()
  (closurevm-isolated
   (let ((nelisp--fx-anon-calls 5)
         (loopy '((let ((i 0)) (while (< i 3) (setq i (1+ i))) i)))
         (plain '((+ cv-x 1))))
     (dotimes (_ 2) (nelisp--fx-first-call loopy '(t) nil))
     (should (vectorp (gethash loopy nelisp--fx-table)))
     (dotimes (_ 4) (nelisp--fx-first-call plain '(t) nil))
     (should (integerp (gethash plain nelisp--fx-table))) ; still counting down
     (nelisp--fx-first-call plain '(t) nil)
     (should (vectorp (gethash plain nelisp--fx-table))))))

(ert-deftest closurevm-not-ready-stays-interpreted ()
  (closurevm-isolated
   (let ((nelisp--fx-anon-ready nil) (body '((+ cv-x 1))))
     (nelisp--fx-first-call body '(t) nil)
     (nelisp--fx-first-call body '(t) nil)
     ;; bfc3e6442: while the machinery is not ready the body is not final; it
     ;; gets a bounded retry countdown (a fixnum), and nothing is compiled.
     (should (integerp (gethash body nelisp--fx-table)))
     (should (= 1 (gethash body nelisp--fx-retry-tries))))))

(ert-deftest closurevm-bare-declaration-env ()
  (closurevm-isolated
   (let ((body '((+ cv-x 1))))
     (nelisp--fx-first-call body '(cv-decl t) nil)
     (nelisp--fx-first-call body '(cv-decl t) nil)
     (should (vectorp (gethash body nelisp--fx-table))))))

(ert-deftest closurevm-captured-binding-stays-interpreted ()
  (closurevm-isolated
   (let ((body '((setq cv-x (+ cv-x 1)))))
     (nelisp--fx-first-call body (list (cons 'cv-x 1) t) nil)
     (nelisp--fx-first-call body (list (cons 'cv-x 1) t) nil)
     (should (eq 'none (gethash body nelisp--fx-table))))))

;; S4d: read-only captured variables compile with the captured names as the
;; first locals; record slot 7 is [NFORMALS NAME...] and the arity is impossible.
(defun closurevm-two-calls (body env formals)
  (nelisp--fx-first-call body env formals)
  (nelisp--fx-first-call body env formals)
  (gethash body nelisp--fx-table))

(ert-deftest closurevm-captured-readonly-compiled ()
  (closurevm-isolated
   (let* ((body '((+ cv-a cv-b x)))
          (rec (closurevm-two-calls body (list (cons 'cv-a 1) (cons 'cv-b 2) t) '(x))))
     (should (vectorp rec))
     ;; abbb69ab1: slot 7 is [MIN MAX REST-INDEX CAPTURED...].
     (should (equal (aref rec 7) [1 1 -1 cv-a cv-b]))
     (should (> (aref rec 2) 65535))
     ;; code: params are cv-a cv-b x -> 3 locals at least
     (should (>= (aref rec 1) 3)))))

(ert-deftest closurevm-captured-setq-stays-interpreted ()
  (closurevm-isolated
   (let ((body '((setq cv-a (1+ cv-a)) x)))
     (should (eq 'none (closurevm-two-calls body (list (cons 'cv-a 1)) '(x)))))))

(ert-deftest closurevm-captured-nested-lambda-stays-interpreted ()
  (closurevm-isolated
   (let ((body '((lambda (y) (+ y cv-a x)))))
     (should (eq 'none (closurevm-two-calls body (list (cons 'cv-a 1)) '(x)))))))

;; af9b6f7be raised `nelisp--fx-cap-max' from 4 to 5.
(ert-deftest closurevm-captured-over-cap-stays-interpreted ()
  (closurevm-isolated
   (let ((body '((+ c1 c2 c3 c4 c5 c6 x)))
         (env (list (cons 'c1 1) (cons 'c2 2) (cons 'c3 3) (cons 'c4 4) (cons 'c5 5)
                    (cons 'c6 6))))
     (should (= (length env) (1+ nelisp--fx-cap-max)))
     (should (eq 'none (closurevm-two-calls body env '(x)))))))

;; abbb69ab1: the VM takes &optional, so such a capturing closure compiles.
(ert-deftest closurevm-captured-optional-formals-compiled ()
  (closurevm-isolated
   (let* ((body '((+ cv-a (or x 0))))
          (rec (closurevm-two-calls body (list (cons 'cv-a 1)) '(&optional x))))
     (should (vectorp rec))
     (should (equal (aref rec 7) [0 1 -1 cv-a])))))

(ert-deftest closurevm-unsupported-before-effects ()
  (closurevm-isolated
   ;; `unwind-protect' compiles to handler frames now (c552d6bbb); `defvar'
   ;; is still a special form the compiler refuses.
   (let ((body '((defvar cv-x))))
     (nelisp--fx-first-call body '(t) nil)
     (nelisp--fx-first-call body '(t) nil)
     (should (eq 'none (gethash body nelisp--fx-table))))))

(ert-deftest closurevm-disabled-registration ()
  (closurevm-isolated
   (let ((nelisp-fx-enabled nil) (body '((+ cv-x 1))))
     (nelisp--fx-first-call body '(t) nil)
     (nelisp--fx-first-call body '(t) nil)
     (should-not (vectorp (gethash body nelisp--fx-table))))))

(ert-deftest closurevm-callee-becoming-macro-retires-anonymous ()
  (closurevm-isolated
   (let ((body '((cv-callee 1))))
     (cl-letf (((symbol-function 'cv-callee) (lambda (x) x)))
       (nelisp--fx-first-call body '(t) nil)
       (nelisp--fx-first-call body '(t) nil)
       (should (vectorp (gethash body nelisp--fx-table)))
       (cl-letf (((symbol-function 'cv-callee) '(macro . (lambda (x) x))))
         (nelisp--fx-check-macro 'cv-callee)
         (should-not (gethash body nelisp--fx-table)))))))

(ert-deftest closurevm-live-semantics ()
  (skip-unless (getenv "CLOSUREVM_BINARY"))
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "CV_REQUIRE_VM" "1")
    (with-temp-buffer
      (let ((rc (process-file "timeout" nil (current-buffer) nil "120"
                              (getenv "CLOSUREVM_BINARY") "--load"
                              (expand-file-name "test/nelisp-closurevm-fixture.el" closurevm-root)
                              "--")))
        (should (equal rc 0))
        (should (string-match-p "CLOSUREVM COMPLETE checked=" (buffer-string)))))))

(provide 'nelisp-closurevm-test)

(defun closurevm-dump-entry (native)
  "Install a synthetic native-provider edge without executing its row."
  (let* ((fn '(closure (t) nil (cv-owner)))
         (body (nthcdr 3 fn)))
    (fset 'cv-native-entry fn)
    (nelisp--fx-register-fn 'cv-native-entry fn)
    (let ((rec (gethash body nelisp--fx-table)))
      (should (vectorp rec))
      ;; Only test the provider selector here; the standalone parity case
      ;; uses the actual installed nelisp--hash-program native row.
      (when native (aset rec 1 -16))
      rec)))

(ert-deftest closurevm-dump-rewarms-retired-named-body ()
  (closurevm-isolated
   (let* ((body '((cv-callee 1)))
          (fn (cons 'closure (cons '(t) (cons nil body)))))
     (cl-letf (((symbol-function 'cv-owner) fn)
               ((symbol-function 'cv-native-entry) nil)
               ((symbol-function 'cv-callee) (lambda (x) x)))
       (nelisp--fx-register-fn 'cv-owner fn)
       (closurevm-dump-entry t)
       (let ((old (gethash body nelisp--fx-table)))
         (should (vectorp old))
         (cl-letf (((symbol-function 'cv-callee) '(macro . (lambda (x) `(+ ,x 2)))))
           (nelisp--fx-check-macro 'cv-callee)
           (should-not (gethash body nelisp--fx-table))
           (should (eq (aref old 7) t))
           (should (eq (gethash body nelisp--fx-retired-pending) 'cv-owner))
           (nelisp--fx-warm-for-dump)
           (let ((new (gethash body nelisp--fx-table)))
             (should (vectorp new))
             (should-not (eq old new))
             (should-not (aref new 7))
             (should-not (equal (aref old 0) (aref new 0))))))))))

(ert-deftest closurevm-dump-retired-decline-stays-retired ()
  (closurevm-isolated
   (let* ((body '((cv-callee 1)))
          (fn (cons 'closure (cons '(t) (cons nil body)))))
     (cl-letf (((symbol-function 'cv-owner) fn)
               ((symbol-function 'cv-native-entry) nil)
               ((symbol-function 'cv-callee) (lambda (x) x)))
       (nelisp--fx-register-fn 'cv-owner fn)
       (closurevm-dump-entry t)
       (let ((old (gethash body nelisp--fx-table)))
         (cl-letf (((symbol-function 'cv-callee) '(macro . (lambda (_x) '(cv-undefined (cv-side-effect))))))
           (nelisp--fx-check-macro 'cv-callee)
           (nelisp--fx-warm-for-dump)
           (should (eq (gethash body nelisp--fx-table) 'none))
           (should (eq (aref old 7) t))))))))

(ert-deftest closurevm-dump-does-not-rewarm-replaced-body ()
  (closurevm-isolated
   (let* ((body '((+ 1 2)))
          (fn (cons 'closure (cons '(t) (cons nil body))))
          (replacement '(closure (t) nil (* 3 4))))
     (cl-letf (((symbol-function 'cv-owner) fn)
               ((symbol-function 'cv-native-entry) nil))
       (nelisp--fx-register-fn 'cv-owner fn)
       (closurevm-dump-entry t)
       (nelisp--fx-retire body)
       (cl-letf (((symbol-function 'cv-owner) replacement))
         (nelisp--fx-warm-for-dump)
         (should-not (gethash body nelisp--fx-table))
         (should-not (gethash (nthcdr 3 replacement) nelisp--fx-table))
         (should-not nelisp--fx-retired-pending))))))

(ert-deftest closurevm-dump-keeps-unrelated-or-stale-callers-cold ()
  (dolist (kind '(fx stale retired))
    (closurevm-isolated
     (let* ((body '((+ 1 2)))
            (fn (cons 'closure (cons '(t) (cons nil body)))))
       (cl-letf (((symbol-function 'cv-owner) fn)
                 ((symbol-function 'cv-native-entry) nil))
         (nelisp--fx-register-fn 'cv-owner fn)
         (let ((entry (closurevm-dump-entry (not (eq kind 'fx)))))
           (when (eq kind 'stale) (aset entry 8 '(different)))
           (when (eq kind 'retired) (aset entry 7 t))
           (nelisp--fx-retire body)
           (nelisp--fx-warm-for-dump)
           (should-not (gethash body nelisp--fx-table))
           (should-not nelisp--fx-retired-pending)))))))

(ert-deftest closurevm-dump-required-cohort-finishes-countdown ()
  ;; Identical live closures must get the same dump tier regardless of calls
  ;; made while an earlier bake stage populated a cache.
  (dolist (count '(nil 1 2))
    (closurevm-isolated
     (let* ((fn '(closure (t) nil (+ 3 4)))
            (body (nthcdr 3 fn)))
       (let ((nemacs-runtime-dump--required-fx-names '(cv-owner))
             (nemacs-runtime-dump--batch-fx-names nil))
        (cl-letf (((symbol-function 'cv-owner) fn))
         (when count (puthash body count nelisp--fx-table))
         (puthash body 'cv-owner nelisp--fx-pending)
         (nemacs-runtime-dump--warm-batch-fx)
         (should (vectorp (gethash body nelisp--fx-table)))
         (should-not (gethash body nelisp--fx-pending))))))))

;; Load only bake-time admission definitions, not reinitialization side effects.
(with-temp-buffer
  (insert-file-contents (expand-file-name "scripts/nemacs-runtime-dump-reinit.el" closurevm-root))
  (condition-case nil
      (while t
        (let ((form (read (current-buffer))))
          (when (and (memq (car-safe form) '(defun defconst))
                     (memq (nth 1 form)
                           '(nemacs-runtime-dump--required-fx-names
                             nemacs-runtime-dump--batch-fx-names
                             nemacs-runtime-dump--warm-batch-fx)))
            (eval form t))))
    (end-of-file nil)))

(ert-deftest closurevm-dump-required-provider-rejects-loss ()
  (closurevm-isolated
   (let* ((fn '(closure (t) nil (+ 1 2)))
          (body (nthcdr 3 fn))
          (nemacs-runtime-dump--required-fx-names '(cv-owner))
          (nemacs-runtime-dump--batch-fx-names nil))
     (cl-letf (((symbol-function 'cv-owner) fn))
       (puthash body 1 nelisp--fx-table)
       (nemacs-runtime-dump--warm-batch-fx)
       (should (vectorp (gethash body nelisp--fx-table)))
       (let ((rec (gethash body nelisp--fx-table)))
         (aset rec 8 '(wrong-shape))
         (should-error (nemacs-runtime-dump--warm-batch-fx))
         (aset rec 8 '(t))
         (aset rec 7 t)
         (should-error (nemacs-runtime-dump--warm-batch-fx)))
       ;; a338f3905: a `none' left by the countdown is retried with FORCE; the
       ;; loss is rejected when the compiler declines the body again.
       (puthash body 'none nelisp--fx-table)
       (cl-letf (((symbol-function 'nelisp--fx-register-fn) #'ignore))
         (should-error (nemacs-runtime-dump--warm-batch-fx))
         (should (eq 'none (gethash body nelisp--fx-table))))
       (nemacs-runtime-dump--warm-batch-fx)
       (should (vectorp (gethash body nelisp--fx-table)))))))
