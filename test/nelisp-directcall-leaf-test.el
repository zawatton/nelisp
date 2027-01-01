;;; nelisp-directcall-leaf-test.el --- Leaf directcall hits take no backtrace record -*- lexical-binding: t; -*-

;; w1leaf: a directcall id below 112 (no allocation beyond the table/cons
;; growth the allocator never collects for, no Lisp re-entry, no safepoint)
;; runs its body with neither `nl_n4_push_words' nor `nl_n4_finish_w' on a hit.
;; Every decline, the depth limit, a missing activation state, the debug
;; policy and the allocating ids 112 and up keep the old route.

(require 'nelisp-directcall-test)
(require 'nelisp-hashfast-test)
(require 'nelisp-test-word-ops)

(defconst ndl--leaf-ids '(1 10 -16 -15 27 90 91 92 93 94 101 102 103 104 105 106 107 108 109 110 111))

(defun ndl--mem (depth)
  "A memory model: env 1000, activation state at 3000 holding DEPTH, policy 0."
  (let ((mem (make-hash-table :test #'eql)))
    (puthash 1176 3000 mem) (puthash 3000 depth mem) (puthash 1112 0 mem)
    mem))

(defmacro ndl--with-invoke (mem pushed finished runs run-status &rest body)
  "Run BODY with invoke's helpers mocked; PUSHED, FINISHED and RUNS count calls."
  (declare (indent 5))
  `(cl-letf (((symbol-function 'heap-read-u64) (lambda (p i) (gethash (+ p i) ,mem 0)))
             ((symbol-function 'ptr-write-u64) (lambda (p i v) (puthash (+ p i) v ,mem)))
             ;; `data-addr' words (profiler state) read as zero.
             ((symbol-function 'ptr-read-u64)
              (lambda (p i) (if (integerp p) (gethash (+ p i) ,mem 0) 0)))
             ;; 6791de287: ids 101-103 enter their hash leaves directly.
             ((symbol-function 'nl_directcall_hash_get)
              (lambda (_b _n out _e)
                (cl-incf ,runs)
                (when (= ,run-status 0) (puthash out 4242 ,mem))
                ,run-status))
             ((symbol-function 'nl_directcall_hash_put)
              (lambda (_b out)
                (cl-incf ,runs)
                (when (= ,run-status 0) (puthash out 4242 ,mem))
                ,run-status))
             ((symbol-function 'nl_ht_rem_leaf)
              (lambda (_b out)
                (cl-incf ,runs)
                (when (= ,run-status 0) (puthash out 4242 ,mem))
                ,run-status))
             ((symbol-function 'nl_sb_worker_p) (lambda (_) 0))
             ((symbol-function 'nl_val_tag) (lambda (_) 4))
             ((symbol-function 'nl_n4_push_words)
              (lambda (&rest _) (cl-incf ,pushed) 55))
             ((symbol-function 'nl_n4_finish_w)
              (lambda (w &rest _) (cl-incf ,finished) w))
             ((symbol-function 'nl_directcall_fast_run)
              (lambda (_id _b _n _out) (cl-incf ,runs) -4))
             ;; Ids 101-104 reach `nl_directcall_hash_run' rather than
             ;; `nl_directcall_run'; both answer with the same modelled status.
             ((symbol-function 'nl_directcall_hash_run)
              (lambda (_id _b _n out _e)
                (cl-incf ,runs)
                (when (= ,run-status 0) (puthash out 4242 ,mem))
                ,run-status))
             ((symbol-function 'nl_directcall_run)
              (lambda (_id _b _n out _e)
                (cl-incf ,runs)
                (when (= ,run-status 0) (puthash out 4242 ,mem))
                ,run-status)))
     ,@body))

(ert-deftest ndl-invoke-leaf-hit-takes-no-record ()
  (ndc--with-definitions
   (lambda (_)
     (dolist (id ndl--leaf-ids)
       (let ((mem (ndl--mem 7)) (pushed 0) (finished 0) (runs 0) (status 0))
         (ndl--with-invoke mem pushed finished runs status
           (cl-letf (((symbol-function 'nl_directcall_id) (lambda (&rest _) id)))
             (should (= (nl_directcall_invoke 50002 20022 100 2 1000 200) 0))
             (should (= (gethash 200 mem) 4242))
             (should (= pushed 0)) (should (= finished 0)) (should (>= runs 1)))))))))

(ert-deftest ndl-invoke-leaf-decline-is-2-without-a-record ()
  (ndc--with-definitions
   (lambda (_)
     (dolist (id ndl--leaf-ids)
       (let ((mem (ndl--mem 7)) (pushed 0) (finished 0) (runs 0) (status -3))
         (puthash 200 99 mem)
         (ndl--with-invoke mem pushed finished runs status
           (cl-letf (((symbol-function 'nl_directcall_id) (lambda (&rest _) id)))
             (should (= (nl_directcall_invoke 50002 20022 100 2 1000 200) 2))
             (should (= (gethash 200 mem) 99))
             (should (= pushed 0)) (should (= finished 0))))))))
  )

(ert-deftest ndl-invoke-keeps-the-record-outside-the-leaf-path ()
  (ndc--with-definitions
   (lambda (_)
     (dolist (c `(;; 044ab46a5: the record-free set now reaches id 114 and
                  ;; 116, so 115 and 117 are the nearest ids outside it.
                  (7 115) (32768 105) (40000 1) (nostate 105) (7 117)))
       (let ((mem (ndl--mem (if (eq (car c) 'nostate) 0 (car c))))
             (pushed 0) (finished 0) (runs 0) (status 0))
         (when (eq (car c) 'nostate) (puthash 1176 0 mem))
         (ndl--with-invoke mem pushed finished runs status
           (cl-letf (((symbol-function 'nl_directcall_id) (lambda (&rest _) (cadr c))))
             (should (= (nl_directcall_invoke 50002 20022 100 2 1000 200) 0))
             (should (= pushed (if (= (cadr c) 105) (if (eq (car c) 7) 0 1) 1)))
             (should (= finished pushed)))))))))

;; 892a8d568: a read-only id such as car (1) assigns no Lisp variable and
;; ignores bit 20; a writing id such as aset (-15) declines on either bit.
(ert-deftest ndl-invoke-debug-policy-still-declines-before-the-body ()
  (ndc--with-definitions
   (lambda (_)
     (dolist (c '((1 2097152) (1 3145728) (-15 1048576) (-15 2097152) (-15 3145728)))
       (let ((mem (ndl--mem 7)) (pushed 0) (finished 0) (runs 0) (status 0))
         (puthash 1112 (cadr c) mem)
         (ndl--with-invoke mem pushed finished runs status
           (cl-letf (((symbol-function 'nl_directcall_id) (lambda (&rest _) (car c))))
             (should (= (nl_directcall_invoke 50002 20022 100 1 1000 200) 2))
             (should (= runs 0)) (should (= pushed 0)))))))))

(ert-deftest ndl-walker-leaf-hit-takes-no-record ()
  (hf--install '(wf_cb_prim_call))
  (dolist (c '((105 7 0 0) (105 7 -3 2) (111 7 0 0) (112 7 0 0) (105 32768 0 0) (1 40000 0 0)))
    (let ((mem (ndl--mem (nth 1 c))) (pushed 0) (finished 0) (runs 0)
          (status (nth 2 c)) (invoked 0))
      (puthash 100 20006 mem) (puthash 140 10002 mem)
      (puthash 148 20006 mem) (puthash 156 10018 mem) (puthash 164 20030 mem)
      (puthash 10000 20006 mem) (puthash 10008 10018 mem)
      (puthash 10016 20030 mem) (puthash 10024 3 mem)
      (puthash (+ 20000 24) 10002 mem)
      (ndl--with-invoke mem pushed finished runs status
        (cl-letf (((symbol-function 'nelisp_env_lookup_function_w) (lambda (&rest _) 10002))
                ((symbol-function 'nelisp_env_lookup_function_raw_w) (lambda (&rest _) 10002))
                  ((symbol-function 'nl_directcall_invoke)
                   (lambda (&rest _) (cl-incf invoked) 2))
                  ((symbol-function 'nl_directcall_readonly_p)
                   (eval (ndc--host (cons 'lambda (cddr (ndc--find 'nl_directcall_readonly_p
                                                                  (nelisp-standalone--directcall-defuns)))))
                         t)))
          (let ((leaf (and (< (car c) 112) (< (nth 1 c) 32768))))
            (should (= (wf_cb_prim_call 1000 100 1 40 (+ 1017 (car c)))
                       (if leaf (nth 3 c) (if (= status -3) 2 0))))
            (should (= invoked 0))
            (should (= pushed (if leaf 0 1)))
            (should (= finished pushed))
            (when (and leaf (= status 0)) (should (= (gethash 124 mem) 4242)))))))))

;;; Static guard: nothing a leaf body can reach is a collector entry, a thread
;;; safepoint or a Lisp re-entry.

(defconst ndl--root (or (getenv "NDL_ROOT")   ; a mutated tree, for the negative control
                        (file-name-directory (directory-file-name
                                              (file-name-directory load-file-name)))))
(defvar ndl--index nil)

(defun ndl--build-index ()
  (or ndl--index
      (let ((table (make-hash-table :test #'eq))
            (files (cons (expand-file-name "scripts/nelisp-standalone-build.el" ndl--root)
                         (directory-files (expand-file-name "lisp" ndl--root) t "\\.el\\'"))))
        (dolist (file files)
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (while (re-search-forward "(defun \\([A-Za-z0-9_]+\\) " nil t)
              (let ((name (intern (match-string 1))) (start (match-beginning 0)))
                (save-excursion
                  (goto-char start)
                  (let ((form (condition-case nil (read (current-buffer)) (error nil))))
                    (when form (puthash name (cons form (gethash name table)) table))))))))
        (setq ndl--index table))))

(defun ndl--symbols (form acc)
  (cond ((symbolp form) (if form (cons form acc) acc))
        ((consp form) (ndl--symbols (cdr form) (ndl--symbols (car form) acc)))
        (t acc)))

(defun ndl--record-only-ids ()
  "Ids below 147 that `nl_directcall_invoke_id' sends to the recorded route.
The leaf set grew past id 111 (bdde5bda0 and later), so take it from the
predicate in the product instead of a copy of it."
  (let (pred out)
    (with-temp-buffer
      (insert-file-contents "scripts/nelisp-standalone-build.el")
      (search-forward "(defun nl_directcall_invoke_id ")
      (search-forward "(or (<= id 114)")
      (goto-char (match-beginning 0))
      (setq pred (read (current-buffer))))
    (dotimes (id 147 (nreverse out))
      (unless (eval pred `((id . ,id))) (push id out)))))

(defun ndl--prune (form ids)
  "Drop from FORM the `cond' clauses that only an id in IDS can take."
  (cond ((atom form) form)
        ((eq (car form) 'cond)
         (cons 'cond
               (delq nil (mapcar (lambda (clause)
                                   (pcase clause
                                     (`((= id ,(and n (pred integerp))) . ,_)
                                      (unless (memq n ids) (ndl--prune clause ids)))
                                     (_ (ndl--prune clause ids))))
                                 (cdr form)))))
        (t (cons (ndl--prune (car form) ids) (ndl--prune (cdr form) ids)))))

(defun ndl--drop-lisp-arms (form)
  "FORM without the arms an ordinary entry alone takes.
A match leaf asks `nl_rx_lisp_ok' before each step that may run Lisp; in a
direct call the answer is 0, so only the other arm belongs to the leaf."
  (cond ((atom form) form)
        ((and (eq (car form) 'if) (equal (cadr form) '(= (nl_rx_lisp_ok 0) 1)))
         (cons 'progn (ndl--drop-lisp-arms (nthcdr 3 form))))
        (t (cons (ndl--drop-lisp-arms (car form)) (ndl--drop-lisp-arms (cdr form))))))

(defun ndl--reach (roots skip &optional record-only)
  (let ((index (ndl--build-index)) (seen (make-hash-table :test #'eq)) (work roots))
    (while work
      (let ((name (pop work)))
        (unless (or (gethash name seen) (memq name skip))
          (puthash name t seen)
          (dolist (form (gethash name index))
            (when (and record-only (eq name 'nl_directcall_run))
              (setq form (ndl--prune form record-only)))
            (when record-only (setq form (ndl--drop-lisp-arms form)))
            (dolist (s (ndl--symbols form nil))
              (when (and (gethash s index) (not (gethash s seen))) (push s work)))))))
    seen))

(defconst ndl--forbidden
  ;; Collector entries (the poll, the mid-form and form-boundary collections,
  ;; the mark/sweep drivers), thread safepoints and waits, Lisp re-entry
  ;; (apply, eval, funcall), the backtrace record, and signalling.  Read-only
  ;; helpers (`nl_gc_in_arena', the dynamic-binding lookups) are not listed.
  "\\`\\(nl_gc_\\(collect\\|midform\\|vm_poll\\|sweep\\|mark\\|run\\|budget\\)\\|wf_bytecode_\\(poll\\|back\\)\\|nl_thread_\\(park\\|join\\|wait\\)\\|nelisp_eval_call\\|nl_apply\\|nl_eval\\|m5_fx_primitive_funcall\\|m5_fx_funcall\\|nl_n4_push\\|nl_n4_finish\\|nl_signal\\|bf_funcall\\|nl_funcall\\)")

(defun ndl--hits (seen)
  (let (hits)
    (maphash (lambda (k _) (when (string-match-p ndl--forbidden (symbol-name k)) (push k hits))) seen)
    (sort hits #'string<)))

(ert-deftest ndl-leaf-bodies-reach-no-collector-safepoint-or-lisp ()
  ;; Control first: the walker does see a collector behind the VM poll.
  (should (memq 'nl_gc_midform_collect_now (ndl--hits (ndl--reach '(wf_bytecode_poll) nil))))
  (should (memq 'nl_thread_park_safepoint (ndl--hits (ndl--reach '(nl_thread_join_wait) nil))))
  ;; The ids a leaf call can carry are exactly the table's ids below 112, and
  ;; 13 (funcall, the only Lisp re-entry in `m5_fx_primitive_run') is not one.
  (let ((ids (mapcar #'cadr '(("car" 1) ("nth" 10) ("length" -16) ("aset" -15) ("logand" 27)
                              ("gethash" 101) ("puthash" 102) ("remhash" 103)
                              ("hash-table-count" 104) ("1+" 105) ("1-" 106) ("+" 107)
                              ("-" 108) ("cdr" 109) ("identity" 110) ("cons" 111)
                              ("symbol-with-pos-p" 90) ("atom" 91) ("vectorp" 92) ("floatp" 93) ("fboundp" 94)))))
    (should (equal (sort (copy-sequence ids) #'<) (sort (copy-sequence ndl--leaf-ids) #'<)))
    (should-not (memq 13 ids)))
;; The generator's own table is the source of the ids the guard assumes.
  ;; It is assembled from several lists (cacbc1978 moved fboundp's entry), so
  ;; check the assembled value.  Stage 2b: the tag predicates keep ids 90-93.
  (dolist (spec '(("car" 1) ("nth" 10) ("length" -16) ("aset" -15) ("logand" 27)
                  ("symbol-with-pos-p" 90) ("atom" 91) ("vectorp" 92) ("floatp" 93)
                  ("fboundp" 94)))
    (should (equal (assoc (car spec) nelisp-standalone--directcall-specs) spec)))
  (let ((seen (ndl--reach '(nl_directcall_fast_run nl_directcall_callback_run
                            nl_directcall_hash_run nl_directcall_run m5_fx_primitive_run
                            nl_directcall_hash_rem nl_ht_rem_synced_w
                            nl_directcall_hash_get nl_directcall_hash_put nl_ht_rem_leaf)
                          ;; r203: a signal runs `handler-bind' handlers, so a
                          ;; leaf must not signal.  Three places stand in the
                          ;; static graph but cannot signal for a leaf: a leaf
                          ;; stores only the match data (never a forwarded
                          ;; integer variable, whose two stores check the type),
                          ;; and `nl_abi_fail' reports a broken character table.
                          '(nl_directcall_alloc_run m5_fx_primitive_funcall
                            nl_sym_fwd_value nl_ent_set_slow nl_abi_fail)
                          (ndl--record-only-ids))))
    (should-not (gethash 'nl_exit_signal_w seen))
    (should-not (gethash 'nl_sig_hook seen))
    ;; The record-only branches (`mapc' is 121) push a frame first, so they
    ;; are not leaf code.  Ordinary leaf ids must not be pruned.
    (should (memq 121 (ndl--record-only-ids)))
    (should-not (cl-intersection ndl--leaf-ids (ndl--record-only-ids)))
    (should (> (hash-table-count seen) 20))
    ;; cacbc1978: `functionp' (leaf id 95) reaches `nl_apply_list_nth', which
    ;; only walks a list despite its name.  Exempt it by exact name, and check
    ;; that nothing forbidden hides behind it.
    (should (equal (ndl--hits (ndl--reach '(nl_apply_list_nth) nil))
                   '(nl_apply_list_nth)))
    ;; The same for two more names the pattern catches in the constructor
    ;; leaves: a symbol-name word compare, and the helper that only charges
    ;; the next GC poll (two stores; it polls and collects nothing).
    (dolist (name '(nl_apply_sym_eq_w nl_gc_budget_poke))
      (should (equal (ndl--hits (ndl--reach (list name) nil)) (list name))))
    (should (null (cl-set-difference
                   (ndl--hits seen)
                   '(nl_apply_list_nth nl_apply_sym_eq_w nl_gc_budget_poke))))))

(provide 'nelisp-directcall-leaf-test)
