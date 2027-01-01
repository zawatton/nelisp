;;; nelisp-standalone-watcher-safe.el --- derive the watcher-safe mark -*- lexical-binding: t; -*-

;;; Commentary:

;; A builtin may run through its own argument-array entry while variable
;; watchers are active when nothing reachable from that entry writes a
;; variable cell natively.  This library derives the set from
;; the Phase47 sources of the linked units: it fails closed, so an indirect
;; call, a callee with no collected definition and an unknown form all make
;; their caller unsafe.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defvar nelisp-watcher-safe--sources nil
  "Phase47 unit sources collected for the current build.")
(defvar nelisp-watcher-safe--result nil
  "Cache (SOURCES . TABLE) of the last analysis of the collected sources.")

(defconst nelisp-watcher-safe-ops
  '(+ - * / mod = /= < > <= >= logand logior logxor lognot shl shr sar ash
    not and or if when unless seq progn while cond setq 1+ 1- min max
    ptr-read-u8 ptr-read-u16 ptr-read-u32 ptr-read-u64
    ptr-write-u8 ptr-write-u16 ptr-write-u32 ptr-write-u64
    heap-read-u8 heap-read-u64 heap-write-u8 heap-write-u64
    heap-sexp-data heap-sexp-length heap-sexp-tag
    alloc-bytes dealloc-bytes mem-copy mem-zero
    sexp-tag sexp-payload-ptr sexp-int-unwrap sexp-int-make sexp-nil-p
    sexp-int sexp-name-eq symbol-name-eq str-len str-byte-at
    str-bytes-ptr sexp-clone-into sexp-write-nil sexp-write-t sexp-write-int
    sexp-write-str sexp-write-symbol sexp-write-symbol-lit cons-car cons-cdr cons-make cons-make-with-clone
    vector-len vector-ref-ptr vector-slot-set record-type-ptr record-slot-count
    record-slot-ref-ptr record-slot-set record-make vector-make
    atomic-fetch-add atomic-compare-exchange atomic-load atomic-store
    syscall-direct cpu-pause f64-add f64-sub f64-mul f64-div f64-lt f64-eq f64-le
    heap-read-s8 heap-read-s16 heap-read-s32 heap-read-s64 heap-read-u16
    heap-read-u32 heap-sexp-tag-word heap-sexp-tag-byte heap-sexp-payload
    frame-alloc frame-alloc-or-heap mut-str-make-empty mut-str-push-byte
    mut-str-finalize f64-bits bits-to-f64 symbol-eq sexp-write-float
    sexp-float-unwrap str-eq i64-to-f64 f64-to-i64-trunc f64-gt f64-ge f64-ne
    cons-set-car cons-set-cdr heap-native-read-u8 heap-native-read-u64
    heap-extern-read-u8 heap-extern-read-u64
    ;; r203: the stack pointer, read by the signal-time handler hook.
    aot-current-sp)
  "Phase47 operators which call nothing and assign no variable.")

(defconst nelisp-watcher-safe-known-external
  '((nl_sexp_write_float . "hand assembled; stores a float into the caller's slot")
    (nl_os_open_read . "OS wrapper; opens a descriptor")
    (nl_os_open_write_truncate . "OS wrapper; opens a descriptor")
    (nl_os_monotonic_ns . "OS wrapper; reads the clock")
    (nl_os_syscall_path_int . "OS wrapper; a path system call")
    (nl_os_process_wait4 . "OS wrapper; fills the caller's status buffer")
    (nl_os_process_pipe . "OS wrapper; fills the caller's descriptor pair")
    (nl_os_stat_path . "OS wrapper; fills the caller's stat buffer")
    (nl_os_lstat_path . "OS wrapper; fills the caller's stat buffer"))
  "Functions outside the collected sources known to write no variable cell.
Each entry is (NAME . REASON); only these exact names are trusted.")

(defconst nelisp-watcher-safe-ignored-args '(data-addr addr-of quote)
  "Operators whose operands are not evaluated calls.")

(defconst nelisp-watcher-safe-cell-writers
  (concat "\\`\\(?:"
          (mapconcat
           #'identity
           '("nelisp_env_setv[a-z_]*" "nelisp_env_set_value[a-z_]*"
             "nelisp_env_makunbound_alias" "bf_makunbound_alias[a-z_]*" "nelisp_mirror_set_value[a-z_]*"
             "nelisp_mirror_clear_value[a-z_]*" "nelisp_mirror_install_entry[a-z_]*"
             "nelisp_cell_set_value" "nl_cell_set_value" "nl_cell_set_w" "nl_n3_cell_set"
             "cell-set-value" "nl_sym_set_[a-z_]*" "nl_env_set_value[a-z_]*"
             "nl_pa_install_w" "nl_pa_operation_w" "nl_sb_bind[a-z_]*" "nl_sb_set"
             "nl_sb_pop[a-z_]*" "nl_thread_[a-z_]*localized" "bf_makunbound_w"
             "nl_sf_\\(?:setq\\|defvar\\|let\\)[a-z_]*" "wf_bytecode_w_lean_store"
             "wf_[a-z_]*\\(?:varset\\|varbind\\|unbind\\)[a-z_]*")
           "\\|")
          "\\)\\'")
  "Names of the functions which assign a variable cell.")

(defconst nelisp-watcher-safe-evaluator
  (concat "\\`\\(?:"
          (mapconcat
           #'identity
           '("nelisp_apply_function\\(?:_w\\)?" "nl_apply_function\\(?:_w\\)?"
             "nl_apply_combiner[a-z_]*" "nelisp_eval_call\\(?:_w\\)?" "nl_eval[a-z_0-9]*"
             "wf_bytecode_call" "nl_n4_apply_raw\\(?:_w\\)?")
           "\\|")
          "\\)\\'")
  "Entries of the evaluator, which the walk does not follow.
Code run by them stores variables through `nl_sym_set_w' and
`nl_env_set_value', which test the watcher bit of the environment at each
store, whichever route called the builtin.")

(defun nelisp-watcher-safe-collect (source)
  "Record the unit SOURCE for the next analysis."
  (unless (memq source nelisp-watcher-safe--sources)
    (push source nelisp-watcher-safe--sources)))

(defun nelisp-watcher-safe-reset ()
  "Forget the collected unit sources."
  (setq nelisp-watcher-safe--sources nil nelisp-watcher-safe--result nil))

(defun nelisp-watcher-safe--walk (form defs note)
  "Call NOTE with (KIND NAME) for every edge or defect in FORM.
DEFS holds the defined functions.  KIND is `call', `writes',
`indirect' or `unresolved'."
  (when (consp form)
    (let ((head (car form)) (args (cdr form)))
      (cond
       ((memq head nelisp-watcher-safe-ignored-args))
       ((consp head) (dolist (f form) (nelisp-watcher-safe--walk f defs note)))
       ((not (symbolp head)))
       ((memq head '(let let*))
        (dolist (b (car args))
          (when (consp b) (nelisp-watcher-safe--walk (cadr b) defs note)))
        (dolist (f (cdr args)) (nelisp-watcher-safe--walk f defs note)))
       ((eq head 'cond)
        (dolist (clause args)
          (dolist (f clause) (nelisp-watcher-safe--walk f defs note))))
       ((eq head 'call-ptr) (funcall note 'indirect head)
        (dolist (f args) (nelisp-watcher-safe--walk f defs note)))
       (t
        (when (eq head 'extern-call)
          (setq head (car args) args (cdr args)))
        ;; A slot store into an entry assigns its value only for slot 0.
        (if (and (eq head 'nl_ent_set)
                 (integerp (nth 1 args)) (/= (nth 1 args) 0))
            nil
          (let ((name (symbol-name head)))
            (cond
             ((or (eq head 'nl_ent_set)
                  (string-match-p nelisp-watcher-safe-cell-writers name))
              (funcall note 'writes head))
             ((string-match-p nelisp-watcher-safe-evaluator name))
             ((gethash head defs) (funcall note 'call head))
             ((memq head nelisp-watcher-safe-ops))
             ((assq head nelisp-watcher-safe-known-external))
             (t (funcall note 'unresolved head)))))
        (dolist (f args) (nelisp-watcher-safe--walk f defs note)))))))

(defun nelisp-watcher-safe-analyze (sources)
  "Return a hash table FUNCTION -> REASON for the unsafe functions of SOURCES.
SOURCES are Phase47 forms holding `defun's.  A function absent from the table
but defined in SOURCES is safe.  REASON is (KIND NAME . VIA), where VIA lists
the calls leading to the function which has the defect.  The second value of
the returned cons is the table of defined functions."
  (let ((defs (make-hash-table :test #'eq))
        (callers (make-hash-table :test #'eq))
        (unsafe (make-hash-table :test #'eq))
        queue)
    (cl-labels ((find-defuns (form)
                  (when (consp form)
                    (cond
                     ((eq (car form) 'defun)
                      ;; Keep every body of a name: any of them may be linked.
                      (cl-pushnew (nthcdr 3 form) (gethash (cadr form) defs) :test #'eq))
                     ((eq (car form) 'quote) (find-defuns (cadr form)))
                     (t (while (consp form)
                          (find-defuns (car form))
                          (setq form (cdr form))))))))
      (mapc #'find-defuns sources))
    (maphash
     (lambda (name bodies)
       (dolist (body bodies)
         (dolist (form body)
           (nelisp-watcher-safe--walk
            form defs
            (lambda (kind callee)
              (cond
               ((eq kind 'call) (cl-pushnew name (gethash callee callers)))
               ((not (gethash name unsafe))
                (puthash name (list kind callee) unsafe)
                (push name queue))))))))
     defs)
    ;; Breadth first from the defects, so each reason is a shortest chain.
    (while queue
      (let (next)
        (dolist (callee (nreverse queue))
          (let ((why (gethash callee unsafe)))
            (dolist (caller (gethash callee callers))
              (unless (gethash caller unsafe)
                (puthash caller (append (list (car why) (cadr why) callee) (cddr why)) unsafe)
                (push caller next)))))
        (setq queue next)))
    (cons unsafe defs)))

(defun nelisp-watcher-safe-function-p (function)
  "Return non-nil when FUNCTION is defined in the collected sources and safe."
  ;; Without collected sources (the analysis never ran) nothing is safe.
  (unless (and nelisp-watcher-safe--result
               (eq (car nelisp-watcher-safe--result) nelisp-watcher-safe--sources))
    (setq nelisp-watcher-safe--result
          (cons nelisp-watcher-safe--sources
                (nelisp-watcher-safe-analyze nelisp-watcher-safe--sources))))
  (let ((table (cdr nelisp-watcher-safe--result)))
    (and (gethash function (cdr table))
         (not (gethash function (car table))))))

(defun nelisp-watcher-safe-reason (function)
  "Return why FUNCTION is not safe, or nil when it is."
  (unless (nelisp-watcher-safe-function-p function)
    (let ((table (cddr nelisp-watcher-safe--result)))
      (if (not (gethash function table)) '(undefined)
        (gethash function (cadr nelisp-watcher-safe--result))))))

(provide 'nelisp-standalone-watcher-safe)
;;; nelisp-standalone-watcher-safe.el ends here
