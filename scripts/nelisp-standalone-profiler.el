;;; nelisp-standalone-profiler.el --- native activation accounting -*- lexical-binding: t; -*-

;; The process-local pointer is in the driver BSS. The mapping contains no
;; Lisp pointers other than its owning EvalCtx. Copy symbol names while the
;; activation roots them, so compaction never has to visit the profiler.
(require 'nelisp-cc-env-lookup-function)

(defconst nelisp-standalone--profiler-forms
  `((defun nl_prof_clock_floor ()
      ;; The minimum adjacent reading filters out preemption during calibration.
      ;; Each timed segment crosses one clock return and one clock entry.
      (let* ((floor 1000000000) (i 0) (first 0) (span 0))
        (seq
         (while (< i 128)
           (seq (setq first (nl_os_monotonic_ns 0))
                (setq span (- (nl_os_monotonic_ns 0) first))
                (if (< span floor) (setq floor span) 0)
                (setq i (+ i 1))))
         (if (> floor 0) floor 0))))
    (defun nl_prof_start (env)
      (let* ((slot (data-addr nl_prof_state))
             (old (ptr-read-u64 slot 0)))
        (if (or (/= env (ptr-read-u64 slot 24)) (/= (ptr-read-u64 slot 8) 0)) 3
          (let* ((p (nl_os_alloc_chunk 11534336)))
            (if (<= p 0) 3
              (seq
               (if (= old 0) 0 (nl_os_free_chunk old 11534336))
               (ptr-write-u64 p 0 env)
               (ptr-write-u64 p 56 (nl_prof_clock_floor))
               (ptr-write-u64 p 48 (nl_os_monotonic_ns 0))
               (ptr-write-u64 slot 0 p)
               (ptr-write-u64 slot 8 env)
               7))))))
    ;; Header: owner, stack depth, dropped names/calls, dropped edges.
    ;; Stack of 32768 x 32: N4 record, function index+1, self, child.
    ;; +32 last transition into Lisp execution, +40 time spent inside
    ;; the accounting windows, +48 session start (elapsed time after stop),
    ;; +56 the calibrated empty clock interval.
    ;; Function table: 16384 x 256, at 1 MiB + 64.
    ;; +0 name length, +8 calls, +16 self, +24 inclusive, +32..71 tier self,
    ;; +72..255 stable name bytes. Slot zero represents unnamed activations.
    ;; Edge table: 131072 x 32, at 5 MiB + 64.
    ;; +0 packed key, +8 calls, +16 inclusive. After the edge table a
    ;; counter records stale activations recovered at a later boundary.
    (defun nl_prof_equal (a b n)
      (let* ((i 0))
        (seq
         (while (if (< i n) (= (ptr-read-u8 a i) (ptr-read-u8 b i)) 0)
           (setq i (+ i 1)))
         (= i n))))
    (defun nl_prof_fn (p name n)
      (let* ((h 0) (i 0) (probe 0) (res 0) (row 0))
        (seq
         (while (< i n)
           (seq (setq h (+ (* h 33) (ptr-read-u8 name i)))
                (setq i (+ i 1))))
         (while (if (< probe 16383) (= res 0) 0)
           (seq
            (setq i (+ 1 (mod (+ (logand h 2147483647) probe) 16383)))
            (setq row (+ p (+ 1048640 (* i 256))))
            (if (= (ptr-read-u64 row 0) 0)
                (seq (nl_string_copy_bytes name (+ row 72) n)
                     (ptr-write-u64 row 0 n)
                     (setq res (+ i 1)))
              (if (if (= (ptr-read-u64 row 0) n) (nl_prof_equal name (+ row 72) n) 0)
                  (setq res (+ i 1)) 0))
            (setq probe (+ probe 1))))
         res)))
    (defun nl_prof_edge (p caller callee elapsed)
      (let* ((key (+ (* caller 32768) callee))
             (i (logand (logxor (* caller 65599) (* callee 8191)) 131071))
             (row 0) (at 0) (probes 0))
        (seq
         (while (if (< probes 131072) (= row 0) 0)
           (seq
            (setq at (+ p (+ 5242944 (* i 32))))
            (if (or (= (ptr-read-u64 at 0) 0) (= (ptr-read-u64 at 0) key))
                (setq row at)
              (setq i (logand (+ i 1) 131071)))
            (setq probes (+ probes 1))))
         (if (= row 0)
             (ptr-write-u64 p 24 (+ (ptr-read-u64 p 24) 1))
           (seq
            (ptr-write-u64 row 0 key)
            (ptr-write-u64 row 8 (+ (ptr-read-u64 row 8) 1))
            (ptr-write-u64 row 16 (+ (ptr-read-u64 row 16) elapsed))))
         0)))
    (defun nl_prof_charge (p depth now)
      (if (= depth 0) 0
        (let* ((top (+ p (+ 64 (* (- depth 1) 32))))
               (elapsed (- (- now (ptr-read-u64 p 32)) (ptr-read-u64 p 56))))
          (if (> elapsed 0)
              (ptr-write-u64 top 16 (+ (ptr-read-u64 top 16) elapsed)) 0))))
    (defun nl_prof_resume (p since)
      (let* ((now (nl_os_monotonic_ns 0)))
        (seq (ptr-write-u64 p 32 now)
             (ptr-write-u64 p 40 (+ (ptr-read-u64 p 40) (- now since))))))
    (defun nl_prof_enter (env frame tier)
      (let* ((p (ptr-read-u64 (data-addr nl_prof_state) 0)))
        (if (or (= p 0) (= frame 0)) 0
          (if (/= (ptr-read-u64 p 0) env) 0
            (let* ((now (nl_os_monotonic_ns 0))
                   (depth (nl_prof_reconcile p frame now))
                   (fn (ptr-read-u64 frame 0))
                   ;; This hook runs only with profiling enabled. Reuse the
                   ;; bounded, side-effect-free callable resolver: observing
                   ;; a function must not autoload it or signal on alias cycles.
                   (resolved (if (or (= fn 0) (/= tier 0)) 0
                               (bf_commandp_resolve_w fn env)))
                   (callee (nl_cl_unwrap resolved))
                   ;; Live cells use the compact Subr representation. Share
                   ;; the public lookup conversion instead of copying its layout.
                   (builtin-object ,(nelisp-cc-env-lookup-function--legacy-form 'callee))
                   ;; Unlike a generic builtin-name test, the evaluator's
                   ;; classifier excludes special forms' unevaluated subrs.
                   (builtin-name (if (= callee 0) 0 (nl_eic_builtin_name builtin-object)))
                   (actual-tier (if (and (= tier 0) (/= callee 0)
                                         (or (= (nl_val_tag callee) 18)
                                             (/= builtin-name 0))) 4 tier))
                   ;; Exposed Lisp primitives already carry a stable name.
                   ;; Keep genuine anonymous closures in the unnamed bucket.
                   (primitive-name (if (= fn 0) 0 (nl_k23_name fn)))
                   (display (if (= fn 0) 0
                              (if (or (= (nl_val_tag fn) 4) (= (nl_val_tag fn) 16)) fn
                                (if (/= primitive-name 0) primitive-name builtin-name))))
                   (tag (if (= display 0) 0 (nl_val_tag display)))
                   (idx (if (or (= tag 4) (= tag 16))
                            (let* ((n (heap-sexp-length display)))
                              (if (if (> n 0) (<= n 184) 0)
                                  (nl_prof_fn p (heap-sexp-data display) n) 0)) 0))
                   (top (+ p (+ 64 (* depth 32)))))
              (seq
               (nl_prof_charge p depth now)
               (if (= idx 0) (ptr-write-u64 p 16 (+ (ptr-read-u64 p 16) 1)) 0)
               (ptr-write-u64 top 0 frame)
               (ptr-write-u64 top 8 (+ (* actual-tier 32768) (if (= idx 0) 1 idx)))
               (ptr-write-u64 top 16 0)
               (ptr-write-u64 top 24 0)
               (ptr-write-u64 p 8 (+ depth 1))
               (nl_prof_resume p now)
               0))))))
    (defun nl_prof_close (p depth)
      (let* ((top (+ p (+ 64 (* (- depth 1) 32))))
             (key (ptr-read-u64 top 8)) (idx (logand key 32767))
             (self (ptr-read-u64 top 16)) (elapsed (+ self (ptr-read-u64 top 24)))
             (parent (- top 32))
             (caller (if (= depth 1) 0 (logand (ptr-read-u64 parent 8) 32767))))
        (seq
         (if (= idx 0) 0
           (let* ((fn (+ p (+ 1048640 (* (- idx 1) 256))))
                  (tier (+ 32 (* (shr key 15) 8))))
             (seq
              (ptr-write-u64 fn 8 (+ (ptr-read-u64 fn 8) 1))
              (ptr-write-u64 fn 16 (+ (ptr-read-u64 fn 16) self))
              (ptr-write-u64 fn 24 (+ (ptr-read-u64 fn 24) elapsed))
              (ptr-write-u64 fn tier (+ (ptr-read-u64 fn tier) self))
              (nl_prof_edge p caller idx elapsed))))
         (if (= depth 1) 0
           (ptr-write-u64 parent 24 (+ (ptr-read-u64 parent 24) elapsed)))
         (ptr-write-u64 p 8 (- depth 1))
         0)))
    ;; If a boundary changes N4 depth without a callback, a later physical
    ;; frame may reuse the slot. Drain obsolete entries before using it so
    ;; the shadow depth cannot exceed N4's 32768 records.
    (defun nl_prof_reconcile (p first-stale now)
      (let* ((depth (ptr-read-u64 p 8))
             (top (+ p (+ 64 (* (- depth 1) 32)))))
        (if (if (> depth 0) (>= (ptr-read-u64 top 0) first-stale) 0)
            (seq
             (nl_prof_charge p depth now)
             (while (if (> depth 0) (>= (ptr-read-u64 top 0) first-stale) 0)
               (seq (nl_prof_close p depth)
                    (ptr-write-u64 p 9437248 (+ (ptr-read-u64 p 9437248) 1))
                    (setq depth (- depth 1))
                    (setq top (- top 32))))
             (ptr-write-u64 p 32 now)
             depth)
          depth)))
    (defun nl_prof_leave (env state)
      (let* ((p (ptr-read-u64 (data-addr nl_prof_state) 0)))
        (if (= p 0) 0
          (if (/= (ptr-read-u64 p 0) env) 0
            (let* ((first (ptr-read-u64 p 8))
                   (frame (+ state (+ 64 (shl (- (ptr-read-u64 state 0) 1) 6))))
                   (top (+ p (+ 64 (* (- first 1) 32)))))
              (if (if (> first 0) (>= (ptr-read-u64 top 0) frame) 0)
                  (let* ((now (nl_os_monotonic_ns 0))
                         (depth (nl_prof_reconcile p (+ frame 1) now)))
                    (seq
                     (if (if (> depth 0)
                             (= (ptr-read-u64 (+ p (+ 64 (* (- depth 1) 32))) 0) frame) 0)
                         (seq (nl_prof_charge p depth now)
                              (nl_prof_close p depth)) 0)
                     (nl_prof_resume p now)
                     0))
                0))))))
    (defun nl_prof_stop (env)
      (let* ((p (ptr-read-u64 (data-addr nl_prof_state) 0)))
        (if (= p 0) 3
          (if (/= (ptr-read-u64 p 0) env) 3
            (seq
             (let* ((now (nl_os_monotonic_ns 0)))
               (seq (nl_prof_charge p (ptr-read-u64 p 8) now)
                    (ptr-write-u64 p 48 (- now (ptr-read-u64 p 48)))))
             (while (> (ptr-read-u64 p 8) 0)
               (nl_prof_close p (ptr-read-u64 p 8)))
             (ptr-write-u64 p 0 0)
             (ptr-write-u64 (data-addr nl_prof_state) 8 0)
             7)))))
    (defun nl_prof_tier (env tier)
      (let* ((p (ptr-read-u64 (data-addr nl_prof_state) 0))
             (state (ptr-read-u64 env 176))
             (depth (ptr-read-u64 p 8)))
        (if (= depth 0) 0
          (let* ((top (+ p (+ 64 (* (- depth 1) 32)))))
            (if (= (ptr-read-u64 top 0)
                   (+ state (+ 64 (shl (- (ptr-read-u64 state 0) 1) 6))))
                (ptr-write-u64 top 8 (+ (logand (ptr-read-u64 top 8) 32767)
                                        (* tier 32768)))
              0)))))
    (defun nl_prof_env (ptr keylen end)
      (if (if (= keylen 14) (> end 15) 0)
          (if (and (= (ptr-read-u64 ptr 0) 5791435964463990094)
                   (= (ptr-read-u32 ptr 8) 1229344594)
                   (= (ptr-read-u16 ptr 12) 17740))
              (ptr-write-u64 (data-addr nl_prof_state) 16 (+ ptr 15)) 0)
        0))
    (defun nl_prof_startup (env)
      (let* ((slot (data-addr nl_prof_state)))
        (seq (ptr-write-u64 slot 24 env)
             (if (= (ptr-read-u64 slot 16) 0) 0 (nl_prof_start env)))))
    (defun nl_prof_write (p cpath)
      (let* ((fd (nl_os_open_write_truncate cpath)))
        (if (< fd 0) 3
          (let* ((header (alloc-bytes 56 8)))
            (seq
             (ptr-write-u64 header 0 3616467807275863118)
             (ptr-write-u64 header 8 (ptr-read-u64 p 16))
             (ptr-write-u64 header 16 (ptr-read-u64 p 24))
             (ptr-write-u64 header 24 (ptr-read-u64 p 40))
             (ptr-write-u64 header 32 (ptr-read-u64 p 48))
             (ptr-write-u64 header 40 (ptr-read-u64 p 56))
             (ptr-write-u64 header 48 (ptr-read-u64 p 9437248))
             (let* ((h (nl_fa_write_all fd header 56 0))
                    (n (nl_fa_write_all fd (+ p 1048640) 8388608 0)))
               (seq (nl_os_close_handle fd)
                    (if (and (= h 56) (= n 8388608)) 7 3))))))))
    (defun nl_prof_driver_done (status)
      (let* ((slot (data-addr nl_prof_state))
             (path (ptr-read-u64 slot 16))
             (p (ptr-read-u64 slot 0))
             (owner (ptr-read-u64 slot 8)))
        (seq
         (if (or (= path 0) (= p 0)) 0
           (seq (if (= owner 0) 0 (nl_prof_stop owner))
                (nl_prof_write p path)
                (ptr-write-u64 slot 16 0)))
         status)))
    ;; Snapshot the counter tables. No profiler pointers reach Lisp.
    (defun nl_prof_export (path)
      (let* ((p (ptr-read-u64 (data-addr nl_prof_state) 0)))
        (if (= p 0) 3
          (if (or (/= (ptr-read-u64 p 0) 0) (= path 0)) 3
            (let* ((tag (nl_val_tag path)))
              (if (or (= tag 5) (= tag 14))
                  (nl_prof_write p (nl_bi_make_cpath path)) 3))))))
    (defun nl_prof_control (args env)
      (let* ((op (wf_arg_word args 0)))
        (if (= op 1) (nl_prof_start env)
          (if (= op 5) (nl_prof_stop env)
            (if (= op 9) (nl_prof_export (wf_arg_word args 1)) 3)))))))

(provide 'nelisp-standalone-profiler)
