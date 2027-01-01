;;; nelisp-cc-rootstack.el --- Doc 152 §11.37 Stage 2: dynamic root stack  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 152 §11.37 (B+E handle-based root API) Stage 2 — a dynamic root
;; stack so that, in Stage 3, every eval transient box can be parked in a
;; REGISTERED root slot (instead of an unenumerable in-flight C-stack /
;; arena-scratch pointer).  This is the foundation that lets a future
;; mid-form / safepoint GC be SOUND: the marker no longer has to "guess"
;; the live in-flight roots — they are all on this stack.
;;
;; Stage 2 installed this API dormant; Doc 152 Stage 3 activates it from
;; the evaluator.  A reserved entry is mutable 32-byte Sexp storage: eval
;; writes the value into the entry, and the marker revisits that same entry
;; after any allocation/safepoint.  The address of the entry is the handle;
;; callers must not copy its value into unregistered scratch and keep that
;; scratch across a safepoint.
;;
;; Main-thread storage is driver-owned BSS, not arena memory:
;;   (data-addr nl_rootstack_top)   = next free entry (0 = uninitialised)
;;   (data-addr nl_rootstack_region)= 131072 fixed 32-byte entries
;; BSS is outside sweep/compaction, so handles stay stable.  Each entry is
;; marked via `nl_gc_mark_slot' exactly like ctx/result/out.
;;
;; Doc 199 Tier 3b extends the same API to Tier-3a workers.  A registered
;; worker uses env+120 as its private top and [env+4096, top) as its private
;; reserve.  `nl_thread_registry' is a fixed driver-owned BSS table:
;;   +0 count, +8 reserved, +16.. 64 entries of {env, published-top} (16B).
;; Reserve/release publish the new top with a SeqCst CAS store.  The marker
;; takes a SeqCst snapshot and reuses `nl_gc_mark_rootstack_walk'; collection
;; remains stop-the-world at the Tier-3b barrier, not concurrent.
;;
;; API (consumed by Stage 3):
;;   nl_root_mark ENV        -> current top (a release marker; LIFO)
;;   nl_root_reserve ENV     -> reserve one zeroed 32B slot, return addr
;;   nl_root_reserve_checked ENV -> reserve one registered slot, or 0 at capacity
;;   nl_root_release ENV M   -> restore top to marker M (pop the frame)
;;
;; Tier 3b park protocol (`nl_thread_parallel_ctx'):
;;   +24 request flag, +32 current parked count, +40 missed-collect count,
;;   +48 last satisfied parked count, +56 successful parked collects.
;; A registered worker increments +32 exactly once per contiguous request,
;; spins until +24 clears, then decrements +32 before returning to eval.  The
;; collector waits for +32 >= the registry count with a bounded spin.  Timeout
;; clears the request, increments +40, and MUST NOT collect.
;;
;; A registered worker is also forbidden to mutate the shared globals mirror.
;; Both the main EvalCtx and the private worker EvalCtx put globals_record at
;; env+0 and frames_record at env+32.  Mirror mutation helpers receive the
;; ADDRESS of globals_record, so their mirror-ptr is numerically the EvalCtx
;; address and can be looked up directly in this same registry.  The guard's
;; count-zero path is deliberately one BSS load + compare; mirror reads never
;; call it.  A refusal raises `nelisp-worker-mirror-mutation' with the attempted
;; global name as its sole data element.

;;; Code:

(defconst nelisp-cc-rootstack--source
  '(seq
    ;; Region = FIXED bss array (data-addr nl_rootstack_region); top = bss slot.
    ;; Do NOT mmap (os_alloc_chunk perturbs the arena chunk-growth VA layout ->
    ;; freelist corruption on the next collect, Doc 152 §11.30-33 class).
    ;; top == 0 means uninitialised (bss zero-fill); after init top >= region
    ;; addr (non-zero), so the zero-check is a reliable "not yet armed" gate.
    (defun nl_rootstack_init ()
      (if (= (heap-read-u64 (data-addr nl_rootstack_top) 0) 0)
          (ptr-write-u64 (data-addr nl_rootstack_top) 0 (data-addr nl_rootstack_region))
        0))
    ;; Fixed worker registry.  ADD is parent-only during the spawn phase, and
    ;; publishes count only after the entry is complete.  CLEAR is likewise
    ;; parent-only after every worker has joined.  Runtime values stay in
    ;; helper arguments: cc-unit locals cannot carry them across calls.
    (defun nl_thread_registry_entry (i)
      (+ (data-addr nl_thread_registry) (+ 16 (* i 16))))
    (defun nl_thread_registry_add_at (env i)
      (if (>= i 64) (- 0 1)
        (seq
         (ptr-write-u64 (nl_thread_registry_entry i) 0 env)
         (ptr-write-u64 (nl_thread_registry_entry i) 8
                        (heap-read-u64 env 120))
         (ptr-write-u64 (data-addr nl_thread_registry) 0 (+ i 1))
         i)))
    ;; Intern the refusal condition on the parent before publishing any worker.
    ;; Otherwise the first refusal would make `nl_alloc_symbol' insert the
    ;; condition name into the shared intern table from the worker itself.
    ;; Runtime allocation results are threaded through helper arguments: the
    ;; cc-unit has no general across-call local other than `status'.
    (defun nl_thread_mirror_condition_init_at (tag-buf tag-slot)
      (seq
       (ptr-write-u64 tag-buf 0 8587643705457665390)
       (ptr-write-u64 (+ tag-buf 8) 0 7596778115794956911)
       (ptr-write-u64 (+ tag-buf 16) 0 8391733522635649650)
       (ptr-write-u64 (+ tag-buf 24) 0 474315584609)
       (extern-call nl_alloc_symbol tag-buf 29 tag-slot)))
    (defun nl_thread_mirror_condition_init ()
      (nl_thread_mirror_condition_init_at
       (alloc-bytes 32 1) (alloc-bytes (vw-slot) 8)))
    (defun nl_thread_registry_add (env)
      (seq
       (nl_thread_mirror_condition_init)
       (nl_thread_registry_add_at
        env (heap-read-u64 (data-addr nl_thread_registry) 0))))
    (defun nl_thread_registry_add_startup_at (env startup i)
      ;; Parent-only ADD transaction, as above. The three canonical WORDs
      ;; live in the existing private reserve, not a borrowed arena view.
      (if (or (< i 0) (>= i 64) (< env 4096) (>= env 2305843009213693952)
              (/= (logand env 31) 0) (vw-isnt cons startup)
              (/= (heap-read-u64 env 120) (+ env 4096))
              (/= (heap-read-u64 env 168) 0))
          (- 0 1)
        (let* ((entry (nl_thread_registry_entry i)))
          (seq
           ;; This entry is outside COUNT until all slots/top are complete.
           (ptr-write-u64 entry 0 env)
           (ptr-write-u64 entry 8 (heap-read-u64 env 120))
           (let* ((slots (nl_root_frame_at env entry 3)))
             (if (= slots 0)
                 (seq (ptr-write-u64 entry 0 0) (ptr-write-u64 entry 8 0) (- 0 1))
               (seq
                (ptr-write-u64 slots 0 startup)
                (ptr-write-u64 slots 8 (vw-fixnum-shl env))
                (ptr-write-u64 slots 16 1)
                (ptr-write-u64 env 168 slots)
                ;; No callout between slot initialization and publication.
                (ptr-write-u64 (data-addr nl_thread_registry) 0 (+ i 1))
                i)))))))
    (defun nl_thread_registry_add_startup (env startup)
      (seq (nl_thread_mirror_condition_init)
           (nl_thread_registry_add_startup_at
            env startup (heap-read-u64 (data-addr nl_thread_registry) 0))))
    (defun nl_thread_registry_rollback_startup (env)
      ;; Only the parent, BEFORE a child exists, may remove its exact last ADD.
      (let* ((count (heap-read-u64 (data-addr nl_thread_registry) 0)))
        (if (or (<= count 0) (> count 64)) 1
          (let* ((entry (nl_thread_registry_entry (- count 1)))
                 (slots (heap-read-u64 env 168)))
            (if (or (/= (heap-read-u64 entry 0) env) (/= slots (+ env 4128))) 1
              (seq
               (ptr-write-u64 (data-addr nl_thread_registry) 0 (- count 1))
               (ptr-write-u64 slots 0 (vw-nil)) (ptr-write-u64 slots 8 (vw-nil)) (ptr-write-u64 slots 16 (vw-nil))
               (ptr-write-u64 env 120 (+ env 4096)) (ptr-write-u64 env 168 0)
               (ptr-write-u64 entry 0 0) (ptr-write-u64 entry 8 0) 0))))))
    (defun nl_thread_registry_clear ()
      (ptr-write-u64 (data-addr nl_thread_registry) 0 0))
    (defun nl_thread_registry_find_from (env i count)
      (if (or (>= i count) (>= i 64)) 0
        (if (= (heap-read-u64 (nl_thread_registry_entry i) 0) env)
            (nl_thread_registry_entry i)
          (nl_thread_registry_find_from env (+ i 1) count))))
    ;; Callers test the registry count inline first: with no worker thread
    ;; registered (the interpreter's normal state) every lookup answers 0, and
    ;; root reservation alone made 21 of these calls per interpreted defun
    ;; call.
    (defun nl_thread_registry_find (env)
      (nl_thread_registry_find_from
       env 0 (heap-read-u64 (data-addr nl_thread_registry) 0)))
    ;; GNU hands a nonlocal exit's values to its handler as Lisp_Object
    ;; values: signal_or_quit unwinds with Fcons (error_symbol, data)
    ;; (eval.c:1943, 1952, 2064), Fthrow with the value (eval.c:1464,
    ;; 1476-1478), unwind_to_catch stores it in the catch's val
    ;; (eval.c:1423, 1432), and internal_catch and
    ;; internal_lisp_condition_case read handlerlist->val (eval.c:1399,
    ;; 1659).  NeLisp leaves by return code, so a pending exit waits for its
    ;; handler in one place: its kind (@268435472: 1 signal, 2 throw, 0
    ;; none) and its two values, the condition symbol and its data or the
    ;; throw's tag and value, as WORDs in `nl_exit_values' (+0, +8).  The
    ;; values outlive the exit (only the kind is cleared), the collector
    ;; marks them (`nl_gc_mark_rootstack'), and 0, before the first exit,
    ;; reads as nil.  A raise site hands over WORDs or 32-byte views, stored
    ;; as a cons cell stores its car (`nl_val_clone_into': a cons or a
    ;; vectorlike keeps its identity), and the mutation epoch (@268435544)
    ;; moves because the values escape.
    (defun nl_exit_signal_w (sym data)
      ;; Tagged words already have the representation `nl_val_clone_into'
      ;; would store. A 32-byte view still needs the usual owned conversion.
      (seq (if (vw-is view sym)
               (extern-call nl_val_clone_into sym (data-addr nl_exit_values))
             (ptr-write-u64 (data-addr nl_exit_values) 0 sym))
           (if (vw-is view data)
               (extern-call nl_val_clone_into data (+ (data-addr nl_exit_values) 8))
             (ptr-write-u64 (data-addr nl_exit_values) 8 data))
           ;; A new signal supersedes any previous unwinding snapshot.
           (ptr-write-u64 (data-addr nl_bt_snapshot) 0 0)
           (ptr-write-u64 268435472 0 1)
           (atomic-fetch-add 268435544 1)
           ;; `handler-bind' and the debugger run here, before unwinding.
           ;; Unarmed, only a non-nil `debug-on-signal' needs Lisp here: +16
           ;; holds its symbol (0 before start-up), +16 of that its value.
           (if (= (ptr-read-u64 (data-addr nl_sig_armed) 0) 0)
               (let* ((dos (ptr-read-u64 (data-addr nl_sig_armed) 16)))
                 (if (= dos 0) 0
                   (if (= (ptr-read-u64 (vw-addr symbol dos) 16) (vw-nil)) 0
                     (extern-call nl_sig_debug 0))))
             (extern-call nl_sig_hook (ptr-read-u64 (data-addr nl_sig_armed) 0)))
           (vw-exit)))
    ;; The same with an explicit kind (1 signal, 2 throw): a throw, or a
    ;; frame that caught an exit and passes it on.
    (defun nl_exit_raise_w (kind tag val)
      ;; The tagged catch/throw operands already own their storage. Only
      ;; legacy views need the conversion before escaping the current frame.
      (seq (if (vw-is view tag)
               (extern-call nl_val_clone_into tag (data-addr nl_exit_values))
             (ptr-write-u64 (data-addr nl_exit_values) 0 tag))
           (if (vw-is view val)
               (extern-call nl_val_clone_into val (+ (data-addr nl_exit_values) 8))
             (ptr-write-u64 (data-addr nl_exit_values) 8 val))
           (ptr-write-u64 (data-addr nl_bt_snapshot) 0 0)
           (ptr-write-u64 268435472 0 kind)
           (atomic-fetch-add 268435544 1)
           0))
    ;; The exit's two values for its handler (handlerlist->val).
    (defun nl_exit_tag_w ()
      (let ((w (heap-read-u64 (data-addr nl_exit_values) 0))) (if (= w 0) (vw-nil) w)))
    (defun nl_exit_val_w ()
      (let ((w (heap-read-u64 (data-addr nl_exit_values) 8))) (if (= w 0) (vw-nil) w)))
    ;; GNU signal_or_quit's Fcons (error_symbol, data) (eval.c:1952): the
    ;; value a condition-case variable receives, built into OUT.
    (defun nl_exit_condition_into (out)
      (extern-call nelisp_cons_construct (nl_exit_tag_w) (nl_exit_val_w) out))
    ;; GNU runs unwind-protect cleanups inside unbind_to while the catch
    ;; holds the exit's value (unwind_to_catch, eval.c:1432, 1445-1454).  Here a cleanup that
    ;; returns normally must leave a pending exit as it found it: save the
    ;; two WORDs in a WORD frame on ENV's root stack, which keeps them alive
    ;; while the cleanup runs, and put them back afterwards.  The caller
    ;; releases the frame with a mark taken before the save.  0: no room.
    (defun nl_exit_save (env)
      (let ((frame (nl_root_frame env 2)))
        (if (= frame 0) 0
          (seq (ptr-write-u64 frame 0 (nl_exit_tag_w))
               (ptr-write-u64 (+ frame 8) 0 (nl_exit_val_w))
               frame))))
    (defun nl_exit_restore (frame)
      (seq (ptr-write-u64 (data-addr nl_exit_values) 0 (heap-read-u64 frame 0))
           (ptr-write-u64 (data-addr nl_exit_values) 8 (heap-read-u64 (+ frame 8) 0))
           0))
    ;; Catchable mirror-write refusal, recorded through `nl_exit_signal_w'.
    ;; Build VAL as (NAME), so the uncaught diagnostic names the
    ;; attempted global and a condition-case handler can inspect `(cadr err)'.
    (defun nl_thread_mirror_mutation_signal_at
        (name-ptr tag-buf nil-slot _pad)
      (let* ((sig-tag (alloc-bytes (vw-slot) 8))
             (sig-val (alloc-bytes (vw-slot) 8)))
        (seq
         (ptr-write-u64 tag-buf 0 8587643705457665390)
         (ptr-write-u64 (+ tag-buf 8) 0 7596778115794956911)
         (ptr-write-u64 (+ tag-buf 16) 0 8391733522635649650)
         (ptr-write-u64 (+ tag-buf 24) 0 474315584609)
         (extern-call nl_alloc_symbol tag-buf 29 sig-tag)
         (ptr-write-u64 nil-slot 0 0)
         (ptr-write-u64 (+ nil-slot 8) 0 0)
         (ptr-write-u64 (+ nil-slot 16) 0 0)
         (ptr-write-u64 (+ nil-slot 24) 0 0)
         (extern-call nelisp_cons_construct name-ptr nil-slot sig-val)
         (nl_exit_signal_w sig-tag sig-val)
         1)))
    (defun nl_thread_mirror_mutation_signal (name-ptr)
      (nl_thread_mirror_mutation_signal_at
       name-ptr (alloc-bytes 32 1) (alloc-bytes (vw-slot) 8) 0))
    (defun nl_thread_mirror_mutation_guard_registered (entry name-ptr)
      (if (= entry 0) 0
        ;; Legacy eval threads have private dynamic bindings and retain their
        ;; ordinary shared-default writes. Registry workers keep their bounded
        ;; no-mirror-mutation contract. env+168 is the legacy launch pointer.
        (if (> (heap-read-u64 (heap-read-u64 entry 0) 168) 4096) 0
          (nl_thread_mirror_mutation_signal name-ptr))))
    (defun nl_thread_mirror_mutation_guard (mirror-ptr name-ptr)
      ;; Outside a parallel section count is zero: one load + compare, no scan.
      (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0)
          0
        (nl_thread_mirror_mutation_guard_registered
         (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 0 (nl_thread_registry_find mirror-ptr)) name-ptr)))
    ;; The AOT DSL has no separate atomic-store operation.  A successful
    ;; SeqCst compare-exchange is the required atomic publication store; the
    ;; fetch-add by zero supplies its SeqCst expected value / marker load.
    (defun nl_thread_registry_store_top (entry top)
      (if (= (atomic-compare-exchange
              (+ entry 8) (atomic-fetch-add (+ entry 8) 0) top)
             1)
          top
        (nl_thread_registry_store_top entry top)))
    ;; Tier 3b stop-the-world park barrier.  The spin loops deliberately use
    ;; the already-proven `nl_thread_join_impl' shape: an aligned atomic/load
    ;; predicate and an empty body.  The collector-side loop is bounded; its
    ;; sole across-call-style local is `status', and every runtime value is
    ;; threaded through helper arguments.
    (defun nl_thread_park_request_store (value)
      (if (= (atomic-compare-exchange
              (+ (data-addr nl_thread_parallel_ctx) 24)
              (atomic-fetch-add (+ (data-addr nl_thread_parallel_ctx) 24) 0)
              value)
             1)
          value
        (nl_thread_park_request_store value)))
    (defun nl_thread_park_missed ()
      (nl_seq2
       (atomic-fetch-add (+ (data-addr nl_thread_parallel_ctx) 40) 1)
       0))
    (defun nl_thread_park_wait_bounded (expected)
      (let ((status 16777216))
        (seq
         (while (if (< (atomic-fetch-add
                        (+ (data-addr nl_thread_parallel_ctx) 32) 0)
                       expected)
                    (> status 0)
                  0)
           (setq status (- status 1)))
         (if (>= (atomic-fetch-add
                  (+ (data-addr nl_thread_parallel_ctx) 32) 0)
                 expected)
             1
           0))))
    (defun nl_thread_park_request_wait (expected)
      (if (= (nl_thread_park_wait_bounded expected) 1)
          (nl_seq2
           (ptr-write-u64 (data-addr nl_thread_parallel_ctx) 48 expected)
           1)
        (nl_seq2
         (nl_thread_park_request_store 0)
         (nl_thread_park_missed))))
    (defun nl_thread_park_request_claim (expected)
      (if (= (atomic-fetch-add
              (+ (data-addr nl_thread_parallel_ctx) 32) 0)
             0)
          (if (= (atomic-compare-exchange
                  (+ (data-addr nl_thread_parallel_ctx) 24) 0 1)
                 1)
              (nl_thread_park_request_wait expected)
            (nl_thread_park_missed))
        (nl_thread_park_missed)))
    (defun nl_thread_park_request_begin ()
      (nl_thread_park_request_claim
       (heap-read-u64 (data-addr nl_thread_registry) 0)))
    (defun nl_thread_park_request_end ()
      (nl_thread_park_request_store 0))
    (defun nl_thread_park_collect_succeeded ()
      (nl_seq2
       (atomic-fetch-add (+ (data-addr nl_thread_parallel_ctx) 56) 1)
       0))
    (defun nl_thread_park_safepoint_at (entry)
      (if (= entry 0) 0
        (if (= (atomic-fetch-add
                (+ (data-addr nl_thread_parallel_ctx) 24) 0)
               1)
            (seq
             (atomic-fetch-add (+ (data-addr nl_thread_parallel_ctx) 32) 1)
             (while (= (atomic-fetch-add
                        (+ (data-addr nl_thread_parallel_ctx) 24) 0)
                       1)
               0)
             (atomic-fetch-add (+ (data-addr nl_thread_parallel_ctx) 32)
                               (- 0 1))
             1)
          0)))
    (defun nl_thread_park_safepoint (env)
      (nl_thread_park_safepoint_at (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 0 (nl_thread_registry_find env))))
    (defun nl_root_mark_at (env entry)
      (if (= entry 0)
          (heap-read-u64 (data-addr nl_rootstack_top) 0)
        (heap-read-u64 env 120)))
    (defun nl_root_mark (env)
      (nl_root_mark_at env (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 0 (nl_thread_registry_find env))))
    (defun nl_root_depth ()
      (if (= (heap-read-u64 (data-addr nl_rootstack_top) 0) 0) 0
        (sar (- (heap-read-u64 (data-addr nl_rootstack_top) 0)
                (data-addr nl_rootstack_region))
             5)))
    ;; Reserve one 32-byte slot at top, zero it, bump top, return slot addr.
    ;; END of the fixed region: 131072 entries * 32 bytes.  The bump below had
    ;; no bound at all, so a deep enough recursion walked `top' straight out of
    ;; `nl_rootstack_region' and kept writing into whatever bss follows it --
    ;; a silent out-of-bounds write that surfaces as a SIGSEGV somewhere else
    ;; entirely.  Doc 152 Stage 3 rooting costs root-depth 3N+6 per non-tail
    ;; recursion, so the ceiling is reachable, and any future arm that roots
    ;; one more slot per call lowers the recursion depth at which it is hit.
    ;; Answering 0 here lets `nl_root_reserve_at' fall back to an ordinary
    ;; scratch: that slot is then unrooted, which is exactly what every caller
    ;; had before Stage 3, rather than memory corruption.
    (defun nl_rootstack_end ()
      (+ (data-addr nl_rootstack_region) 4194304))
    ;; Mirror lookup accepts a Sexp view only while its 32-byte slot is a
    ;; live root. Main-thread roots occupy the global BSS range; registered
    ;; workers use their private env+4096 arena and publish the active top in
    ;; the registry. Keep this check bounded and require a complete aligned
    ;; slot below the current top so freed, future, or interior addresses do
    ;; not become trusted lookup keys.
    (defun nl_rootstack_slot_active_worker (slot i count)
      (if (>= i count) 0
        (let* ((entry (nl_thread_registry_entry i))
               (env (heap-read-u64 entry 0))
               (top (atomic-fetch-add (+ entry 8) 0))
               (base (+ env 4096))
               (end (+ env 1052672)))
          (if (and (/= env 0)
                   (>= top base) (<= top end)
                   (= (logand (- top base) 31) 0)
                   (>= slot base) (<= slot (- top 32))
                   (= (logand (- slot base) 31) 0))
              1
            (nl_rootstack_slot_active_worker slot (+ i 1) count)))))
    (defun nl_rootstack_slot_active (slot)
      (let* ((base (data-addr nl_rootstack_region))
             (end (nl_rootstack_end))
             (top (heap-read-u64 (data-addr nl_rootstack_top) 0)))
        (if (and (/= top 0)
                 (>= top base) (<= top end)
                 (= (logand (- top base) 31) 0)
                 (>= slot base) (<= slot (- top 32))
                 (= (logand (- slot base) 31) 0))
            1
          (nl_rootstack_slot_active_worker
           slot 0 (heap-read-u64 (data-addr nl_thread_registry) 0)))))
    (defun nl_root_reserve_slot (slot)
      (if (= slot 0) 0
        (if (> (+ slot 32) (nl_rootstack_end)) 0
          (seq (ptr-write-u64 slot 0 0)
               (ptr-write-u64 (+ slot 8) 0 0)
               (ptr-write-u64 (+ slot 16) 0 0)
               (ptr-write-u64 (+ slot 24) 0 0)
               (ptr-write-u64 (data-addr nl_rootstack_top) 0 (+ slot 32))
               slot))))
    (defun nl_root_reserve_private (env entry slot)
      (if (= slot 0) 0
        (seq
         (ptr-write-u64 slot 0 0)
         (ptr-write-u64 (+ slot 8) 0 0)
         (ptr-write-u64 (+ slot 16) 0 0)
         (ptr-write-u64 (+ slot 24) 0 0)
         (ptr-write-u64 env 120 (+ slot 32))
         (nl_thread_registry_store_top entry (+ slot 32))
         slot)))
    ;; A full region answers an ordinary scratch slot instead of 0: every
    ;; caller writes through the returned pointer immediately, so 0 would be a
    ;; null store.  The fallback slot is not a GC root -- the caller is back to
    ;; pre-Stage-3 behaviour for that one value -- which is a bounded loss of
    ;; precision at a recursion depth that already had none.
    (defun nl_root_reserve_or_scratch (slot)
      (if (= slot 0) (alloc-bytes (vw-slot) 8) slot))
    (defun nl_root_reserve_at (env entry)
      (if (= entry 0)
          (seq
           (if (= (heap-read-u64 (data-addr nl_rootstack_top) 0) 0)
               (nl_rootstack_init) 0)
           (nl_root_reserve_or_scratch
            (nl_root_reserve_slot
             (heap-read-u64 (data-addr nl_rootstack_top) 0))))
        (nl_root_reserve_or_scratch
         (nl_root_reserve_private env entry (heap-read-u64 env 120)))))
    (defun nl_root_reserve (env)
      (nl_root_reserve_at env (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 0 (nl_thread_registry_find env))))
    ;; The native loader cannot use `nl_root_reserve': its capacity fallback
    ;; is deliberately unrooted scratch for legacy callers.  Object arguments
    ;; must remain visible to a moving collection, so this variant reserves
    ;; only from a validated registered region and answers 0 on exhaustion.
    (defun nl_root_reserve_checked (env)
      (let* ((entry (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 0 (nl_thread_registry_find env))))
        (if (= entry 0)
            (seq
             (if (= (heap-read-u64 (data-addr nl_rootstack_top) 0) 0)
                 (nl_rootstack_init) 0)
             (let* ((slot (heap-read-u64 (data-addr nl_rootstack_top) 0))
                    (base (data-addr nl_rootstack_region)))
               (if (if (< slot base) 1
                     (if (> (+ slot 32) (nl_rootstack_end)) 1
                       (if (/= (logand (- slot base) 31) 0) 1 0)))
                   0
                 (nl_root_reserve_slot slot))))
          (let* ((slot (heap-read-u64 env 120))
                 (base (+ env 4096))
                 (end (+ env 1052672)))
            (if (if (< slot base) 1
                  (if (> (+ slot 32) end) 1
                    (if (/= (logand (- slot base) 31) 0) 1 0)))
                0
              (nl_root_reserve_private env entry slot))))))
    (defun nl_root_release_at (env entry marker)
      (if (= entry 0)
          (ptr-write-u64 (data-addr nl_rootstack_top) 0 marker)
        (seq
         (ptr-write-u64 env 120 marker)
         (nl_thread_registry_store_top entry marker)
         0)))
    (defun nl_root_release (env marker)
      (nl_root_release_at env (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 0 (nl_thread_registry_find env)) marker))
    ;; WORD frames (word-heap S6.3), after GNU's bytecode stack: a bc_frame
    ;; header followed by its data stack (bytecode.c:366-376), traced by
    ;; mark_bytecode (bytecode.c:396-428).  A frame is one 32-byte header
    ;; entry -- +0 the marker 1464226381 (no Sexp tag is that large), +8 the
    ;; slot count N, +16 and +24 zero -- followed by N WORD slots padded to
    ;; whole 32-byte entries, so every later entry stays aligned.  The walkers
    ;; below trace the N slots with `nl_gc_mark_word' and step over the
    ;; padding.  Every slot starts as nil (3), never 0, which the WORD marker
    ;; would take for a block.  A frame belongs to the same LIFO stack as the
    ;; Sexp slots: `nl_root_release' to a mark taken before it pops it, on
    ;; the main thread and in a Tier-3b worker's private region alike.
    ;; Answers the address of slot 0, or 0 when the region cannot hold it.
    (defun nl_root_frame_at (env entry n)
      (let* ((top (if (= entry 0) (heap-read-u64 (data-addr nl_rootstack_top) 0)
                    (heap-read-u64 env 120)))
             (base (if (= entry 0) (data-addr nl_rootstack_region) (+ env 4096)))
             (end (if (= entry 0) (nl_rootstack_end) (+ env 1052672)))
             (next (+ top (+ 32 (logand (+ (* n 8) 31) -32))))
             (i 0))
        (if (if (< top base) 1
              (if (> next end) 1
                (if (/= (logand (- top base) 31) 0) 1 0)))
            0
          (seq
           (ptr-write-u64 top 0 1464226381)
           (ptr-write-u64 top 8 n)
           (ptr-write-u64 top 16 0)
           (ptr-write-u64 top 24 0)
           (while (< i n)
             (seq (ptr-write-u64 (+ top (+ 32 (* i 8))) 0 (vw-nil))
                  (setq i (+ i 1))))
           (if (= entry 0)
               (ptr-write-u64 (data-addr nl_rootstack_top) 0 next)
             (seq (ptr-write-u64 env 120 next)
                  (nl_thread_registry_store_top entry next)))
           (+ top 32)))))
    ;; The evaluator's normal state, the main thread with no worker
    ;; registered and its stack set up, takes the frame inline: one bounds
    ;; check, the header and the nil slots, as GNU's frame push is a few
    ;; stores (bytecode.c:510-525).  Anything else goes through
    ;; `nl_root_frame_at'.
    (defun nl_root_frame (env n)
      (let* ((top (heap-read-u64 (data-addr nl_rootstack_top) 0))
             (next (+ top (+ 32 (logand (+ (* n 8) 31) -32)))))
        (if (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0)
                (if (= top 0) 0 (<= next (nl_rootstack_end))) 0)
            (let* ((slot (+ top 32)) (end (+ slot (* n 8))))
              (seq
               (ptr-write-u64 top 0 1464226381)
               (ptr-write-u64 top 8 n)
               (ptr-write-u64 top 16 0)
               (ptr-write-u64 top 24 0)
               ;; A nonempty frame already has one padded 32-byte block.
               ;; Initialize it at fixed offsets and loop only for the tail.
               (if (> n 0)
                   (seq (ptr-write-u64 slot 0 (vw-nil))
                        (ptr-write-u64 slot 8 (vw-nil))
                        (ptr-write-u64 slot 16 (vw-nil))
                        (ptr-write-u64 slot 24 (vw-nil))
                        (setq slot (+ slot 32))
                        (while (< slot end)
                          (seq (ptr-write-u64 slot 0 (vw-nil))
                               (setq slot (+ slot 8)))))
                 0)
               (ptr-write-u64 (data-addr nl_rootstack_top) 0 next)
               (+ top 32)))
          (nl_root_frame_slow env n))))
    (defun nl_root_frame_slow (env n)
      (let* ((entry (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 0
                      (nl_thread_registry_find env))))
        (seq
         (if (= entry 0)
             (if (= (heap-read-u64 (data-addr nl_rootstack_top) 0) 0)
                 (nl_rootstack_init) 0)
           0)
         (nl_root_frame_at env entry n))))
    ;; Native loader roots live in a separate driver-owned BSS region.  The
    ;; evaluator restores its ordinary root top after every interpreted call,
    ;; so a loader frame must never borrow that stack.  Pinning is single-owner:
    ;; calls from registered workers, and any caller with a different env,
    ;; fail closed instead of sharing mutable roots.  Doc 207: the owning env
    ;; may nest frames strictly LIFO (a native activation calling back into
    ;; Lisp that enters another native activation).  A nested frame starts
    ;; with a link slot holding the enclosing marker; the enclosing frame's
    ;; slots stay below it, still scanned as roots, but outside the inner
    ;; frame's active range.
    (defun nl_root_pin_begin_nested (env)
      (let* ((control (data-addr nl_root_pin_control))
             (base (data-addr nl_root_pin_region))
             (end (+ base 524288))
             (top (atomic-fetch-add (+ control 24) 0))
             (prev (heap-read-u64 control 16)))
        (if (if (/= (atomic-fetch-add control 0) 1) 1
              (if (/= (heap-read-u64 control 8) env) 1
                (if (/= (heap-read-u64 control 48) 1) 1
                (if (< top base) 1
                  (if (> (+ top 64) end) 1
                    (if (/= (logand (- top base) 31) 0) 1 0))))))
            0
          (seq
           ;; Fixnum-tagged link: the collector treats it as an integer.
           (ptr-write-u64 top 0 2)
           (ptr-write-u64 (+ top 8) 0 prev)
           (ptr-write-u64 (+ top 16) 0 1234567890123456789)
           (ptr-write-u64 (+ top 24) 0 (+ top 32))
           (ptr-write-u64 (+ control 24) 0 (+ top 32))
           (ptr-write-u64 (+ control 16) 0 (+ top 32))
           (+ top 32)))))
    (defun nl_root_pin_begin (env)
        (if (/= (heap-read-u64 (data-addr nl_thread_registry) 0) 0)
            0
        (if (= (heap-read-u64 (data-addr nl_root_pin_control) 48) 0)
            (if (= (atomic-compare-exchange
                    (data-addr nl_root_pin_control) 0 1)
                   1)
                (seq
                 (ptr-write-u64 (data-addr nl_root_pin_control) 8 env)
                 (if (= (heap-read-u64 (data-addr nl_root_pin_control) 24) 0)
                     (ptr-write-u64 (data-addr nl_root_pin_control) 24
                                    (data-addr nl_root_pin_region))
                   0)
                 (let ((marker
                        (heap-read-u64 (data-addr nl_root_pin_control) 24)))
                   (ptr-write-u64 (data-addr nl_root_pin_control) 16 marker)
                   (ptr-write-u64 (data-addr nl_root_pin_control) 48 1)
                   marker))
              0)
          (if (= (heap-read-u64 (data-addr nl_root_pin_control) 48) 1)
              (nl_root_pin_begin_nested env)
            0))))
    (defun nl_root_pin_reserve (env marker)
      (let* ((control (data-addr nl_root_pin_control))
             (base (data-addr nl_root_pin_region))
             (end (+ base 524288))
             (top (atomic-fetch-add (+ control 24) 0)))
        (if (if (/= (atomic-fetch-add control 0) 1) 1
              (if (/= (heap-read-u64 control 8) env) 1
              (if (/= (heap-read-u64 control 48) 1) 1
               (if (/= (heap-read-u64 control 16) marker) 1
                  (if (if (< top base) 1
                        (if (> (+ top 32) end) 1
                          (if (/= (logand (- top base) 31) 0) 1 0)))
                      1 0)))))
            0
          (seq
           (ptr-write-u64 top 0 0)
           (ptr-write-u64 (+ top 8) 0 0)
           (ptr-write-u64 (+ top 16) 0 0)
           (ptr-write-u64 (+ top 24) 0 0)
           (if (= (atomic-compare-exchange (+ control 24) top (+ top 32)) 1)
               top
             0)))))
    ;; Native artifact name slots are valid Sexp views while their pin frame
    ;; is active, even though the driver-owned pin region is outside the GC
    ;; arena.  Keep acceptance bounded to an aligned, fully reserved slot.
    (defun nl_root_pin_slot_active (slot)
      (let* ((control (data-addr nl_root_pin_control))
             (base (data-addr nl_root_pin_region))
             (end (+ base 524288))
             (top (atomic-fetch-add (+ control 24) 0))
             (marker (heap-read-u64 control 16)))
        (if (and (= (atomic-fetch-add control 0) 1)
                 (> (heap-read-u64 control 8) 0)
                 (>= top base)
                 (<= top end)
                 (= (logand (- top base) 31) 0)
                 (>= marker base)
                 (<= marker top)
                 (<= marker end)
                 (= (logand (- marker base) 31) 0)
                 (>= slot marker)
                 (>= slot base)
                 (<= slot (- top 32))
                 (= (logand (- slot base) 31) 0))
            1
          0)))
    (defun nl_root_pin_end_valid (base top marker)
        (if (< marker base) 0
          (if (> marker top) 0
            (if (> top (+ base 524288)) 0
              (if (/= (logand (- marker base) 31) 0) 0 1)))))
    (defun nl_root_pin_nested_link_p (base marker)
      (if (< marker (+ base 32)) 0
        (let ((link (- marker 32)))
          (if (and (= (heap-read-u64 link 0) 2)
                   (= (heap-read-u64 link 16) 1234567890123456789)
                   (= (heap-read-u64 link 24) marker))
              1 0))))
    (defun nl_root_pin_end_nested (control marker)
      (let ((link (- marker 32)))
        (seq
         (ptr-write-u64 (+ control 16) 0 (heap-read-u64 link 8))
         (ptr-write-u64 (+ control 24) 0 link)
         (ptr-write-u64 link 0 0)
         (ptr-write-u64 (+ link 8) 0 0)
         (ptr-write-u64 (+ link 16) 0 0)
         (ptr-write-u64 (+ link 24) 0 0)
         1)))
    (defun nl_root_pin_end (env marker)
      (let* ((control (data-addr nl_root_pin_control))
             (base (data-addr nl_root_pin_region))
             (top (atomic-fetch-add (+ control 24) 0)))
        (if (= (atomic-fetch-add control 0) 1)
            (if (= (heap-read-u64 control 48) 1)
                (if (= (heap-read-u64 control 8) env)
                    (if (= (heap-read-u64 control 16) marker)
                        (if (= (nl_root_pin_end_valid base top marker) 1)
                            (if (= (nl_root_pin_nested_link_p base marker) 1)
                                (nl_root_pin_end_nested control marker)
                              (seq
                               (ptr-write-u64 (+ control 24) 0 marker)
                               (ptr-write-u64 (+ control 8) 0 0)
                               (ptr-write-u64 (+ control 16) 0 0)
                               (ptr-write-u64 (+ control 48) 0 0)
                               (if (= (atomic-compare-exchange control 1 0) 1)
                                   1 0)))
                          0)
                      0)
                  0)
              0)
          0)))
    ;; V2 tickets are process-local identities, independent of reusable root
    ;; addresses.  Control offsets +32/+40/+48 hold current/next/mode; nested
    ;; links store the enclosing ticket in their +16 word.  The monotonic
    ;; counter fails closed before signed-i64 wrap and is never serialized.
    ;; The standalone linker reserves a 64-byte control prefix before the
    ;; pin-root region so these fields cannot overlap the first root slot.
    (defun nl_root_pin_v2_next_token (control)
      (let* ((next (heap-read-u64 control 40))
             (token (if (= next 0) 1 next)))
        ;; Tickets are positive signed-i64 values in the ptr-call ABI; stop at
        ;; INT64_MAX instead of allowing an emitter or host to wrap the u64.
        (if (>= token 9223372036854775807) 0 token)))
    (defun nl_root_pin_v2_commit_token (control token)
      (seq
       (ptr-write-u64 (+ control 32) 0 token)
       (ptr-write-u64 (+ control 40) 0 (+ token 1))
       token))
    (defun nl_root_pin_begin_v2 (env)
      (let* ((control (data-addr nl_root_pin_control))
             (base (data-addr nl_root_pin_region))
             (mode (heap-read-u64 control 48))
             (token (nl_root_pin_v2_next_token control)))
        (if (or (= token 0)
                (/= (heap-read-u64 (data-addr nl_thread_registry) 0) 0))
            0
          (if (= mode 0)
              (if (= (atomic-compare-exchange control 0 1) 1)
                  (seq
                   (ptr-write-u64 (+ control 8) 0 env)
                   (if (= (heap-read-u64 control 24) 0)
                       (ptr-write-u64 (+ control 24) 0 base)
                     0)
                   (ptr-write-u64 (+ control 16) 0
                                  (heap-read-u64 control 24))
                   (ptr-write-u64 (+ control 48) 0 2)
                   (nl_root_pin_v2_commit_token control token))
                0)
            (if (= mode 2)
                (let* ((top (atomic-fetch-add (+ control 24) 0))
                       (prev-marker (heap-read-u64 control 16))
                       (prev-token (heap-read-u64 control 32))
                       (end (+ base 524288)))
                  (if (if (/= (atomic-fetch-add control 0) 1) 1
                        (if (/= (heap-read-u64 control 8) env) 1
                          (if (< top base) 1
                            (if (> (+ top 64) end) 1
                              (if (/= (logand (- top base) 31) 0) 1 0)))))
                      0
                    (seq
                     (ptr-write-u64 top 0 2)
                     (ptr-write-u64 (+ top 8) 0 prev-marker)
                     (ptr-write-u64 (+ top 16) 0 prev-token)
                     (ptr-write-u64 (+ top 24) 0 (+ top 32))
                     (ptr-write-u64 (+ control 24) 0 (+ top 32))
                     (ptr-write-u64 (+ control 16) 0 (+ top 32))
                     (nl_root_pin_v2_commit_token control token))))
              0)))))
    (defun nl_root_pin_reserve_v2 (env token)
      (let* ((control (data-addr nl_root_pin_control))
             (base (data-addr nl_root_pin_region))
             (end (+ base 524288))
             (top (atomic-fetch-add (+ control 24) 0)))
        (if (if (/= (atomic-fetch-add control 0) 1) 1
              (if (/= (heap-read-u64 control 48) 2) 1
                (if (/= (heap-read-u64 control 8) env) 1
                  (if (/= (heap-read-u64 control 32) token) 1
                    (if (if (< top base) 1
                          (if (> (+ top 32) end) 1
                            (if (/= (logand (- top base) 31) 0) 1 0)))
                        1 0)))))
            0
          (seq
           (ptr-write-u64 top 0 0)
           (ptr-write-u64 (+ top 8) 0 0)
           (ptr-write-u64 (+ top 16) 0 0)
           (ptr-write-u64 (+ top 24) 0 0)
           (if (= (atomic-compare-exchange (+ control 24) top (+ top 32)) 1)
               top
             0)))))
    ;; Clause 1 root storage. Reserve and publish one contiguous, zeroed bank
    ;; with the same ownership, ticket, alignment and capacity checks as the
    ;; single-slot API. No allocation/evaluator/GC call occurs before publish.
    (defun nl_root_pin_reserve_many_v2 (env token count)
      (let* ((control (data-addr nl_root_pin_control))
             (base (data-addr nl_root_pin_region))
             (end (+ base 524288))
             (top (atomic-fetch-add (+ control 24) 0))
             (next (+ top (* count 32))) (i 0))
        (if (or (< count 1) (> count 255)
                (/= (atomic-fetch-add control 0) 1)
                (/= (heap-read-u64 control 48) 2)
                (/= (heap-read-u64 control 8) env)
                (/= (heap-read-u64 control 32) token)
                (< top base) (> next end)
                (/= (logand (- top base) 31) 0))
            0
          (seq
           (while (< i count)
             (let ((slot (+ top (* i 32))))
               (ptr-write-u64 slot 0 0)
               (ptr-write-u64 slot 8 0)
               (ptr-write-u64 slot 16 0)
               (ptr-write-u64 slot 24 0))
             (setq i (+ i 1)))
           (if (= (atomic-compare-exchange (+ control 24) top next) 1) top 0)))))
    (defun nl_root_pin_end_v2 (env token)
      (let* ((control (data-addr nl_root_pin_control))
             (base (data-addr nl_root_pin_region))
             (top (atomic-fetch-add (+ control 24) 0))
             (marker (heap-read-u64 control 16)))
        (if (= (atomic-fetch-add control 0) 1)
          (if (= (heap-read-u64 control 48) 2)
           (if (= (heap-read-u64 control 8) env)
            (if (= (heap-read-u64 control 32) token)
             (if (= (nl_root_pin_end_valid base top marker) 1)
            (if (> marker base)
                (let ((link (- marker 32)))
                  (if (and (= (heap-read-u64 link 0) 2)
                           (= (heap-read-u64 link 24) marker)
                           (> (heap-read-u64 link 16) 0))
                      (seq
                       (ptr-write-u64 (+ control 16) 0
                                      (heap-read-u64 link 8))
                       (ptr-write-u64 (+ control 24) 0 link)
                       (ptr-write-u64 (+ control 32) 0
                                      (heap-read-u64 link 16))
                       (ptr-write-u64 link 0 0)
                       (ptr-write-u64 (+ link 8) 0 0)
                       (ptr-write-u64 (+ link 16) 0 0)
                       (ptr-write-u64 (+ link 24) 0 0)
                       1)
                    0))
              (seq
               (ptr-write-u64 (+ control 24) 0 marker)
               (ptr-write-u64 (+ control 8) 0 0)
               (ptr-write-u64 (+ control 16) 0 0)
               (ptr-write-u64 (+ control 32) 0 0)
               (ptr-write-u64 (+ control 48) 0 0)
               (if (= (atomic-compare-exchange control 1 0) 1) 1 0)))
             0)
            0)
           0)
          0)
          0)))
    ;; Return an index into only the active frame's reserved slots.  The
    ;; caller supplies no address, so every pointer is derived from the
    ;; runtime-owned frame marker after validating its ticket and link.
    (defun nl_root_pin_slot_v2 (env token index)
      (let* ((control (data-addr nl_root_pin_control))
             (base (data-addr nl_root_pin_region))
             (region-end (if (> base 9223372036854251519)
                             0 (+ base 524288)))
             (top (atomic-fetch-add (+ control 24) 0))
             (marker (heap-read-u64 control 16))
             (safe-marker
              (if (if (= region-end 0) 1
                    (if (< marker base) 1 (> marker region-end)))
                  base marker))
             (safe-top
              (if (if (= region-end 0) 1
                    (if (< top base) 1 (> top region-end)))
                  base top))
             (safe-index
              (if (if (< index 0) 1
                    (if (>= index 16384)
                        1 (> safe-marker 9223372036854251519)))
                  0 index))
             (slot (+ safe-marker (* safe-index 32)))
             (slot-end (if (> slot 9223372036854775775)
                           0 (+ slot 32)))
             (link (if (> safe-marker base) (- safe-marker 32) base))
             (parent-marker (heap-read-u64 link 8))
             (safe-parent-marker
              (if (if (< parent-marker base) 1 (> parent-marker link))
                  base parent-marker))
             (parent-token (heap-read-u64 link 16))
             (frame-valid
              (if (= safe-marker base) 1
                (if (and (> safe-marker base)
                         (>= link base)
                         (= (heap-read-u64 link 0) 2)
                         (= (heap-read-u64 link 24) safe-marker)
                         (>= parent-marker base)
                         (<= parent-marker link)
                         (= (logand (- safe-parent-marker base) 31) 0)
                         (> parent-token 0)
                         (< parent-token token))
                    1 0))))
        (if (if (or (/= (atomic-fetch-add control 0) 1)
                    (/= (heap-read-u64 control 48) 2)
                    (/= (heap-read-u64 control 8) env)
                    (<= token 0)
                    (/= (heap-read-u64 control 32) token)
                    (= region-end 0)
                    (< marker base) (> marker top) (> top region-end)
                    (/= (logand (- marker base) 31) 0)
                    (/= (logand (- safe-top base) 31) 0)
                    (= frame-valid 0)
                    (< index 0) (>= index 16384)
                    (= slot-end 0) (< slot marker) (> slot-end top))
                1 0)
            0
          slot)))
    ;; Return status: 0 success, 1 unsupported input tag, 2 malformed request.
    ;; The caller supplies only root-slot indices; both addresses are resolved
    ;; and authenticated before either slot is dereferenced.  No object pointer
    ;; is kept across the CAR accessor call, which may materialise an immediate.
    ;; Doc 215: store value WORD W as a 32-byte Sexp in root slot OUTPUT.
    ;; A pointer WORD is the child's own box (copied, as the old view copy
    ;; did); an immediate is written as its storage form (tag 0 nil, 1 t,
    ;; 2 fixnum) without allocating.  Returns 0 (success status).
    (defun nl_native_store_word_v2 (output w)
      (if (vw-isnt view w)
          (seq (nl_sexp_clone_into w output) 0)
        (seq (ptr-write-u64 output 0 (heap-read-u64 w 0))
             (ptr-write-u64 output 8 (heap-read-u64 w 8))
             (ptr-write-u64 output 16 (heap-read-u64 w 16))
             (ptr-write-u64 output 24 (heap-read-u64 w 24)) 0)))

    (defun nl_native_car_v2 (env token input-index output-index)
      (let* ((input (nl_root_pin_slot_v2 env token input-index))
             (output (nl_root_pin_slot_v2 env token output-index)))
        (if (or (= input 0) (= output 0)) 2
          (let ((tag (heap-sexp-tag-word input)))
            (if (= tag 0)
                (seq
                 (ptr-write-u64 output 0 0)
                 (ptr-write-u64 output 8 0)
                 (ptr-write-u64 output 16 0)
                 (ptr-write-u64 output 24 0)
                 0)
              (if (= tag 7)
                  ;; Doc 215: read the car WORD and store it into the pinned
                  ;; OUTPUT root slot directly (no materialised view box).
                  (let ((car-word (nl_cons_car_word input)))
                    (if (= car-word 0) 2
                      (nl_native_store_word_v2 output car-word)))
                1))))))
    ;; Return status: 0 success, 2 malformed request.  Resolve every input
    ;; and output slot before reading values or calling the allocating
    ;; constructor.  The constructor receives only addresses inside this live
    ;; frame, so its allocations can collect without losing either input.
    (defun nl_native_cons_v2 (env token car-index cdr-index output-index)
      (let* ((car-slot (nl_root_pin_slot_v2 env token car-index))
             (cdr-slot (nl_root_pin_slot_v2 env token cdr-index))
             (output-slot (nl_root_pin_slot_v2 env token output-index)))
        (if (or (= car-slot 0) (= cdr-slot 0) (= output-slot 0))
            2
          (seq (extern-call nelisp_cons_construct
                            car-slot cdr-slot output-slot)
               0))))
    ;; Return status: 0 success, 1 wrong type, 2 malformed request.
    ;; The result of nl_cons_cdr_ptr is copied immediately into the already
    ;; authenticated output root; the input/output roots remain live during
    ;; any materialization allocation inside that accessor.
    (defun nl_native_cdr_v2 (env token input-index output-index)
      (let* ((input (nl_root_pin_slot_v2 env token input-index))
             (output (nl_root_pin_slot_v2 env token output-index)))
        (if (or (= input 0) (= output 0)) 2
          (let ((tag (heap-sexp-tag-word input)))
            (if (= tag 0)
                (seq
                 (ptr-write-u64 output 0 0)
                 (ptr-write-u64 output 8 0)
                 (ptr-write-u64 output 16 0)
                 (ptr-write-u64 output 24 0)
                 0)
              (if (= tag 7)
                  ;; Doc 215: read the cdr WORD and store it into the pinned
                  ;; OUTPUT root slot directly (no materialised view box).
                  (let ((cdr-word (nl_cons_cdr_word input)))
                    (if (= cdr-word 0) 2
                      (nl_native_store_word_v2 output cdr-word)))
                1))))))
    ;; GC: walk [region, top) in 32-byte steps, mark each slot like a root;
    ;; a WORD frame (`nl_root_frame_at') marks its N slots as WORDs, as
    ;; GNU's mark_bytecode marks a frame's data stack (bytecode.c:396-428).
    (defun nl_gc_mark_rootstack_walk (p end)
      (if (>= p end) 0
        (if (= (heap-read-u64 p 0) 1464226381)
            (let* ((n (heap-read-u64 p 8)) (i 0))
              (seq
               (while (< i n)
                 (seq (extern-call nl_gc_mark_word (heap-read-u64 (+ p (+ 32 (* i 8))) 0))
                      (setq i (+ i 1))))
               (nl_gc_mark_rootstack_walk (+ p (+ 32 (logand (+ (* n 8) 31) -32))) end)))
          (seq (extern-call nl_gc_mark_slot p)
               (nl_gc_mark_rootstack_walk (+ p 32) end)))))
    ;; The nonlocal exit's values are a root too.  `nl_exit_values' keeps
    ;; the last thrown or signalled tag and value after the exit completes
    ;; (the flag @268435472 is cleared, the values are not), as GNU marks
    ;; each handler's val (thread.c:679, mark_one_thread); the cleanups that
    ;; keep a pending exit save and restore the two WORDs.  (History: the
    ;; 32-byte stash slots this replaced were cloned on every pass.)  Unrooted,
    ;; a thrown cons dies once its catcher drops it and those clones then
    ;; bump the refcount word of whatever reuses the block.  Once cold-image
    ;; holes became collectable, the (FORM . END) cons that
    ;; `emacs-load--native-read-one' throws was freed this way; ~19k
    ;; increments in one collection interval rewrote the neighbouring block
    ;; header, and the global hash tables (special variables, symbol plists)
    ;; broke.
    (defun nl_gc_mark_rootstack ()
      (seq
       (if (= (heap-read-u64 (data-addr nl_rootstack_top) 0) 0) 0
         (nl_gc_mark_rootstack_walk (data-addr nl_rootstack_region)
                                    (heap-read-u64 (data-addr nl_rootstack_top) 0)))
       (nl_gc_mark_pinned_roots)
       ;; Doc 226 D9 stage 3: the mirror record (BSS `nl_symcells_root').
       (let* ((mirror (heap-read-u64 (data-addr nl_symcells_root) 0)))
         (if (= mirror 0) 0 (extern-call nl_gc_mark_word mirror)))
       (let* ((tag (heap-read-u64 (data-addr nl_exit_values) 0))
              (val (heap-read-u64 (data-addr nl_exit_values) 8)))
         (seq (if (= tag 0) 0 (extern-call nl_gc_mark_word tag))
              (if (= val 0) 0 (extern-call nl_gc_mark_word val))))))
    (defun nl_gc_mark_pinned_roots ()
      (let* ((base (data-addr nl_root_pin_region))
             (top (atomic-fetch-add
                   (+ (data-addr nl_root_pin_control) 24) 0)))
        (if (= (atomic-fetch-add (data-addr nl_root_pin_control) 0) 0)
            0
          (if (if (< top base) 1
                (if (> top (+ base 524288)) 1
                  (if (/= (logand (- top base) 31) 0) 1 0)))
              0
            (nl_gc_mark_rootstack_walk base top)))))
    ;; Tier 3b: marker-side enumeration of every published private reserve.
    ;; The barrier has stopped workers before this runs; the atomic top load is
    ;; still paired with reserve/release publication so the API is explicit.
    (defun nl_gc_mark_thread_roots_one (env top)
      (if (= env 0) 0
        (nl_seq2
         ;; The mmap-resident EvalCtx is not itself in the private reserve.
         ;; Mark its mirror/frame-stack/unbound slots exactly like a recorded
         ;; evaluator frame before walking transient handles; otherwise a
         ;; parked `let' can resume through a swept frame backing vector.
         (extern-call nl_gc_mark_recorded_env env)
         (nl_gc_mark_rootstack_walk (+ env 4096) top))))
    (defun nl_gc_mark_thread_roots_from (i count)
      (if (>= i count) 0
        (seq
         (nl_gc_mark_thread_roots_one
          (heap-read-u64 (nl_thread_registry_entry i) 0)
          (atomic-fetch-add (+ (nl_thread_registry_entry i) 8) 0))
         (nl_gc_mark_thread_roots_from (+ i 1) count))))
    (defun nl_gc_mark_thread_roots ()
      (nl_gc_mark_thread_roots_from
       0 (heap-read-u64 (data-addr nl_thread_registry) 0))))
  "AOT source for the Doc 152 §11.37 Stage 2 dynamic root stack.

Lazy-inits on the first main-thread `nl_root_reserve'.
Stage-3 evaluator callers use
the returned mutable entry directly as their eval/function result slot and
restore a saved `nl_root_mark' on every status path.  Tier-3b workers select
their registered private reserve by EvalCtx address.  See the Commentary for
the storage layout and soundness rationale.")

(provide 'nelisp-cc-rootstack)

;;; nelisp-cc-rootstack.el ends here
