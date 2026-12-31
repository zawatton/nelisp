;;; nelisp-cc-fx-call-primitives.el --- VM primitive WORD calls -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; WORD entries for the evaluator and existing primitives.
;; Inspect the live resolved definition, retaining normal APPLY on decline.

(defconst nelisp-cc-fx-call-primitives--source
  '(seq
    ;; Hash-table writes. The caller has checked the live Subr and validated
    ;; H with nl_ht_fast_hdr, including the test and the identity stamps.
    (defun nl_ht_put_leaf (h table key value)
      (let* ((mode (- -101 (vw-fixnum-sar (ptr-read-u64 h 48))))
             (hash (if (vw-is fixnum key)
                       (logand (vw-fixnum-sar key) (if (= mode 0) 2147483647 1073741823))
                     (nl_ht_hash key mode)))
             (i (nl_ht_find_index table key hash mode)))
        (seq
         (wf_dirty_escape)
         (if (< i 0)
             ;; Reuse the probed hash. The native insertion also owns growth
             ;; and reindexing, preserving the existing pair order.
             (nl_ht_hash_put table key value hash)
           (nl_val_clone_into value
                              (+ (nl_word_payload (ptr-read-u64 h 96)) (+ 16 (* i 16)))))
         value)))

    (defun nl_ht_rem_leaf (base result)
      (let* ((table (ptr-read-u64 base 8)) (h (nl_ht_fast_hdr table)))
        (if (= h 0) -3
          (let* ((mode (- -101 (vw-fixnum-sar (ptr-read-u64 h 48)))))
            (if (= (nl_ht_fast_rem h table (ptr-read-u64 base 0) mode) 0)
                (seq (wf_dirty_escape) (ptr-write-u64 result 0 (vw-nil)) 0)
              -3)))))

    ;; GNU Emacs 31.1 sort.c. A run uses contiguous rooted keys and optional values.
    ;; The merge stack holds offsets, lengths and powers, all machine integers.
    ;; The comparison state holds the existing sort dispatch and its roots.
    ;; Slice pointers address rooted word arrays or a vector payload directly.
    ;; A closure comparator the bytecode walker does not take: resolve its
    ;; compiled record once, as the `mapcar' walk does, and pass both arguments
    ;; in the same rooted words.  STATE +88 record, +96 epoch stamp, +104 arity,
    ;; +112 rooted words (two arguments, result, function), +120 attempts left.
    (defun nl_sort_fx_arm (state)
      (let* ((env (ptr-read-u64 state 16))
             (words (ptr-read-u64 state 112))
             (stamp (m5_fx_prepare_epoch))
             (rec (m5_fx_covered (ptr-read-u64 words 24) 2 env 0))
             (arity (if (= rec 0) -1 (m5_fx_arity_code rec 2))))
        (seq (ptr-write-u64 state 120 (- (ptr-read-u64 state 120) 1))
             (if (and (>= arity 0) (<= arity 1073741823))
                 (seq (ptr-write-u64 state 88 rec)
                      (ptr-write-u64 state 104 arity)
                      (ptr-write-u64 state 96 stamp))
               (ptr-write-u64 state 88 0))
             0)))
    ;; 0 done (the value in the result word), 1 a signal is stashed,
    ;; 2 not handled here (nothing was run).
    (defun nl_sort_fx_call (state a b)
      (let* ((words (ptr-read-u64 state 112))
             (env (ptr-read-u64 state 16)))
        (if (or (= words 0)
                (/= (logand (ptr-read-u64 env 112) 2097152) 0)
                (/= (ptr-read-u64 (data-addr nl_thread_registry) 0) 0))
            2
          (seq
           (when (and (> (ptr-read-u64 state 120) 0)
                      (or (= (ptr-read-u64 state 88) 0)
                          (/= (ptr-read-u64 state 96) (m5_fx_prepare_epoch))))
             (nl_sort_fx_arm state))
           (if (or (= (ptr-read-u64 state 88) 0)
                   (/= (ptr-read-u64 state 96) (m5_fx_prepare_epoch)))
               2
             (seq
              (ptr-write-u64 words 0 a)
              (ptr-write-u64 words 8 b)
              (let* ((st (m5_fx_call_words_entry
                          (ptr-read-u64 state 88) (ptr-read-u64 words 24) words 2
                          env 0 (+ words 16) (ptr-read-u64 state 104) 5)))
                (if (= st 0) 0 (if (= st -3) 2 1)))))))))

    (defun nl_sort_compare_callback (state a b)
      (let* ((roots (ptr-read-u64 state 48))
             (env (ptr-read-u64 state 16))
             (called (if (= roots 0) (nl_sort_fx_call state a b)
                       (seq (ptr-write-u64 roots 32 a)
                            (ptr-write-u64 roots 40 b)
                            (nl_prepcall_call env roots 2 8 2)))))
        (let* ((r (if (= called 0)
                      (if (= roots 0) (ptr-read-u64 (ptr-read-u64 state 112) 16)
                        (ptr-read-u64 roots 24))
                    (if (= called 1) (vw-exit)
                      (m5_sort_before a b (ptr-read-u64 state 8) (ptr-read-u64 state 0)
                                      env (ptr-read-u64 state 24)))))
               (live (ptr-read-u64 state 72)))
          (seq
           ;; A callback can prepare a native dependency on the vector
           ;; contents it just observed. Invalidate it before the next move.
           (when (/= live 0) (wf_dirty_fx_vector live))
           r))))

    ;; Leaf predicates.  A byte-code predicate of two required arguments whose
    ;; code is one straight run of the operations below (stack references, dup,
    ;; car, cdr, car-safe, cdr-safe, constants, not, = > < <= >=, string= and
    ;; string<) has no effect and calls nothing, so while its operands are plain
    ;; its value can be read off without the call.  Everything a call can show
    ;; stays with the call: the first comparison and every 256th run it (quit,
    ;; collection, the debugger and profiler switches), and so does every one
    ;; whose operands are not plain (errors, markers, symbols, NaN rules aside).
    ;; STATE +128 comparisons left before the next real call, +136 the first
    ;; code byte, +144 the comparison opcode of (lambda (a b) (OP a b)) or 0,
    ;; +152 the constants, +160 declines left before the leaf is given up,
    ;; +168 eight stack words.  The raw code and constants addresses are taken
    ;; again after each real call; nothing here allocates.
    (defun nl_sort_leaf_check (code len nconst)
      ;; 1 when the LEN bytes at CODE are such a run that keeps within the stack.
      (let* ((i 0) (sp 2) (ok 1) (last (- len 1)))
        (seq
         (while (and (= ok 1) (< i last))
           (let* ((op (ptr-read-u8 code i)))
             (seq
              (cond
               ((>= op 192) (if (< (- op 192) nconst) (setq sp (+ sp 1)) (setq ok 0)))
               ((= op 137) (setq sp (+ sp 1)))
               ((and (>= op 1) (<= op 5)) (if (< op sp) (setq sp (+ sp 1)) (setq ok 0)))
               ((or (= op 64) (= op 65) (= op 63) (= op 160) (= op 161)) 0)
               ((or (and (>= op 85) (<= op 89)) (= op 152) (= op 153))
                (if (>= sp 2) (setq sp (- sp 1)) (setq ok 0)))
               (t (setq ok 0)))
              (if (> sp 8) (setq ok 0) 0)
              (setq i (+ i 1)))))
         (if (and (= ok 1) (and (>= sp 1) (= (ptr-read-u8 code last) 135))) 1 0))))
    (defun nl_sort_leaf_arm (state)
      ;; Take the addresses of the predicate again and answer 1, or 0 when it is
      ;; not a leaf or a mode is on that a real call must see.
      (let* ((env (ptr-read-u64 state 16)) (pred (ptr-read-u64 state 8))
             (rp (+ (nl_word_payload pred) 16))
             (dw (ptr-read-u64 rp 0)) (codew (ptr-read-u64 rp 8))
             (constants (ptr-read-u64 rp 16)))
        (if (or (/= (logand (ptr-read-u64 env 112) 2097156) 0)
                (= (ptr-read-u64 (data-addr nl_prof_state) 8) env)
                (vw-isnt fixnum dw) (/= (vw-fixnum-sar dw) 514)
                (vw-isnt string codew) (vw-isnt vectorlike constants))
            0
          (let* ((header (vw-addr string codew)) (bytes (ptr-read-u64 header 8))
                 (len (if (< bytes 0)
                          (logand (ptr-read-u64 header 0) 9223372036854775807) bytes))
                 (code (ptr-read-u64 header 24)))
            (if (or (< len 2) (> len 16)) 0
              (if (= (nl_sort_leaf_check code len (vector-len constants)) 0) 0
                (seq
                 (ptr-write-u64 state 128 255)
                 (ptr-write-u64 state 136 code)
                 (ptr-write-u64 state 144
                                (if (and (= len 4) (and (= (ptr-read-u8 code 0) 1) (= (ptr-read-u8 code 1) 1)))
                                    (ptr-read-u8 code 2) 0))
                 (ptr-write-u64 state 152 (+ (nl_word_payload constants) 8))
                 1)))))))
    (defun nl_sort_leaf_binary (op a b)
      ;; The value of one comparison opcode, 0 when the operands are not plain.
      (cond
       ((and (vw-is fixnum a) (vw-is fixnum b))
        (cond ((= op 87) (if (< a b) (vw-t) (vw-nil))) ((= op 86) (if (> a b) (vw-t) (vw-nil)))
              ((= op 85) (if (= a b) (vw-t) (vw-nil))) ((= op 88) (if (<= a b) (vw-t) (vw-nil)))
              ((= op 89) (if (>= a b) (vw-t) (vw-nil))) (t 0)))
       ((>= op 152)
        (if (and (vw-is string a) (vw-is string b))
            (if (= op 153) (if (< (m5_sort_string_order a b) 0) (vw-t) (vw-nil))
              (if (= (m5_streq a b) 1) (vw-t) (vw-nil)))
          0))
       ((and (= (wf_num_tag_ok (nl_val_tag a)) 1) (= (wf_num_tag_ok (nl_val_tag b)) 1))
        ;; 2 is unordered (a NaN): every comparison is false.
        (let* ((r (nl_number_order_words a b)))
          (cond ((= r 2) (vw-nil))
                ((= op 87) (if (< r 0) (vw-t) (vw-nil))) ((= op 86) (if (> r 0) (vw-t) (vw-nil)))
                ((= op 85) (if (= r 0) (vw-t) (vw-nil))) ((= op 88) (if (<= r 0) (vw-t) (vw-nil)))
                (t (if (>= r 0) (vw-t) (vw-nil))))))
       (t 0)))
    (defun nl_sort_leaf_run (state a b)
      (let* ((ip (ptr-read-u64 state 136)) (sp (+ state 184)) (r -1))
        (seq
         (ptr-write-u64 sp -16 a) (ptr-write-u64 sp -8 b)
         (while (= r -1)
           (let* ((op (ptr-read-u8 ip 0)) (top (ptr-read-u64 sp -8)))
             (seq
              (setq ip (+ ip 1))
              (cond
               ((< op 6)
                (seq (ptr-write-u64 sp 0 (ptr-read-u64 sp (- -8 (* op 8)))) (setq sp (+ sp 8))))
               ((< op 66)
                (if (= op 63) (ptr-write-u64 sp -8 (if (vw-is nil top) (vw-t) (vw-nil)))
                  (if (vw-is cons top)
                      (ptr-write-u64 sp -8 (ptr-read-u64 (vw-addr cons top) (* (- op 64) 8)))
                    (if (vw-is nil top) 0 (setq r 0)))))
               ((= op 135) (setq r top))
               ((= op 137) (seq (ptr-write-u64 sp 0 top) (setq sp (+ sp 8))))
               ((>= op 192)
                (seq (ptr-write-u64 sp 0 (ptr-read-u64 (ptr-read-u64 state 152) (* (- op 192) 8)))
                     (setq sp (+ sp 8))))
               ((>= op 160)
                (if (vw-is cons top)
                    (ptr-write-u64 sp -8 (ptr-read-u64 (vw-addr cons top) (* (- op 160) 8)))
                  ;; A legacy view may be a cons: only the call knows.
                  (if (vw-is view top) (setq r 0) (ptr-write-u64 sp -8 (vw-nil)))))
               (t (let* ((v (nl_sort_leaf_binary op (ptr-read-u64 sp -16) top)))
                    (if (= v 0) (setq r 0)
                      (seq (setq sp (- sp 8)) (ptr-write-u64 sp -8 v))))))))) 
         r)))
    (defun nl_sort_leaf_call (state a b)
      ;; The real call, then the leaf again unless too many operands declined.
      (let* ((left (ptr-read-u64 state 160))
             (r (nl_sort_compare_callback state a b)))
        (seq
         (when (> (ptr-read-u64 state 128) 0) (setq left (- left 1)))
         (ptr-write-u64 state 160 left)
         (when (/= r (vw-exit))
           (when (or (< left 0) (= (nl_sort_leaf_arm state) 0)) (ptr-write-u64 state 0 0)))
         r)))
    (defun nl_sort_leaf_order (state a b)
      (let* ((left (ptr-read-u64 state 128)) (op (ptr-read-u64 state 144)) (r 0))
        (seq
         (when (> left 0)
           (setq r (if (/= op 0) (nl_sort_leaf_binary op a b) (nl_sort_leaf_run state a b))))
         (if (= r 0)
             (let* ((v (nl_sort_leaf_call state a b)))
               (if (= v (vw-exit)) -1 (if (= (nl_val_tag v) 0) 0 1)))
           (seq (ptr-write-u64 state 128 (- left 1)) (if (= r (vw-nil)) 0 1))))))

    (defun nl_sort_run_order (state a b)
      (let* ((mode (ptr-read-u64 state 0)))
        (cond
         ((= mode 8)
          ;; (lambda (a b) (< a b)) on fixnums, without another call.
          (if (and (= (ptr-read-u64 state 144) 87) (and (vw-is fixnum a) (vw-is fixnum b))
                   (> (ptr-read-u64 state 128) 0))
              (seq (ptr-write-u64 state 128 (- (ptr-read-u64 state 128) 1)) (if (< a b) 1 0))
            (nl_sort_leaf_order state a b)))
         ((and (vw-is fixnum a) (vw-is fixnum b)
               (or (= mode 1) (= mode 2)))
          (if (if (= mode 1) (< a b) (> a b)) 1 0))
         ((and (= mode 3) (vw-is string a) (vw-is string b))
          (if (< (m5_sort_string_order a b) 0) 1 0))
         ;; `value<' on two fixnums or two strings, without the general walk.
         ((and (= mode 5) (vw-is fixnum a) (vw-is fixnum b))
          (if (< a b) 1 0))
         ((and (= mode 5) (vw-is string a) (vw-is string b))
          (if (< (m5_sort_string_order a b) 0) 1 0))
         (t (let* ((r (nl_sort_compare_callback state a b)))
              (if (= r (vw-exit)) -1 (if (= (nl_val_tag r) 0) 0 1)))))))

    (defun nl_sort_run_copy (to from count stride td fd)
      (seq
       (while (> count 0)
         (seq (ptr-write-u64 to 0 (ptr-read-u64 from 0))
              (when (/= td 0) (ptr-write-u64 to td (ptr-read-u64 from fd)))
              (setq to (+ to stride) from (+ from stride) count (- count 1))))
       to))

    (defun nl_sort_run_reverse (data delta n)
      (let* ((left data) (right (+ data (* (- n 1) 8))))
        (seq
         (while (< left right)
           (let* ((key (ptr-read-u64 left 0)))
             (seq (ptr-write-u64 left 0 (ptr-read-u64 right 0))
                  (ptr-write-u64 right 0 key)
                  (when (/= delta 0)
                    (let* ((value (ptr-read-u64 left delta)))
                      (seq (ptr-write-u64 left delta (ptr-read-u64 right delta))
                           (ptr-write-u64 right delta value))))
                  (setq left (+ left 8) right (- right 8)))))
         0)))

    (defun nl_sort_run_length (state data n)
      (if (= n 1) 1
        (let* ((descending (nl_sort_run_order state (ptr-read-u64 data 8)
                                             (ptr-read-u64 data 0)))
               (order descending) (length 2) (current (+ data 16)))
          (seq
           (while (and (= order descending) (>= order 0) (< length n))
             (seq
              (setq order (nl_sort_run_order state (ptr-read-u64 current 0)
                                             (ptr-read-u64 current -8)))
              (if (= order descending)
                  (setq length (+ length 1) current (+ current 8)) 0)))
           (if (< order 0) -1
             (seq (if (= descending 1) (nl_sort_run_reverse data (ptr-read-u64 state 56) length) 0) length))))))

    (defun nl_sort_run_extend (state data sorted n)
      (let* ((i sorted) (ok 1) (delta (ptr-read-u64 state 56)))
        (seq
         (while (and (= ok 1) (< i n))
           (let* ((pos (+ data (* i 8))) (key (ptr-read-u64 pos 0))
                  (value (if (= delta 0) key (ptr-read-u64 pos delta)))
                  (lo 0) (hi i))
             (seq
              (while (and (= ok 1) (< lo hi))
                (let* ((mid (shr (+ lo hi) 1))
                       (order (nl_sort_run_order state key (ptr-read-u64 data (* mid 8)))))
                  (cond ((< order 0) (setq ok 0))
                        ((= order 1) (setq hi mid))
                        (t (setq lo (+ mid 1))))))
              (when (= ok 1)
                (nl_sort_run_copy pos (- pos 8) (- i lo) -8 delta delta)
                (ptr-write-u64 data (* lo 8) key)
                (when (/= delta 0) (ptr-write-u64 data (+ (* lo 8) delta) value)))
              (setq i (+ i 1)))))
         ok)))

    (defun nl_sort_gallop_order (state key other right)
      ;; Whether OTHER belongs before KEY's insertion point. RIGHT puts
      ;; equal elements before KEY and reverses the comparison's arguments.
      (if (= right 0) (nl_sort_run_order state other key)
        (let* ((order (nl_sort_run_order state key other)))
          (if (< order 0) -1 (- 1 order)))))

    (defun nl_sort_gallop (state key data n hint right)
      (let* ((at (+ data (* hint 8)))
             (order (nl_sort_gallop_order state key (ptr-read-u64 at 0) right))
             (step (if (= order 1) 1 -1))
             (limit (if (= step 1) (- n hint) (+ hint 1)))
             (last 0) (ofs 1) (lo 0) (hi 0) (probe order))
        (seq
         (while (and (= probe order) (>= probe 0) (< ofs limit))
           (seq
            (setq probe (nl_sort_gallop_order state key
                        (ptr-read-u64 at (* step (* 8 ofs))) right))
            (if (= probe order) (setq last ofs ofs (+ (* ofs 2) 1)) 0)))
         (if (> ofs limit) (setq ofs limit) 0)
         (if (= step 1)
             (setq lo (+ (+ hint last) 1) hi (+ hint ofs))
           (setq lo (+ (- hint ofs) 1) hi (- hint last)))
         (while (and (>= probe 0) (< lo hi))
           (let* ((mid (shr (+ lo hi) 1)))
             (seq
              (setq probe (nl_sort_gallop_order state key
                          (ptr-read-u64 data (* mid 8)) right))
              (if (= probe 1) (setq lo (+ mid 1)) (setq hi mid)))))
         (if (< probe 0) -1 lo))))

    (defun nl_sort_merge_runs (state data na nb)
      ;; Locate the sections needing a merge before copying the smaller run.
      (let* ((right (+ data (* na 8)))
             (skip (nl_sort_gallop state (ptr-read-u64 right 0) data na 0 1)))
        (if (< skip 0) 0
          (if (= skip na) 1
            (let* ((left (+ data (* skip 8))) (len (- na skip))
                   (end (nl_sort_gallop state (ptr-read-u64 right -8)
                                         right nb (- nb 1) 0)))
              (if (< end 0) 0
                (if (= end 0) 1 (nl_sort_merge_trimmed state left len right end))))))))

    (defun nl_sort_merge_trimmed (state left na right nb)
      ;; Merge from the low end when A fits in less scratch, otherwise
      ;; from the high end. Ties always place the left value first.
      (let* ((temp (ptr-read-u64 state 32)) (low (if (<= na nb) 1 0))
             (stride (if (= low 1) 8 -8))
             (dd (ptr-read-u64 state 56)) (tempd (ptr-read-u64 state 64))
             (ad (if (= low 1) tempd dd)) (bd (if (= low 1) dd tempd))
             (basea (if (= low 1) temp left)) (baseb (if (= low 1) right temp))
             (a (if (= low 1) temp (+ left (* (- na 1) 8))))
             (b (if (= low 1) right (+ temp (* (- nb 1) 8))))
             (dest (if (= low 1) left (+ right (* (- nb 1) 8))))
             (amin low) (bmin (- 1 low))
             (threshold (ptr-read-u64 state 40))
             (acount 0) (bcount 0) (order 0) (ok 1) (gallop 0) (k 0))
        (seq
         ;; GNU registers relocation on unwind only when keys or a merge
         ;; buffer require dynamic storage. Keep that state across merges.
         (when (and (= dd 0) (if (= low 1) (> na 256) (> nb 256)))
           (ptr-write-u64 state 80 1))
         (if (= low 1)
             (seq (nl_sort_run_copy temp left na 8 tempd dd)
                  (setq dest (nl_sort_run_copy dest b 1 stride dd bd)
                        b (+ b stride) nb (- nb 1)))
           (seq (nl_sort_run_copy temp right nb 8 tempd dd)
                (setq dest (nl_sort_run_copy dest a 1 stride dd ad)
                      a (+ a stride) na (- na 1))))
         (while (and (= ok 1) (> na amin) (> nb bmin))
           (seq
            (setq acount 0 bcount 0)
            (while (and (= ok 1) (> na amin) (> nb bmin)
                        (< acount threshold) (< bcount threshold))
              (seq
               (setq order (nl_sort_run_order state (ptr-read-u64 b 0) (ptr-read-u64 a 0)))
               (if (< order 0) (setq ok 0)
                 (if (= order low)
                     (seq (ptr-write-u64 dest 0 (ptr-read-u64 b 0))
                          (when (/= dd 0) (ptr-write-u64 dest dd (ptr-read-u64 b bd)))
                          (setq dest (+ dest stride) b (+ b stride) nb (- nb 1)
                                acount 0 bcount (+ bcount 1)))
                   (seq (ptr-write-u64 dest 0 (ptr-read-u64 a 0))
                        (when (/= dd 0) (ptr-write-u64 dest dd (ptr-read-u64 a ad)))
                        (setq dest (+ dest stride) a (+ a stride) na (- na 1)
                              bcount 0 acount (+ acount 1)))))))
            (if (and (= ok 1) (> na amin) (> nb bmin))
                (seq
                 (setq threshold (+ threshold 1) gallop 1)
                 (while (and (= ok 1) (= gallop 1) (> na amin) (> nb bmin))
                   (seq
                    (if (> threshold 1) (setq threshold (- threshold 1)) 0)
                    (ptr-write-u64 state 40 threshold)
                    (setq k (nl_sort_gallop state (ptr-read-u64 b 0)
                                 (if (= low 1) a basea) na (if (= low 1) 0 (- na 1)) 1))
                    (if (< k 0) (setq ok 0)
                      (seq
                       (setq acount (if (= low 1) k (- na k))
                             dest (nl_sort_run_copy dest a acount stride dd ad)
                             a (+ a (* stride acount)) na (- na acount))
                       (when (> na amin)
                         (setq dest (nl_sort_run_copy dest b 1 stride dd bd)
                               b (+ b stride) nb (- nb 1))
                         (when (> nb bmin)
                           (setq k (nl_sort_gallop state (ptr-read-u64 a 0)
                                    (if (= low 1) b baseb) nb (if (= low 1) 0 (- nb 1)) 0))
                           (if (< k 0) (setq ok 0)
                             (seq
                              (setq bcount (if (= low 1) k (- nb k))
                                    dest (nl_sort_run_copy dest b bcount stride dd bd)
                                    b (+ b (* stride bcount)) nb (- nb bcount))
                              (when (> nb bmin)
                                (setq dest (nl_sort_run_copy dest a 1 stride dd ad)
                                      a (+ a stride) na (- na 1)))))))))
                    (if (and (< acount 7) (< bcount 7)) (setq gallop 0) 0)))
                 (if (and (= ok 1) (> na amin) (> nb bmin))
                     (seq (setq threshold (+ threshold 1)) (ptr-write-u64 state 40 threshold)) 0)) 0)))
         (if (= ok 1)
             (if (= low 1)
                 (seq (if (= na 1) (setq dest (nl_sort_run_copy dest b nb stride dd bd)) 0)
                      (nl_sort_run_copy dest a na stride dd ad))
               (seq (if (= nb 1) (setq dest (nl_sort_run_copy dest a na stride dd ad)) 0)
                    (nl_sort_run_copy dest b nb stride dd bd)))
           (when (= (ptr-read-u64 state 80) 1)
             (if (= low 1) (nl_sort_run_copy dest a na stride dd ad)
               (nl_sort_run_copy dest b nb stride dd bd))))
         ok)))

    (defun nl_sort_run_power (start n1 n2 n)
      ;; Powersort compares bits of the midpoints of two adjacent runs.
      (let* ((a (+ (* start 2) n1)) (b (+ (+ a n1) n2)) (power 1))
        (seq
         (while (or (>= a n) (< b n))
           (seq (if (>= a n) (setq a (- a n) b (- b n)) 0)
                (setq a (* a 2) b (* b 2) power (+ power 1))))
         power)))

    (defun nl_sort_merge_pending (state data stack count i)
      (let* ((run (+ stack (* i 24))) (start (ptr-read-u64 run 0))
             (na (ptr-read-u64 run 8)) (nb (ptr-read-u64 run 32)))
        (seq
         (ptr-write-u64 run 8 (+ na nb))
         (when (= i (- count 3))
           (ptr-write-u64 run 24 (ptr-read-u64 run 48))
           (ptr-write-u64 run 32 (ptr-read-u64 run 56))
           (ptr-write-u64 run 40 (ptr-read-u64 run 64)))
         (nl_sort_merge_runs state (+ data (* start 8)) na nb))))

    (defun nl_sort_timsort (data delta temp tempdelta n pred mode env ca live)
      (let* ((state (alloc-bytes 240 8))
             (stack (if (>= n 64) (alloc-bytes 1536 8) (alloc-bytes 24 8)))
             (i 0) (count 0) (ok 1) (minimum n) (carry 0)
             (roots (if (and (= mode 0) (>= pred 4096) (= (nl_val_tag pred) 17))
                        (nl_root_frame env 9) 0))
             (words (if (and (= mode 0) (= roots 0) (>= pred 4096) (> n 1))
                        (nl_root_frame env 4) 0)))
        (seq
         (ptr-write-u64 state 88 0)
         (ptr-write-u64 state 96 0)
         (ptr-write-u64 state 112 words)
         ;; A new closure is compiled only after some calls; stop asking later.
         (ptr-write-u64 state 120 40)
         (when (/= words 0) (ptr-write-u64 words 24 pred))
         (ptr-write-u64 state 0 mode) (ptr-write-u64 state 8 pred)
         (ptr-write-u64 state 16 env) (ptr-write-u64 state 24 ca)
         (ptr-write-u64 state 32 temp) (ptr-write-u64 state 40 7)
         (ptr-write-u64 state 48 roots)
         (ptr-write-u64 state 56 delta) (ptr-write-u64 state 64 tempdelta)
         (ptr-write-u64 state 72 live)
         (ptr-write-u64 state 80 (if (and (/= delta 0) (>= n 128)) 1 0))
         (when (/= roots 0)
           ;; The predicate is already resolved by sort. Reserve the
           ;; bytecode execution frame once, as the other native walkers do.
           (ptr-write-u64 roots 0 pred)
           (ptr-write-u64 roots 8 pred)
           (wf_cb_reserve env roots pred)
           (ptr-write-u64 roots 64 (vw-nil))
           (ptr-write-u64 state 128 0) (ptr-write-u64 state 144 0) (ptr-write-u64 state 160 16)
           ;; Mode 8: a leaf predicate.  The first comparison is still a real call.
           (when (> n 1)
             (when (and (= (nl_prepcall_begin env roots 8 2) 1) (= (nl_sort_leaf_arm state) 1))
               (ptr-write-u64 state 128 0) (ptr-write-u64 state 0 8))))
         (while (>= minimum 64)
           (setq carry (logior carry (logand minimum 1)) minimum (shr minimum 1)))
         (setq minimum (+ minimum carry))
         (while (and (= ok 1) (< i n))
           (let* ((current (+ data (* i 8))) (remaining (- n i))
                  (len (nl_sort_run_length state current remaining))
                  (force (if (< remaining minimum) remaining minimum)))
             (if (< len 0) (setq ok 0)
               (seq
                (when (< len force)
                  (setq ok (nl_sort_run_extend state current len force) len force))
                (when (and (= ok 1) (> count 0))
                  (let* ((previous (+ stack (* (- count 1) 24)))
                         (power (nl_sort_run_power (ptr-read-u64 previous 0)
                                                  (ptr-read-u64 previous 8) len n)))
                    (seq
                     (while (and (= ok 1) (> count 1)
                                 (> (ptr-read-u64 stack (+ (* (- count 2) 24) 16)) power))
                       (setq ok (nl_sort_merge_pending state data stack count (- count 2))
                             count (- count 1)))
                     (ptr-write-u64 stack (+ (* (- count 1) 24) 16) power))))
                (when (= ok 1)
                  (ptr-write-u64 stack (* count 24) i)
                  (ptr-write-u64 stack (+ (* count 24) 8) len)
                  (setq count (+ count 1) i (+ i len)))))))
         (while (and (= ok 1) (> count 1))
           (let* ((penultimate (- count 2))
                  (index (if (and (> penultimate 0)
                                  (< (ptr-read-u64 stack (+ (* (- penultimate 1) 24) 8))
                                     (ptr-read-u64 stack (+ (* (+ penultimate 1) 24) 8))))
                             (- penultimate 1) penultimate)))
             (setq ok (nl_sort_merge_pending state data stack count index)
                   count (- count 1))))
         (when (/= roots 0) (nl_prepcall_end env roots))
         ok)))

    (defun nl_sort_list_result (sequence values n inplace env)
      (if (= inplace 1)
          (let* ((tail sequence) (i 0) (invalidated 0))
            (seq
             (wf_dirty_escape)
             (while (and (< i n) (if (vw-is cons tail) 1 (= (nl_val_tag tail) 7)))
               (let* ((address (if (vw-is cons tail) (vw-addr cons tail) (nl_word_payload tail)))
                      (value (ptr-read-u64 values (* i 8))))
                 (seq
                  (when (/= value (ptr-read-u64 address 0))
                    (when (and (= invalidated 0)
                               (= (nl_fx_cons_dependency_matches address 1) 1))
                      (nl_fx_epoch_bump)
                      (setq invalidated 1))
                    (ptr-write-u64 address 0 value))
                  (setq tail (ptr-read-u64 address 8) i (+ i 1)))))
             sequence))
        (let* ((result (vw-nil)) (root (m5_fx_arg_words env 1)) (i (- n 1)))
          (if (= root 0) 0
            (seq
             (while (>= i 0)
               (seq (setq result (nelisp_cons_construct_w (ptr-read-u64 values (* i 8)) result 0))
                    (ptr-write-u64 root 0 result)
                    (setq i (- i 1))))
             result)))))

    (defun nl_sort_execute (sequence n key pred reverse inplace env)
      ;; A vector sorted in place is the values slice itself. A predicate
      ;; sees earlier moves, and updates to future slots remain visible.
      (let* ((vectorp (if (= (nl_val_tag sequence) 8) 1 0))
             (live (if (and (= vectorp 1) (= inplace 1)) sequence 0))
             (keyed (if (and (> n 1) (/= (nl_val_tag key) 0)) 1 0))
             (value-slots (if (= vectorp 1) 0 n))
             (key-slots (* n keyed))
             (temp-slots (if (>= n 64) (+ n key-slots) 0))
             (slots (+ (+ value-slots key-slots) temp-slots))
             (roots (m5_fx_arg_words env 2)) (ca (m5_fx_arg_words env 7))
             (big (if (> n 4096) 1 0))
             (store 0) (data 0) (result (vw-nil)) (values 0) (keys 0) (delta 0) (temp 0)
             (i 0) (tail sequence) (ok 1) (fn (vw-nil)) (mode 0))
        (if (or (= roots 0) (= ca 0)) 0
          (seq
           (when (> slots 0)
             (if (= big 1)
                 (seq (setq store (nl_w_vector_make slots 0))
                      (when (/= store 0)
                        (ptr-write-u64 roots 0 store)
                        (setq data (+ (nl_word_payload store) 8))))
               (setq data (m5_fx_arg_words env slots))))
           (if (and (> slots 0) (= data 0)) 0
             (seq
              (when (= vectorp 1)
                (setq result (if (or (= inplace 1) (= n 0)) sequence (nl_w_vector_make n 0))))
              (if (= result 0) 0
                (seq
                 (ptr-write-u64 roots 8 result)
                 (setq values (if (= vectorp 1) (+ (nl_word_payload result) 8) data)
                       keys (if (= keyed 1) (+ data (* value-slots 8)) values)
                       delta (if (= keyed 1) (- values keys) 0)
                       temp (+ data (* (+ value-slots key-slots) 8)))
                 (when (= live 0)
                   ;; Direct conses, which the reader and `cons' build, in line.
                   (while (and (< i n) (vw-is cons tail))
                     (seq (ptr-write-u64 values (* i 8) (ptr-read-u64 (vw-addr cons tail) 0))
                          (setq tail (ptr-read-u64 (vw-addr cons tail) 8) i (+ i 1))))
                   (while (< i n)
                     (seq
                      (ptr-write-u64 values (* i 8)
                                     (if (= vectorp 1) (nl_vector_slot_word sequence i) (nl_cons_car_word tail)))
                      (when (= vectorp 0) (setq tail (nl_cons_cdr_word tail)))
                      (setq i (+ i 1)))))
                 (when (> n 1)
                   (setq fn (m5_sort_resolve pred env))
                   (setq mode (if (or (= fn 0) (= fn 2)) 0 (m5_sort_mode fn env)))
                   (when (and (= mode 0) (/= fn 0) (/= fn 2))
                     (let* ((entry (nelisp_mirror_lookup_entry env (m5_sort_symbol env 2))))
                       (when (and (/= entry 0) (= (wf_bytecode_w_eqw fn (nl_ent_w entry 0)) 1))
                         (setq mode 5))))
                   (when (and (/= fn 0) (/= fn 2) (/= (nl_val_tag fn) 0))
                     (ptr-write-u64 ca 16 fn)
                     (setq pred fn))
                   (when (/= live 0) (wf_dirty_fx_vector live))
                   (when (= reverse 1) (nl_sort_run_reverse values 0 n))
                   (when (= keyed 1)
                     (when (or (= (nl_val_tag key) 4) (= (nl_val_tag key) 16))
                       (setq key (m5_sort_resolve key env))
                       (ptr-write-u64 ca 24 key))
                     (setq i 0)
                     (let ((kk (m5_sort_key_kind key)))
                       (while (and (= ok 1) (< i n))
                         (let ((v (ptr-read-u64 values (* i 8))))
                           (seq
                            (if (and (> kk 0) (vw-is cons v))
                                (ptr-write-u64 keys (* i 8)
                                               (ptr-read-u64 (vw-addr cons v) (if (= kk 1) 0 8)))
                              (seq
                               (ptr-write-u64 ca 0 v)
                               (let* ((word (m5_sort_call key ca 1 env)))
                                 (if (= word (vw-exit)) (setq ok 0) (ptr-write-u64 keys (* i 8) word)))))
                            (setq i (+ i 1))))))
                     (when (/= live 0) (wf_dirty_fx_vector live)))
                   (when (= ok 1)
                     (setq ok (nl_sort_timsort keys delta temp (* 8 key-slots)
                                               n pred mode env ca live))
                     (when (and (= ok 1) (= reverse 1))
                       (nl_sort_run_reverse values 0 n))))
                 (if (= ok 0) 0
                   (if (= vectorp 1) result (nl_sort_list_result sequence values n inplace env)))))))))))

    ;; GNU bytecode.c:803 reads the called symbol's function cell directly.
    ;; The symbol cell (Doc 221 M02) replaces the per-site entry cache that
    ;; was validated against the table, its count and its buckets on every
    ;; call; CACHE's slot 0 is the call site's symbol, owned by CACHE.
    ;; Alias symbols and malformed/immediate definitions retain the full
    ;; checked resolver: this answers 0 for them.  The live function cell
    ;; is read every time, including after FSET and FMAKUNBOUND.
    ;; A symbol object is its own entry (Doc 226 D9). A direct cons,
    ;; byte-code function, or interpreted closure cannot be the unbound
    ;; marker. Read these values from the live cell, including after fset.
    (defun m5_fx_cached_function (sym env)
      (let* ((entry (if (vw-is symbol sym)
                        (let* ((k (logand (ptr-read-u8 (vw-addr symbol sym) 0) 63)))
                          (if (or (= k 4) (= k 16)) sym
                            (nelisp_mirror_lookup_entry_owned env sym)))
                      (nelisp_mirror_lookup_entry_owned env sym))))
        (if (or (= entry 0) (vw-is nil entry)) 0
          (let* ((fn (if (vw-is symbol entry) (ptr-read-u64 entry (vw-off symbol 24))
                       (nl_record_slot_word entry 1))))
            (if (vw-is cons fn) fn
              (if (and (vw-is vectorlike fn) (>= fn 4096))
                  (let* ((kind (logand (ptr-read-u8 (vw-addr vectorlike fn) 0) 63)))
                    ;; The call-out consumes the legacy builtin list.
                    (if (= kind 20) (ptr-read-u64 (vw-addr vectorlike fn) 8)
                      (if (or (= kind 17) (= kind 23)) fn 0)))
                (if (= (m5_fx_word_cons_p fn 0) 1) fn 0)))))))
    ;; NAME's WORD when FN is (builtin NAME), else 0.
    (defun m5_fx_builtin_name (fn _pad)
      (if (= (m5_fx_word_cons_p fn 0) 0) 0
        (let* ((head (nl_cons_car_word fn)) (tail (nl_cons_cdr_word fn)))
          (if (vw-is immediate head) 0
            (if (= (sexp-name-eq head "builtin") 0) 0
              (if (= (m5_fx_word_cons_p tail 0) 0) 0
                (nl_cons_car_word tail)))))))
    (defun m5_fx_primitive (fn stk sp argc resw env scratch)
      (let* ((name (m5_fx_builtin_name fn 0)))
        (if (= name 0) -3
          (m5_fx_primitive_named name stk sp argc resw env scratch))))
    ;; The primitives VM code calls without an argument list, by id: the
    ;; names are compared once per call site and definition (the call-out's
    ;; inline cache, `m5_fx_callout'), not on every call.  0: no primitive
    ;; for NAME with ARGC arguments.
    (defun m5_fx_primitive_id (name argc)
      (if (= argc 1)
          (cond
           ((= (sexp-name-eq name "car") 1) 1)
           ((= (sexp-name-eq name "cdr") 1) 2)
           ((or (= (sexp-name-eq name "null") 1) (= (sexp-name-eq name "not") 1)) 3)
           ((= (sexp-name-eq name "consp") 1) 4)
           ((= (sexp-name-eq name "length") 1) -16)
           ((= (sexp-name-eq name "funcall") 1) 13)
           ;; nc3: `fboundp' (`bf_fboundp_w') on the operand word.
           ((= (sexp-name-eq name "fboundp") 1) -19)
           ;; callpath2: `symbol-function' (GNU Bsymbol_function) on the operand word.
           ((= (sexp-name-eq name "symbol-function") 1) -21)
           (t 0))
        (if (= argc 2)
            (cond
             ((= (sexp-name-eq name "setcdr") 1) 5)
             ((= (sexp-name-eq name "setcar") 1) 6)
             ((= (sexp-name-eq name "eq") 1) 7)
             ((= (sexp-name-eq name "<") 1) 8)
             ((= (sexp-name-eq name "string<") 1) 9)
             ((= (sexp-name-eq name "nth") 1) 10)
             ((= (sexp-name-eq name "nthcdr") 1) 11)
             ((= (sexp-name-eq name "aref") 1) -14)
             ((= (sexp-name-eq name "%") 1) -17)
             ((= (sexp-name-eq name "logand") 1) -18)
             ((= (sexp-name-eq name "funcall") 1) 13)
             (t 0))
          ;; Negative internal kinds do not overlap the interpreter's
          ;; positive descriptor IDs or FX globals21/22. The site's signed
          ;; fixnum cache preserves them; -3 remains a return status only.
          (if (if (= argc 3) (= (sexp-name-eq name "aset") 1) 0) -15
            ;; nc3: the builtin arm of `nelisp--string-search-chars' on the
            ;; operand words.
            (if (if (= argc 3) (= (sexp-name-eq name "nelisp--string-search-chars") 1) 0) -20
              (if (if (> argc 0) (= (sexp-name-eq name "funcall") 1) 0) 13 0))))))
    ;; bufedit/bufstore: the buffer text is a gap buffer of bytes in Emacs's internal encoding
    ;; (see `nelisp--gb-char-reference' in the prelude).  GNU buffer.h: BEG_ADDR..GPT_ADDR | gap |
    ;; GAP_END_ADDR..Z_ADDR, one array of bytes; a character is one byte in a unibyte buffer and its
    ;; internal (UTF-8 based, character.h) sequence in a multibyte one, a raw byte 0x80..0xFF being
    ;; the two bytes C0/C1 xx.  The record's STORE slot (1) is a unibyte string of CAP bytes: the
    ;; GBYTE bytes before the gap, the gap, then ZBYTE - GBYTE bytes at the end (physical byte =
    ;; logical + CAP - ZBYTE from GBYTE on).  Positions handed in and out stay character indexes:
    ;; BLEN (GPT) and LEN (Z) count characters, GBYTE (GPT_BYTE) and ZBYTE (Z_BYTE) bytes, and
    ;; CCHAR/CBYTE is one known character/byte pair (marker.c's cached_charpos/cached_bytepos).
    ;; When ZBYTE = LEN every character is one byte and a position is its own byte position (the
    ;; Z == Z_BYTE early return of buf_charpos_to_bytepos); otherwise a position is found by
    ;; scanning from the nearest known pair (BEG, GPT, Z, the cache: best_below/best_above).  Slot
    ;; K of the record is the word at payload + 16 + 8K: store 24, unibyte 32, modified 40, markers
    ;; 48, overlays 56, narrow-start 64, narrow-end 72, text-properties 80, tick 96, pend 104, blen
    ;; 112, len 120, ins 136, gbyte 144, zbyte 152, cchar 160, cbyte 168.  A string word (tag 4) has
    ;; its header at word-4: nchars 0, nbytes 8 (negative: unibyte), intervals 16, data pointer 24
    ;; (read again after any allocation: string data can move).  GNU: insdel.c make_gap/
    ;; move_gap_both/insert_1_both/copy_text/del_range_2, marker.c buf_charpos_to_bytepos/
    ;; buf_bytepos_to_charpos, search.c find_newline, editfns.c Fchar_after/make_buffer_string.
    ;; The header of the store when the record's text state is consistent, else 0.
    (defun nl_gb_ok (r)
      (let* ((s (ptr-read-u64 r 24)))
        (if (vw-isnt string s) 0
          (let* ((h (vw-addr string s)) (bw (ptr-read-u64 r 112)) (lw (ptr-read-u64 r 120))
                 (gw (ptr-read-u64 r 144)) (zw (ptr-read-u64 r 152)))
            (if (>= (ptr-read-u64 h 8) 0) 0
              (if (/= (logand (logand bw lw) (logand gw zw) 3) 1) 0
                (if (/= (logand (logior bw lw) (logior gw zw) 3) 1) 0
                  (let* ((blen (vw-fixnum-sar bw)) (len (vw-fixnum-sar lw)) (gb (vw-fixnum-sar gw)) (zb (vw-fixnum-sar zw))
                         (cap (logand (ptr-read-u64 h 0) 9223372036854775807)))
                    (if (< blen 0) 0
                      (if (> blen len) 0
                        (if (> zb cap) 0
                          (if (> gb zb) 0
                            (if (< gb blen) 0
                              (if (< zb len) 0
                                (if (> (- gb blen) (- zb len)) 0 h)))))))))))))))
    ;; The physical byte P after N characters from physical byte P inside one side of the gap:
    ;; eight bytes per step while they are ASCII.
    (defun nl_gb_fwd (d p n)
      (seq
       (while (> n 0)
         (if (if (>= n 8) (= (logand (ptr-read-u64 d p) -9187201950435737472) 0) 0)
             (seq (setq p (+ p 8)) (setq n (- n 8)))
           (seq (setq p (+ p (nl_u8_clen_at (ptr-read-u8 d p)))) (setq n (- n 1)))))
       p))
    ;; The physical byte N characters before the character boundary P (one side of the gap).
    (defun nl_gb_bwd (d p n)
      (seq
       (while (> n 0)
         (if (if (>= n 8) (= (logand (ptr-read-u64 d (- p 8)) -9187201950435737472) 0) 0)
             (seq (setq p (- p 8)) (setq n (- n 8)))
           (seq (setq p (- p 1))
                (while (= (logand (ptr-read-u8 d p) 192) 128) (setq p (- p 1)))
                (setq n (- n 1)))))
       p))
    ;; The number of characters (bytes that are not 10xxxxxx continuation bytes) at physical
    ;; [P, E): four bytes per step, the continuation lanes counted with one multiply.
    (defun nl_gb_leads (d p e)
      (let* ((n 0))
        (seq
         (while (<= (+ p 4) e)
           (let* ((w (ptr-read-u32 d p))
                  (c (sar (logand (logand w (logxor (shl w 1) 4294967295)) 2155905152) 7)))
             (seq (setq n (+ n (- 4 (logand (sar (* c 16843009) 24) 255))))
                  (setq p (+ p 4)))))
         (while (< p e)
           (seq (if (= (logand (ptr-read-u8 d p) 192) 128) 0 (setq n (+ n 1)))
                (setq p (+ p 1))))
         n)))
    ;; Record the known pair CHARPOS/BYTEPOS of R (the cache) and answer BYTEPOS.
    (defun nl_gb_cache (r c b)
      (seq (ptr-write-u64 r 160 (vw-fixnum-shl c)) (ptr-write-u64 r 168 (vw-fixnum-shl b)) b))
    ;; buf_charpos_to_bytepos: the logical byte position of the character index POS (0 <= POS
    ;; <= LEN) of record R with store data D.
    (defun nl_gb_c2b (r d pos)
      (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120))) (zb (vw-fixnum-sar (ptr-read-u64 r 152))))
        (if (= zb len) pos
          (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))) (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
                 (cc (vw-fixnum-sar (ptr-read-u64 r 160))) (cb (vw-fixnum-sar (ptr-read-u64 r 168)))
                 (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807) zb))
                 (lc 0) (lb 0) (hc len) (hb zb))
            (seq
             ;; best_below / best_above among BEG, GPT, Z and the cache
             (if (<= blen pos) (seq (setq lc blen) (setq lb gb)) (seq (setq hc blen) (setq hb gb)))
             (if (if (<= cc pos) (> cc lc) 0) (seq (setq lc cc) (setq lb cb)) 0)
             (if (if (>= cc pos) (< cc hc) 0) (seq (setq hc cc) (setq hb cb)) 0)
             (if (= pos lc) lb
               (if (= pos hc) hb
                 ;; CONSIDER in marker.c: as many bytes as characters between the
                 ;; two known positions, so every character there is one byte.
                 ;; The cache keeps its pair: a far one proves a longer run.
                 (if (= (- hb lb) (- hc lc)) (+ lb (- pos lc))
                 (nl_gb_cache r pos
                              (if (<= (- pos lc) (- hc pos))
                                  (if (< lb gb) (nl_gb_fwd d lb (- pos lc))
                                    (- (nl_gb_fwd d (+ lb gapb) (- pos lc)) gapb))
                                (if (<= hb gb) (nl_gb_bwd d hb (- hc pos))
                                  (- (nl_gb_bwd d (+ hb gapb) (- hc pos)) gapb))))))))))))
    ;; buf_bytepos_to_charpos: the character index of the logical character boundary BPOS.
    (defun nl_gb_b2c (r d bpos)
      (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120))) (zb (vw-fixnum-sar (ptr-read-u64 r 152))))
        (if (= zb len) bpos
          (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))) (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
                 (cc (vw-fixnum-sar (ptr-read-u64 r 160))) (cb (vw-fixnum-sar (ptr-read-u64 r 168)))
                 (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807) zb))
                 (lc 0) (lb 0) (hc len) (hb zb))
            (seq
             (if (<= gb bpos) (seq (setq lc blen) (setq lb gb)) (seq (setq hc blen) (setq hb gb)))
             (if (if (<= cb bpos) (> cb lb) 0) (seq (setq lc cc) (setq lb cb)) 0)
             (if (if (>= cb bpos) (< cb hb) 0) (seq (setq hc cc) (setq hb cb)) 0)
             (if (= (- hb lb) (- hc lc)) (+ lc (- bpos lb))
             (let* ((c (if (<= (- bpos lb) (- hb bpos))
                           (+ lc (if (< lb gb) (nl_gb_leads d lb bpos)
                                   (nl_gb_leads d (+ lb gapb) (+ bpos gapb))))
                         (- hc (if (<= hb gb) (nl_gb_leads d bpos hb)
                                 (nl_gb_leads d (+ bpos gapb) (+ hb gapb)))))))
               (seq (nl_gb_cache r c bpos) c))))))))
    ;; The character at the physical byte P of a multibyte store (STRING_CHAR).
    (defun nl_gb_pchar (d p)
      (let* ((x (ptr-read-u8 d p)))
        (if (< x 128) x (sar (nl_gb_dec d p (+ p 8)) 3))))
    ;; The character at character index I (0 <= I < LEN) of record R with store data D.
    (defun nl_gb_at (r d i)
      (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120))) (zb (vw-fixnum-sar (ptr-read-u64 r 152)))
             (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807) zb)))
        (if (= zb len)
            (ptr-read-u8 d (if (< i (vw-fixnum-sar (ptr-read-u64 r 112))) i (+ i gapb)))
          (let* ((lb (nl_gb_c2b r d i)))
            (nl_gb_pchar d (if (< lb (vw-fixnum-sar (ptr-read-u64 r 144))) lb (+ lb gapb)))))))
    ;; 1 when the 32-bit word W has a byte equal to C (K = C in every byte), else 0.
    (defun nl_gb_hasb (w k)
      (let* ((y (logxor w k)))
        (if (= (logand (logior (+ (logand y 2139062143) 2139062143) y) 2155905152) 2155905152) 0 1)))
    ;; Last physical byte in [LO, HI] equal to C scanning down, or -1: eight bytes per step.
    (defun nl_gb_rscan (d lo hi c)
      (let* ((p hi) (res -1) (go 1) (k (* c 72340172838076673)))
        (seq
         (while (if (= go 1) (>= (- p 7) lo) 0)
           (if (let* ((x (logxor (ptr-read-u64 d (- p 7)) k)))
                 (= (logand (logand (- x 72340172838076673) (logxor x -1))
                            -9187201950435737472) 0))
               (setq p (- p 8))
             (setq go 0)))
         (while (if (= res -1) (>= p lo) 0)
           (if (= (ptr-read-u8 d p) c) (setq res p) (setq p (- p 1))))
         res)))
    ;; First physical byte in [LO, HI] equal to C scanning up, or -1.
    (defun nl_gb_fscan (d lo hi c)
      (let* ((p lo) (res -1) (go 1) (k (* c 72340172838076673)))
        (seq
         (while (if (= go 1) (<= (+ p 7) hi) 0)
           ;; One bounded word load. A possible hit switches to the scalar
           ;; tail once; substring search reuses this scanner for each candidate.
           (if (let* ((x (logxor (ptr-read-u64 d p) k)))
                 (= (logand (logand (- x 72340172838076673) (logxor x -1))
                            -9187201950435737472) 0))
               (setq p (+ p 8))
             (setq go 0)))
         (while (if (= res -1) (<= p hi) 0)
           (if (= (ptr-read-u8 d p) c) (setq res p) (setq p (+ p 1))))
         res)))
    ;; Last logical byte in [FL, I] equal to C, or -1 (GPT byte GB, gap GAPB bytes).
    (defun nl_gb_rfindb (d gb gapb i fl c)
      (let* ((res -1))
        (seq
         (if (>= i gb)
             (let* ((lo2 (if (> fl gb) fl gb))
                    (p (nl_gb_rscan d (+ lo2 gapb) (+ i gapb) c)))
               (seq (if (>= p 0) (setq res (- p gapb)) 0)
                    (setq i (- gb 1))))
           0)
         (if (< res 0)
             (if (>= i fl) (setq res (nl_gb_rscan d fl i c)) 0)
           0)
         res)))
    ;; First logical byte in [I, END] equal to C, or -1.
    (defun nl_gb_ffindb (d gb gapb i end c)
      (let* ((res -1))
        (seq
         (if (< i gb)
             (let* ((e2 (if (< end gb) end (- gb 1)))
                    (p (nl_gb_fscan d i e2 c)))
               (seq (if (>= p 0) (setq res p) 0)
                    (setq i gb)))
           0)
         (if (< res 0)
             (if (<= i end)
                 (let* ((p (nl_gb_fscan d (+ i gapb) (+ end gapb) c)))
                   (if (>= p 0) (setq res (- p gapb)) 0))
               0)
           0)
         res)))
    ;; First physical byte in [P, E) that is not ASCII, or E: eight bytes per step.
    (defun nl_gb_hiscan (d p e)
      (seq
       (while (if (<= (+ p 8) e) (= (logand (ptr-read-u64 d p) -9187201950435737472) 0) 0)
         (setq p (+ p 8)))
       (while (if (< p e) (< (ptr-read-u8 d p) 128) 0)
         (setq p (+ p 1)))
       p))
    ;; (gb-find-nonascii B I END): the first character index in [I, END) holding a character
    ;; above ASCII, or END (0 <= I, END <= LEN).  The byte position of I is left in the cache
    ;; (cchar, cbyte) for the caller.  Every byte before the hit is ASCII, so the bytes scanned
    ;; count characters and END is never converted.
    (defun nl_gb_fnonascii (r d i end)
      (let* ((p (nl_gb_c2b r d i)) (res end))
        (seq
         (nl_gb_cache r i p)
         (if (< i end)
             (let* ((zb (vw-fixnum-sar (ptr-read-u64 r 152))) (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
                    (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807) zb))
                    (e (+ p (- end i))) (q p))
               (seq
                (if (< p gb) (setq q (nl_gb_hiscan d p (if (< e gb) e gb))) 0)
                (if (if (>= q gb) (< q e) 0)
                    (setq q (- (nl_gb_hiscan d (+ q gapb) (+ e gapb)) gapb))
                  0)
                (setq res (+ i (- q p)))))
           0)
         res)))
    ;; Character starts in the logical byte range [A, B).
    (defun nl_gb_span (d gb gapb a b)
      (if (<= b gb) (nl_gb_leads d a b)
        (if (>= a gb) (nl_gb_leads d (+ a gapb) (+ b gapb))
          (+ (nl_gb_leads d a gb) (nl_gb_leads d (+ gb gapb) (+ b gapb))))))
    ;; Last character index in [FL, I] holding the byte-sized character C (ASCII, or any byte of a
    ;; unibyte buffer), or -1 (GNU find_newline backward).
    (defun nl_gb_rfind (r d i fl c)
      (if (< i fl) -1
        (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120))) (zb (vw-fixnum-sar (ptr-read-u64 r 152)))
               (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
               (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807) zb)))
          (if (= zb len) (nl_gb_rfindb d gb gapb i fl c)
            ;; FL is never converted to bytes: it can be far from point.  K
            ;; characters remain below byte TOP, and a character is at least
            ;; one byte, so a hit in the K bytes below TOP is at or above FL.
            ;; Only I is converted, keeping the cached pair near point.
            (let* ((top (+ (nl_gb_c2b r d i) 1)) (k (+ (- i fl) 1)) (res -1))
              (seq
               (while (> k 0)
                 (let* ((lo (if (> top k) (- top k) 0))
                        (j (nl_gb_rfindb d gb gapb (- top 1) lo c)))
                   (if (>= j 0)
                       (seq (setq res (- (+ fl k) (nl_gb_span d gb gapb j top)))
                            (nl_gb_cache r res j)
                            (setq k 0))
                     (if (= lo 0) (setq k 0)
                       (seq (setq k (- k (nl_gb_span d gb gapb lo top)))
                            (setq top lo))))))
               res))))))
    ;; First character index in [I, END) holding C, or -1 (GNU find_newline forward).
    (defun nl_gb_ffind (r d i end c)
      (if (>= i end) -1
        (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120))) (zb (vw-fixnum-sar (ptr-read-u64 r 152)))
               (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
               (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807) zb)))
          (if (= zb len) (nl_gb_ffindb d gb gapb i (- end 1) c)
            ;; END is never converted to bytes: it can be far from point.  K
            ;; characters remain from byte P, so a hit in the K bytes from P is
            ;; before END.  Nothing at or past Z is read, and only I is
            ;; converted, keeping the cached pair near point.
            (let* ((p (nl_gb_c2b r d i)) (k (- end i)) (res -1))
              (seq
               (while (> k 0)
                 (let* ((hi (if (< (+ p k) zb) (+ p k) zb))
                        (j (nl_gb_ffindb d gb gapb p (- hi 1) c)))
                   (if (>= j 0)
                       (seq (setq res (+ (- end k) (nl_gb_span d gb gapb p j)))
                            (nl_gb_cache r res j)
                            (setq k 0))
                     (if (= hi zb) (setq k 0)
                       (seq (setq k (- k (nl_gb_span d gb gapb p hi)))
                            (setq p hi))))))
               res))))))
    ;; Number of newline bytes at physical [LO, HI): eight per step, zero lanes counted exactly.
    (defun nl_gb_pcount (d lo hi)
      (let* ((p lo) (n 0)
             (k64 723401728380766730)
             (byte-mask 72340172838076673)
             (low7-mask 9187201950435737471)
             (high-bit-mask -9187201950435737472))
	(seq
	 (while (<= (+ p 8) hi)
	   (let* ((y (logxor (ptr-read-u64 d p) k64))
		  (z (logand (logxor (logior (+ (logand y low7-mask) low7-mask) y) -1) high-bit-mask))
		  (ones (logand (sar z 7) byte-mask)))
             (seq (setq n (+ n (logand (sar (* ones byte-mask) 56) 255)))
		  (setq p (+ p 8)))))
	 (while (<= (+ p 4) hi)
	   (let* ((y (logxor (ptr-read-u32 d p) 168430090))
		  (z (logand (logxor (logior (+ (logand y 2139062143) 2139062143) y) 4294967295) 2155905152)))
             (seq (if (= z 0) 0 (setq n (+ n (logand (sar (* (sar z 7) 16843009) 24) 255))))
		  (setq p (+ p 4)))))
	 (while (< p hi)
	   (seq (if (= (ptr-read-u8 d p) 10) (setq n (+ n 1)) 0)
		(setq p (+ p 1))))
	 n)))
    ;; Number of newlines at character indexes [S, E) of record R.
    (defun nl_gb_count (r d s e)
      (let* ((sb (nl_gb_c2b r d s)) (eb (nl_gb_c2b r d e))
             (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
             (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807)
                      (vw-fixnum-sar (ptr-read-u64 r 152))))
             (n 0))
        (seq
         (if (< sb gb)
             (seq (setq n (nl_gb_pcount d sb (if (< eb gb) eb gb)))
                  (setq sb gb))
           0)
         (if (< sb eb) (+ n (nl_gb_pcount d (+ sb gapb) (+ eb gapb))) n))))
    ;; Copy N bytes within the store from physical SRC to DST (memmove: overlap safe), eight at a
    ;; time.
    (defun nl_gb_copy (d dst src n)
      (let* ((i 0))
        (seq
         (if (< dst src)
             (seq (while (<= (+ i 8) n)
                    (seq (ptr-write-u64 d (+ dst i) (ptr-read-u64 d (+ src i)))
                         (setq i (+ i 8))))
                  (while (< i n)
                    (seq (ptr-write-u8 d (+ dst i) (ptr-read-u8 d (+ src i)))
                         (setq i (+ i 1)))))
           (seq (setq i n)
                (while (>= i 8)
                  (seq (setq i (- i 8))
                       (ptr-write-u64 d (+ dst i) (ptr-read-u64 d (+ src i)))))
                (while (> i 0)
                  (seq (setq i (- i 1))
                       (ptr-write-u8 d (+ dst i) (ptr-read-u8 d (+ src i)))))))
         0)))
    ;; Copy N bytes from SRC to DST (distinct memory: copy_text's memcpy): 32 bytes per step.
    (defun nl_gb_mcopy (src dst n)
      (let* ((i 0))
        (seq
         (while (<= (+ i 32) n)
           (let* ((a (ptr-read-u64 src i)) (b (ptr-read-u64 src (+ i 8)))
                  (c (ptr-read-u64 src (+ i 16))) (e (ptr-read-u64 src (+ i 24))))
             (seq (ptr-write-u64 dst i a) (ptr-write-u64 dst (+ i 8) b)
                  (ptr-write-u64 dst (+ i 16) c) (ptr-write-u64 dst (+ i 24) e)
                  (setq i (+ i 32)))))
         (while (<= (+ i 8) n)
           (seq (ptr-write-u64 dst i (ptr-read-u64 src i)) (setq i (+ i 8))))
         (while (< i n)
           (seq (ptr-write-u8 dst i (ptr-read-u8 src i)) (setq i (+ i 1))))
         1)))
    ;; Move the gap of the (valid) store H of record R to character index POS (move_gap_both).
    (defun nl_gb_move (r h pos)
      (let* ((d (ptr-read-u64 h 24)) (gb (vw-fixnum-sar (ptr-read-u64 r 144))) (zb (vw-fixnum-sar (ptr-read-u64 r 152)))
             (gapb (- (logand (ptr-read-u64 h 0) 9223372036854775807) zb))
             (pb (nl_gb_c2b r d pos)))
        (seq
         (if (< pb gb) (nl_gb_copy d (+ pb gapb) pb (- gb pb))
           (if (> pb gb) (nl_gb_copy d gb (+ gb gapb) (- pb gb)) 0))
         (ptr-write-u64 r 112 (vw-fixnum-shl pos))
         (ptr-write-u64 r 144 (vw-fixnum-shl pb))
         0)))
    ;; Make the gap of record R at least N bytes (make_gap_larger): a new store with the gap kept
    ;; where it is, GNU's GAP_BYTES_DFL (2000) more than asked, or half the text when that is more
    ;; (no realloc here, so appends grow the store geometrically).  1 when the gap is large enough
    ;; afterwards, 0 when memory is short.
    (defun nl_gb_grow (r n)
      (let* ((h (nl_gb_ok r)))
        (if (= h 0) 0
          (let* ((gb (vw-fixnum-sar (ptr-read-u64 r 144))) (zb (vw-fixnum-sar (ptr-read-u64 r 152)))
                 (cap (logand (ptr-read-u64 h 0) 9223372036854775807)))
            (if (>= (- cap zb) n) 1
              (let* ((need (+ zb n)) (ncap (+ need (if (< (/ zb 2) 2000) 2000 (/ zb 2))))
                     (w (nl_string_new 0 ncap 1)))
                (if (= w 0) 0
                  (let* ((h2 (ptr-read-u64 r 24)) (old (vw-addr string h2))
                         (od (ptr-read-u64 old 24)) (nd (ptr-read-u64 (vw-addr string w) 24))
                         (tail (- zb gb)))
                    (seq (nl_gb_mcopy od nd gb)
                         (nl_gb_mcopy (+ od (- cap tail)) (+ nd (- ncap tail)) tail)
                         (wf_dirty_escape)
                         (ptr-write-u64 r 24 w)
                         1)))))))))
    ;; The character (shifted left 3) and byte count of the internal sequence at byte BI of the
    ;; NB bytes at SD, as character*8 + length, or -1 for a truncated or malformed one.
    (defun nl_gb_dec (sd bi nb)
      (let* ((b0 (ptr-read-u8 sd bi)))
        (if (< b0 128) (+ (shl b0 3) 1)
          (if (< b0 194)
              (if (< (+ bi 1) nb)
                  (+ (shl (+ 4194176 (* (logand b0 1) 64) (logand (ptr-read-u8 sd (+ bi 1)) 63)) 3) 2)
                -1)
            (if (< b0 224)
                (if (< (+ bi 1) nb)
                    (+ (shl (logior (* (logand b0 31) 64) (logand (ptr-read-u8 sd (+ bi 1)) 63)) 3) 2)
                  -1)
              (if (< b0 240)
                  (if (< (+ bi 2) nb)
                      (+ (shl (logior (logior (* (logand b0 15) 4096)
                                              (* (logand (ptr-read-u8 sd (+ bi 1)) 63) 64))
                                      (logand (ptr-read-u8 sd (+ bi 2)) 63)) 3) 3)
                    -1)
                (if (< b0 248)
                    (if (< (+ bi 3) nb)
                        (+ (shl (logior (logior (* (logand b0 7) 262144)
                                                (* (logand (ptr-read-u8 sd (+ bi 1)) 63) 4096))
                                        (logior (* (logand (ptr-read-u8 sd (+ bi 2)) 63) 64)
                                                (logand (ptr-read-u8 sd (+ bi 3)) 63))) 3) 4)
                      -1)
                  (if (= b0 248)
                      (if (< (+ bi 4) nb)
                          (+ (shl (logior (logior (* (logand (ptr-read-u8 sd (+ bi 1)) 63) 262144)
                                                  (* (logand (ptr-read-u8 sd (+ bi 2)) 63) 4096))
                                          (logior (* (logand (ptr-read-u8 sd (+ bi 3)) 63) 64)
                                                  (logand (ptr-read-u8 sd (+ bi 4)) 63))) 3) 5)
                        -1)
                    -1))))))))
    ;; regfix: a legacy string box (tag 5 or 14: the result of a native string builtin such as
    ;; `number-to-string', `upcase' or `decode-coding-string' that a VM local or an argument list
    ;; still holds) as the String WORD the store operations take, as `nl_val_clone_into' makes it
    ;; for a stored value; any other word comes back unchanged.
    (defun nl_gb_strw (w)
      (if (vw-isnt view w) w
        (if (< w 4096) w
          (let* ((tg (heap-read-u8 w 0)))
            (if (or (= tg 5) (= tg 14))
                (let* ((v (nl_string_from_view w)))
                  (if (/= v 0) v
                    (let* ((o (nl_sym_name_string w))) (if (= o 0) w o))))
              w)))))
    ;; The number of bytes at SD (N of them) that are 128 or more: eight per step.
    (defun nl_gb_highs (sd n)
      (let* ((k 0) (m 0))
        (seq
         (while (<= (+ k 8) n)
           (seq (if (= (logand (ptr-read-u64 sd k) -9187201950435737472) 0) 0
                  (let* ((j k) (e (+ k 8)))
                    (while (< j e)
                      (seq (if (>= (ptr-read-u8 sd j) 128) (setq m (+ m 1)) 0) (setq j (+ j 1))))))
                (setq k (+ k 8))))
         (while (< k n)
           (seq (if (>= (ptr-read-u8 sd k) 128) (setq m (+ m 1)) 0) (setq k (+ k 1))))
         m)))
    ;; The bytes the string with header H2 takes in a buffer (UNI 1: unibyte), copy_text's count:
    ;; its bytes when the representations agree, one per character into a unibyte buffer, two for
    ;; each byte >= 128 of a unibyte string into a multibyte buffer.
    (defun nl_gb_need (h2 uni)
      (let* ((n (logand (ptr-read-u64 h2 0) 9223372036854775807)) (sb (ptr-read-u64 h2 8)))
        (if (= uni 1) n
          (if (>= sb 0) sb (+ n (nl_gb_highs (ptr-read-u64 h2 24) n))))))
    ;; Write the string with header H2 at physical byte P of the store data D (insert_1_both /
    ;; copy_text): the bytes as they are when the representations agree (memcpy), a unibyte byte
    ;; >= 128 as the raw-byte character's two bytes in a multibyte buffer (UNI 0), a multibyte
    ;; character's low byte in a unibyte one.  The number of bytes written, or -1 for a
    ;; malformed string.
    (defun nl_gb_put (d p h2 uni)
      (let* ((n (logand (ptr-read-u64 h2 0) 9223372036854775807)) (sb (ptr-read-u64 h2 8))
             (sd (ptr-read-u64 h2 24)))
        (if (if (= uni 1) (if (< sb 0) 1 (= sb n)) (>= sb 0))
            (seq (nl_gb_mcopy sd (+ d p) (if (< sb 0) n sb)) (if (< sb 0) n sb))
          (if (= uni 0)
              ;; unibyte string into a multibyte buffer
              (let* ((k 0) (o p))
                (seq
                 (while (< k n)
                   (if (if (<= (+ k 8) n) (= (logand (ptr-read-u64 sd k) -9187201950435737472) 0) 0)
                       (seq (ptr-write-u64 d o (ptr-read-u64 sd k)) (setq k (+ k 8)) (setq o (+ o 8)))
                     (let* ((c (ptr-read-u8 sd k)))
                       (seq (if (< c 128) (seq (ptr-write-u8 d o c) (setq o (+ o 1)))
                              (seq (ptr-write-u8 d o (logior 192 (logand (sar c 6) 1)))
                                   (ptr-write-u8 d (+ o 1) (logior 128 (logand c 63)))
                                   (setq o (+ o 2))))
                            (setq k (+ k 1))))))
                 (- o p)))
            ;; multibyte string into a unibyte buffer: each character's low byte
            (let* ((k 0) (bi 0) (bad 0))
              (seq
               (while (if (= bad 0) (< k n) 0)
                 (let* ((x (nl_gb_dec sd bi sb)))
                   (if (< x 0) (setq bad 1)
                     (seq (ptr-write-u8 d (+ p k) (logand (sar x 3) 255))
                          (setq bi (+ bi (logand x 7)))
                          (setq k (+ k 1))))))
               (if (= bad 1) -1 n)))))))
    ;; 1 when the string with header H2 is multibyte text beyond ASCII (its byte count differs from
    ;; its character count), which makes the slices of a multibyte buffer multibyte strings too.
    (defun nl_gb_wide_p (h2)
      (let* ((sb (ptr-read-u64 h2 8)))
        (if (< sb 0) 0
          (if (= sb (logand (ptr-read-u64 h2 0) 9223372036854775807)) 0 1))))
    ;; The internal length of character C.
    (defun nl_gb_enclen (c)
      (if (< c 128) 1 (if (< c 2048) 2 (if (< c 65536) 3 (if (< c 2097152) 4 (if (< c 4194176) 5 2))))))
    ;; Write the internal form of C at DST; its length.
    (defun nl_gb_enc (dst c)
      (if (< c 128) (seq (ptr-write-u8 dst 0 c) 1)
        (if (< c 2048)
            (seq (ptr-write-u8 dst 0 (logior 192 (sar c 6)))
                 (ptr-write-u8 dst 1 (logior 128 (logand c 63))) 2)
          (if (< c 65536)
              (seq (ptr-write-u8 dst 0 (logior 224 (sar c 12)))
                   (ptr-write-u8 dst 1 (logior 128 (logand (sar c 6) 63)))
                   (ptr-write-u8 dst 2 (logior 128 (logand c 63))) 3)
            (if (< c 2097152)
                (seq (ptr-write-u8 dst 0 (logior 240 (sar c 18)))
                     (ptr-write-u8 dst 1 (logior 128 (logand (sar c 12) 63)))
                     (ptr-write-u8 dst 2 (logior 128 (logand (sar c 6) 63)))
                     (ptr-write-u8 dst 3 (logior 128 (logand c 63))) 4)
              (if (< c 4194176)
                  (seq (ptr-write-u8 dst 0 248)
                       (ptr-write-u8 dst 1 (logior 128 (logand (sar c 18) 63)))
                       (ptr-write-u8 dst 2 (logior 128 (logand (sar c 12) 63)))
                       (ptr-write-u8 dst 3 (logior 128 (logand (sar c 6) 63)))
                       (ptr-write-u8 dst 4 (logior 128 (logand c 63))) 5)
                (seq (ptr-write-u8 dst 0 (logior 192 (logand (sar (- c 4194048) 6) 1)))
                     (ptr-write-u8 dst 1 (logior 128 (logand (- c 4194048) 63))) 2)))))))
    ;; 1 when every byte at physical [LO, HI) is below 128 (eight per load).
    (defun nl_gb_ascii_p (d lo hi)
      (let* ((p lo) (acc 0))
        (seq
         (while (<= (+ p 8) hi)
           (seq (setq acc (logior acc (ptr-read-u64 d p))) (setq p (+ p 8))))
         (while (< p hi)
           (seq (setq acc (logior acc (ptr-read-u8 d p))) (setq p (+ p 1))))
         (if (= (logand acc -9187201950435737472) 0) 1 0))))
    ;; Adjust the cache of record R for an insertion of N characters, NB bytes at the gap start
    ;; BLEN: a pair after it moves with the text (one at it stays: the new text starts there).
    (defun nl_gb_cache_ins (r blen n nb)
      (let* ((cc (vw-fixnum-sar (ptr-read-u64 r 160))))
        (if (> cc blen)
            (seq (ptr-write-u64 r 160 (+ (ptr-read-u64 r 160) (vw-fixnum-scale-shl n)))
                 (ptr-write-u64 r 168 (+ (ptr-read-u64 r 168) (vw-fixnum-scale-shl nb))))
          0)))
    ;; make_buffer_string: the text of the record B at character indexes [S, E) as a new string
    ;; word, or 0 (declined: bad range or state, or no memory).  Unibyte for a unibyte buffer or
    ;; ASCII text; the bytes are copied as they are (the internal encodings agree).
    (defun nl_gb_substring (b s e)
      (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)))
        (if (= h 0) 0
          (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120))))
            (if (< s 0) 0
              (if (> s e) 0
                (if (> e len) 0
                  (let* ((d (ptr-read-u64 h 24))
                         (sb (nl_gb_c2b r d s)) (eb (nl_gb_c2b r d e))
                         (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
                         (gapb (- (logand (ptr-read-u64 h 0) 9223372036854775807) (vw-fixnum-sar (ptr-read-u64 r 152))))
                         (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                         ;; the two physical ranges of [SB, EB)
                         (a1 sb) (z1 (if (< eb gb) eb gb))
                         (a2 (+ (if (> sb gb) sb gb) gapb)) (z2 (+ eb gapb))
                         (mb (if (= uni 1) 0
                               (if (= (ptr-read-u64 r 136) (vw-t)) 1
                                 (if (= (nl_gb_ascii_p d a1 z1) 1)
                                     (if (= (nl_gb_ascii_p d a2 z2) 1) 0 1) 1))))
                         (nbytes (- eb sb))
                         (w (nl_string_new 0 nbytes (if (= mb 1) 0 1))))
                    (if (= w 0) 0
                      (let* ((h3 (nl_gb_ok r)))
                        (if (= h3 0) 0
                          (let* ((d2 (ptr-read-u64 h3 24)) (dst (ptr-read-u64 (vw-addr string w) 24))
                                 (n1 (if (< a1 z1) (- z1 a1) 0)))
                            (seq (if (> n1 0) (nl_gb_mcopy (+ d2 a1) dst n1) 0)
                                 (if (< a2 z2) (nl_gb_mcopy (+ d2 a2) (+ dst n1) (- z2 a2)) 0)
                                 (if (= mb 1)
                                     (seq (ptr-write-u64 (vw-addr string w) 0 (- e s))
                                          (ptr-write-u64 (vw-addr string w) 8 nbytes))
                                   0)
                                 w)))))))))))))
    ;; The gap-buffer writers update only buffer metadata and private bytes.
    ;; Keep the escape barrier without expiring prepared Lisp entries.
    ;; Insert the string word SW at the gap start of record B (reserving room): the character
    ;; count as a fixnum word, or 0 (declined).
    (defun nl_gb_insert_w (b sw0)
      (let* ((r (vw-addr vectorlike-only b)) (sw (nl_gb_strw sw0)))
        (if (vw-isnt string sw) 0
          (if (= (nl_gb_ok r) 0) 0
            (let* ((uni0 (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                   (n (logand (ptr-read-u64 (vw-addr string sw) 0) 9223372036854775807))
                   (nb (nl_gb_need (vw-addr string sw) uni0)))
              (if (= (nl_gb_grow r nb) 0) 0
                (let* ((h (nl_gb_ok r)))
                  (if (= h 0) 0
                    (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))) (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
                           (k (nl_gb_put (ptr-read-u64 h 24) gb (vw-addr string sw) uni0)))
                      (if (/= k nb) 0
                        (seq (wf_dirty_escape)
                             (if (= uni0 1) 0 (if (= (nl_gb_wide_p (vw-addr string sw)) 1) (ptr-write-u64 r 136 (vw-t)) 0))
                             (nl_gb_cache_ins r blen n nb)
                             (ptr-write-u64 r 112 (+ (ptr-read-u64 r 112) (vw-fixnum-scale-shl n)))
                             (ptr-write-u64 r 120 (+ (ptr-read-u64 r 120) (vw-fixnum-scale-shl n)))
                             (ptr-write-u64 r 144 (+ (ptr-read-u64 r 144) (vw-fixnum-scale-shl nb)))
                             (ptr-write-u64 r 152 (+ (ptr-read-u64 r 152) (vw-fixnum-scale-shl nb)))
                             (vw-fixnum-shl n))))))))))))
    ;; A plain replacement commits only after validating the range, marker
    ;; table and available gap. Overlays and interval trees use the Lisp path.
    (defun nl_gb_replace_plain_prim_w (args env)
      (if (/= (m5_list_len args 0) 4) (vw-nil)
        (let* ((b (nl_gb_record (wf_arg_word args 0)))
               (from (wf_arg_word args 1)) (to (wf_arg_word args 2))
               (str (nl_gb_strw (wf_arg_word args 3))))
          (if (or (= b 0) (vw-isnt fixnum from) (vw-isnt fixnum to)
                  (vw-isnt string str)) (vw-nil)
            (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)))
              (if (= h 0) (vw-nil)
                (nl_gb_replace_plain r h from to (vw-addr string str))))))))

    (defun nl_gb_replace_plain (r h from to str)
      (let* ((lo (ptr-read-u64 r 64)) (hi (ptr-read-u64 r 72))
             (tick (ptr-read-u64 r 96)) (length (ptr-read-u64 r 120))
             (s (- (vw-fixnum-sar from) 1)) (e (- (vw-fixnum-sar to) 1))
             (n (logand (ptr-read-u64 str 0) 9223372036854775807)))
        (if (or (< s 0) (<= e s) (> to (+ length (vw-fixnum-delta 1)))
                (and (/= lo (vw-nil)) (< from lo))
                (and (/= hi (vw-nil)) (> to hi))
                (vw-isnt fixnum tick)
                (/= (ptr-read-u64 r 56) (vw-nil)) (/= (ptr-read-u64 r 80) (vw-nil))
                (/= (ptr-read-u64 str 16) 0)) (vw-nil)
          (let* ((markers (ptr-read-u64 r 48))
                 (pairs (if (= markers (vw-nil)) 1 (nl_gb_marker_pairs markers)))
                 (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                 (bytes (nl_gb_need str uni))
                 (capacity (logand (ptr-read-u64 h 0) 9223372036854775807))
                 (gap (- capacity (vw-fixnum-sar (ptr-read-u64 r 152)))))
            (if (or (= pairs 0) (/= bytes n) (= (nl_gb_wide_p str) 1)
                    (> bytes (+ gap (- e s)))) (vw-nil)
              (nl_gb_replace_plain_commit r h from to str s e n pairs hi tick))))))

    (defun nl_gb_replace_plain_commit (r h from to str s e n pairs hi tick)
      (seq
       (wf_dirty_escape)
       (nl_gb_delete_text r h s e)
       (let* ((gb (vw-fixnum-sar (ptr-read-u64 r 144)))
              (change (vw-fixnum-scale-shl (- n (- e s)))))
         (seq
          (nl_gb_mcopy (ptr-read-u64 str 24) (+ (ptr-read-u64 h 24) gb) n)
          (nl_gb_cache_ins r s n n)
          (ptr-write-u64 r 112 (vw-fixnum-shl (+ s n)))
          (ptr-write-u64 r 120 (+ (ptr-read-u64 r 120) (vw-fixnum-scale-shl n)))
          (ptr-write-u64 r 144 (vw-fixnum-shl (+ gb n)))
          (ptr-write-u64 r 152 (+ (ptr-read-u64 r 152) (vw-fixnum-scale-shl n)))
          (if (= hi (vw-nil)) 0 (ptr-write-u64 r 72 (+ hi change)))
          (ptr-write-u64 r 40 (vw-t))
          (ptr-write-u64 r 96 (+ tick (nl_gb_modiff (+ (- e s) n))))
          (ptr-write-u64 r 104 (vw-nil))
          (ptr-write-u64 r 128 (vw-nil))
          (if (> pairs 1) (nl_gb_shift_replace_markers pairs from to change) 0)
          (vw-t)))))

    (defun nl_gb_shift_replace_markers (pairs from to change)
      (let* ((off 8)
             (end (+ 8 (shl (sar (ptr-read-u64 pairs 0) 8) 3))))
        (while (< off end)
          (let* ((key (ptr-read-u64 pairs off)))
            (seq
             (if (= key (vw-nil)) 0
               (let* ((m (nl_gb_marker_address key)) (pos (ptr-read-u64 m 24)))
                 (if (>= pos to) (ptr-write-u64 m 24 (+ pos change))
                   (if (> pos from) (ptr-write-u64 m 24 from) 0))))
             (setq off (+ off 16)))))))

    ;; (nelisp--gb-motion BUFFER OP A B): a motion primitive on the gap buffer, or nil with
    ;; nothing changed.  OP 3/4 beginning-of-line/end-of-line (A the count; the value is t),
    ;; 5 current-indentation (A the tab width); B is unused.
    (defun nl_gm_prim_w (args env)
      (if (/= (m5_list_len args 0) 4) (vw-nil)
        (nl_gm_run (nl_gb_record (wf_arg_word args 0))
                   (wf_arg_word args 1) (wf_arg_word args 2) (wf_arg_word args 3))))
    (defun nl_gm_run (b op x y)
          (if (if (= b 0) 1 (vw-isnt fixnum op)) (vw-nil)
            (let* ((r (vw-addr vectorlike b)) (h (nl_gb_ok r)) (o (vw-fixnum-sar op)))
              (if (= h 0) (vw-nil)
                (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))) (len (vw-fixnum-sar (ptr-read-u64 r 120)))
                       (pend (ptr-read-u64 r 104)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
                       (pt (if (vw-is nil pend) (+ blen 1) (if (vw-is fixnum pend) (vw-fixnum-sar pend) -9)))
                       (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
                       (hi (if (vw-is nil ne) (+ len 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9))))
                  (if (if (< pt 1) 1
                        (if (< lo 1) 1
                          (if (> hi (+ len 1)) 1
                            (if (< hi lo) 1 (if (> pt hi) 1 (< pt lo)))))) (vw-nil)
                    (if (< o 3) (vw-nil)
                      (if (= o 5) (nl_gm_indent r (ptr-read-u64 h 24) x pt lo hi)
                        ;; Fields need overlays or text properties.
                        (if (if (/= (ptr-read-u64 r 56) (vw-nil)) 1 (/= (ptr-read-u64 r 80) (vw-nil))) (vw-nil)
                          (nl_gm_line r (ptr-read-u64 h 24) o x pt lo hi))))))))))
    (defun nl_gm_goto (r pos)
      (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))))
        (seq (wf_dirty_escape)
             (ptr-write-u64 r 104 (if (= pos (+ blen 1)) (vw-nil) (vw-fixnum-shl pos)))
             0)))
    (defun nl_gm_line (r d o x pt lo hi)
      (if (if (vw-is nil x) 0 (vw-isnt fixnum x)) (vw-nil)
        (seq
         (nl_gm_goto r (nl_gm_line_position r d o (if (vw-is nil x) 1 (vw-fixnum-sar x)) pt lo hi))
         (vw-t))))
    ;; The start (O 3) or end (O 4) of the Nth line from the 1-based PT within [LO, HI].
    (defun nl_gm_line_position (r d o n pt lo hi)
        (let* ((cur pt) (k (- n 1)))
          (seq
           (while (if (> k 0) (< cur hi) 0)
             (let* ((nl (nl_gb_eol r d cur hi)))
               (seq (setq cur (if (< nl hi) (+ nl 1) hi))
                    (setq k (- k 1)))))
           (if (< n 1)
               (seq (setq cur (nl_gb_bol r d cur lo))
                    (setq k (if (= o 3) (- 1 n) (- 0 n)))
                    (while (if (> k 0) (> cur lo) 0)
                      (seq (setq cur (nl_gb_bol r d (- cur 1) lo))
                           (setq k (- k 1))))
                    (if (= o 4) (if (> cur lo) (setq cur (- cur 1)) 0) 0))
             (if (= o 4) (setq cur (nl_gb_eol r d cur hi))
               (if (= n 1) (setq cur (nl_gb_bol r d cur lo)) 0)))
           cur)))
    (defun nl_gm_indent (r d x pt lo hi)
      (if (if (vw-isnt fixnum x) 1 (< (vw-fixnum-sar x) 1)) (vw-nil)
        (let* ((tw (vw-fixnum-sar x)) (p (nl_gb_bol r d pt lo)) (col 0) (go 1) (next 0))
          (seq
           (while (if (= go 1) (< p hi) 0)
             (let* ((ch (nl_gb_at r d (- p 1))))
               (if (= ch 32) (seq (setq col (+ col 1)) (setq p (+ p 1)))
                 (if (= ch 9)
                     (seq (while (<= next col) (setq next (+ next tw)))
                          (setq col next)
                          (setq p (+ p 1)))
                   (setq go 0)))))
           (vw-fixnum-shl col)))))
    ;; (nelisp--gb-edit BUFFER GATE FROM TO STRING [HOOKS-HANDLED]): one edit as insdel.c
    ;; does it, with its undo record.  t, or nil with nothing changed.  FROM and TO nil mean
    ;; point.  GATE is a vector of
    ;; the values and variable symbols listed at `emacs-buffer-builtins--edit-gate'.
    ;; The value word of the variable in GATE slot I is stored in OUT; 0 when read.
    (defun nl_ec_read (env gate i out)
      (let* ((sym (nl_vector_slot_word gate i))
             (g (extern-call nl_gv_fast_s env sym out)))
        (if (= g 3) (extern-call wf_bytecode_w_local_read_s env sym out) g)))
    (defun nl_ec_val (env gate i out)
      (if (= (nl_ec_read env gate i out) 0) (ptr-read-u64 out 0) 0))
    (defun nl_ec_nil (env gate i out) (if (= (nl_ec_val env gate i out) (vw-nil)) 1 0))
    (defun nl_ec_consp (w) (if (= (nl_val_tag w) 7) 1 0))
    ;; 1 when a plain symbol's value cell may be read in place (the state tests of
    ;; `nl_gv_fast_s', once for all the variables of an edit).
    (defun nl_ec_plain_env (env)
      (if (= (logior (ptr-read-u64 env 168)
                     (ptr-read-u64 (data-addr nl_thread_registry) 0)) 0)
          (if (/= (ptr-read-u64 (data-addr nl_root_pin_control) 48) 2) 1 0)
        0))
    ;; `nl_ec_nil', the value nil of a plain untrapped symbol seen in place.  Q is the
    ;; address of slot 0 of GATE.
    (defun nl_ec_nilq (env gate i out q plain)
      (let* ((sym (ptr-read-u64 q (* i 8))))
        (if (if (= plain 1)
                (if (vw-is symbol sym)
                    (if (= (logand (ptr-read-u64 (vw-addr symbol sym) 0) 831) 4)
                        (= (ptr-read-u64 (vw-addr symbol sym) 16) (vw-nil))
                      0)
                  0)
              0)
            1
          (nl_ec_nil env gate i out))))
    (defun nl_ec_quiet (env gate hooked out b)
      (let* ((q (+ (nl_word_payload gate) 8)) (p (nl_ec_plain_env env)))
        (if (if (= (nl_ec_nilq env gate 1 out q p) 1)
                (if (= (nl_ec_nilq env gate 2 out q p) 1)
                    (if (= (nl_ec_nilq env gate 3 out q p) 1)
                        (if (= (nl_ec_nilq env gate 4 out q p) 1) (= (nl_ec_nilq env gate 7 out q p) 1) 0)
                      0)
                  0)
              0)
            (if (= hooked 1) 1
              (if (= (nl_ec_nilq env gate 8 out q p) 0)
                  ;; bound to non-nil: no hook runs; 0 when it can't be read
                  (if (= (nl_ec_val env gate 8 out) 0) 0 1)
                ;; HOOKED 2: the caller runs the two change hooks itself.
                (if (if (= hooked 2) 1
                      (if (= (nl_ec_nilq env gate 9 out q p) 1) (= (nl_ec_nilq env gate 10 out q p) 1) 0))
                    (if (= (nl_ec_nilq env gate 5 out q p) 1)
                        (if (= (nl_ec_nilq env gate 6 out q p) 1)
                            ;; `first-change-hook' matters on an unmodified buffer only
                            (if (= (nl_ec_nilq env gate 11 out q p) 1) 1
                              (nl_ec_modified env gate out b (vw-addr vectorlike-only b)))
                          0)
                      0)
                  0)))
          0)))
    ;; The cdr of the entry of KEY in the alist LIST, or 0.
    (defun nl_ec_assq (list key)
      (let* ((found 0))
        (seq
         (while (if (= found 0) (= (nl_ec_consp list) 1) 0)
           (let* ((e (nl_cons_car_word list)))
             (seq (if (= (nl_ec_consp e) 1)
                      (if (= (nl_cons_car_word e) key) (setq found (nl_cons_cdr_word e)) 0)
                    0)
                  (setq list (nl_cons_cdr_word list)))))
         found)))
    (defun nl_ec_memq (list x)
      (let* ((found 0))
        (seq
         (while (if (= found 0) (= (nl_ec_consp list) 1) 0)
           (if (= (nl_cons_car_word list) x) (setq found 1)
             (setq list (nl_cons_cdr_word list))))
         found)))
    ;; Whether buffer B (record R) is modified, as `buffer-modified-p'; 0 also when unsure.
    (defun nl_ec_modified (env gate out b r)
      (let* ((saves (nl_ec_val env gate 18 out))
             (init (nl_ec_val env gate 19 out))
             (table (nl_ec_val env gate 20 out))
             (tick (ptr-read-u64 r 96))
             (h (if (= table 0) 0 (nl_ht_fast_hdr table))))
        (if (if (= saves 0) 1 (if (= h 0) 1 (vw-isnt fixnum tick))) 0
          (let* ((save (nl_ec_assq saves b))
                 (mode (- -101 (vw-fixnum-sar (ptr-read-u64 h 48))))
                 (i (nl_ht_find_index table b (nl_ht_hash b mode) mode))
                 (ext (if (< i 0) 0
                        (ptr-read-u64 (nl_word_payload (ptr-read-u64 h 96)) (+ 16 (* i 16)))))
                 (delta 1))
            (seq
             (if (= save 0) (setq save init) 0)
             (if (= ext 0) 0
               (if (= (nl_record_slot_word ext 6) (vw-nil))
                   (let* ((d (nl_record_slot_word ext 8)))
                     (if (vw-is fixnum d) (setq delta d) (setq save 0)))
                 (setq save 0)))
             (if (vw-is fixnum save)
                 (if (< (vw-fixnum-sar save) (+ (vw-fixnum-sar tick) (+ 1 (if (= ext 0) 0 (vw-fixnum-sar delta))))) 1 0)
               0))))))
    ;; The private cell of the buffer-local value of the localized symbol word SYM, or 0.
    (defun nl_ec_cell (env sym)
      (if (vw-isnt symbol sym) 0
        (if (/= (logand (ptr-read-u64 (vw-addr symbol sym) 0) 3903) 516) 0
          (if (if (= (ptr-read-u64 env 168) 0)
                  (if (= (ptr-read-u64 (data-addr nl_thread_registry) 0) 0)
                      (/= (ptr-read-u64 (data-addr nl_root_pin_control) 48) 2)
                    0)
                0)
              (let* ((blv (ptr-read-u64 (vw-addr symbol sym) 16)))
                (if (vw-isnt vectorlike-only blv) 0
                  (let* ((cell (extern-call wf_bytecode_w_local_cell env (ptr-read-u64 blv (vw-off vectorlike-only 8)))))
                    (if (if (= cell -1) 1 (if (= cell 0) 1 (vw-isnt symbol cell))) 0
                      (if (/= (logand (ptr-read-u64 (vw-addr symbol cell) 0) 3903) 4) 0 cell)))))
            0))))
    ;; The position undo.c record_point would push before a record starting at BEG, or 0.
    (defun nl_ec_point (env gate out b list beg)
      (if (if (= (nl_ec_consp list) 1) (/= (nl_cons_car_word list) (vw-nil)) 0) 0
        (if (/= (nl_ec_val env gate 13 out) (vw-nil)) 0
          (let* ((ctx (nl_ec_val env gate 14 out)))
            (seq
             (if (= ctx (vw-nil)) (setq ctx (nl_ec_val env gate 15 out)) 0)
             (if (/= (nl_ec_consp ctx) 1) 0
               (if (/= (nl_cons_car_word ctx) b) 0
                 (let* ((p (nl_cons_cdr_word ctx)))
                   (if (if (vw-is fixnum p) (/= p beg) 0) p 0)))))))))
    ;; Whether the head of LIST is an insertion record ending at BEG (a fixnum word).
    (defun nl_ec_adjacent (list beg)
      (if (/= (nl_ec_consp list) 1) 0
        (let* ((head (nl_cons_car_word list)))
          (if (/= (nl_ec_consp head) 1) 0
            (if (vw-isnt fixnum (nl_cons_car_word head)) 0
              (if (= (nl_cons_cdr_word head) beg) head 0))))))
    (defun nl_ec_cons (a d) (extern-call nelisp_cons_construct_w a d 0))
    ;; Store VAL, a fixnum, as the cdr of the cons word W.
    (defun nl_ec_setcdr (w val)
      (seq (wf_dirty_escape) (ptr-write-u64 (vw-addr cons w) 8 val) 0))
    ;; The list LIST with the record of an insertion of [BEG, END) added, BEG and END fixnum
    ;; words.  HEAD is the adjacent record, extended after the change.
    (defun nl_ec_insert_list (list pt head beg end)
      (let* ((l (if (= pt 0) list (nl_ec_cons pt list))))
        (if (/= head 0) l (nl_ec_cons (nl_ec_cons beg end) l))))
    ;; GNU's (MARKER . ADJUSTMENT) records of a deletion of [FROM, TO] in front of LIST,
    ;; in marker table order.  A cons can collect, which clears dead keys of the weak table in
    ;; place: read the pairs again after each one.
    (defun nl_ec_marker_records (table from to list)
      (let* ((pairs (nl_gb_marker_pairs table)))
        (if (<= pairs 1) list
          (let* ((off (+ 8 (shl (sar (ptr-read-u64 pairs 0) 8) 3))) (tail list))
            (seq
             (while (> off 8)
               (seq
                (setq off (- off 16))
                (let* ((now (nl_gb_marker_pairs table))
                       (key (if (<= now 1) (vw-nil) (ptr-read-u64 now off))))
                  (if (= key (vw-nil)) 0
                    (let* ((m (nl_gb_marker_address key))
                           (pos (vw-fixnum-sar (ptr-read-u64 m 24))))
                      (if (if (< pos from) 0 (<= pos to))
                          (let* ((back (- (if (= (nl_word_length (ptr-read-u64 m 8)) 17) to from) pos)))
                            (if (= back 0) 0
                              (setq tail (nl_ec_cons (nl_ec_cons key (vw-fixnum-shl back)) tail))))
                        0))))))
             tail)))))
    ;; 1 when every registered marker position of TABLE is a fixnum (compaction not needed).
    (defun nl_ec_markers_ok (table)
      (if (= table (vw-nil)) 1
        (let* ((pairs (nl_gb_marker_pairs table)))
          (if (= pairs 0) 0
            (if (= pairs 1) 1
              (let* ((off 8) (end (+ 8 (shl (sar (ptr-read-u64 pairs 0) 8) 3))) (ok 1))
                (seq
                 (while (if (= ok 1) (< off end) 0)
                   (let* ((key (ptr-read-u64 pairs off)))
                     (seq
                      (if (= key (vw-nil)) 0
                        (if (vw-isnt fixnum (ptr-read-u64 (nl_gb_marker_address key) 24))
                            (setq ok 0) 0))
                      (setq off (+ off 16)))))
                 ok)))))))
    (defun nl_ec_shift_delete (table from to)
      (if (= table (vw-nil)) 0
        (let* ((pairs (nl_gb_marker_pairs table)))
          (if (<= pairs 1) 0
            (let* ((off 8) (end (+ 8 (shl (sar (ptr-read-u64 pairs 0) 8) 3))))
              (while (< off end)
                (let* ((key (ptr-read-u64 pairs off)))
                  (seq
                   (if (= key (vw-nil)) 0
                     (let* ((m (nl_gb_marker_address key))
                            (pos (vw-fixnum-sar (ptr-read-u64 m 24))))
                       (if (> pos from)
                           (ptr-write-u64 m 24 (vw-fixnum-shl (if (> pos to) (- pos (- to from)) from)))
                         0)))
                   (setq off (+ off 16))))))))))
    ;; The deletion of the 1-based range [S, E) once nothing can decline any more.
    (defun nl_ec_delete (r h s e pt tick)
      (let* ((delta (- e s)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
             (np (if (<= pt s) pt (if (>= pt e) (- pt delta) s))))
        (seq
         (wf_dirty_escape)
         (nl_gb_delete_text r h (- s 1) (- e 1))
         (nl_ec_shift_delete (ptr-read-u64 r 48) s e)
         (if (= ns (vw-nil)) 0
           (let* ((om (vw-fixnum-sar ns)))
             (ptr-write-u64 r 64 (vw-fixnum-shl (if (<= om s) om (if (>= om e) (- om delta) s))))))
         (if (= ne (vw-nil)) 0
           (let* ((om (vw-fixnum-sar ne)))
             (ptr-write-u64 r 72 (vw-fixnum-shl (if (<= om s) om (if (>= om e) (- om delta) s))))))
         (ptr-write-u64 r 40 (vw-t))
         (ptr-write-u64 r 96 (+ tick (nl_gb_modiff delta)))
         (ptr-write-u64 r 104 (if (= np (+ (vw-fixnum-sar (ptr-read-u64 r 112)) 1)) (vw-nil) (vw-fixnum-shl np)))
         0)))
    ;; The position word W, where nil means point of buffer B.
    (defun nl_ec_at (b w)
      (if (if (= w (vw-nil)) (/= b 0) 0)
          (let* ((p (ptr-read-u64 (vw-addr vectorlike-only b) 104)))
            (if (= p (vw-nil)) (+ (ptr-read-u64 (vw-addr vectorlike-only b) 112) 4) p))
        w))
    (defun nl_ec_prim_w (args env)
      (let* ((argc (m5_list_len args 0)))
        (if (if (< argc 5) 1 (> argc 6)) (vw-nil)
          (let* ((b (nl_gb_record (wf_arg_word args 0)))
                 (gate (wf_arg_word args 1))
                 (from (nl_ec_at b (wf_arg_word args 2)))
                 (to (nl_ec_at b (wf_arg_word args 3)))
                 (str (wf_arg_word args 4))
                 (hooked (if (= argc 6) (if (= (wf_arg_word args 5) (vw-nil)) 0 1) 0))
                 (out (alloc-bytes 8 8)))
            (if (if (= b 0) 1
                  (if (/= (nl_val_tag gate) 8) 1
                    (if (vw-isnt fixnum from) 1 (vw-isnt fixnum to)))) (vw-nil)
              (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)))
                (if (= h 0) (vw-nil)
                  (if (= (nl_ec_quiet env gate hooked out b) 0) (vw-nil)
                    (nl_ec_run env gate out b from to str)))))))))
    ;; (nelisp--self-insert-usual N CHAR BUFFER GATE): the usual case of cmds.c
    ;; self-insert-command, change hooks included, up to, not including,
    ;; `post-self-insert-hook': t, or
    ;; nil with no effect at all.  GATE is `emacs-edit--self-insert-gate'.
    ;; A symbol whose value may be stored in place (plain, untrapped).
    (defun nl_si_plain (env sym)
      (if (vw-isnt symbol sym) 0
        (let* ((h (ptr-read-u64 (vw-addr symbol sym) 0)) (kind (logand h 63)))
          (if (if (= kind 4) 1 (= kind 16))
              (if (= (logand (sar h 8) 15) 0) (extern-call nl_sym_direct_env_p env) 0)
            0))))
    ;; CHAR does not expand an abbrev and does not call auto fill.
    (defun nl_si_quiet_char (env sg out c)
      (if (if (= (nl_ec_nil env sg 3 out) 1) 1
            ;; word syntax (?w) never expands
            (let* ((b (nl_buf_current env)))
              (if (= b 0) 0
                (if (= (nl_ss_char_syntax (vw-fixnum-shl c) out b env) 0) (= (ptr-read-u64 out 0) 477) 0))))
          (let* ((fill (nl_ec_val env sg 4 out)))
            (if (= fill (vw-nil)) 1
              (if (= fill 0) 0
                (let* ((table (nl_ec_val env sg 5 out)))
                  (if (= table 0) 0
                    (if (= (nl_fw_owned_tbl table) 0) 0
                      (= (nl_lct_owner_ref table c env) (vw-nil))))))))
        0))
    ;; Point, when `nl_ec_run' will not decline an insertion there; else 0.
    (defun nl_si_point (env gate out b)
      (let* ((r (vw-addr vectorlike-only b))
             (len (vw-fixnum-sar (ptr-read-u64 r 120))) (blen (vw-fixnum-sar (ptr-read-u64 r 112)))
             (pend (ptr-read-u64 r 104)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
             (pt (if (vw-is nil pend) (+ blen 1) (if (vw-is fixnum pend) (vw-fixnum-sar pend) -9)))
             (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
             (hi (if (vw-is nil ne) (+ len 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9))))
        (if (if (/= (ptr-read-u64 r 56) (vw-nil)) 1
              (if (/= (ptr-read-u64 r 80) (vw-nil)) 1
                (if (< pt 1) 1
                  (if (< lo 1) 1
                    (if (> hi (+ len 1)) 1
                      (if (< pt lo) 1 (if (> pt hi) 1 (vw-isnt fixnum (ptr-read-u64 r 96)))))))))
            0
          (let* ((list (nl_ec_val env gate 12 out)))
            (if (= list 0) 0
              (if (= list (ptr-read-u64 (+ (nl_word_payload gate) 8) 0)) pt
                (if (= (nl_ec_cell env (nl_vector_slot_word gate 12)) 0) 0
                  (if (= (nl_ec_modified env gate out b r) 0) 0
                    (if (if (= (nl_ec_nil env gate 17 out) 1) 1 (= (nl_ec_val env gate 17 out) 0)) 0
                      (if (= (nl_ec_memq (nl_ec_val env gate 16 out) b) 0) 0 pt))))))))))
    ;; What simple.el `undo-auto-amalgamate' has to do: 0 decline, 1 only set
    ;; the flag, 2 also drop the boundary of this buffer, 3 also set the cause
    ;; to 0.
    (defun nl_si_amalgamate (env sg gate out b)
      (let* ((cause (nl_ec_val env sg 9 out)))
        (if (= cause 0) 0
          (if (= (nl_ec_consp cause) 0) 1
            (let* ((n (nl_cons_car_word cause)))
              (if (vw-is nil n) 1
                (if (vw-isnt fixnum n) 0
                  (let* ((limit (nl_ec_val env sg 13 out))
                         (this (nl_ec_val env sg 11 out))
                         (last (nl_ec_val env sg 12 out))
                         (bufs (nl_cons_cdr_word cause)))
                    (if (if (vw-isnt fixnum limit) 1 (if (= this 0) 1 (= last 0))) 0
                      (if (if (< (vw-fixnum-sar n) (vw-fixnum-sar limit)) (= this last) 0)
                          (if (= bufs (vw-nil)) 1
                            (if (= (nl_ec_consp bufs) 0) 0
                              (if (if (/= (nl_cons_car_word bufs) b) 1 (/= (nl_cons_cdr_word bufs) (vw-nil))) 0
                                (let* ((list (nl_ec_val env gate 12 out)))
                                  (if (= (nl_ec_consp list) 0) 1
                                    (if (= (nl_cons_car_word list) (vw-nil)) 2 1))))))
                        3))))))))))
    ;; `emacs-font-lock-mark-dirty-region' for buffer B: 1 no work, the :dirty
    ;; interval cons to widen, or 0 when Lisp has to make it.
    (defun nl_si_dirty (env sg out b)
      (let* ((mode (nl_ec_val env sg 6 out))
             (table (nl_ec_val env sg 7 out))
             (h (if (= table 0) 0 (nl_ht_fast_hdr table))))
        (if (if (= mode 0) 1 (= h 0)) 0
          (let* ((test (- -101 (vw-fixnum-sar (ptr-read-u64 h 48))))
                 (i (nl_ht_find_index table b (nl_ht_hash b test) test)))
            (if (< i 0) (if (= mode 3) 1 0)
              (let* ((p (ptr-read-u64 (nl_word_payload (ptr-read-u64 h 96)) (+ 16 (* i 16))))
                     (key (nl_vector_slot_word sg 8))
                     (found 0))
                (seq
                 (while (if (= found 0) (= (nl_ec_consp p) 1) 0)
                   (let* ((rest (nl_cons_cdr_word p)))
                     (if (= (nl_ec_consp rest) 0) (setq p (vw-nil))
                       (if (= (nl_cons_car_word p) key)
                           (setq found (nl_cons_car_word rest))
                         (setq p (nl_cons_cdr_word rest))))))
                 (if (= (nl_ec_consp found) 0) 0
                   (if (vw-is fixnum (nl_cons_car_word found))
                       (if (vw-is fixnum (nl_cons_cdr_word found)) found 0)
                     0)))))))))
    ;; A new string of the one character C (below #x110000, no surrogate).
    (defun nl_si_string (c)
      (let* ((n (if (< c 128) 1 (if (< c 2048) 2 (if (< c 65536) 3 4))))
             (w (nl_string_new 0 n (if (= n 1) 1 0))))
        (if (= w 0) 0
          (let* ((d (ptr-read-u64 (vw-addr string w) 24)))
            (seq
             (if (= n 1) (ptr-write-u8 d 0 c)
               (seq
                (ptr-write-u8 d 0 (logior (if (= n 2) 192 (if (= n 3) 224 240))
                                          (shr c (* 6 (- n 1)))))
                (ptr-write-u8 d (- n 1) (logior 128 (logand c 63)))
                (if (> n 2) (ptr-write-u8 d (- n 2) (logior 128 (logand (shr c 6) 63))) 0)
                (if (> n 3) (ptr-write-u8 d 1 (logior 128 (logand (shr c 12) 63))) 0)
                (ptr-write-u64 (vw-addr string w) 0 1)
                (ptr-write-u64 (vw-addr string w) 8 n)))
             w)))))
    (defun nl_si_prim_w (args env)
      (if (/= (m5_list_len args 0) 4) (vw-nil)
        (let* ((chr (wf_arg_word args 1))
               (b (nl_gb_record (wf_arg_word args 2)))
               (sg (wf_arg_word args 3))
               (out (alloc-bytes 8 8)))
          (if (if (/= (wf_arg_word args 0) (vw-fixnum-literal 1)) 1 (if (= b 0) 1 (/= (nl_val_tag sg) 8))) (vw-nil)
            (let* ((gate (nl_vector_slot_word sg 0))
                   (cw (if (= chr (vw-nil)) (nl_ec_val env sg 1 out) chr))
                   (c (vw-fixnum-sar cw)))
              (if (if (vw-isnt fixnum cw) 1
                    (if (< c 0) 1
                      (if (> c 1114111) 1
                        (if (= (sar c 11) 27) 1
                          (if (/= (nl_val_tag gate) 8) 1
                            (if (= (nl_gb_ok (vw-addr vectorlike-only b)) 0) 1
                              (if (< c 128) 0 (/= (ptr-read-u64 (vw-addr vectorlike-only b) 32) (vw-nil)))))))))
                  (vw-nil)
                (if (if (= (nl_ec_nil env sg 2 out) 1)
                        (if (= (nl_si_quiet_char env sg out c) 1)
                            (= (nl_ec_quiet env gate 2 out b) 1) 0)
                      0)
                    (nl_si_run env sg gate out b chr c (wf_arg_word args 2))
                  (vw-nil))))))))
    ;; The remaining gates, then the effects in GNU's order.  With change hooks
    ;; (`inhibit-modification-hooks' nil) the root frame is taken before the
    ;; first effect: from there on nothing declines.
    (defun nl_si_run (env sg gate out b chr c buffer)
      (let* ((pt (nl_si_point env gate out b))
             (plan (if (= pt 0) 0 (nl_si_amalgamate env sg gate out b)))
             (dirty (if (= plan 0) 0 (nl_si_dirty env sg out b)))
             (hooked (if (= dirty 0) 0 (nl_si_hooks_p env gate out)))
             (mark (if (= hooked 1) (nl_root_mark env) 0))
             (roots (if (= hooked 1)
                        (if (< (nl_vector_length sg) 17) 0 (nl_root_frame env 2))
                      0)))
        (if (if (= dirty 0) 1
              (if (if (= hooked 1) (= roots 0) 0) 1
                (if (= (nl_si_plain env (nl_vector_slot_word sg 10)) 0) 1
                  (if (if (= plan (vw-nil)) (= (nl_si_plain env (nl_vector_slot_word sg 9)) 0) 0) 1
                    (if (= chr (vw-nil)) 0 (= (nl_si_plain env (nl_vector_slot_word sg 1)) 0))))))
            (seq (if (= roots 0) 0 (nl_root_release env mark)) (vw-nil))
          (let* ((str (if (= hooked 1) 0 (nl_si_string c)))
                 (from (vw-fixnum-shl pt)))
            (if (if (= hooked 0) (= str 0) 0) (vw-nil)
              (seq
               (if (= chr (vw-nil)) 0
                 (extern-call nl_sym_set_plain_w env (nl_vector_slot_word sg 1) chr))
               (extern-call nl_sym_set_plain_w env (nl_vector_slot_word sg 10)
                            (ptr-read-u64 (+ (nl_word_payload gate) 8) 0))
               (if (= plan (vw-nil))
                   (extern-call nl_sym_set_plain_w env (nl_vector_slot_word sg 9) 1)
                 0)
               (if (= plan 2)
                   (extern-call wf_bytecode_w_local_set env (nl_vector_slot_word gate 12)
                                (nl_cons_cdr_word (nl_ec_val env gate 12 out)))
                 0)
               (if (= hooked 1)
                   (seq
                    (ptr-write-u64 roots 0 sg)
                    (ptr-write-u64 roots 8 buffer)
                    (let* ((r (nl_si_hooked env out roots c from dirty)))
                      (seq (nl_root_release env mark) r)))
                 (if (/= (nl_ec_run env gate out b from from str) (vw-t)) (vw-nil)
                   (seq (nl_si_mark env sg out b from dirty) (vw-t))))))))))
    ;; 1 when a change hook has to run around the insertion.
    (defun nl_si_hooks_p (env gate out)
      (if (= (nl_ec_nil env gate 8 out) 0) 0
        (if (= (nl_ec_nil env gate 9 out) 0) 1
          (= (nl_ec_nil env gate 10 out) 0))))
    ;; Widen the dirty interval by the character at FROM.
    (defun nl_si_mark (env sg out b from dirty)
      (if (= dirty 1) 0
        (let* ((d (nl_si_dirty env sg out b))
               (end (+ from (vw-fixnum-delta 1))))
          (if (< d 2) 0
            (seq
             (wf_dirty_escape)
             (if (< from (nl_cons_car_word d)) (ptr-write-u64 (vw-addr cons d) 0 from) 0)
             (if (> end (nl_cons_cdr_word d)) (ptr-write-u64 (vw-addr cons d) 8 end) 0))))))
    ;; insdel.c signal_before_change, the insertion, signal_after_change.  ROOTS
    ;; holds the gate 0 and the buffer 8.  The hooks run in the Lisp walkers,
    ;; which bind `inhibit-modification-hooks' and empty a hook that does not
    ;; return.  Point, the buffer and its state are read again afterwards; when
    ;; the native insertion no longer applies, Lisp inserts (gate slot 16).
    ;; 7, or 0 for a signal.
    (defun nl_si_hooked (env out roots c from dirty)
      (let* ((sg (ptr-read-u64 roots 0))
             (rc (if (= (nl_ec_nil env (nl_vector_slot_word sg 0) 9 out) 1) (vw-t)
                   (nl_apply_function_w
                    (nl_vector_slot_word sg 14)
                    (wf_bytecode_w_cons2 from (wf_bytecode_w_cons2 from (vw-nil))) env 0))))
        (if (= rc (vw-exit)) 0
          (let* ((sg (ptr-read-u64 roots 0))
                 (gate (nl_vector_slot_word sg 0))
                 (buffer (ptr-read-u64 roots 8))
                 (b (if (= (nl_buf_current env) buffer) (nl_gb_record buffer) 0))
                 (pt (if (= b 0) 0
                       (if (= (nl_gb_ok (vw-addr vectorlike-only b)) 0) 0
                         (if (if (< c 128) 0 (= (ptr-read-u64 (vw-addr vectorlike-only b) 32) (vw-nil))) 0
                           (if (= (nl_ec_quiet env gate 2 out b) 0) 0
                             (nl_si_point env gate out b))))))
                 (str (if (= pt 0) 0 (nl_si_string c)))
                 (at (vw-fixnum-shl pt)))
            (if (if (= str 0) 0 (= (nl_ec_run env gate out b at at str) (vw-t)))
                (nl_si_hooked_after env out roots at dirty)
              (if (= (nl_apply_function_w (nl_vector_slot_word (ptr-read-u64 roots 0) 16)
                                          (wf_bytecode_w_cons2 (vw-fixnum-shl c) (vw-nil)) env 0)
                     (vw-exit))
                  0 (vw-t)))))))
    (defun nl_si_hooked_after (env out roots at dirty)
      (let* ((sg (ptr-read-u64 roots 0))
             (rc (if (= (nl_ec_nil env (nl_vector_slot_word sg 0) 10 out) 1) (vw-t)
                   (nl_apply_function_w
                    (nl_vector_slot_word sg 15)
                    (wf_bytecode_w_cons2
                     at (wf_bytecode_w_cons2 (+ at (vw-fixnum-delta 1)) (wf_bytecode_w_cons2 1 (vw-nil))))
                    env 0))))
        (if (= rc (vw-exit)) 0
          (let* ((b (nl_gb_record (ptr-read-u64 roots 8))))
            (seq (if (= b 0) 0 (nl_si_mark env (ptr-read-u64 roots 0) out b at dirty))
                 (vw-t))))))
    ;; Overlays, intervals, narrowing and positions; then the undo list.
    (defun nl_ec_run (env gate out b from to str)
      (let* ((r (vw-addr vectorlike-only b))
             (s (vw-fixnum-sar from)) (e (vw-fixnum-sar to))
             (len (vw-fixnum-sar (ptr-read-u64 r 120))) (blen (vw-fixnum-sar (ptr-read-u64 r 112)))
             (pend (ptr-read-u64 r 104)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
             (pt (if (vw-is nil pend) (+ blen 1) (if (vw-is fixnum pend) (vw-fixnum-sar pend) -9)))
             (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
             (hi (if (vw-is nil ne) (+ len 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9))))
        (if (if (/= (ptr-read-u64 r 56) (vw-nil)) 1
              (if (/= (ptr-read-u64 r 80) (vw-nil)) 1
                (if (< pt 1) 1
                  (if (< lo 1) 1
                    (if (> hi (+ len 1)) 1
                      (if (< s lo) 1 (if (> e hi) 1 (if (> s e) 1 (vw-isnt fixnum (ptr-read-u64 r 96)))))))))) (vw-nil)
          ;; A pure insertion only shifts the markers; it does not read them.
          (if (if (= s e) 0 (= (nl_ec_markers_ok (ptr-read-u64 r 48)) 0)) (vw-nil)
            (if (if (= str (vw-nil)) (= s e) 0) (vw-t)
              (let* ((list (nl_ec_val env gate 12 out))
                     (tsym (ptr-read-u64 (+ (nl_word_payload gate) 8) 0))
                     (cell 0))
                (if (= list 0) (vw-nil)
                  (if (= list tsym)
                      (nl_ec_apply env gate b from to str pt 0 0 0 0)
                    (seq
                     (setq cell (nl_ec_cell env (nl_vector_slot_word gate 12)))
                     (if (= cell 0) (vw-nil)
                       (if (= (nl_ec_modified env gate out b r) 0) (vw-nil)
                         (if (if (= (nl_ec_nil env gate 17 out) 1) 1 (= (nl_ec_val env gate 17 out) 0)) (vw-nil)
                           (if (= (nl_ec_memq (nl_ec_val env gate 16 out) b) 0) (vw-nil)
                             (nl_ec_record env gate out b from to str pt cell))))))))))))))
    ;; Allocate the records, then change.
    (defun nl_ec_record (env gate out b from to str pt cell)
      (let* ((r (vw-addr vectorlike b)) (s (vw-fixnum-sar from)) (e (vw-fixnum-sar to))
             (list (ptr-read-u64 (vw-addr vectorlike cell) 16))
             (tail list) (head 0) (end 0))
        (if (= str (vw-nil))
            (let* ((old (nl_gb_substring b (- s 1) (- e 1))))
              (if (= old 0) (vw-nil)
                (let* ((p (nl_ec_point env gate out b list from)))
                  (seq
                   (if (= p 0) 0 (setq tail (nl_ec_cons p tail)))
                   (if (= (ptr-read-u64 r 48) (vw-nil)) 0
                     (setq tail (nl_ec_marker_records (ptr-read-u64 r 48) s e tail)))
                   (setq tail (nl_ec_cons (nl_ec_cons old (if (= pt e) (vw-fixnum-shl (- 0 s)) from)) tail))
                   (nl_ec_apply env gate b from to str pt cell tail 0 0)))))
          (let* ((sv (nl_gb_strw str)))
            (if (vw-isnt string sv) (vw-nil)
              (let* ((n (logand (ptr-read-u64 (vw-addr string sv) 0) 9223372036854775807)))
                (if (if (= s e) (= n 0) 0) (vw-t)
                  (if (= s e)
                      (let* ((p (nl_ec_point env gate out b list from)))
                        (seq
                         (if (= p 0) (setq head (nl_ec_adjacent list from)) 0)
                         (setq end (+ from (vw-fixnum-scale-shl n)))
                         (setq tail (nl_ec_insert_list list p head from end))
                         (nl_ec_apply env gate b from to sv pt cell tail head end)))
                    (let* ((old (nl_gb_substring b (- s 1) (- e 1))))
                      (if (= old 0) (vw-nil)
                        (let* ((p (nl_ec_point env gate out b list to)))
                          (seq
                           (if (= p 0) (setq head (nl_ec_adjacent list to)) 0)
                           (setq end (+ to (vw-fixnum-scale-shl n)))
                           (setq tail (nl_ec_insert_list list p head to end))
                           ;; point-before equal to END of the old text negates it
                           (setq tail (nl_ec_cons (nl_ec_cons old (if (= pt e) (vw-fixnum-shl (- 0 s)) from))
                                                  tail))
                           (nl_ec_apply env gate b from to sv pt cell tail head end)))))))))))))
    ;; The change itself, then the undo list (CELL 0: undo disabled).
    (defun nl_ec_apply (env gate b from to str pt cell tail head end)
      (let* ((r (vw-addr vectorlike b)) (s (vw-fixnum-sar from)) (e (vw-fixnum-sar to))
             (done (if (= str (vw-nil))
                       (if (= (nl_ec_markers_ok (ptr-read-u64 r 48)) 0) (vw-nil)
                         (seq (nl_ec_delete r (nl_gb_ok r) s e pt (ptr-read-u64 r 96)) (vw-t)))
                     (let* ((sv (nl_gb_strw str)))
                       (if (vw-isnt string sv) (vw-nil)
                         (if (= s e)
                             (if (/= s pt) (vw-nil) (nl_ec_insert r sv))
                           (let* ((h (nl_gb_ok r)))
                             (if (= h 0) (vw-nil)
                               (nl_gb_replace_plain r h from to (vw-addr string sv))))))))))
        (seq
         (if (if (= done (vw-t)) (/= cell 0) 0)
             (seq
              (if (= head 0) 0 (nl_ec_setcdr head end))
              (extern-call wf_bytecode_w_local_set env (nl_vector_slot_word gate 12) tail))
           0)
         done)))
    ;; Insert the String word SV at the point of record R: t, or nil with nothing changed.
    (defun nl_ec_insert (r sv)
      (let* ((uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1)))
        (if (/= (ptr-read-u64 (vw-addr string sv) 16) 0) (vw-nil)
          (if (= (nl_gb_grow r (nl_gb_need (vw-addr string sv) uni)) 0) (vw-nil)
            (let* ((h (nl_gb_ok r)) (stk (alloc-bytes 8 8)) (res (alloc-bytes 8 8)))
              (if (= h 0) (vw-nil)
                (seq
                 (ptr-write-u64 stk 0 sv)
                 (if (= (nl_gb_insert_run stk 1 1 res r h (ptr-read-u64 r 72)
                                          (ptr-read-u64 r 96) (ptr-read-u64 r 104))
                        0)
                     (vw-t) (vw-nil)))))))))
    ;; Overwrite the characters at index S.. with those of the string SW (same count) when they
    ;; take the same bytes and the run lies wholly before or wholly after the gap; 3 on success,
    ;; 0 when declined.
    (defun nl_gb_overwrite_w (b s sw0)
      (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)) (sw (nl_gb_strw sw0)))
        (if (= h 0) 0
          (if (vw-isnt string sw) 0
            (let* ((n (logand (ptr-read-u64 (vw-addr string sw) 0) 9223372036854775807))
                   (len (vw-fixnum-sar (ptr-read-u64 r 120)))
                   (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1)))
              (if (< s 0) 0
                (if (> (+ s n) len) 0
                  (let* ((d (ptr-read-u64 h 24)) (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
                         (gapb (- (logand (ptr-read-u64 h 0) 9223372036854775807) (vw-fixnum-sar (ptr-read-u64 r 152))))
                         (sb (nl_gb_c2b r d s)) (eb (nl_gb_c2b r d (+ s n)))
                         (nb (nl_gb_need (vw-addr string sw) uni)))
                    (if (/= nb (- eb sb)) 0
                      (if (if (<= eb gb) 0 (< sb gb)) 0
                        (if (< (nl_gb_put d (if (<= eb gb) sb (+ sb gapb)) (vw-addr string sw) uni) 0) 0
                          (seq (if (= uni 1) 0 (if (= (nl_gb_wide_p (vw-addr string sw)) 1) (ptr-write-u64 r 136 (vw-t)) 0)) (vw-nil)))))))))))))
    ;; Weak sweeps unlink dead keys but leave the allocation.  Return one
    ;; for an empty table and zero for a sparse table that needs Lisp compaction.
    (defun nl_gb_marker_pairs (table)
      (let* ((meta (nl_ht_raw_meta table)))
        (if (= meta 0) 0
          (let* ((count (vw-fixnum-sar (nl_vector_slot_word meta 1)))
                 (capacity (vw-fixnum-sar (nl_vector_slot_word meta 3))))
            (if (= count 0) 1
              (if (and (> capacity 64) (> capacity (* 8 count))) 0
                (nl_word_payload (nl_vector_slot_word meta 11))))))))
    ;; A live key is a registered marker; weak GC and remhash clear dead
    ;; keys.  Neither edit loop allocates or calls back into Lisp.
    (defun nl_gb_marker_address (key)
      (if (vw-is vectorlike key) (vw-addr vectorlike key) (nl_word_payload key)))
    ;; Keep the Lisp undo path if any marker can be affected.  A marker
    ;; exactly at START can need an undo adjustment despite staying put.
    (defun nl_gb_delete_markers_clear (table start)
      (let* ((pairs (nl_gb_marker_pairs table)))
        ;; 1 means an empty table: nothing stands in the way.
        (if (<= pairs 1) pairs
          (let* ((off 8)
                 (end (+ 8 (shl (sar (ptr-read-u64 pairs 0) 8) 3)))
                 (clear 1))
            (seq
             (while (and (= clear 1) (< off end))
               (let* ((key (ptr-read-u64 pairs off)))
                 (seq
                  (if (= key (vw-nil)) 0
                    (if (>= (ptr-read-u64 (nl_gb_marker_address key) 24) start)
                        (setq clear 0) 0))
                  (setq off (+ off 16)))))
             clear)))))
    ;; Only equality uses the insertion-type tag: a registered marker has
    ;; type nelisp-marker (13 bytes) or nelisp-marker-ins (17 bytes).
    (defun nl_gb_shift_insert_markers (pairs at delta)
      (let* ((off 8)
             (end (+ 8 (shl (sar (ptr-read-u64 pairs 0) 8) 3))))
        (while (< off end)
          (let* ((key (ptr-read-u64 pairs off)))
            (seq
             (if (= key (vw-nil)) 0
               (let* ((m (nl_gb_marker_address key))
                      (pos (ptr-read-u64 m 24)))
                 (if (or (> pos at)
                         (and (= pos at) (= (nl_word_length (ptr-read-u64 m 8)) 17)))
                     (ptr-write-u64 m 24 (+ pos delta)) 0)))
             (setq off (+ off 16)))))))
    ;; Text-property tree changes of the native edits (node layout as at `nl_tp_find_run').
    ;; Every function checks a whole path before the first write; stores go through
    ;; `nl_tp_vset'.  Depth is bounded by 64.
    (defun nl_gb_tp_node_ok (n)
      (if (/= (nl_tp_vec_len n) 6) 0
        (if (vw-isnt fixnum (nl_tp_slot n 2)) 0
          (if (vw-isnt fixnum (nl_tp_slot n 4)) 0
            (if (vw-isnt fixnum (nl_tp_slot n 5)) 0
              (if (< (nl_tp_left_total (nl_tp_slot n 0)) 0) 0
                (if (< (nl_tp_left_total (nl_tp_slot n 1)) 0) 0 1)))))))
    ;; The nodes along the CHILD slot chain of N, which a join walks.
    (defun nl_gb_tp_spine_ok (n child depth)
      (if (= n (vw-nil)) 1
        (if (> depth 64) 0
          (if (= (nl_gb_tp_node_ok n) 0) 0
            (nl_gb_tp_spine_ok (nl_tp_slot n child) child (+ depth 1))))))
    ;; How [K, K+CNT) of the tree N can be deleted: 1 inside one longer interval, 2 as one
    ;; whole interval, 0 otherwise.
    (defun nl_gb_tp_del_kind (n k cnt depth)
      (if (> depth 64) 0
        (if (= (nl_gb_tp_node_ok n) 0) 0
          (let* ((lt (nl_tp_left_total (nl_tp_slot n 0))) (len (vw-fixnum-sar (nl_tp_slot n 2))))
            (if (< k lt) (nl_gb_tp_del_kind (nl_tp_slot n 0) k cnt (+ depth 1))
              (if (>= k (+ lt len))
                  (nl_gb_tp_del_kind (nl_tp_slot n 1) (- (- k lt) len) cnt (+ depth 1))
                (if (< cnt len) (if (<= (+ (- k lt) cnt) len) 1 0)
                  (if (if (= cnt len) (= k lt) 0)
                      (if (= (nl_gb_tp_spine_ok (nl_tp_slot n 0) 1 depth) 0) 0
                        (if (= (nl_gb_tp_spine_ok (nl_tp_slot n 1) 0 depth) 0) 0 2))
                    0))))))))
    ;; The whole tree may not become empty; the Lisp path clears the slot.
    (defun nl_gb_tp_del_ok (root s cnt len)
      (if (= root (vw-nil)) 1
        (if (/= (nl_tp_vec_len root) 6) 0
          (if (/= (nl_tp_left_total root) len) 0
            (if (>= cnt len) 0 (nl_gb_tp_del_kind root s cnt 0))))))
    ;; `nelisp--tp-join' of the adjacent trees A and B.
    (defun nl_gb_tp_join (a b)
      (if (= a (vw-nil)) b
        (if (= b (vw-nil)) a
          (if (> (nl_tp_slot a 5) (nl_tp_slot b 5))
              (seq (nl_tp_vset a 1 (nl_gb_tp_join (nl_tp_slot a 1) b)) (nl_tp_fix a) a)
            (seq (nl_tp_vset b 0 (nl_gb_tp_join a (nl_tp_slot b 0))) (nl_tp_fix b) b)))))
    ;; Delete [K, K+CNT) as `nl_gb_tp_del_kind' allowed: shrink the interval, or remove the
    ;; whole one as `nelisp--tp-remove-node' does.  Return the new subtree.
    (defun nl_gb_tp_del (n k cnt)
      (let* ((l (nl_tp_slot n 0)) (lt (nl_tp_left_total l)) (len (vw-fixnum-sar (nl_tp_slot n 2))))
        (if (< k lt)
            (seq (nl_tp_vset n 0 (nl_gb_tp_del l k cnt)) (nl_tp_fix n) n)
          (if (>= k (+ lt len))
              (seq (nl_tp_vset n 1 (nl_gb_tp_del (nl_tp_slot n 1) (- (- k lt) len) cnt))
                   (nl_tp_fix n) n)
            (if (< cnt len)
                (seq (nl_tp_vset n 2 (vw-fixnum-shl (- len cnt))) (nl_tp_fix n) n)
              (nl_gb_tp_join l (nl_tp_slot n 1)))))))
    ;; May a node go in at offset K of the tree N?  K must be an interval boundary.
    (defun nl_gb_tp_attach_ok (n k depth)
      (if (= n (vw-nil)) 1
        (if (> depth 64) 0
          (if (= (nl_gb_tp_node_ok n) 0) 0
            (let* ((lt (nl_tp_left_total (nl_tp_slot n 0))) (end (+ lt (vw-fixnum-sar (nl_tp_slot n 2)))))
              (if (<= k lt) (nl_gb_tp_attach_ok (nl_tp_slot n 0) k (+ depth 1))
                (if (>= k end) (nl_gb_tp_attach_ok (nl_tp_slot n 1) (- k end) (+ depth 1))
                  0)))))))
    ;; Attach the single node M at the boundary K: a treap insertion that rotates M up while
    ;; its priority beats its parent's, as `nelisp--tp-attach-reference' does.
    (defun nl_gb_tp_attach (n k m)
      (if (= n (vw-nil)) m
        (let* ((l (nl_tp_slot n 0)) (lt (nl_tp_left_total l)) (end (+ lt (vw-fixnum-sar (nl_tp_slot n 2)))))
          (if (<= k lt)
              (let* ((c (nl_gb_tp_attach l k m)))
                (seq
                 (nl_tp_vset n 0 c)
                 (if (if (= c m) (> (nl_tp_slot m 5) (nl_tp_slot n 5)) 0)
                     (seq (nl_tp_vset n 0 (nl_tp_slot m 1)) (nl_tp_fix n)
                          (nl_tp_vset m 1 n) (nl_tp_fix m) m)
                   (seq (nl_tp_fix n) n))))
            (let* ((c (nl_gb_tp_attach (nl_tp_slot n 1) (- k end) m)))
              (seq
               (nl_tp_vset n 1 c)
               (if (if (= c m) (> (nl_tp_slot m 5) (nl_tp_slot n 5)) 0)
                   (seq (nl_tp_vset n 1 (nl_tp_slot m 0)) (nl_tp_fix n)
                        (nl_tp_vset m 0 n) (nl_tp_fix m) m)
                 (seq (nl_tp_fix n) n))))))))
    ;; Store ROOT as the tree of the buffer record R.
    (defun nl_gb_tp_set_root (r root)
      (if (= (ptr-read-u64 r 80) root) 0
        (seq (wf_dirty_fx_vector_header (ptr-read-u64 r 0))
             (ptr-write-u64 r 80 (nl_word_canon root)))))
    ;; (nelisp--gb-delete-interval BUFFER N): `delete-char' for a BUFFER with a tree, for a
    ;; caller that knows it has no indirect buffers.  t when done; nil with nothing changed
    ;; when the range needs more than one interval shrunk or removed, or the leaf declines.
    (defun nl_gb_delete_interval_prim_w (args env)
      (if (/= (m5_list_len args 0) 2) (vw-nil)
        (let* ((b (nl_gb_record (wf_arg_word args 0))))
          (if (= b 0) (vw-nil)
            (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)))
              (if (= h 0) (vw-nil)
                (nl_gb_delete_interval r h (wf_arg_word args 1))))))))
    (defun nl_gb_delete_interval (r h x)
      (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))) (len (vw-fixnum-sar (ptr-read-u64 r 120)))
             (pend (ptr-read-u64 r 104)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
             (tick (ptr-read-u64 r 96))
             (pt (if (vw-is nil pend) (+ blen 1) (if (vw-is fixnum pend) (vw-fixnum-sar pend) -9)))
             (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
             (hi (if (vw-is nil ne) (+ len 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9))))
        (if (if (/= (ptr-read-u64 r 56) (vw-nil)) 1
              (if (vw-isnt fixnum x) 1 (vw-isnt fixnum tick))) (vw-nil)
          (if (if (< pt 1) 1 (if (< lo 1) 1 (if (> hi (+ len 1)) 1 (if (> pt hi) 1 (< pt lo))))) (vw-nil)
            (let* ((pos (+ pt (vw-fixnum-sar x))))
              (if (if (< pos lo) 1 (> pos hi)) (vw-nil)
                (let* ((res (alloc-bytes 8 8)))
                  (if (/= (nl_gb_delete_core res r h blen len pt (if (< pt pos) pt pos) (if (< pt pos) pos pt) tick) 0)
                      (vw-nil)
                    (vw-t)))))))))
    ;; (nelisp--gb-insert-node BUFFER NODE STRING): the plain native insertion of STRING at
    ;; point of a BUFFER with a tree, NODE (made by the caller, no plist) becoming its interval.
    ;; t when done; nil with nothing changed when point is inside an interval or any other
    ;; condition of the leaf fails.
    (defun nl_gb_insert_node_prim_w (args env)
      (if (/= (m5_list_len args 0) 3) (vw-nil)
        (let* ((b (nl_gb_record (wf_arg_word args 0))))
          (if (= b 0) (vw-nil)
            (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)) (m (wf_arg_word args 1)))
              (if (= h 0) (vw-nil)
                (nl_gb_insert_node r h m (wf_arg_word args 2)))))))) 
    (defun nl_gb_insert_node (r h m s0)
      (let* ((s (nl_gb_strw s0)) (root (ptr-read-u64 r 80))
             (ne (ptr-read-u64 r 72)) (tick (ptr-read-u64 r 96)) (pend (ptr-read-u64 r 104))
             (len (vw-fixnum-sar (ptr-read-u64 r 120))))
        (if (vw-isnt string s) (vw-nil)
          (let* ((n (logand (ptr-read-u64 (vw-addr string s) 0) 9223372036854775807))
                 (p (if (= pend (vw-nil)) (vw-fixnum-sar (ptr-read-u64 r 112)) (- (vw-fixnum-sar pend) 1))))
            (if (if (/= (ptr-read-u64 r 56) (vw-nil)) 1
                  (if (vw-isnt fixnum tick) 1 (if (vw-is nil ne) 0 (vw-isnt fixnum ne)))) (vw-nil)
              (if (if (= n 0) 1 (if (< p 0) 1 (> p len))) (vw-nil)
                (if (= (nl_gb_tp_node_ok m) 0) (vw-nil)
                  (if (if (/= (nl_tp_slot m 0) (vw-nil)) 1
                        (if (/= (nl_tp_slot m 1) (vw-nil)) 1
                          (if (/= (nl_tp_slot m 3) (vw-nil)) 1 (/= (vw-fixnum-sar (nl_tp_slot m 2)) n)))) (vw-nil)
                    (if (if (/= (nl_tp_vec_len root) 6) 1 (/= (nl_tp_left_total root) len)) (vw-nil)
                      (if (= (nl_gb_tp_attach_ok root p 0) 0) (vw-nil)
                        (let* ((stk (alloc-bytes 8 8)) (res (alloc-bytes 8 8)))
                          (seq
                           (ptr-write-u64 stk 0 s)
                           (if (/= (nl_gb_insert_run stk 1 1 res r h ne tick pend) 0) (vw-nil)
                             (seq (nl_gb_tp_set_root r (nl_gb_tp_attach root p m)) (vw-t)))))))))))))))
    ;; What a change of N characters adds to the tick word: insdel.c modiff_incr,
    ;; elogb (N) + 1, shifted as a fixnum.  Nothing for no characters.
    (defun nl_gb_modiff (n)
      (let* ((v n) (inc 0))
        (seq
         (while (> v 0) (seq (setq inc (+ inc (vw-fixnum-delta 1))) (setq v (sar v 1))))
         inc)))
    ;; 1 when the word W is an ASCII character.
    (defun nl_gb_ascii_char_p (w)
      (if (vw-is fixnum w) (if (>= (vw-fixnum-sar w) 0) (if (< (vw-fixnum-sar w) 128) 1 0) 0) 0))
    ;; Plain string and ASCII character insert: overlays, intervals, and gap growth use Lisp.
    (defun nl_gb_insert_leaf (stk sp argc resw r h)
      (let* ((ne (ptr-read-u64 r 72)) (tick (ptr-read-u64 r 96))
             (pend (ptr-read-u64 r 104)))
        (if (= argc 0) (seq (ptr-write-u64 resw 0 (vw-nil)) 0)
          (if (or (/= (ptr-read-u64 r 56) (vw-nil)) (/= (ptr-read-u64 r 80) (vw-nil))
                  (vw-isnt fixnum tick) (and (vw-isnt nil ne) (vw-isnt fixnum ne))) -3
            (nl_gb_insert_run stk sp argc resw r h ne tick pend)))))
    (defun nl_gb_insert_run (stk sp argc resw r h ne tick pend)
      (let* ((i 0) (ok 1) (total 0) (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1)))
        (seq
         (while (if (= ok 1) (< i argc) 0)
           (let* ((w0 (heap-read-u64 (+ stk (* (+ (- sp argc) i) 8)) 0))
                  (w (nl_gb_strw w0)))
             (seq
              (if (/= w w0) (ptr-write-u64 (+ stk (* (+ (- sp argc) i) 8)) 0 w) 0)
              ;; An ASCII character is one byte in either representation.
              (if (= (nl_gb_ascii_char_p w) 1)
                  (seq (setq total (+ total 1)) (setq i (+ i 1)))
                (if (vw-isnt string w) (setq ok 0)
                  (let* ((h2 (vw-addr string w)))
                    (if (/= (ptr-read-u64 h2 16) 0) (setq ok 0)
                      (seq (setq total (+ total (nl_gb_need h2 uni)))
                           (setq i (+ i 1))))))))))
         (if (= ok 0) -3
           (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120))) (zb (vw-fixnum-sar (ptr-read-u64 r 152)))
                  (cap (logand (ptr-read-u64 h 0) 9223372036854775807))
                  ;; Strings are canonical now. Nothing allocates while PAIRS is live.
                  (table (ptr-read-u64 r 48))
                  (pairs (if (= table (vw-nil)) -1 (nl_gb_marker_pairs table))))
             (if (or (= pairs 0) (< (- cap zb) total)) -3
               (if (if (vw-is nil pend) 0 (if (vw-isnt fixnum pend) 1 (if (< (vw-fixnum-sar pend) 1) 1 (if (> (vw-fixnum-sar pend) (+ len 1)) 1 0)))) -3
                 (seq
                  (if (vw-is nil pend) 0
                    (seq (nl_gb_move r h (- (vw-fixnum-sar pend) 1))
                         (ptr-write-u64 r 104 (vw-nil))))
                  (let* ((d (ptr-read-u64 h 24)) (p (vw-fixnum-sar (ptr-read-u64 r 144)))
                         (blen (vw-fixnum-sar (ptr-read-u64 r 112)))
                         (k 0) (kc 0) (j 0) (bad 0) (wd 0) (mt 0))
                    (seq
                     (while (if (= bad 0) (< j argc) 0)
                       (let* ((w (heap-read-u64 (+ stk (* (+ (- sp argc) j) 8)) 0))
                              (char (nl_gb_ascii_char_p w))
                              (n (if (= char 1)
                                     (seq (ptr-write-u8 d (+ p k) (vw-fixnum-sar w)) 1)
                                   (nl_gb_put d (+ p k) (vw-addr string w) uni))))
                         (if (< n 0) (setq bad 1)
                           (seq (setq k (+ k n))
                                (let* ((nc (if (= char 1) 1
                                             (logand (ptr-read-u64 (vw-addr string w) 0) 9223372036854775807))))
                                  (seq (setq kc (+ kc nc)) (setq mt (+ mt (nl_gb_modiff nc)))))
                                (setq j (+ j 1))
                                (if (if (= uni 1) 1 (= char 1)) 0
                                  (if (= (nl_gb_wide_p (vw-addr string w)) 1) (setq wd 1) 0))))))
                     (if (= bad 1) -3
                       (seq (wf_dirty_escape)
                            (if (= wd 1) (ptr-write-u64 r 136 (vw-t)) 0)
                            (if (> pairs 0)
                                (if (= pairs 1)
                                    (ptr-write-u64 r 48 (vw-nil))
                                  (if (= kc 0) 0
                                    (nl_gb_shift_insert_markers pairs (+ (vw-fixnum-scale-shl blen) (vw-fixnum-literal 1)) (vw-fixnum-scale-shl kc))))
                              0)
                            (nl_gb_cache_ins r blen kc k)
                            (ptr-write-u64 r 112 (vw-fixnum-shl (+ blen kc)))
                            (ptr-write-u64 r 120 (vw-fixnum-shl (+ len kc)))
                            (ptr-write-u64 r 144 (vw-fixnum-shl (+ p k)))
                            (ptr-write-u64 r 152 (vw-fixnum-shl (+ zb k)))
                            (if (= ne (vw-nil)) 0 (ptr-write-u64 r 72 (+ ne (vw-fixnum-scale-shl kc))))
                            (ptr-write-u64 r 40 (vw-t))
                            (ptr-write-u64 r 96 (+ tick mt))
                            (ptr-write-u64 resw 0 (vw-nil))
                            0))))))))))))
    ;; Line start and line end positions (the bodies of ids 54, 55) for the forward-line loops.
    (defun nl_gb_bol (r d pos lo)
      (if (<= pos lo) lo
        (let* ((j (nl_gb_rfind r d (- pos 2) (- lo 1) 10)))
          (if (>= j 0) (+ j 2) lo))))
    (defun nl_gb_eol (r d cur hi)
      (if (>= cur hi) hi
        (let* ((j (nl_gb_ffind r d (- cur 1) (- hi 1) 10)))
          (if (>= j 0) (+ j 1) hi))))
    ;; forward-line (id 64, GNU Fforward_line / scan_newline_from_point): the point moves N lines
    ;; (nil is 1) clamped to the accessible portion; the value is the shortage, a final line
    ;; without a newline counting as one line moved.  N a fixnum or nil.
    (defun nl_gb_forward_line (stk sp argc resw r)
      (let* ((h (nl_gb_ok r)))
        (if (= h 0) -3
          (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))) (len (vw-fixnum-sar (ptr-read-u64 r 120)))
                 (pend (ptr-read-u64 r 104)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
                 (pt (if (vw-is nil pend) (+ blen 1) (if (vw-is fixnum pend) (vw-fixnum-sar pend) -9)))
                 (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
                 (hi (if (vw-is nil ne) (+ len 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9)))
                 (a (if (= argc 1) (heap-read-u64 (+ stk (* (- sp 1) 8)) 0) (vw-nil))))
            (if (< pt 1) -3
              (if (< lo 1) -3
                (if (> hi (+ len 1)) -3
                  (if (< hi lo) -3
                    (if (> pt hi) -3
                      (if (< pt lo) -3
                        (if (if (> argc 1) 1 (if (vw-is nil a) 0 (if (vw-is fixnum a) 0 1))) -3
                          (let* ((n (if (vw-is nil a) 1 (vw-fixnum-sar a))) (d (ptr-read-u64 h 24))
                                 (cur pt) (rem n) (ran 0) (stall 0))
                            (seq
                             (if (= n 0)
                                 (seq (setq cur (nl_gb_bol r d pt lo)) (setq rem 0))
                               (if (> n 0)
                                   (seq
                                    (while (if (> rem 0) (= ran 0) 0)
                                      (if (>= cur hi) (setq ran 1)
                                        (let* ((nl (nl_gb_eol r d cur hi)))
                                          (if (< nl hi)
                                              (seq (setq cur (+ nl 1)) (setq rem (- rem 1)))
                                            (seq (setq cur hi) (setq ran 1))))))
                                    ;; GNU: a short count is one less when the point moved to the end
                                    ;; of a nonempty accessible portion that ends in a non-newline
                                    (if (> rem 0)
                                        (if (> hi lo)
                                            (if (/= cur pt)
                                                (if (/= (nl_gb_at r d (- cur 2)) 10)
                                                    (setq rem (- rem 1)) 0)
                                              0)
                                          0)
                                      0))
                                 (seq
                                  (setq cur (nl_gb_bol r d pt lo))
                                  (setq rem (- 0 n))
                                  (while (if (> rem 0) (= stall 0) 0)
                                    (let* ((prev (if (<= cur lo) lo (nl_gb_bol r d (- cur 1) lo))))
                                      (if (= prev cur) (setq stall 1)
                                        (seq (setq cur prev) (setq rem (- rem 1))))))
                                  (setq rem (- 0 rem)))))
                             (wf_dirty_escape)
                             (ptr-write-u64 r 104 (if (= cur (+ blen 1)) (vw-nil) (vw-fixnum-shl cur)))
                             (ptr-write-u64 resw 0 (vw-fixnum-shl rem))
                             0)))))))))))))
    ;; The hot readers of the text with every state word read once: 50 char-after, 51 char-before,
    ;; 52 following-char, 53 preceding-char, 54/59 line-beginning-position/pos-bol, 55/60
    ;; line-end-position/pos-eol, 56 bolp, 57 eolp.  0 with RESW written, -3 declined.  They
    ;; allocate nothing.
    (defun nl_gb_fast (id stk sp argc resw r)
      (let* ((h (nl_gb_ok r)))
        (if (= h 0) -3
          (let* ((a (if (= argc 1) (heap-read-u64 (+ stk (* (- sp 1) 8)) 0) (vw-nil))))
            (if (if (<= id 51) (if (= argc 1) (if (vw-is fixnum a) 1 0) 0) 0)
                (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120)))
                       (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
                       (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
                       (hi (if (vw-is nil ne) (+ len 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9)))
                       (d (ptr-read-u64 h 24)) (pos (vw-fixnum-sar a)))
                  (if (< lo 1) -3
                    (if (> hi (+ len 1)) -3
                      (if (< hi lo) -3
                        (seq
                         (ptr-write-u64
                          resw 0
                          (if (= id 50)
                              (if (>= pos lo)
                                  (if (< pos hi) (vw-fixnum-shl (nl_gb_at r d (- pos 1))) (vw-nil))
                                (vw-nil))
                            (if (> pos lo)
                                (if (<= pos hi) (vw-fixnum-shl (nl_gb_at r d (- pos 2))) (vw-nil))
                              (vw-nil))))
                         0))))))
              (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))) (len (vw-fixnum-sar (ptr-read-u64 r 120)))
                     (pend (ptr-read-u64 r 104)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
                     (pt (if (vw-is nil pend) (+ blen 1) (if (vw-is fixnum pend) (vw-fixnum-sar pend) -9)))
                     (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
                     (hi (if (vw-is nil ne) (+ len 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9))))
                (if (< pt 1) -3
                  (if (< lo 1) -3
                    (if (> hi (+ len 1)) -3
                      (if (< hi lo) -3
                        (if (> pt hi) -3
                          (if (< pt lo) -3
                            (if (if (> argc 1) 1
                                  (if (<= id 51) (if (vw-is nil a) 0 (if (vw-is fixnum a) 0 1))
                                    (if (if (= id 54) 1 (if (= id 55) 1 (if (= id 59) 1 (if (= id 60) 1 0))))
                                        (if (vw-is nil a) 0 (if (= a (vw-fixnum-literal 1)) 0 1))
                                      argc)))
                                -3
                              (let* ((d (ptr-read-u64 h 24)))
                                (if (<= id 51)
                                    (let* ((pos (if (vw-is nil a) pt (vw-fixnum-sar a))))
                                      (seq
                                       (ptr-write-u64 resw 0
                                                      (if (= id 50)
                                                          (if (>= pos lo) (if (< pos hi) (vw-fixnum-shl (nl_gb_at r d (- pos 1))) (vw-nil)) (vw-nil))
                                                        (if (> pos lo) (if (<= pos hi) (vw-fixnum-shl (nl_gb_at r d (- pos 2))) (vw-nil)) (vw-nil))))
                                       0))
                                  (if (<= id 53)
                                      (seq
                                       (ptr-write-u64 resw 0
                                                      (if (= id 52)
                                                          (if (>= pt lo) (if (< pt hi) (vw-fixnum-shl (nl_gb_at r d (- pt 1))) 1) 1)
                                                        (if (> pt lo) (if (<= pt hi) (vw-fixnum-shl (nl_gb_at r d (- pt 2))) 1) 1)))
                                       0)
                                    (if (= id 56)
                                        (seq (ptr-write-u64 resw 0 (if (<= pt lo) (vw-t) (if (= (nl_gb_at r d (- pt 2)) 10) (vw-t) (vw-nil)))) 0)
                                      (if (= id 57)
                                          (seq (ptr-write-u64 resw 0 (if (>= pt hi) (vw-t) (if (= (nl_gb_at r d (- pt 1)) 10) (vw-t) (vw-nil)))) 0)
                                        (if (if (= id 54) 1 (= id 59))
                                            (seq (ptr-write-u64 resw 0 (vw-fixnum-shl (nl_gb_bol r d pt lo))) 0)
                                          (seq (ptr-write-u64 resw 0 (vw-fixnum-shl (nl_gb_eol r d pt hi))) 0)))))))))))))))))))
    (defun nl_gb_leaf_run (id stk sp argc resw b)
      (if (= id 64) (nl_gb_forward_line stk sp argc resw (vw-addr vectorlike-only b))
      (if (if (<= id 57) 1 (if (= id 59) 1 (= id 60))) (nl_gb_fast id stk sp argc resw (vw-addr vectorlike-only b))
      (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)))
        (if (= h 0) -3
          (if (= id 58) (nl_gb_insert_leaf stk sp argc resw r h)
          (if (= id 65) (nl_gb_insert_char stk sp argc resw r h)
            (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))) (len (vw-fixnum-sar (ptr-read-u64 r 120)))
                   (pend (ptr-read-u64 r 104)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
                   (pt (if (vw-is nil pend) (+ blen 1) (if (vw-is fixnum pend) (vw-fixnum-sar pend) -9)))
                   (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
                   (hi (if (vw-is nil ne) (+ len 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9))))
              (if (< pt 1) -3
                (if (< lo 1) -3
                  (if (> hi (+ len 1)) -3
                    (if (< hi lo) -3
                      (if (> pt hi) -3
                        (if (< pt lo) -3
                          (if (= id 61) (nl_gb_delete_run stk sp argc resw r h blen len pt lo hi)
                            (if (= id 66) (nl_gb_delete_char stk sp argc resw r h blen len pt lo hi)
                              -3))))))))))))))))
    ;; The deletion itself (GNU del_range_2) of the 1-based range [S, E) inside the accessible
    ;; portion of a buffer without affected markers, overlays or properties: the gap moves to its end and
    ;; grows over it; the point and the narrowing follow `nelisp-delete-region'.  TICK is the
    ;; record's fixnum tick word.  An empty range changes nothing (GNU del_range_1).
    (defun nl_gb_delete_core (resw r h blen len pt s e tick)
      (let* ((table (ptr-read-u64 r 48)))
        (if (and (/= table (vw-nil)) (= (nl_gb_delete_markers_clear table (vw-fixnum-shl s)) 0))
            -3
          (if (= s e)
              (seq (ptr-write-u64 resw 0 (vw-nil)) 0)
            (let* ((root (ptr-read-u64 r 80)) (start (- s 1)) (delta (- e s)))
              (if (and (/= root (vw-nil)) (= (nl_gb_tp_del_ok root start delta len) 0))
                  -3
                (let* ((ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
                       (np (if (<= pt s) pt (if (>= pt e) (- pt delta) s))))
                  (seq
                   (wf_dirty_escape)
                   (nl_gb_delete_text r h start (- e 1))
                   (if (= root (vw-nil)) 0
                     (nl_gb_tp_set_root r (nl_gb_tp_del root start delta)))
                   (if (= ns (vw-nil)) 0
                     (let* ((om (vw-fixnum-sar ns)))
                       (ptr-write-u64 r 64 (vw-fixnum-shl (if (<= om s) om (if (>= om e) (- om delta) s))))))
                   (if (= ne (vw-nil)) 0
                     (let* ((om (vw-fixnum-sar ne)))
                       (ptr-write-u64 r 72 (vw-fixnum-shl (if (<= om s) om (if (>= om e) (- om delta) s))))))
                   (ptr-write-u64 r 40 (vw-t))
                   (ptr-write-u64 r 96 (+ tick (nl_gb_modiff delta)))
                   (ptr-write-u64 r 104 (if (= np s) (vw-nil) (vw-fixnum-shl np)))
                   (ptr-write-u64 resw 0 (vw-nil))
                   0))))))))
    ;; Delete the characters at indexes [S, E) of the valid store H of record R: the gap moves to
    ;; E and grows over the range; the cache follows the text.
    (defun nl_gb_delete_text (r h s e)
      (let* ((d (ptr-read-u64 h 24)) (sb (nl_gb_c2b r d s)))
        (seq
         (nl_gb_move r h e)
         (let* ((eb (vw-fixnum-sar (ptr-read-u64 r 144))) (cc (vw-fixnum-sar (ptr-read-u64 r 160))))
           (seq
            (if (>= cc e)
                (seq (ptr-write-u64 r 160 (- (ptr-read-u64 r 160) (vw-fixnum-scale-shl (- e s))))
                     (ptr-write-u64 r 168 (- (ptr-read-u64 r 168) (vw-fixnum-scale-shl (- eb sb)))))
              (if (> cc s) (nl_gb_cache r s sb) 0))
            (ptr-write-u64 r 112 (vw-fixnum-shl s))
            (ptr-write-u64 r 144 (vw-fixnum-shl sb))
            (ptr-write-u64 r 120 (- (ptr-read-u64 r 120) (vw-fixnum-scale-shl (- e s))))
            (ptr-write-u64 r 152 (- (ptr-read-u64 r 152) (vw-fixnum-scale-shl (- eb sb))))
            0)))))
    ;; delete-region (id 61): two fixnum positions inside the accessible portion.
    (defun nl_gb_delete_run (stk sp argc resw r h blen len pt lo hi)
      (if (/= argc 2) -3
        (if (/= (ptr-read-u64 r 56) (vw-nil)) -3
          (if (/= (ptr-read-u64 r 80) (vw-nil)) -3
            (let* ((x (heap-read-u64 (+ stk (* (- sp 2) 8)) 0)) (y (heap-read-u64 (+ stk (* (- sp 1) 8)) 0))
                   (tick (ptr-read-u64 r 96)))
              (if (vw-isnt fixnum x) -3
                (if (vw-isnt fixnum y) -3
                  (if (vw-isnt fixnum tick) -3
                    (let* ((sx (vw-fixnum-sar x)) (sy (vw-fixnum-sar y))
                           (s (if (< sx sy) sx sy)) (e (if (< sx sy) sy sx)))
                      (if (< s lo) -3
                        (if (> e hi) -3
                          (nl_gb_delete_core resw r h blen len pt s e tick))))))))))))
    ;; delete-char (id 66): N characters after the point (before it when negative) inside the
    ;; accessible portion; a second argument (KILLFLAG) is ignored as the reference ignores it.
    (defun nl_gb_delete_char (stk sp argc resw r h blen len pt lo hi)
      (if (if (< argc 1) 1 (> argc 2)) -3
        (if (/= (ptr-read-u64 r 56) (vw-nil)) -3
          (if (/= (ptr-read-u64 r 80) (vw-nil)) -3
            (let* ((x (heap-read-u64 (+ stk (* (- sp argc) 8)) 0)) (tick (ptr-read-u64 r 96)))
              (if (vw-isnt fixnum x) -3
                (if (vw-isnt fixnum tick) -3
                  (let* ((pos (+ pt (vw-fixnum-sar x))))
                    (if (< pos lo) -3
                      (if (> pos hi) -3
                        (nl_gb_delete_core resw r h blen len pt
                                           (if (< pt pos) pt pos) (if (< pt pos) pos pt) tick)))))))))))
    ;; insert-char (id 65): CHARACTER (a fixnum) COUNT (nil or a fixnum) times at the point, when
    ;; the buffer has no markers, overlays or properties, INHERIT is nil and the gap is large
    ;; enough.  COUNT <= 0 inserts nothing.  A unibyte buffer keeps the low byte.
    (defun nl_gb_insert_char (stk sp argc resw r h)
      (if (if (< argc 1) 1 (> argc 3)) -3
        (let* ((c (heap-read-u64 (+ stk (* (- sp argc) 8)) 0))
               (cw (if (> argc 1) (heap-read-u64 (+ stk (* (+ (- sp argc) 1) 8)) 0) (vw-nil)))
               (iw (if (> argc 2) (heap-read-u64 (+ stk (* (+ (- sp argc) 2) 8)) 0) (vw-nil)))
               (tick (ptr-read-u64 r 96)) (ne (ptr-read-u64 r 72)) (pend (ptr-read-u64 r 104)))
          (if (vw-isnt fixnum c) -3
            (if (/= iw (vw-nil)) -3
              (if (if (vw-is nil cw) 0 (vw-isnt fixnum cw)) -3
                (let* ((count (if (vw-is nil cw) 1 (vw-fixnum-sar cw))) (ch (vw-fixnum-sar c)))
                  (if (<= count 0) (seq (ptr-write-u64 resw 0 (vw-nil)) 0)
                    (if (< ch 0) -3
                      (if (> ch 4194303) -3
                        (if (= (nl_ec_no_markers (ptr-read-u64 r 48)) 0) -3
                          (if (/= (ptr-read-u64 r 56) (vw-nil)) -3
                            (if (/= (ptr-read-u64 r 80) (vw-nil)) -3
                              (if (vw-isnt fixnum tick) -3
                                (if (if (vw-is nil ne) 0 (vw-isnt fixnum ne)) -3
                                  (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120))) (zb (vw-fixnum-sar (ptr-read-u64 r 152)))
                                         (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                                         (cl (if (= uni 1) 1 (nl_gb_enclen ch)))
                                         (cap (logand (ptr-read-u64 h 0) 9223372036854775807)))
                                    (if (< (- cap zb) (* count cl)) -3
                                      (if (if (vw-is nil pend) 0 (if (vw-isnt fixnum pend) 1 (if (< (vw-fixnum-sar pend) 1) 1 (if (> (vw-fixnum-sar pend) (+ len 1)) 1 0)))) -3
                                        (seq
                                         (if (vw-is nil pend) 0
                                           (seq (nl_gb_move r h (- (vw-fixnum-sar pend) 1))
                                                (ptr-write-u64 r 104 (vw-nil))))
                                         (let* ((d (ptr-read-u64 h 24)) (p (vw-fixnum-sar (ptr-read-u64 r 144)))
                                                (blen (vw-fixnum-sar (ptr-read-u64 r 112)))
                                                (k 0) (nb (* count cl)))
                                           (seq
                                            (wf_dirty_escape)
                                            (if (= cl 1)
                                                (let* ((v (logand ch 255)) (v8 (* v 72340172838076673)))
                                                  (seq
                                                   (while (<= (+ k 8) count)
                                                     (seq (ptr-write-u64 d (+ p k) v8) (setq k (+ k 8))))
                                                   (while (< k count)
                                                     (seq (ptr-write-u8 d (+ p k) v) (setq k (+ k 1))))))
                                              (seq
                                               (nl_gb_enc (+ d p) ch)
                                               (setq k cl)
                                               (while (< k nb)
                                                 (seq (ptr-write-u8 d (+ p k) (ptr-read-u8 d (+ p (- k cl))))
                                                      (setq k (+ k 1))))))
                                            (if (= uni 1) 0 (if (>= ch 128) (ptr-write-u64 r 136 (vw-t)) 0))
                                            (nl_gb_cache_ins r blen count nb)
                                            (ptr-write-u64 r 112 (vw-fixnum-shl (+ blen count)))
                                            (ptr-write-u64 r 120 (vw-fixnum-shl (+ len count)))
                                            (ptr-write-u64 r 144 (vw-fixnum-shl (+ p nb)))
                                            (ptr-write-u64 r 152 (vw-fixnum-shl (+ zb nb)))
                                            (if (vw-is nil ne) 0 (ptr-write-u64 r 72 (+ ne (vw-fixnum-scale-shl count))))
                                            (ptr-write-u64 r 40 (vw-t))
                                            (ptr-write-u64 r 96 (+ tick (nl_gb_modiff count)))
                                            (ptr-write-u64 resw 0 (vw-nil))
                                            0)))))))))))))))))))))
    ;; Whether the three bytes at I (first byte X) are a character that is certainly two
    ;; columns wide: U+3000..U+301F, U+3041..U+3096, U+30A0..U+30FF, U+4E00..U+9FBF.
    (defun nl_gb_wide3 (d i gb gapb x e)
      (if (> (+ i 3) e) 0
        (let* ((j (+ i 1)) (k (+ i 2))
               (y (ptr-read-u8 d (if (< j gb) j (+ j gapb))))
               (z (ptr-read-u8 d (if (< k gb) k (+ k gapb))))
               (c (+ (shl (logand x 15) 12) (+ (shl (logand y 63) 6) (logand z 63)))))
          (if (or (< x 227) (> x 233)) 0
            (if (or (<= 19968 c 40895) (<= 12353 c 12438) (<= 12448 c 12543) (<= 12288 c 12319)) 1 0)))))
    ;; The column of the point of record R (its store state already validated): characters from the
    ;; line start, a tab advancing to the next multiple of WIDTH. Only text whose width is
    ;; certain is counted here: printable ASCII, kana and CJK ideographs. Any other character
    ;; (control, Latin-1, symbols, halfwidth kana, combining marks, emoji) declines, and the
    ;; Lisp reference asks `char-width'. The fixnum word, or 0 when declined or point is not a fixnum.
    (defun nl_gb_column (r d len width)
      (let* ((pend (ptr-read-u64 r 104)) (ns (ptr-read-u64 r 64))
             (blen (vw-fixnum-sar (ptr-read-u64 r 112)))
             (pt (if (vw-is nil pend) (+ blen 1) (if (vw-is fixnum pend) (vw-fixnum-sar pend) -9)))
             (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9))))
        (if (< pt 1) 0
          (if (< lo 1) 0
            (if (> pt (+ len 1)) 0
              (let* ((bol (nl_gb_bol r d pt lo)) (i (nl_gb_c2b r d (- bol 1))) (e (nl_gb_c2b r d (- pt 1)))
                     (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
                     (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807)
                              (vw-fixnum-sar (ptr-read-u64 r 152))))
                     (col 0) (ok 1))
                (seq
                 (while (< i e)
                   (let* ((x (ptr-read-u8 d (if (< i gb) i (+ i gapb)))))
                     (if (< x 127)
                         (seq (if (>= x 32) (setq col (+ col 1))
                                (if (= x 9) (setq col (* width (+ 1 (/ col width)))) (setq ok 0)))
                              (setq i (if (= ok 1) (+ i 1) e)))
                       (if (= (nl_gb_wide3 d i gb gapb x e) 1)
                           (seq (setq col (+ col 2)) (setq i (+ i 3)))
                         (seq (setq ok 0) (setq i e))))))
                 (if (= ok 1) (vw-fixnum-shl col) 0))))))))
    ;; The width GNU scan_for_column gives the non-ASCII character C of a multibyte buffer:
    ;; its entry in `char-width-table' CWT, or without one (nil) 2 for the kana and ideograph
    ;; bytes of `nl_gb_wide3' (here WIDE).  -1 when this cannot say.
    (defun nl_gb_char_width (cwt c wide env)
      (if (= cwt (vw-nil)) (if (= wide 1) 2 -1)
        (let* ((entry (nk_chars_table_ref cwt c env)))
          (if (= entry 0) -1
            (if (= (nl_val_tag entry) 2) (nl_word_payload entry) -1)))))
    ;; (nelisp--gb-move-column B GOAL WIDTH DISPLAY CWT): GNU indent.c scan_for_column.  Move
    ;; the point of B from the start of its line until the column reaches GOAL or the line or
    ;; the narrowing ends, and answer the column.  A tab advances to a multiple of |WIDTH|; a
    ;; control character takes 2 columns, or 4 when WIDTH is negative (`ctl-arrow' nil); a
    ;; unibyte byte from 128 takes 4.  DISPLAY is the active display table or nil: a character
    ;; it has an entry for declines, as does any state not read here: 0, nothing moved.
    (defun nl_gb_move_column (args env)
      (if (/= (m5_list_len args 0) 5) 0
        (let* ((b (nl_gb_record (wf_arg_word args 0))))
          (if (= b 0) 0
            (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r))
                   (gw (wf_arg_word args 1)) (ww (wf_arg_word args 2)))
              (if (or (= h 0) (vw-isnt fixnum gw) (vw-isnt fixnum ww)) 0
                (let* ((goal (vw-fixnum-sar gw)) (wv (vw-fixnum-sar ww))
                       (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
                       (pend (ptr-read-u64 r 104)))
                  (if (or (< goal 0) (= wv 0)
                          (if (vw-is nil ns) 0 (vw-isnt fixnum ns))
                          (if (vw-is nil ne) 0 (vw-isnt fixnum ne))
                          (if (vw-is nil pend) 0 (vw-isnt fixnum pend)))
                      0
                    (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120)))
                           (gap (vw-fixnum-sar (ptr-read-u64 r 112)))
                           (pt (if (vw-is nil pend) gap (- (vw-fixnum-sar pend) 1)))
                           (lo (if (vw-is nil ns) 1 (vw-fixnum-sar ns)))
                           (zv (if (vw-is nil ne) len (- (vw-fixnum-sar ne) 1))))
                      (if (or (< pt 0) (> pt len) (< lo 1) (> zv len) (< pt (- lo 1))) 0
                        (nl_gb_move_column_scan
                         r (ptr-read-u64 h 24) goal wv
                         (- (nl_gb_bol r (ptr-read-u64 h 24) (+ pt 1) lo) 1)
                         zv pt (wf_arg_word args 3) (wf_arg_word args 4) env)))))))))))
    (defun nl_gb_move_column_scan (r d goal wv bol zv pt table cwt env)
      (let* ((width (if (< wv 0) (- 0 wv) wv))
             (ctl (if (< wv 0) 4 2))
             (i (nl_gb_c2b r d bol)) (e (nl_gb_c2b r d zv))
             (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
             (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807)
                      (vw-fixnum-sar (ptr-read-u64 r 152))))
             (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
             (col 0) (n 0) (go 1))
        (seq
         (while (if (= go 1) (if (< i e) (< col goal) 0) 0)
           (let* ((p (if (< i gb) i (+ i gapb)))
                  (x (ptr-read-u8 d p))
                  (c x) (size 1) (w 1))
             (if (if (= table (vw-nil)) (if (> x 31) (< x 127) 0) 0)
                 (seq (setq col (+ col 1)) (setq n (+ n 1)) (setq i (+ i 1)))
             (if (= x 10) (setq go 0)
               (seq
                (if (if (>= x 128) (= uni 0) 0)
                    (let* ((dec (nl_gb_dec d p (+ p 8))))
                      (seq (setq c (sar dec 3)) (setq size (logand dec 7))))
                  0)
                (if (/= table (vw-nil))
                    (let* ((entry (nk_chars_table_ref table c env)))
                      (if (= entry 0) (setq go -1)
                        (if (/= (nl_val_tag entry) 0) (setq go -1) 0)))
                  0)
                (if (= x 9) (setq w (- (* width (+ 1 (/ col width))) col))
                  (if (< x 128)
                      (if (or (< x 32) (= x 127)) (setq w ctl) 0)
                    (if (= uni 1) (setq w 4)
                      (seq
                       (setq w (nl_gb_char_width cwt c (if (= size 3) (nl_gb_wide3 d i gb gapb x e) 0) env))
                       (if (< w 0) (setq go -1) 0)))))
                (if (= go 1)
                    (seq (setq col (+ col w)) (setq n (+ n 1)) (setq i (+ i size)))
                  0))))))
         (if (< go 0) 0
           (let* ((new (+ bol n)))
             (seq
              (if (/= new pt)
                  (seq (wf_dirty_escape)
                       (ptr-write-u64 r 104 (if (= new (vw-fixnum-sar (ptr-read-u64 r 112))) (vw-nil) (vw-fixnum-shl (+ new 1)))))
                0)
              (vw-fixnum-shl col)))))))
    ;; The record word V when it is a record of the 20 slots of `nelisp-buffer', else 0.
    (defun nl_gb_record (v)
      (if (vw-is vectorlike-only v)
          (if (> v 4096)
              (if (= (logand (ptr-read-u64 (vw-addr vectorlike-only v) 0) 63) 12)
                  (if (>= (nl_record_length v) 20) v 0)
                0)
            0)
        0))
    ;; With property lookup disabled, the syntax scanner can use a current
    ;; text memo or the contiguous ASCII store. Otherwise it reads the buffer.
    (defun nl_gb_plain_subject (args)
      (let* ((buffer (wf_arg_word args 0)) (record (nl_gb_record buffer)))
        (if (= record 0) (vw-nil)
          (let* ((r (vw-addr vectorlike-only record))
                 (chars (ptr-read-u64 r 120))
                 (memo (if (<= chars (vw-fixnum-literal 32768)) (ptr-read-u64 r 128) (vw-nil)))
                 (bytes (ptr-read-u64 r 152)))
            (if (vw-isnt fixnum chars) (vw-nil)
              (if (and (vw-is cons memo)
                       (= (ptr-read-u64 (vw-addr cons memo) 0) (ptr-read-u64 r 96)))
                  (ptr-read-u64 (vw-addr cons memo) 8)
                (if (and (= chars bytes) (= (ptr-read-u64 r 144) bytes))
                    (ptr-read-u64 r 24)
                  buffer)))))))
    ;; The store operations as builtins on the argument list ARGS (ids 70-80): GNU's
    ;; BUF_CHAR/move_gap/make_gap/insert/del_range/make_buffer_string/find_newline.  They answer
    ;; the value WORD, or 0 for an argument shape or state the Lisp reference owns.
    (defun nl_gb_wprim (id args env)
      (let* ((argc (m5_list_len args 0))
             (b (if (> argc 0) (nl_gb_record (wf_arg_word args 0)) 0)))
        (if (= b 0) 0
          (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)))
            (if (= h 0) 0
              (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120)))
                     (x (if (> argc 1) (wf_arg_word args 1) (vw-nil)))
                     (y (if (> argc 2) (wf_arg_word args 2) (vw-nil)))
                     (fx (if (vw-is fixnum x) 1 0)) (fy (if (vw-is fixnum y) 1 0)))
                (if (= id 70)
                    (if (= argc 2)
                        (if (= fx 1)
                            (if (>= (vw-fixnum-sar x) 0)
                                (if (< (vw-fixnum-sar x) len)
                                    (vw-fixnum-shl (nl_gb_at r (ptr-read-u64 h 24) (vw-fixnum-sar x)))
                                  0)
                              0)
                          0)
                      0)
                  (if (= id 71)
                      (if (= argc 2)
                          (if (= fx 1)
                              (if (>= (vw-fixnum-sar x) 0)
                                  (if (<= (vw-fixnum-sar x) len)
                                      (seq (wf_dirty_escape) (nl_gb_move r h (vw-fixnum-sar x)) (vw-nil))
                                    0)
                                0)
                            0)
                        0)
                    (if (= id 72)
                        (if (= argc 2)
                            (if (= fx 1)
                                (if (>= (vw-fixnum-sar x) 0)
                                    (if (= (nl_gb_grow r (vw-fixnum-sar x)) 1) (vw-nil) 0)
                                  0)
                              0)
                          0)
                      (if (= id 73)
                          (if (= argc 2) (nl_gb_insert_w b x) 0)
                        (if (= id 74)
                            (if (= argc 3)
                                (if (= fx 1)
                                    (if (= fy 1)
                                        (if (>= (vw-fixnum-sar x) 0)
                                            (if (<= (vw-fixnum-sar x) (vw-fixnum-sar y))
                                                (if (<= (vw-fixnum-sar y) len)
                                                    (seq (wf_dirty_escape)
                                                         (nl_gb_delete_text r h (vw-fixnum-sar x) (vw-fixnum-sar y))
                                                         (vw-nil))
                                                  0)
                                              0)
                                          0)
                                      0)
                                  0)
                              0)
                          (if (= id 75)
                              (if (= argc 3)
                                  (if (= fx 1)
                                      (if (= fy 1) (nl_gb_substring b (vw-fixnum-sar x) (vw-fixnum-sar y)) 0)
                                    0)
                                0)
                            (nl_gb_wprim_more id args r h len argc x y fx fy)))))))))))))
    ;; bufread: insert-file-contents reads straight into the gap (GNU fileio.c Finsert_file_contents:
    ;; emacs_read into BYTE_POS_ADDR (PT_BYTE) after make_gap, then the decoder runs on the gap in
    ;; place, decode_coding_gap).  1 when the byte at physical Q of D is a continuation byte.
    (defun nl_gb_cont (d q) (if (= (logand (ptr-read-u8 d q) 192) 128) 1 0))
    ;; The number of characters of the bytes at physical [LO, HI) of D when they are well-formed
    ;; UTF-8 (shortest form, no surrogates, at most U+10FFFF; ASCII eight bytes per load), else -1.
    ;; Well-formed UTF-8 is its own internal encoding, so no byte moves.
    (defun nl_gb_utf8_chars (d lo hi)
      (let* ((p lo) (n 0) (bad 0))
        (seq
         (while (if (= bad 0) (< p hi) 0)
           (if (if (<= (+ p 8) hi) (= (logand (ptr-read-u64 d p) -9187201950435737472) 0) 0)
               (seq (setq p (+ p 8)) (setq n (+ n 8)))
             (let* ((c (ptr-read-u8 d p)))
               (if (< c 128) (seq (setq p (+ p 1)) (setq n (+ n 1)))
                 (let* ((k (if (< c 194) 0 (if (< c 224) 1 (if (< c 240) 2 (if (< c 245) 3 0))))))
                   (if (= k 0) (setq bad 1)
                     (if (> (+ p k) (- hi 1)) (setq bad 1)
                       (let* ((b1 (ptr-read-u8 d (+ p 1))))
                         (if (= (nl_gb_cont d (+ p 1)) 0) (setq bad 1)
                           (if (if (= c 224) (< b1 160)
                                 (if (= c 237) (>= b1 160)
                                   (if (= c 240) (< b1 144) (if (= c 244) (>= b1 144) 0))))
                               (setq bad 1)
                             (if (if (>= k 2) (= (nl_gb_cont d (+ p 2)) 0) 0) (setq bad 1)
                               (if (if (>= k 3) (= (nl_gb_cont d (+ p 3)) 0) 0) (setq bad 1)
                                 (seq (setq p (+ (+ p k) 1)) (setq n (+ n 1)))))))))))))))
         (if (= bad 0) n -1))))
    ;; The tail of `nl_gb_insert_file': GOT bytes (-1: the read failed) were read at the gap start
    ;; GB of the store data D, OFF of them to be skipped (the BEG offset), M = GOT - OFF being the
    ;; text.  Count its characters under the representation rules (LIT non-nil: the bytes
    ;; undecoded; else UTF-8 text), then account for them exactly as `nl_gb_insert_w' does for a
    ;; string.  The fixnum word of the character count, or the fixnum word -1 (nothing inserted:
    ;; the Lisp route decodes it).
    (defun nl_gb_insert_file_done (r d gb off got lit)
      (if (< got 0) -3
        (let* ((m (if (> got off) (- got off) 0)))
          (seq
           (if (> off 0) (if (> m 0) (nl_gb_copy d gb (+ gb off) m) 0) 0)
           (let* ((uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                  (n (if (= (nl_gb_ascii_p d gb (+ gb m)) 1) m
                       (if (/= lit (vw-nil)) (if (= uni 1) m -1)
                         (if (= uni 1) -1 (nl_gb_utf8_chars d gb (+ gb m)))))))
             (if (< n 0) -3
               (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))))
                 (seq (wf_dirty_escape)
                      (if (= uni 1) 0 (if (< n m) (ptr-write-u64 r 136 (vw-t)) 0))
                      (nl_gb_cache_ins r blen n m)
                      (ptr-write-u64 r 112 (+ (ptr-read-u64 r 112) (vw-fixnum-scale-shl n)))
                      (ptr-write-u64 r 120 (+ (ptr-read-u64 r 120) (vw-fixnum-scale-shl n)))
                      (ptr-write-u64 r 144 (+ (ptr-read-u64 r 144) (vw-fixnum-scale-shl m)))
                      (ptr-write-u64 r 152 (+ (ptr-read-u64 r 152) (vw-fixnum-scale-shl m)))
                      (vw-fixnum-shl n)))))))))
    ;; Open the file, read OFF + NB bytes into the gap of the store H of record R (made large
    ;; enough by the caller), close it, and account for the text.
    (defun nl_gb_insert_file_read (args r h off nb lit)
      (let* ((d (ptr-read-u64 h 24)) (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
             (fd (nl_os_open_read (nl_bi_make_cpath (wf_arg_ptr args 1))))
             (want (+ off nb)) (got 0) (stop 0))
        (if (< fd 0) -3
          (seq
           (while (if (= stop 0) (< got want) 0)
             (let* ((k (nl_os_read_file_handle fd (+ (+ d gb) got) (- want got))))
               (if (> k 0) (setq got (+ got k))
                 (if (= k -4) 0 ; EINTR: read again
                   (seq (setq stop 1) (if (< k 0) (setq got k) 0))))))
           (nl_os_close_handle fd)
           ;; A failed read answers the fixnum -(2^50 + errno), which no other
           ;; answer reaches; the caller signals it.
           (if (< got 0)
               (vw-fixnum-shl (- got 1125899906842624))
             (nl_gb_insert_file_done r d gb off got lit))))))
    ;; (nelisp--gb-insert-file B PATH OFF NBYTES LITERAL): the NBYTES bytes of the file PATH from
    ;; byte OFF, read into the gap of B and counted as characters; see `nl_gb_insert_file_done'.  0
    ;; for an argument shape or state the Lisp reference owns.
    (defun nl_gb_insert_file (args r)
      (let* ((pw (nl_gb_strw (wf_arg_word args 1))) (beg (wf_arg_word args 2))
             (nbw (wf_arg_word args 3)) (lit (wf_arg_word args 4)))
        (if (vw-isnt string pw) 0
          (if (vw-isnt fixnum beg) 0
            (if (vw-isnt fixnum nbw) 0
              (let* ((off (vw-fixnum-sar beg)) (nb (vw-fixnum-sar nbw)))
                (if (< off 0) 0
                  (if (< nb 0) 0
                    (if (= (nl_gb_grow r (+ off nb)) 0) 0
                      (let* ((h2 (nl_gb_ok r)))
                        (if (= h2 0) 0
                          (nl_gb_insert_file_read args r h2 off nb lit))))))))))))
    (defun nl_gb_wprim_more (id args r h len argc x y fx fy)
      (let* ((d (ptr-read-u64 h 24)))
        (if (= id 76)
            ;; (gb-find-char B C POS LIM DIR): a byte-sized C (ASCII, any byte of a unibyte buffer,
            ;; or nothing to find in an ASCII-only one); a wider character is the reference's
            (if (= argc 5)
                (let* ((pos (wf_arg_word args 2)) (lim (wf_arg_word args 3)) (dir (wf_arg_word args 4)))
                  (if (= fx 1)
                      (if (vw-is fixnum pos)
                          (if (vw-is fixnum lim)
                              (if (vw-is fixnum dir)
                                  (let* ((c (vw-fixnum-sar x)) (p (vw-fixnum-sar pos)) (l (vw-fixnum-sar lim))
                                         (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                                         (ascii (if (= (vw-fixnum-sar (ptr-read-u64 r 152)) len) 1 0)))
                                    (if (< c 0) 0
                                      (if (> c 2147483647) 0
                                        (if (if (< c 128) 0 (if (= uni 1) 0 (= ascii 0))) 0
                                          (if (> (vw-fixnum-sar dir) 0)
                                              (if (< p 0) 0
                                                (if (> l len) 0
                                                  (vw-fixnum-shl (if (< p l) (if (< c (if (= uni 1) 256 128)) (nl_gb_ffind r d p l c) -1) -1))))
                                            (if (> p len) 0
                                              (if (< l 0) 0
                                                (vw-fixnum-shl (if (> p l) (if (< c (if (= uni 1) 256 128)) (nl_gb_rfind r d (- p 1) l c) -1) -1)))))))))
                                0)
                            0)
                        0)
                    0))
              0)
          (if (= id 77)
              (if (= argc 3)
                  (if (= fx 1)
                      (if (= fy 1)
                          (if (>= (vw-fixnum-sar x) 0)
                              (if (<= (vw-fixnum-sar x) (vw-fixnum-sar y))
                                  (if (<= (vw-fixnum-sar y) len)
                                      (vw-fixnum-shl (nl_gb_count r d (vw-fixnum-sar x) (vw-fixnum-sar y)))
                                    0)
                                0)
                            0)
                        0)
                    0)
                0)
            (if (= id 78)
                (if (= argc 3)
                    (if (= fx 1)
                        (if (>= (vw-fixnum-sar x) 0) (nl_gb_overwrite_w (wf_arg_word args 0) (vw-fixnum-sar x) y) 0)
                      0)
                  0)
              (if (= id 79)
                  ;; (gb-count-lines B LO HI): the lines between two 1-based positions
                  (if (= argc 3)
                      (if (= fx 1)
                          (if (= fy 1)
                              (if (>= (vw-fixnum-sar x) 1)
                                  (if (<= (vw-fixnum-sar x) (vw-fixnum-sar y))
                                      (if (<= (vw-fixnum-sar y) (+ len 1))
                                          (if (= x y) 1
                                            (vw-fixnum-shl (+ (nl_gb_count r d (- (vw-fixnum-sar x) 1) (- (vw-fixnum-sar y) 1))
                                                              (if (= (nl_gb_at r d (- (vw-fixnum-sar y) 2)) 10) 0 1))))
                                        0)
                                    0)
                                0)
                            0)
                        0)
                    0)
                (if (= id 80)
                    ;; (gb-column B WIDTH): point's column, tabs to multiples of WIDTH
                    (if (= argc 2)
                        (if (= fx 1)
                            (if (> (vw-fixnum-sar x) 0)
                                (nl_gb_column r d len (vw-fixnum-sar x))
                              0)
                          0)
                      0)
                  (if (= id 81) (if (= argc 5) (nl_gb_insert_file args r) 0) 0))))))))
    ;; forward-word natively (explicit user instruction; GNU implements it in C: syntax.c
    ;; Fforward_word / scan_words).  The scan is pure until the final point write and covers the
    ;; GNU-exact ASCII case only; every other case answers -3 (nothing written) and the builtin
    ;; delegates to the Lisp reference `nelisp--forward-word-reference'.
    ;; The value word of the variable number K of the gate list (symbol interned from its name).
    (defun nl_fw_gate (env k buf)
      (let* ((view (+ buf 48))
             (n (if (= k 0) (seq (ptr-write-u64 (+ buf 0) 0 7310236533904269680) (ptr-write-u64 (+ buf 8) 0 8460978849292578936) (ptr-write-u64 (+ buf 16) 0 8243118316935196016) (ptr-write-u64 (+ buf 24) 0 1936025972) 28)
            (if (= k 1) (seq (ptr-write-u64 (+ buf 0) 0 7955940190356402039) (ptr-write-u64 (+ buf 8) 0 8315102200509852771) (ptr-write-u64 (+ buf 16) 0 495623102819) 21)
            (if (= k 2) (seq (ptr-write-u64 (+ buf 0) 0 8245940479580858726) (ptr-write-u64 (+ buf 8) 0 7017855570009009508) (ptr-write-u64 (+ buf 16) 0 8386668381598480754) (ptr-write-u64 (+ buf 24) 0 7809911855420174185) (ptr-write-u64 (+ buf 32) 0 101) 33)
            (if (= k 3) (seq (ptr-write-u64 (+ buf 0) 0 8099006143691648887) (ptr-write-u64 (+ buf 8) 0 3271705053511119457) (ptr-write-u64 (+ buf 16) 0 7598258011201888611) (ptr-write-u64 (+ buf 24) 0 29541) 26)
            (if (= k 4) (seq (ptr-write-u64 (+ buf 0) 0 8751388474522824037) (ptr-write-u64 (+ buf 8) 0 7089075027099874414) (ptr-write-u64 (+ buf 16) 0 8246782936488961388) (ptr-write-u64 (+ buf 24) 0 7630437) 27)
            (if (= k 5) (seq (ptr-write-u64 (+ buf 0) 0 8751388474522824037) (ptr-write-u64 (+ buf 8) 0 7089075027099874414) (ptr-write-u64 (+ buf 16) 0 7378714104018330988) (ptr-write-u64 (+ buf 24) 0 7809632559044588133) 32)
            (if (= k 6) (seq (ptr-write-u64 (+ buf 0) 0 8751388474522824037) (ptr-write-u64 (+ buf 8) 0 7089075027099874414) (ptr-write-u64 (+ buf 16) 0 7953766454941017452) (ptr-write-u64 (+ buf 24) 0 7018969065866813796) (ptr-write-u64 (+ buf 32) 0 28548142445374834) 39)
            (if (= k 7) (seq (ptr-write-u64 (+ buf 0) 0 8458373023767031141) (ptr-write-u64 (+ buf 8) 0 7521905475854886502) (ptr-write-u64 (+ buf 16) 0 8318271049052287585) (ptr-write-u64 (+ buf 24) 0 474147549997) 29)
            (if (= k 8) (seq (ptr-write-u64 (+ buf 0) 0 3275362080406267236) (ptr-write-u64 (+ buf 8) 0 8030604426084902260) (ptr-write-u64 (+ buf 16) 0 32481125921351024) 23)
            (seq (ptr-write-u64 (+ buf 0) 0 8030604426049841251) (ptr-write-u64 (+ buf 8) 0 7809573228505097584) (ptr-write-u64 (+ buf 16) 0 8316297351546495337) (ptr-write-u64 (+ buf 24) 0 116) 25))))))))))))
        (seq (nl_alloc_symbol buf n view)
             (nl_sym_find_value_w env view 0))))
    ;; 1 when V is nil or void (word 3 / 2).
    (defun nl_fw_nilvoid (v) (if (= v (vw-nil)) 1 (if (= v 2) 1 0)))
    ;; 1 when V is the list ((72 . 75)): GNU's default word-separating-categories ((?H . ?K)).
    (defun nl_fw_sepdefault (v)
      (if (= (nl_val_tag v) 7)
          (let* ((p (nl_cons_car_word v)) (rest (nl_cons_cdr_word v)))
            (if (= (nl_val_tag rest) 0)
                (if (= (nl_val_tag p) 7)
                    (if (= (nl_cons_car_word p) (vw-fixnum-literal 72))
                        (if (= (nl_cons_cdr_word p) (vw-fixnum-literal 75)) 1 0)
                      0)
                  0)
              0))
        0))
    ;; 1 when V is an owned eight-slot library char-table.
    (defun nl_fw_owned_tbl (v)
      (if (= (nl_val_tag v) 8) (bf_nemacs_char_table_owned_vector_p v) 0))
    ;; The gates of the native scan: 0 with the syntax table written at OUT+0 and the
    ;; find-word-boundary-function-table (or 0 when nil) at OUT+8, else -3 (the Lisp reference's).
    ;; The value word of gate K: through the symbol vector GATE when the caller passes one, else (0)
    ;; by name.  `nl_gv_fast_s' answers a plain cell (0) or void (2); everything else, a buffer-local
    ;; cell included, takes the general lookup, so both routes give the same word.
    (defun nl_fw_read (env gate k buf)
      (if (= gate 0) (nl_fw_gate env k buf)
        (let* ((sym (nl_vector_slot_word gate k))
               (g (extern-call nl_gv_fast_s env sym buf)))
          (if (= g 0) (ptr-read-u64 buf 0) (nl_sym_find_value_w env sym 0)))))
    ;; 1 when buffer B has no overlays and no text properties, in the record and in the sidecar
    ;; table `emacs-buffer--state' (gate 10; text properties are slot 3 of the sidecar record).
    ;; 0 also when the table cannot be read here.
    (defun nl_fw_clean (env gate b buf)
      (if (/= (ptr-read-u64 (vw-addr vectorlike-only b) 56) (vw-nil)) 0
        (if (/= (ptr-read-u64 (vw-addr vectorlike-only b) 80) (vw-nil)) 0
          (let* ((table (nl_fw_read env gate 10 buf))
                 (h (if (= table 0) 0 (nl_ht_fast_hdr table))))
            (if (= h 0) 0
              (let* ((mode (- -101 (vw-fixnum-sar (ptr-read-u64 h 48))))
                     (i (nl_ht_find_index table b (nl_ht_hash b mode) mode)))
                (if (< i 0) 1
                  (let* ((ext (ptr-read-u64 (nl_word_payload (ptr-read-u64 h 96)) (+ 16 (* i 16)))))
                    (if (= (nl_val_tag ext) 12)
                        (if (= (nl_record_slot_word ext 3) (vw-nil)) 1 0)
                      (if (= ext (vw-nil)) 1 0))))))))))
    ;; OUT holds the gate vector (or 0) and the buffer record on entry.
    (defun nl_fw_gates (env out)
      ;; Each lookup consumes its name view before returning the live value.
      (let* ((scratch (alloc-bytes 80 8))
             (gate (ptr-read-u64 out 0))
             (b (ptr-read-u64 out 8)))
        (if (= (nl_fw_nilvoid (nl_fw_read env gate 0 scratch)) 0) -3
          (if (= (nl_fw_nilvoid (nl_fw_read env gate 1 scratch)) 0) -3
            (if (if (= (nl_fw_nilvoid (nl_fw_read env gate 7 scratch)) 1) 0
                  (if (= gate 0) 1 (= (nl_fw_clean env gate b scratch) 0))) -3
              (if (= (nl_fw_nilvoid (nl_fw_read env gate 8 scratch)) 0) -3
                (if (= (nl_fw_nilvoid (nl_fw_read env gate 9 scratch)) 0) -3
                  (if (= (nl_fw_sepdefault (nl_fw_read env gate 3 scratch)) 0) -3
                    (let* ((ft (nl_fw_read env gate 2 scratch)) (cur (nl_fw_read env gate 4 scratch)) (loc (nl_fw_read env gate 5 scratch)))
                      (if (if (= (nl_fw_nilvoid ft) 0) (= (nl_fw_owned_tbl ft) 0) 0) -3
                        (let* ((tbl (if (= (nl_fw_nilvoid cur) 0) cur
                                      (if (= (nl_fw_nilvoid loc) 0) loc
                                        (nl_fw_read env gate 6 scratch)))))
                          (if (= (nl_fw_owned_tbl tbl) 0) -3
                            (seq (ptr-write-u64 out 0 tbl)
                                 (ptr-write-u64 out 8 (if (= (nl_fw_nilvoid ft) 1) 0 ft))
                                 0)))))))))))))
    ;; 1 when C (< 128) has word syntax in the owned syntax table TBL (CONT its 128-slot node
    ;; contents or 0), 0 when not, -1 when the entry is not understood.  The class is the low
    ;; byte of the entry's code (a cons (CODE . MATCH) or an integer); an entry nil (no default,
    ;; no parent) is whitespace, GNU syntax.h SYNTAX.
    (defun nl_fw_cls (tbl cont c env)
      (let* ((v (if (/= cont 0) (nl_vector_slot_word cont c) 0))
             (e (if (= v 0) (nl_lct_owner_ref tbl c env)
                  (if (= (nl_val_tag v) 0) (nl_lct_owner_ref tbl c env) v))))
        (if (= e 0) -1
          (let* ((tg (nl_val_tag e)))
            (if (= tg 7)
                (let* ((cw (nl_cons_car_word e)))
                  (if (= (nl_val_tag cw) 2)
                      (if (= (logand (nl_word_payload cw) 255) 2) 1 0)
                    -1))
              (if (= tg 2) (if (= (logand (nl_word_payload e) 255) 2) 1 0)
                (if (= tg 0) 0 -1)))))))
    ;; The scan of GNU scan_words (ASCII text, no fields).  OUT: syntax table 0, find-word-boundary
    ;; table 8, BLEN 16, PT 24, BEGV 32, ZV 40, count 48 (integers).
    (defun nl_fw_scan (r h env resw out)
      (let* ((tbl (ptr-read-u64 out 0)) (ft (ptr-read-u64 out 8))
             (blen (ptr-read-u64 out 16)) (hi (ptr-read-u64 out 40)) (lo (ptr-read-u64 out 32))
             (cnt (ptr-read-u64 out 48))
             (cont (nl_lct_owner_contents tbl env)) (d (ptr-read-u64 h 24))
             (pos (ptr-read-u64 out 24)) (rem (if (< cnt 0) (- 0 cnt) cnt)) (fwd (if (< cnt 0) 0 1))
             (complete 1) (bad 0) (go 1) (c 0) (k 0))
        (seq
         (while (if (> rem 0) (if (= complete 1) (= bad 0) 0) 0)
           (seq
            (setq go 1)
            (while (if (= go 1) (if (= fwd 1) (< pos hi) (> pos lo)) 0)
              (seq
               (setq c (nl_gb_at r d (if (= fwd 1) (- pos 1) (- pos 2))))
               (if (>= c 128) (seq (setq bad 1) (setq go 0))
                 (seq
                  (setq k (nl_fw_cls tbl cont c env))
                  (if (< k 0) (seq (setq bad 1) (setq go 0))
                    (if (= k 1) (setq go 0)
                      (setq pos (if (= fwd 1) (+ pos 1) (- pos 1)))))))))
            (if (= bad 1) 0
              (if (if (= fwd 1) (>= pos hi) (<= pos lo)) (setq complete 0)
                (seq
                 (if (/= ft 0)
                     (if (= (nl_lct_owner_ref ft (nl_gb_at r d (if (= fwd 1) (- pos 1) (- pos 2))) env) (vw-nil)) 0
                       (setq bad 1))
                   0)
                 (if (= bad 1) 0
                   (seq
                    (setq pos (if (= fwd 1) (+ pos 1) (- pos 1)))
                    (setq go 1)
                    (while (if (= go 1) (if (= fwd 1) (< pos hi) (> pos lo)) 0)
                      (seq
                       (setq c (nl_gb_at r d (if (= fwd 1) (- pos 1) (- pos 2))))
                       (if (>= c 128) (seq (setq bad 1) (setq go 0))
                         (seq
                          (setq k (nl_fw_cls tbl cont c env))
                          (if (< k 0) (seq (setq bad 1) (setq go 0))
                            (if (= k 1) (setq pos (if (= fwd 1) (+ pos 1) (- pos 1)))
                              (setq go 0)))))))
                    (setq rem (- rem 1)))))))))
         (if (= bad 1) -3
           (seq (wf_dirty_escape)
                (ptr-write-u64 r 104 (if (= pos (+ blen 1)) (vw-nil) (vw-fixnum-shl pos)))
                (ptr-write-u64 resw 0 (if (= complete 1) (vw-t) (vw-nil)))
                0)))))
    ;; Fforward_word on the current buffer record B with the count word A: 0 with the value in
    ;; RESW (point moved like goto-char), -3 with nothing changed.
    (defun nl_fw_run (a b env resw)
      (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)))
        (if (= h 0) -3
          (let* ((blenw (ptr-read-u64 r 112)) (lenw (ptr-read-u64 r 120)) (pend (ptr-read-u64 r 104))
                 (nsw (ptr-read-u64 r 64)) (new (ptr-read-u64 r 72)))
            (if (vw-isnt fixnum blenw) -3
              (if (vw-isnt fixnum lenw) -3
                (let* ((blen (vw-fixnum-sar blenw)) (len (vw-fixnum-sar lenw))
                       (ptw (if (= pend (vw-nil)) (+ blenw (vw-fixnum-delta 1)) pend))
                       (lo (if (vw-is nil nsw) 1 (if (vw-is fixnum nsw) (vw-fixnum-sar nsw) -9)))
                       (hi (if (vw-is nil new) (+ len 1) (if (vw-is fixnum new) (vw-fixnum-sar new) -9)))
                       (argok (if (vw-is nil a) 1 (if (vw-is fixnum a) 1 0)))
                       (cnt (if (vw-is nil a) 1 (if (vw-is fixnum a) (vw-fixnum-sar a) 0))))
                  (if (= argok 0) -3
                    (if (vw-isnt fixnum ptw) -3
                      (let* ((pt (vw-fixnum-sar ptw)))
                        (if (< lo 1) -3
                          (if (> hi (+ len 1)) -3
                            (if (< pt lo) -3
                              (if (> pt hi) -3
                                (let* ((out (alloc-bytes 56 8)))
                                  (if (/= (seq (ptr-write-u64 out 0 (ptr-read-u64 resw 8))
                                               (ptr-write-u64 out 8 b)
                                               (nl_fw_gates env out))
                                          0) -3
                                    (seq (ptr-write-u64 out 16 blen) (ptr-write-u64 out 24 pt)
                                         (ptr-write-u64 out 32 lo) (ptr-write-u64 out 40 hi)
                                         (ptr-write-u64 out 48 cnt)
                                         (nl_fw_scan r h env resw out))))))))))))))))))
    ;; The reference route of `forward-word': the Lisp reference defun of the prelude on ARGS.
    (defun nl_fw_slow_w (args env)
      (let* ((buf (alloc-bytes 40 8)))
        (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 3270864992319205222) (ptr-write-u64 (+ buf 16) 0 7378429103800741751) (ptr-write-u64 (+ buf 24) 0 111477728309861)
             (nl_buf_delegate args env buf 30))))
    ;; forward-word as a builtin on the argument list ARGS.
    (defun nl_fw_prim_w (id args env)
      (let* ((argc (m5_list_len args 0)) (b (nl_buf_current env)))
        (if (> argc 1) (nl_fw_slow_w args env)
          (if (= b 0) (nl_fw_slow_w args env)
            (let* ((res (alloc-bytes 16 8))
                   (a (if (= argc 1) (wf_arg_word args 0) (vw-nil))))
              (seq
               (ptr-write-u64 res 8 0)
               (if (= (nl_fw_run a b env res) 0) (heap-read-u64 res 0)
                 (nl_fw_slow_w args env))))))))
    ;; (nelisp--forward-word-gated ARG GATE): the same scan with the variables read through the
    ;; symbol vector GATE, and a non-nil `emacs-buffer--char-props-seen' accepted when the current
    ;; buffer has no property in either store.  Answers t or nil, or the fixnum 0 with nothing
    ;; written when it declines.  Runs no Lisp and signals nothing.
    (defun nl_fw_gated_w (args env)
      (if (/= (m5_list_len args 0) 2) 1
        (let* ((b (nl_buf_current env))
               (gate (wf_arg_word args 1)))
          (if (if (= b 0) 1
                (if (/= (nl_val_tag gate) 8) 1 (< (nl_vector_length gate) 11))) 1
            (let* ((res (alloc-bytes 16 8)))
              (seq
               (ptr-write-u64 res 8 gate)
               (if (= (nl_fw_run (wf_arg_word args 0) b env res) 0) (heap-read-u64 res 0) 1)))))))
    ;; The reference route of the ids 50-60, 70-78 and 82: the Lisp reference defun of the prelude on ARGS.
    (defun nl_gb_slow_w (id args env)
      (let* ((buf (alloc-bytes 72 8)))
        (if (= id 82)
            (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 3271150925299671655) (ptr-write-u64 (+ buf 16) 0 8227353510676295523) (ptr-write-u64 (+ buf 24) 0 7305804402515076709)
                 (nl_buf_delegate args env buf 32))
        (if (= id 50)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8387498203844536419) (ptr-write-u64 (+ buf 16) 0 8243107278864872037) (ptr-write-u64 (+ buf 24) 0 1701015141)
                 (nl_buf_delegate args env buf 28))
              (if (= id 51)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7378411511848462435) (ptr-write-u64 (+ buf 16) 0 7306638986517508719) (ptr-write-u64 (+ buf 24) 0 435459876210)
                 (nl_buf_delegate args env buf 29))
              (if (= id 52)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7956021537170812774) (ptr-write-u64 (+ buf 16) 0 8227357856964488551) (ptr-write-u64 (+ buf 24) 0 7305804402515076709)
                 (nl_buf_delegate args env buf 32))
              (if (= id 53)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7956000603348759152) (ptr-write-u64 (+ buf 16) 0 8227357856964488551) (ptr-write-u64 (+ buf 24) 0 7305804402515076709)
                 (nl_buf_delegate args env buf 32))
              (if (= id 54)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7450469105669138796) (ptr-write-u64 (+ buf 16) 0 8083230630112816745) (ptr-write-u64 (+ buf 24) 0 3273676477860246383) (ptr-write-u64 (+ buf 32) 0 7164775599194924402) (ptr-write-u64 (+ buf 40) 0 101)
                 (nl_buf_delegate args env buf 41))
              (if (= id 55)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7236832896880634220) (ptr-write-u64 (+ buf 16) 0 8028075807021690925) (ptr-write-u64 (+ buf 24) 0 7310016635638787438) (ptr-write-u64 (+ buf 32) 0 6644590)
                 (nl_buf_delegate args env buf 35))
              (if (= id 56)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7378429104001675106) (ptr-write-u64 (+ buf 16) 0 111477728309861)
                 (nl_buf_delegate args env buf 22))
              (if (= id 57)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7378429104001675109) (ptr-write-u64 (+ buf 16) 0 111477728309861)
                 (nl_buf_delegate args env buf 22))
              (if (= id 58)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8227360128952921705) (ptr-write-u64 (+ buf 16) 0 7305804402515076709)
                 (nl_buf_delegate args env buf 24))
              (if (= id 59)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 3273113496651526000) (ptr-write-u64 (+ buf 16) 0 7164775599194924402) (ptr-write-u64 (+ buf 24) 0 101)
                 (nl_buf_delegate args env buf 25))
              (if (= id 60)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 3273113509536427888) (ptr-write-u64 (+ buf 16) 0 7164775599194924402) (ptr-write-u64 (+ buf 24) 0 101)
                 (nl_buf_delegate args env buf 25))
              (if (= id 61)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8227343644867978596) (ptr-write-u64 (+ buf 16) 0 7309955097514567525) (ptr-write-u64 (+ buf 24) 0 28538298447324518)
                 (nl_buf_delegate args env buf 31))
              (if (= id 62)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8299415468148946274) (ptr-write-u64 (+ buf 16) 0 7453010373645656693) (ptr-write-u64 (+ buf 24) 0 7954890096655036973) (ptr-write-u64 (+ buf 32) 0 25955)
                 (nl_buf_delegate args env buf 34))
              (if (= id 63)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8299415468148946274) (ptr-write-u64 (+ buf 16) 0 7453010373645656693) (ptr-write-u64 (+ buf 24) 0 8101820080786992685) (ptr-write-u64 (+ buf 32) 0 8227358973673894501) (ptr-write-u64 (+ buf 40) 0 7305804402515076709)
                 (nl_buf_delegate args env buf 48))
              (if (= id 64)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 3270864992319205222) (ptr-write-u64 (+ buf 16) 0 7378429103817255276) (ptr-write-u64 (+ buf 24) 0 111477728309861)
                 (nl_buf_delegate args env buf 30))
              (if (= id 65)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7146496218384002665) (ptr-write-u64 (+ buf 16) 0 7306638986518356328) (ptr-write-u64 (+ buf 24) 0 435459876210)
                 (nl_buf_delegate args env buf 29))
              (if (= id 66)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7146479734299059556) (ptr-write-u64 (+ buf 16) 0 7306638986518356328) (ptr-write-u64 (+ buf 24) 0 435459876210)
                 (nl_buf_delegate args env buf 29))
              (if (= id 70)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 3274786980020183655) (ptr-write-u64 (+ buf 16) 0 7164775599194924402) (ptr-write-u64 (+ buf 24) 0 101)
                 (nl_buf_delegate args env buf 25))
              (if (= id 71)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 3271150925299671655) (ptr-write-u64 (+ buf 16) 0 7164775599194924402) (ptr-write-u64 (+ buf 24) 0 101)
                 (nl_buf_delegate args env buf 25))
              (if (= id 72)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8243121572516029031) (ptr-write-u64 (+ buf 16) 0 8243107278864868726) (ptr-write-u64 (+ buf 24) 0 1701015141)
                 (nl_buf_delegate args env buf 28))
              (if (= id 73)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8243121611019739751) (ptr-write-u64 (+ buf 16) 0 7310016635638787444) (ptr-write-u64 (+ buf 24) 0 6644590)
                 (nl_buf_delegate args env buf 27))
              (if (= id 74)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8387229063775609447) (ptr-write-u64 (+ buf 16) 0 7310016635638787429) (ptr-write-u64 (+ buf 24) 0 6644590)
                 (nl_buf_delegate args env buf 27))
              (if (= id 75)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8391158787304415847) (ptr-write-u64 (+ buf 16) 0 7378429103850809714) (ptr-write-u64 (+ buf 24) 0 111477728309861)
                 (nl_buf_delegate args env buf 30))
              (if (= id 76)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 3270860628342694503) (ptr-write-u64 (+ buf 16) 0 7378429104034506851) (ptr-write-u64 (+ buf 24) 0 111477728309861)
                 (nl_buf_delegate args env buf 30))
              (if (= id 77)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8389772277103551079) (ptr-write-u64 (+ buf 16) 0 7306638986517966381) (ptr-write-u64 (+ buf 24) 0 435459876210)
                 (nl_buf_delegate args env buf 29))
              (if (= id 78)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8607053397204230759) (ptr-write-u64 (+ buf 16) 0 7378429103817648498) (ptr-write-u64 (+ buf 24) 0 111477728309861)
                 (nl_buf_delegate args env buf 30))
              (if (= id 79)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8389772277103551079) (ptr-write-u64 (+ buf 16) 0 8227358973757058093) (ptr-write-u64 (+ buf 24) 0 7305804402515076709)
                 (nl_buf_delegate args env buf 32))
              (if (= id 82)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 3270860628342694503) (ptr-write-u64 (+ buf 16) 0 7595711593744068462) (ptr-write-u64 (+ buf 24) 0 7954890096655036973) (ptr-write-u64 (+ buf 32) 0 25955)
                 (nl_buf_delegate args env buf 34))
              (if (= id 81)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8243121611019739751) (ptr-write-u64 (+ buf 16) 0 8227343610574941556) (ptr-write-u64 (+ buf 24) 0 7305804402515076709)
                 (nl_buf_delegate args env buf 32))
              (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7887329548070380135) (ptr-write-u64 (+ buf 16) 0 7310016635638787438) (ptr-write-u64 (+ buf 24) 0 6644590)
                 (nl_buf_delegate args env buf 27))))))))))))))))))))))))))))))))))
    ;; The leaf bodies as builtins (ids 50-61), ARGS a list of any length.
    (defun nl_gb_prim_w (id args env)
      (let* ((argc (m5_list_len args 0)) (stk (alloc-bytes (+ 8 (* argc 8)) 8)) (res (alloc-bytes 8 8)) (i 0))
        (seq
         (while (< i argc)
           (seq (ptr-write-u64 stk (* i 8) (wf_arg_word args i)) (setq i (+ i 1))))
         (let* ((b (nl_buf_current env)))
           (if (= b 0) (nl_gb_slow_w id args env)
             (if (= (nl_gb_leaf_run id stk argc argc res b) 0) (heap-read-u64 res 0)
               (nl_gb_slow_w id args env)))))))
    ;; buffer-substring (62) and buffer-substring-no-properties (63) on the current buffer: the
    ;; accessible range of two fixnums, a buffer without text properties for 62 (a range that
    ;; needs intervals is the reference's); the new string word.
    (defun nl_gb_bufsub_w (id args env)
      (let* ((argc (m5_list_len args 0)) (b (nl_buf_current env)))
        (if (/= argc 2) (nl_gb_slow_w id args env)
          (if (= b 0) (nl_gb_slow_w id args env)
            (let* ((r (vw-addr vectorlike-only b)) (x (wf_arg_word args 0)) (y (wf_arg_word args 1))
                   (len (ptr-read-u64 r 120)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72)))
              (if (vw-isnt fixnum x) (nl_gb_slow_w id args env)
                (if (vw-isnt fixnum y) (nl_gb_slow_w id args env)
                  (if (if (= id 62) (/= (ptr-read-u64 r 80) (vw-nil)) 0) (nl_gb_slow_w id args env)
                    (if (vw-isnt fixnum len) (nl_gb_slow_w id args env)
                      (let* ((n (vw-fixnum-sar len))
                             (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
                             (hi (if (vw-is nil ne) (+ n 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9)))
                             (sx (vw-fixnum-sar x)) (sy (vw-fixnum-sar y))
                             (s (if (< sx sy) sx sy)) (e (if (< sx sy) sy sx)))
                        (if (< lo 1) (nl_gb_slow_w id args env)
                          (if (< s lo) (nl_gb_slow_w id args env)
                            (if (> e hi) (nl_gb_slow_w id args env)
                              (let* ((w (nl_gb_substring b (- s 1) (- e 1))))
                                (if (= w 0) (nl_gb_slow_w id args env) w)))))))))))))))
    ;; The store operations as builtins (ids 70-80).
    (defun nl_gb_wprim_w (id args env)
      (let* ((v (if (= id 82) (nl_gb_move_column args env) (nl_gb_wprim id args env))))
        (if (= v 0) (nl_gb_slow_w id args env) v)))
    ;; (nelisp--var-probe OP SYMBOL MARK): read one fact about a variable
    ;; without the operation-name dispatch of `nelisp--env-globals-op'.
    ;; OP 0 is the redirect object (entry slot 5) or nil, 1 the canonical
    ;; symbol, 2 the default value.  Anything it does not own (a non-symbol,
    ;; an alias cycle, a void default) answers MARK.  It reads only.
    (defun nl_vp_default (env canonical mark)
      (let* ((entry (nelisp_mirror_lookup_entry env canonical))
             (cell (nelisp_frame_stack_find_kind (+ env 32) canonical 1 0))
             (old (if (/= cell 0) (nl_cell_get_value_w cell 0)
                    (if (= entry 0) 2 (nl_ent_w entry 0)))))
        (if (= old 2) mark
          (if (= (wf_bytecode_w_unbound_p env old) 1) mark old))))
    (defun nl_vp_redirect (env canonical)
      (let* ((entry (nelisp_mirror_lookup_entry env canonical)))
        (if (= entry 0) (vw-nil) (nl_ent_w entry 5))))
    (defun nl_var_probe_w (args env)
      (let* ((op (wf_arg_word args 0))
             (name (nl_apply_list_nth args 1))
             (mark (wf_arg_word args 2))
             (tag (nl_val_tag name)))
        (if (if (= tag 4) 0 (/= tag 16)) mark
          (let ((canonical (nl_pa_canonical env name)))
            (if (= canonical 0) mark
              (if (= (vw-fixnum-sar op) 0) (nl_vp_redirect env canonical)
                (if (= (vw-fixnum-sar op) 1)
                    (if (= canonical name) (wf_arg_word args 1) canonical)
                  (nl_vp_default env canonical mark))))))))
    ;; (gb-find-nonascii B I END) has its own entry: an arm in `nl_gb_wprim_more'
    ;; would push that past `nelisp-argframe-walk-max-spec-size'.
    (defun nl_gb_nonascii_w (args env)
      (let* ((v 0))
        (seq
         (if (= (m5_list_len args 0) 3)
             (let* ((b (nl_gb_record (wf_arg_word args 0))))
               (if (= b 0) 0
                 (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)))
                   (if (= h 0) 0
                     (let* ((x (wf_arg_word args 1)) (y (wf_arg_word args 2))
                            (len (vw-fixnum-sar (ptr-read-u64 r 120))))
                       (if (vw-is fixnum x)
                           (if (vw-is fixnum y)
                               (if (>= (vw-fixnum-sar x) 0)
                                   (if (<= (vw-fixnum-sar x) len)
                                       (if (>= (vw-fixnum-sar y) 0)
                                           (if (<= (vw-fixnum-sar y) len)
                                               (setq v (vw-fixnum-shl (nl_gb_fnonascii r (ptr-read-u64 h 24) (vw-fixnum-sar x) (vw-fixnum-sar y))))
                                             0)
                                         0)
                                     0)
                                 0)
                             0)
                         0))))))
           0)
         (if (= v 0) (nl_gb_slow_w 82 args env) v))))
;; (nelisp--syntax-parse-run REGION ASCII SCAN END N OFFSET TARGETDEPTH
    ;; FLAGS STYLE-SYMBOL): the main loop of GNU syntax.c scan_sexps_forward
    ;; over text without a syntax property, mirroring
    ;; `emacs-syntax-table--parse-interval' (emacs-syntax-table.el).  SCAN is its
    ;; 14-slot state vector, updated in place.  REGION is a byte string or a
    ;; buffer record; ASCII is the 640-slot code cache.  FLAGS: bit 0
    ;; comment-end-can-be-escaped, bit 1 STOPBEFORE, bits 2-3 COMMENTSTOP
    ;; (0 nil, 1 non-nil, 2 `syntax-table').  Answers a non-ASCII character
    ;; missing from the cache (the caller fills it and calls again), else nil:
    ;; SCAN then tells how far it got; the Lisp loop continues from there.
    ;; The only allocation is the open-paren conses (`nelisp_cons_construct_w'
    ;; never collects, moves or answers failure).
    ;; GC: the SCAN stores need no barrier (non-moving, no poll in the leaf), so each new cons is in SCAN before a collection can start.
    ;; P: data 0, record 8 (0: string), ascii slots 16, offset 24, end 32,
    ;; n 40, targetdepth word 48, flags 56, style symbol word 64.
    (defun nl_sp_ch (p i)
      (let* ((r (ptr-read-u64 p 8)))
        (if (= r 0) (ptr-read-u8 (ptr-read-u64 p 0) i)
          (nl_gb_at r (ptr-read-u64 p 0) i))))
    ;; The raw syntax code of CH, -1 when the cache does not hold CH, -2 when
    ;; the slot is not a fixnum.
    (defun nl_sp_raw (p ch)
      (let* ((a (ptr-read-u64 p 16)))
        (if (< ch 128)
            (let* ((w (ptr-read-u64 a (* ch 8))))
              (if (vw-is fixnum w) (vw-fixnum-sar w) -2))
          (let* ((slot (+ 128 (logand ch 255))))
            (if (/= (ptr-read-u64 a (* slot 8)) (vw-fixnum-shl ch)) -1
              (let* ((w (ptr-read-u64 a (* (+ slot 256) 8))))
                (if (vw-is fixnum w) (vw-fixnum-sar w) -2)))))))
    ;; The end of the ASCII run from I: class below 7 inside a string or a
    ;; comment (LITERAL), else word, symbol and quote-prefix characters.
    (defun nl_sp_run (p i literal)
      (let* ((end (ptr-read-u64 p 32)) (go 1))
        (seq
         (while (if (= go 1) (< i end) 0)
           (let* ((ch (nl_sp_ch p i)))
             (if (>= ch 128) (setq go 0)
               (let* ((raw (nl_sp_raw p ch)))
                 (if (if (= literal 1) (if (>= raw 0) (< raw 7) 0)
                       (or (= raw 2) (= raw 3) (= raw 6)))
                     (setq i (+ i 1))
                   (setq go 0))))))
         i)))
    (defun nl_sp_style (a b)
      (let* ((v (logior (logand (shr a 21) 1) (logand (shr (logior a b) 22) 2))))
        (if (= v 0) (vw-nil) (vw-fixnum-shl v))))
    ;; `emacs-syntax-table--parse-comment-action': 0 none, 1 end, 2 nested,
    ;; 3 escape, 4 pending.
    (defun nl_sp_action (s raw pv sp)
      (let* ((incomment (ptr-read-u64 s 40)) (style (ptr-read-u64 s 48))
             (code (logand raw 255)))
        (if (if (vw-is t incomment) (if (vw-is nil style) (or (= raw 11) (= raw 12)) 0) 0)
            (if (= raw 12) 1 0)
          (let* ((endp (if (/= (logand pv 262144) 0) (if (/= (logand raw 524288) 0) 1 0) 0))
                 (pn (if (or (= sp 1) (= endp 1))
                         (if (/= (logand (logior raw pv) 4194304) 0) 1 0)
                       0))
                 (nested (if (vw-is fixnum incomment) 1 0)))
            (cond
             ((if (if (= code 14) (vw-isnt nil style) 0) (vw-isnt fixnum style) 0) 1)
             ((if (= endp 1) (if (= pn nested) (= (nl_sp_style pv raw) style) 0) 0) 1)
             ((if (= code 12)
                  (if (= (if (/= (logand raw 4194304) 0) 1 0) nested) (= (nl_sp_style raw 0) style) 0)
                0)
              1)
             ((if (= nested 1)
                  (or (if (if (= sp 1) (= pn 1) 0) (= (nl_sp_style raw pv) style) 0)
                      (if (if (= code 11) (/= (logand raw 4194304) 0) 0)
                          (= (nl_sp_style raw 0) style)
                        0))
                0)
              2)
             ((or (= code 9) (= code 10)) 3)
             ((or (/= (logand raw 262144) 0) (if (= nested 1) (/= (logand raw 65536) 0) 0)) 4)
             (t 0))))))
    ;; Move a pending token start to last-sexp and last-start, and clear it.
    (defun nl_sp_flush (s)
      (let* ((tok (ptr-read-u64 s 88)))
        (seq (if (vw-is fixnum tok)
                 (seq (ptr-write-u64 s 64 tok) (ptr-write-u64 s 72 tok))
               0)
             (ptr-write-u64 s 88 (vw-nil)))))
    (defun nl_sp_targetdepth (p s abs)
      (let* ((td (ptr-read-u64 p 48)))
        (if (if (/= td (vw-nil)) (= (ptr-read-u64 s 8) td) 0)
            (ptr-write-u64 s 104 (vw-fixnum-shl (+ abs 1)))
          0)))
    ;; Code outside strings and comments; answers the next index.
    (defun nl_sp_plain (p s i ch raw)
      (let* ((code (logand raw 255)) (abs (+ (ptr-read-u64 p 24) i))
             (absw (vw-fixnum-shl abs)) (rawword (vw-fixnum-shl raw))
             (flags (ptr-read-u64 p 56)) (cstop (logand (shr flags 2) 3)))
        (seq
         (cond
          ((or (= code 2) (= code 3))
           (seq (if (= (ptr-read-u64 s 88) (vw-nil)) (ptr-write-u64 s 88 absw) 0)
                (if (< raw 16) (setq i (- (nl_sp_run p (+ i 1) 0) 1)) 0)))
          ((= code 4)
           (seq (ptr-write-u64 s 8 (+ (ptr-read-u64 s 8) (vw-fixnum-delta 1)))
                (ptr-write-u64 s 24 (nelisp_cons_construct_w absw (ptr-read-u64 s 24) 0))
                (ptr-write-u64 s 64 (vw-nil)) (ptr-write-u64 s 72 (vw-nil)) (ptr-write-u64 s 88 (vw-nil))
                (nl_sp_targetdepth p s abs)))
          ((= code 5)
           (let* ((tok (ptr-read-u64 s 88)) (open (ptr-read-u64 s 24)))
             (seq (if (vw-is fixnum tok) (ptr-write-u64 s 72 tok) 0)
                  (ptr-write-u64 s 88 (vw-nil))
                  (ptr-write-u64 s 8 (- (ptr-read-u64 s 8) (vw-fixnum-delta 1)))
                  (if (< (ptr-read-u64 s 8) (ptr-read-u64 s 16))
                      (ptr-write-u64 s 16 (ptr-read-u64 s 8))
                    0)
                  (if (vw-is nil open) 0
                    (if (= (ptr-read-u64 (vw-addr cons open) 0) (vw-nil)) 0
                      (ptr-write-u64 s 72 (ptr-read-u64 (vw-addr cons open) 0))))
                  (ptr-write-u64 s 64 (ptr-read-u64 s 72))
                  (if (vw-is nil open) 0 (ptr-write-u64 s 24 (ptr-read-u64 (vw-addr cons open) 8)))
                  (nl_sp_targetdepth p s abs))))
          ((or (= code 9) (= code 10))
           (seq (ptr-write-u64 s 56 (vw-t)) (ptr-write-u64 s 96 rawword)
                (if (= (ptr-read-u64 s 88) (vw-nil)) (ptr-write-u64 s 88 absw) 0)))
          ((or (= code 7) (= code 15))
           (seq (nl_sp_flush s)
                (ptr-write-u64 s 32 (if (= code 15) (vw-t) (vw-fixnum-shl ch)))
                (ptr-write-u64 s 80 absw) (ptr-write-u64 s 72 absw)
                (if (= cstop 2) (ptr-write-u64 s 104 (+ absw 4)) 0)))
          ((or (= code 11) (= code 14))
           (seq (nl_sp_flush s)
                (ptr-write-u64 s 40 (if (if (= code 11) (/= (logand raw 4194304) 0) 0) (vw-fixnum-literal 1) (vw-t)))
                (ptr-write-u64 s 48 (if (= code 14) (ptr-read-u64 p 64) (nl_sp_style raw 0)))
                (ptr-write-u64 s 80 absw)
                (if (/= cstop 0) (ptr-write-u64 s 104 (+ absw 4)) 0)))
          ((if (= code 6) (/= (ptr-read-u64 s 88) (vw-nil)) 0) 0)
          (t (nl_sp_flush s)))
         (+ i 1))))
    (defun nl_sp_comment (p s i raw pv sp)
      (let* ((abs (+ (ptr-read-u64 p 24) i)) (rawword (vw-fixnum-shl raw))
             (flags (ptr-read-u64 p 56)) (action (nl_sp_action s raw pv sp))
             (incomment (ptr-read-u64 s 40)) (out raw))
        (seq
         (ptr-write-u64 s 56 (vw-nil))
         (cond
          ((= action 1)
           (if (if (vw-is fixnum incomment) (> incomment (vw-fixnum-literal 1)) 0)
               (ptr-write-u64 s 40 (- incomment (vw-fixnum-delta 1)))
             (seq (ptr-write-u64 s 40 (vw-nil)) (ptr-write-u64 s 80 (vw-nil)) (ptr-write-u64 s 48 (vw-nil))
                  (setq out 0)
                  (if (= (logand (shr flags 2) 3) 2)
                      (ptr-write-u64 s 104 (vw-fixnum-shl (+ abs 1)))
                    0))))
          ((= action 2) (ptr-write-u64 s 40 (+ incomment (vw-fixnum-delta 1))))
          ((= action 3)
           (if (or (= (logand flags 1) 1) (= (+ i 1) (ptr-read-u64 p 40)))
               (seq (ptr-write-u64 s 56 (vw-t)) (ptr-write-u64 s 96 rawword))
             0))
          ((= action 4) (ptr-write-u64 s 96 rawword))
          (t 0))
         out)))
    ;; One character CH with code RAW at index I; answers the next index.
    (defun nl_sp_step (p s i ch raw)
      (let* ((code (logand raw 255)) (abs (+ (ptr-read-u64 p 24) i))
             (absw (vw-fixnum-shl abs)) (flags (ptr-read-u64 p 56))
             (pending (ptr-read-u64 s 96))
             (pv (if (= pending (vw-nil)) 0 (vw-fixnum-sar pending)))
             (sp (if (/= (logand pv 65536) 0) (/= (logand raw 131072) 0) 0))
             (instr (ptr-read-u64 s 32)) (incomment (ptr-read-u64 s 40))
             (next (+ i 1)))
        (seq
         (ptr-write-u64 s 96 (vw-nil))
         (cond
          ((if (/= (ptr-read-u64 s 56) (vw-nil)) (or (= incomment (vw-nil)) (= (logand flags 1) 1)) 0)
           (seq (ptr-write-u64 s 56 (vw-nil))
                (if (if (= instr (vw-nil)) (if (= incomment (vw-nil)) (= (ptr-read-u64 s 88) (vw-nil)) 0) 0)
                    (ptr-write-u64 s 88 absw)
                  0)))
          ((if (or (/= instr (vw-nil)) (/= incomment (vw-nil))) (< raw 7) 0)
           (seq (ptr-write-u64 s 56 (vw-nil)) (setq next (nl_sp_run p (+ i 1) 1))))
          ((/= instr (vw-nil))
           (cond
            ((or (= code 9) (= code 10))
             (seq (ptr-write-u64 s 56 (vw-t)) (ptr-write-u64 s 96 (vw-fixnum-shl raw))))
            ((if (= instr (vw-t)) (= code 15) (if (= code 7) (= (vw-fixnum-shl ch) instr) 0))
             (seq (ptr-write-u64 s 32 (vw-nil)) (ptr-write-u64 s 80 (vw-nil))
                  (ptr-write-u64 s 64 (ptr-read-u64 s 72))
                  (if (= (logand (shr flags 2) 3) 2) (ptr-write-u64 s 104 (+ absw 4)) 0)))
            (t 0)))
          ((/= incomment (vw-nil)) (setq raw (nl_sp_comment p s i raw pv sp)))
          ((= sp 1)
           (let* ((open (ptr-read-u64 s 24)))
             (seq
              (if (if (= (logand pv 255) 4)
                      (if (vw-isnt nil open) (= (ptr-read-u64 (vw-addr cons open) 0) (- absw 4)) 0)
                    0)
                  (seq (ptr-write-u64 s 8 (- (ptr-read-u64 s 8) (vw-fixnum-delta 1)))
                       (ptr-write-u64 s 24 (ptr-read-u64 (vw-addr cons open) 8)))
                0)
              (ptr-write-u64 s 88 (vw-nil))
              (ptr-write-u64 s 80 (- absw 4))
              (ptr-write-u64 s 48 (nl_sp_style raw pv))
              (ptr-write-u64 s 40 (if (= (logand (logior raw pv) 4194304) 0) (vw-t) (vw-fixnum-literal 1)))
              (if (/= (logand (shr flags 2) 3) 0) (ptr-write-u64 s 104 (+ absw 4)) 0))))
          ((if (/= (logand raw 1048576) 0)
               (if (/= (ptr-read-u64 s 88) (vw-nil))
                   (if (or (= code 2) (= code 3) (= code 6) (= code 9) (= code 10)) 0 1)
                 1)
             0)
           (nl_sp_flush s))
          ((if (/= (logand flags 2) 0)
               (or (= code 4) (= code 7) (= code 15)
                   (if (= (ptr-read-u64 s 88) (vw-nil))
                       (or (= code 2) (= code 3) (= code 9) (= code 10))
                     0))
             0)
           (seq (ptr-write-u64 s 104 absw) (ptr-write-u64 s 96 pending)))
          (t (setq next (nl_sp_plain p s i ch raw))))
         (if (if (>= raw 65536)
                 (if (= (ptr-read-u64 s 104) (vw-nil))
                     (if (= (ptr-read-u64 s 40) (vw-nil))
                         (if (= (ptr-read-u64 s 56) (vw-nil))
                             (if (= sp 0) (/= (logand raw 327680) 0) 0)
                           0)
                       0)
                   0)
               0)
             (ptr-write-u64 s 96 (vw-fixnum-shl raw))
           0)
         next)))
    ;; Scan from SCAN's index to END of the P block, updating S.
    (defun nl_sp_loop (p s)
      (let* ((i (vw-fixnum-sar (ptr-read-u64 s 0))) (end (ptr-read-u64 p 32))
             (go 1) (res (vw-nil)))
        (seq
         (while (if (= go 1) (if (< i end) (= (ptr-read-u64 s 104) (vw-nil)) 0) 0)
           (let* ((ch (nl_sp_ch p i)) (raw (nl_sp_raw p ch)))
             (if (< raw 0)
                 (seq (if (= raw -1) (setq res (vw-fixnum-shl ch)) 0) (setq go 0))
               (setq i (nl_sp_step p s i ch raw)))))
         (ptr-write-u64 s 0 (vw-fixnum-shl i))
         (wf_dirty_escape)
         res)))
    ;; The slot words of vector word V holding at least N elements, or 0.
    (defun nl_sp_vec (v n)
      (if (if (vw-is vectorlike-only v) (> v 4096) 0)
          (let* ((header (ptr-read-u64 (vw-addr vectorlike-only v) 0)))
            (if (if (= (logand header 63) 8) (>= (sar header 8) n) 0) (+ (vw-addr vectorlike-only v) 8) 0))
        0))
    ;; 1 when the state words are of the shapes `nl_sp_step' handles.
    (defun nl_sp_state_p (s sym)
      (let* ((open (ptr-read-u64 s 24)) (instr (ptr-read-u64 s 32))
             (incomment (ptr-read-u64 s 40)) (style (ptr-read-u64 s 48))
             (pending (ptr-read-u64 s 96)))
        (if (vw-isnt fixnum (ptr-read-u64 s 0)) 0
          (if (if (vw-isnt fixnum (ptr-read-u64 s 8)) 1 (vw-isnt fixnum (ptr-read-u64 s 16))) 0
            (if (if (vw-is nil open) 0 (vw-isnt cons open)) 0
              (if (if (or (vw-is nil instr) (vw-is t instr)) 0 (vw-isnt fixnum instr)) 0
                (if (if (or (vw-is nil incomment) (vw-is t incomment)) 0 (vw-isnt fixnum incomment)) 0
                  (if (if (or (vw-is nil style) (= style sym)) 0 (vw-isnt fixnum style)) 0
                    (if (if (vw-is nil pending) 1 (vw-is fixnum pending)) 1 0)))))))))
    ;; Fill P from the arguments and run, or answer nil without any change.
    (defun nl_sp_start (p region args)
      (let* ((a (nl_sp_vec (wf_arg_word args 1) 640))
             (s (nl_sp_vec (wf_arg_word args 2) 14))
             (e (wf_arg_word args 3)) (n (wf_arg_word args 4))
             (o (wf_arg_word args 5)) (td (wf_arg_word args 6))
             (flags (wf_arg_word args 7)) (sym (wf_arg_word args 8)))
        (if (if (= a 0) 1 (= s 0)) (vw-nil)
          (if (or (vw-isnt fixnum e) (vw-isnt fixnum n) (vw-isnt fixnum o) (vw-isnt fixnum flags)) (vw-nil)
            (if (if (vw-is nil td) 0 (vw-isnt fixnum td)) (vw-nil)
              (if (= (nl_sp_state_p s sym) 0) (vw-nil)
                (let* ((end (vw-fixnum-sar e)) (i (vw-fixnum-sar (ptr-read-u64 s 0)))
                       (len 0))
                  (seq
                   (if (vw-is string region)
                       (let* ((h (vw-addr string region))
                              (nc (logand (ptr-read-u64 h 0) 9223372036854775807))
                              (nb (ptr-read-u64 h 8)))
                         (if (if (< nb 0) 1 (= nb nc))
                             (seq (setq len nc)
                                  (ptr-write-u64 p 0 (ptr-read-u64 h 24))
                                  (ptr-write-u64 p 8 0))
                           (setq len -1)))
                     (let* ((b (nl_gb_record region)))
                       (if (= b 0) (setq len -1)
                         (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r)))
                           (if (= h 0) (setq len -1)
                             (seq (setq len (vw-fixnum-sar (ptr-read-u64 r 120)))
                                  (ptr-write-u64 p 0 (ptr-read-u64 h 24))
                                  (ptr-write-u64 p 8 r)))))))
                   (if (if (< i 0) 1 (> end len)) (vw-nil)
                     (seq (ptr-write-u64 p 16 (+ a 0)) (ptr-write-u64 p 24 (vw-fixnum-sar o))
                          (ptr-write-u64 p 32 end) (ptr-write-u64 p 40 (vw-fixnum-sar n))
                          (ptr-write-u64 p 48 td) (ptr-write-u64 p 56 (vw-fixnum-sar flags))
                          (ptr-write-u64 p 64 sym)
                          (nl_sp_loop p s)))))))))))
    (defun nl_sp_run_w (args env)
      (if (/= (m5_list_len args 0) 9) (vw-nil)
        (nl_sp_start (alloc-bytes 72 8) (wf_arg_word args 0) args)))
    ;; (nelisp--syntax-scan-run BUFFER CODES STATE FLAGS): GNU syntax.c
    ;; scan_lists over a buffer without syntax properties, mirroring
    ;; `nelisp--cc03-scan' (prelude).  CODES is a 640-slot cache like the one
    ;; of `nelisp--syntax-parse-run'.  STATE is [FROM COUNT DEPTH MIN-DEPTH
    ;; LAST-GOOD MATHEXIT LO HI STATUS CHAR RUNS]; FLAGS bit 0 sexpflag, bit 1
    ;; ignore comments, bit 2 LO is not the start of the accessible text, bit 3
    ;; `forward-comment' over COUNT comments instead of lists, bit 4 a comment
    ;; end may be escaped.
    ;; RUNS is nil or a sorted vector of the `syntax-table' property runs of
    ;; LO..HI, four fixnums each: start, end, raw code, 0.  STATUS: 0 FROM is the answer, 1 the answer is nil,
    ;; 2 or 3 the caller looks for the comment ending at FROM (1 or 2
    ;; characters) and calls again, 4 CHAR is missing from CODES, 5 the Lisp
    ;; scanner does the whole call (errors included).  Nothing but STATE is
    ;; written and nothing is allocated.
    ;; P: data 0, record 8, codes 16, lo 24, hi 32, flags 40, from 48,
    ;; depth 56, min-depth 64, last-good 72, mathexit 80, found 88, lose 96,
    ;; status 104, char 112, count 120, run slots 128, runs 136, gap start
    ;; 144, gap end 152.  The gap is a stretch without a property run.
    ;; The index of the first run ending after POS.
    (defun nl_sc_find (p pos)
      (let* ((v (ptr-read-u64 p 128)) (a 0) (b (ptr-read-u64 p 136)))
        (seq
         (while (< a b)
           (let* ((m (sar (+ a b) 1)))
             (if (> (vw-fixnum-sar (ptr-read-u64 v (+ (shl m 5) 8))) pos)
                 (setq b m)
               (setq a (+ m 1)))))
         a)))
    ;; The raw code of the run holding POS; -1 after moving the gap to POS.
    (defun nl_sc_prop (p pos)
      (let* ((i (nl_sc_find p pos)) (n (ptr-read-u64 p 136))
             (v (ptr-read-u64 p 128))
             (s (if (< i n) (vw-fixnum-sar (ptr-read-u64 v (shl i 5)))
                  1152921504606846975)))
        (if (if (< i n) (>= pos s) 0)
            (vw-fixnum-sar (ptr-read-u64 v (+ (shl i 5) 16)))
          (seq (ptr-write-u64 p 144
                              (if (> i 0) (vw-fixnum-sar (ptr-read-u64 v (- (shl i 5) 24))) 0))
               (ptr-write-u64 p 152 s)
               -1))))
    (defun nl_sc_raw (p pos)
      (if (if (>= pos (ptr-read-u64 p 144)) (< pos (ptr-read-u64 p 152)) 0)
          (nl_sc_cached p pos)
        (let* ((r (nl_sc_prop p pos)))
          (if (>= r 0) r (nl_sc_cached p pos)))))
    (defun nl_sc_cached (p pos)
      (let* ((ch (nl_sp_ch p (- pos 1))) (raw (nl_sp_raw p ch)))
        (if (>= raw 0) raw
          (seq (if (= (ptr-read-u64 p 104) 0)
                   (seq (ptr-write-u64 p 104 (if (= raw -1) 4 5))
                        (ptr-write-u64 p 112 ch)
                        (ptr-write-u64 p 24 1152921504606846975)
                        (ptr-write-u64 p 32 0))
                 0)
               0))))
    (defun nl_sc_code (p pos) (logand (nl_sc_raw p pos) 255))
    (defun nl_sc_flags (p pos) (logand (shr (nl_sc_raw p pos) 16) 255))
    (defun nl_sc_style (main other)
      (logior (if (= (logand main 32) 0) 0 1)
              (if (= (logand (logior main other) 128) 0) 0 2)))
    (defun nl_sc_in (raw mask strict)
      (let* ((code (logand raw 255)))
        (if (< code 16)
            (if (= (logand (shr mask code) 1) 1)
                (if (= strict 1) (if (< raw 65536) 1 0) 1)
              0)
          0)))
    (defun nl_sc_skip_fwd (p from mask strict)
      (let* ((go 1))
        (seq
         (while (if (= go 1) (< from (ptr-read-u64 p 32)) 0)
           (if (= (nl_sc_in (nl_sc_raw p from) mask strict) 1)
               (setq from (+ from 1))
             (setq go 0)))
         from)))
    (defun nl_sc_skip_back (p from mask strict)
      (let* ((go 1))
        (seq
         (while (if (= go 1) (> from (ptr-read-u64 p 24)) 0)
           (if (= (nl_sc_in (nl_sc_raw p (- from 1)) mask strict) 1)
               (setq from (- from 1))
             (setq go 0)))
         from)))
    (defun nl_sc_quote_p (p pos)
      (let* ((code (nl_sc_code p pos)))
        (if (or (= code 9) (= code 10)) 1 0)))
    (defun nl_sc_escaped (p pos)
      (let* ((n 0) (q (- pos 1)) (go 1))
        (seq
         (while (if (= go 1) (>= q (ptr-read-u64 p 24)) 0)
           (if (= (nl_sc_quote_p p q) 1)
               (seq (setq n (+ n 1)) (setq q (- q 1)))
             (setq go 0)))
         (logand n 1))))
    ;; The length, style and nesting of a comment starting at Q, packed as
    ;; LEN + 4*STYLE + 16*NESTED, or 0 when it cannot nest in STYLE.
    (defun nl_sc_nest_start (p q style)
      (let* ((f (nl_sc_flags p q)))
        (if (if (/= (logand f 1) 0)
                (if (< (+ q 1) (ptr-read-u64 p 32))
                    (/= (logand (nl_sc_flags p (+ q 1)) 2) 0)
                  0)
              0)
            (let* ((f2 (nl_sc_flags p (+ q 1))))
              (if (if (/= (logand (logior f f2) 64) 0) (= (nl_sc_style f2 f) style) 0) 2 0))
          (if (= (nl_sc_code p q) 11)
              (if (if (/= (logand f 64) 0) (= (nl_sc_style f 0) style) 0) 1 0)
            0))))
    ;; The length of a comment end of STYLE at Q, or 0.
    (defun nl_sc_end_len (p q style nested)
      (let* ((f (nl_sc_flags p q)))
        (if (= style 256)
            (if (= (nl_sc_code p q) 14) 1 0)
          (if (if (/= (logand f 4) 0)
                  (if (< (+ q 1) (ptr-read-u64 p 32))
                      (let* ((f2 (nl_sc_flags p (+ q 1))))
                        (if (/= (logand f2 8) 0)
                            (if (= (nl_sc_style f f2) style)
                                (= nested (if (/= (logand (logior f f2) 64) 0) 1 0))
                              0)
                          0))
                    0)
                0)
              2
            (if (if (= (nl_sc_code p q) 12)
                    (if (= (nl_sc_style f 0) style)
                        (if (= nested (if (/= (logand f 64) 0) 1 0))
                            ;; GNU `comment-end-can-be-escaped' (flag 16).
                            (if (= (logand (ptr-read-u64 p 40) 16) 0) 1
                              (= (nl_sc_escaped p q) 0))
                          0)
                      0)
                  0)
                1 0)))))
    ;; The position after the comment body starting at Q, or 0.
    (defun nl_sc_comment_end (p q style nested)
      (let* ((depth 1) (end 0))
        (seq
         (while (if (= end 0) (< q (ptr-read-u64 p 32)) 0)
           (let* ((len (nl_sc_end_len p q style nested)))
             (if (> len 0)
                 (seq (setq depth (- depth 1)) (setq q (+ q len))
                      (if (= depth 0) (setq end q) 0))
               (let* ((start (if (= nested 1) (nl_sc_nest_start p q style) 0)))
                 (if (> start 0)
                     (seq (setq depth (+ depth 1)) (setq q (+ q start)))
                   ;; syntax.c forw_comment: with `comment-end-can-be-escaped'
                   ;; (flag 16) an escape also takes the next character.
                   (setq q (+ q (if (if (/= (logand (ptr-read-u64 p 40) 16) 0)
                                        (= (nl_sc_quote_p p q) 1)
                                      0)
                                    2
                                  1))))))))
         end)))
;; GNU back_comment for a one-character, non-nested end of STYLE at FROM:
    ;; the comment's start, 0 when nothing there starts one, or -1 when only a
    ;; forward parse or the Lisp matcher can tell (two-character markers,
    ;; fences, mixed quotes or styles, a starter inside a string, the edge of a
    ;; partial window).  P word 160 holds the start found, 168 the open quote
    ;; character plus 1.
    ;; Slot 168 is 0, the open quote's character plus one, or 4294967295
    ;; once two kinds of quote have crossed, which matters only if a comment
    ;; starter turns up later.
    (defun nl_sc_back_quote (p q)
      (let* ((c (+ (nl_sp_ch p (- q 1)) 1)) (open (ptr-read-u64 p 168)))
        (ptr-write-u64 p 168 (if (= open 0) c (if (= open c) 0 4294967295)))))
    ;; Non-nil when the character at Q and its right neighbour are the two
    ;; characters of a comment starter or ender.
    (defun nl_sc_back_pair (p q raw)
      (let* ((right (nl_sc_raw p (+ q 1))))
        (if (if (/= (logand raw 65536) 0) (/= (logand right 131072) 0) 0) 1
          (if (/= (logand raw 262144) 0) (/= (logand right 524288) 0) 0))))
    ;; The next position to look at before Q, 0 to stop, -1 to give up.
    (defun nl_sc_back_step (p q style)
      (let* ((raw (nl_sc_raw p q)) (code (logand raw 255))
             (f (logand (shr raw 16) 255))
             (same (if (= (logand f 64) 0) (= (nl_sc_style f 0) style) 0)))
        (if (if (/= (logand f 15) 0) (= (nl_sc_back_pair p q raw) 1) 0) -1
          (if (if (or (= code 4) (= code 7) (= code 11) (= code 12))
                  (= (nl_sc_escaped p q) 1)
                0)
              (if (= code 12) -1 (- q 1))
            (cond
             ((or (= code 14) (= code 15)) -1)
             ((= code 7) (seq (nl_sc_back_quote p q) (- q 1)))
             ((= code 11)
              (if (= same 1)
                  (if (= (ptr-read-u64 p 168) 0)
                      (seq (ptr-write-u64 p 160 q) (- q 1))
                    -1)
                (- q 1)))
             ((= code 12)
              (if (= same 1) 0
                (if (if (= (ptr-read-u64 p 160) 0)
                        (= (nl_sp_ch p (- q 1)) 10)
                      0)
                    (- q 1)
                  -1)))
             ((= code 4) (nl_sc_back_open p q style))
             (t (- q 1)))))))
    ;; GNU may stop at an open parenthesis in column 0.  That changes nothing
    ;; when the newline before it ends a comment of STYLE anyway.
    (defun nl_sc_back_open (p q style)
      (if (<= q (ptr-read-u64 p 24)) (- q 1)
        (if (/= (nl_sp_ch p (- q 2)) 10) (- q 1)
          (let* ((raw (nl_sc_raw p (- q 1))) (f (logand (shr raw 16) 255)))
            (if (if (= (logand raw 255) 12)
                    (if (= (logand f 79) 0) (= (nl_sc_style f 0) style) 0)
                  0)
                (- q 1)
              -1)))))
    (defun nl_sc_comment_back (p from style)
      (let* ((q (- from 1)) (go 1) (res 0))
        (seq
         (ptr-write-u64 p 160 0)
         (ptr-write-u64 p 168 0)
         (while (if (= go 1) (>= q (ptr-read-u64 p 24)) 0)
           (let* ((next (nl_sc_back_step p q style)))
             (if (> next 0) (setq q next)
               (seq (setq res next) (setq go 0)))))
         (if (if (= go 1) (/= (logand (ptr-read-u64 p 40) 4) 0) 0)
             -1
           (if (< res 0) -1 (ptr-read-u64 p 160))))))
    ;; A comment end at FROM, going back: the position to continue from.
    (defun nl_sc_end_back (p from style nested two)
      (let* ((r (if (if (= two 0) (= nested 0) 0)
                    (nl_sc_comment_back p from style)
                  -1)))
        (if (> r 0) r
          (seq (if (< r 0)
                   (if (= (ptr-read-u64 p 104) 0)
                       (ptr-write-u64 p 104 (+ two 2))
                     0)
                 0)
               from))))
    (defun nl_sc_found (p) (ptr-write-u64 p 88 1))
    (defun nl_sc_lose (p) (ptr-write-u64 p 96 1))
    (defun nl_sc_open (p step)
      (let* ((depth (+ (ptr-read-u64 p 56) step)))
        (seq (ptr-write-u64 p 56 depth)
             (if (= depth 0) (nl_sc_found p)
               (if (< depth (ptr-read-u64 p 64)) (nl_sc_lose p) 0)))))
    ;; Forward: the rest of a symbol starting before FROM.
    (defun nl_sc_word_fwd (p from)
      (let* ((go 1))
        (seq
         (while (if (= go 1) (< from (ptr-read-u64 p 32)) 0)
           (let* ((code (nl_sc_code p from)))
             (if (or (= code 9) (= code 10))
                 (seq (setq from (+ from 1))
                      (if (>= from (ptr-read-u64 p 32))
                          (seq (nl_sc_lose p) (setq go 0))
                        (setq from (+ from 1))))
               (if (or (= code 2) (= code 3) (= code 6))
                   (setq from (+ from 1))
                 (setq go 0)))))
         from)))
    (defun nl_sc_string_fwd (p from code c)
      (let* ((go 1))
        (seq
         (while (= go 1)
           (seq
            (if (< from (ptr-read-u64 p 32))
                (setq from (nl_sc_skip_fwd p from 31103 0))
              0)
            (if (>= from (ptr-read-u64 p 32))
                (seq (nl_sc_lose p) (setq go 0))
              (let* ((c2 (nl_sp_ch p (- from 1))) (cc (nl_sc_code p from)))
                (if (if (= code 7) (if (= c2 c) (= cc 7) 0) (= cc 15))
                    (setq go 0)
                  (if (or (= cc 9) (= cc 10))
                      (setq from (+ from 2))
                    (setq from (+ from 1))))))))
         (+ from 1))))
    (defun nl_sc_math (p back)
      (if (= (ptr-read-u64 p 80) 1)
          (seq (ptr-write-u64 p 80 0) (nl_sc_open p -1))
        (seq (ptr-write-u64 p 80 1)
             (ptr-write-u64 p 56 (+ (ptr-read-u64 p 56) 1))
             (if (= (ptr-read-u64 p 56) 0) (nl_sc_found p)
               (if (= back 0) (ptr-write-u64 p 80 0) 0)))))
    ;; One significant forward character, code CODE already consumed.
    (defun nl_sc_fwd_code (p from code c style nested)
      (let* ((sexp (logand (ptr-read-u64 p 40) 1))
             (ignore (logand (ptr-read-u64 p 40) 2)))
        (seq
         (cond
          ((or (= code 9) (= code 10) (= code 2) (= code 3))
           (seq (if (or (= code 9) (= code 10))
                    (if (>= from (ptr-read-u64 p 32)) (nl_sc_lose p) (setq from (+ from 1)))
                  0)
                (if (if (= (ptr-read-u64 p 96) 0) (if (= (ptr-read-u64 p 56) 0) (= sexp 1) 0) 0)
                    (seq (setq from (nl_sc_word_fwd p from))
                         (if (= (ptr-read-u64 p 96) 0) (nl_sc_found p) 0))
                  0)))
          ((or (= code 11) (= code 14))
           (if (/= ignore 0)
               (let* ((e (nl_sc_comment_end p from (if (= code 14) 256 style)
                                            (if (= code 14) 0 nested))))
                 (if (> e 0) (setq from e)
                   (seq (setq from (ptr-read-u64 p 32))
                        (if (= (ptr-read-u64 p 56) 0) (nl_sc_found p) (nl_sc_lose p)))))
             0))
          ((= code 8)
           (if (= sexp 1)
               (seq (if (if (< from (ptr-read-u64 p 32)) (= c (nl_sp_ch p (- from 1))) 0)
                        (setq from (+ from 1))
                      0)
                    (nl_sc_math p 0))
             0))
          ((= code 4)
           (seq (ptr-write-u64 p 56 (+ (ptr-read-u64 p 56) 1))
                (if (= (ptr-read-u64 p 56) 0) (nl_sc_found p) (ptr-write-u64 p 80 0))))
          ((= code 5) (nl_sc_open p -1))
          ((or (= code 7) (= code 15))
           (seq (setq from (nl_sc_string_fwd p from code c))
                (if (= (ptr-read-u64 p 96) 0)
                    (if (if (= (ptr-read-u64 p 56) 0) (= sexp 1) 0) (nl_sc_found p) 0)
                  0)))
          (t 0))
         (ptr-write-u64 p 48 from))))
    (defun nl_sc_fwd (p)
      (let* ((from (ptr-read-u64 p 48)) (depth (ptr-read-u64 p 56))
             (flags (ptr-read-u64 p 40))
             (mask (if (= (logand flags 1) 1) (if (= depth 0) 4163 4175) 4431))
             (n (nl_sc_skip_fwd p from mask 1)))
        (seq
         (if (> n from)
             (seq (if (= depth (ptr-read-u64 p 64)) (ptr-write-u64 p 72 (- n 1)) 0)
                  (setq from n))
           0)
         (if (< from (ptr-read-u64 p 32))
             (let* ((raw (nl_sc_raw p from)) (code (logand raw 255))
                    (f (logand (shr raw 16) 255)) (c (nl_sp_ch p (- from 1)))
                    (style (nl_sc_style f 0)) (nested (if (/= (logand f 64) 0) 1 0)))
               (seq
                (if (= depth (ptr-read-u64 p 64)) (ptr-write-u64 p 72 from) 0)
                (setq from (+ from 1))
                (if (if (< from (ptr-read-u64 p 32))
                        (if (/= (logand flags 2) 0) (/= (logand f 1) 0) 0)
                      0)
                    (let* ((f2 (nl_sc_flags p from)))
                      (if (/= (logand f2 2) 0)
                          (seq (setq code 11)
                               (setq style (nl_sc_style f2 f))
                               (if (/= (logand f2 64) 0) (setq nested 1) 0)
                               (setq from (+ from 1)))
                        0))
                  0)
                (if (= (logand f 16) 0)
                    (nl_sc_fwd_code p from code c style nested)
                  (ptr-write-u64 p 48 from))))
           (ptr-write-u64 p 48 from)))))
    ;; Backward: the rest of a symbol ending at FROM.
    (defun nl_sc_word_back (p from)
      (let* ((go 1))
        (seq
         (while (if (= go 1) (> from (ptr-read-u64 p 24)) 0)
           (let* ((m (nl_sc_skip_back p from 76 0)))
             (seq
              (if (if (< m from) (> m (ptr-read-u64 p 24)) 0)
                  (if (= (nl_sc_quote_p p (- m 1)) 1) (setq m (+ m 1)) 0)
                0)
              (setq from m)
              (if (> from (ptr-read-u64 p 24))
                  (let* ((cc (nl_sc_code p (- from 1))))
                    (if (= cc 12) (setq go 0)
                      (if (= (nl_sc_escaped p (- from 1)) 1)
                          (setq from (- from 2))
                        (if (or (= cc 2) (= cc 3) (= cc 6))
                            (setq from (- from 1))
                          (setq go 0)))))
                0))))
         from)))
    ;; A string (CODE 7) or fence (14, 15) whose end is at FROM.
    (defun nl_sc_string_back (p from code c)
      (let* ((go 1))
        (seq
         (while (= go 1)
           (if (<= from (ptr-read-u64 p 24))
               (seq (nl_sc_lose p) (setq go 0))
             (seq
              (if (= code 7) (setq from (nl_sc_skip_back p from 31103 0)) 0)
              (if (<= from (ptr-read-u64 p 24))
                  (seq (nl_sc_lose p) (setq go 0))
                (seq
                 (setq from (- from 1))
                 (if (= code 7)
                     (if (= (nl_sp_ch p (- from 1)) c)
                         (if (= (nl_sc_code p from) 7)
                             (if (= (nl_sc_escaped p from) 0) (setq go 0) 0)
                           0)
                       0)
                   (if (= (nl_sc_escaped p from) 0)
                       (if (= (nl_sc_code p from) code) (setq go 0) 0)
                     0)))))))
         from)))
    (defun nl_sc_bwd_code (p from code c style nested two)
      (let* ((sexp (logand (ptr-read-u64 p 40) 1))
             (ignore (logand (ptr-read-u64 p 40) 2)))
        (seq
         (cond
          ((or (= code 2) (= code 3) (= code 9) (= code 10))
           (if (if (= (ptr-read-u64 p 56) 0) (= sexp 1) 0)
               (seq (setq from (nl_sc_word_back p from)) (nl_sc_found p))
             0))
          ((= code 8)
           (if (= sexp 1)
               (seq (if (if (> from (ptr-read-u64 p 24)) (= c (nl_sp_ch p (- from 2))) 0)
                        (setq from (- from 1))
                      0)
                    (nl_sc_math p 1))
             0))
          ((= code 5)
           (seq (ptr-write-u64 p 56 (+ (ptr-read-u64 p 56) 1))
                (if (= (ptr-read-u64 p 56) 0) (nl_sc_found p) 0)))
          ((= code 4) (nl_sc_open p -1))
          ((= code 12)
           (if (/= ignore 0)
               (setq from (nl_sc_end_back p from style nested two))
             0))
          ((or (= code 14) (= code 15))
           (seq (setq from (nl_sc_string_back p from code c))
                (if (= (ptr-read-u64 p 96) 0)
                    (if (if (= code 15) (if (= (ptr-read-u64 p 56) 0) (= sexp 1) 0) 0)
                        (nl_sc_found p)
                      0)
                  0)))
          ((= code 7)
           (seq (setq from (nl_sc_string_back p from code c))
                (if (= (ptr-read-u64 p 96) 0)
                    (if (if (= (ptr-read-u64 p 56) 0) (= sexp 1) 0) (nl_sc_found p) 0)
                  0)))
          (t 0))
         (ptr-write-u64 p 48 from))))
    (defun nl_sc_bwd (p)
      (let* ((from (ptr-read-u64 p 48)) (depth (ptr-read-u64 p 56))
             (flags (ptr-read-u64 p 40))
             (mask (+ (if (= (logand flags 1) 1) (if (= depth 0) 67 79) 335)
                      (if (= (logand flags 2) 0) 4096 0)))
             (m (nl_sc_skip_back p from mask 1)))
        (seq
         (if (< m from)
             (seq
              (if (> m (ptr-read-u64 p 24))
                  (if (= (nl_sc_quote_p p (- m 1)) 1) (setq m (+ m 1)) 0)
                0)
              (if (< m from)
                  (seq (if (= depth (ptr-read-u64 p 64)) (ptr-write-u64 p 72 m) 0)
                       (setq from m))
                0))
           0)
         (if (> from (ptr-read-u64 p 24))
             (let* ((q (- from 1)) (raw (nl_sc_raw p q)) (code (logand raw 255))
                    (f (logand (shr raw 16) 255)) (c (nl_sp_ch p (- q 1)))
                    (style (if (= code 12) (nl_sc_style f 0) 0))
                    (nested (if (/= (logand f 64) 0) 1 0)) (two 0) (skip 0))
               (seq
                (setq from q)
                (if (= depth (ptr-read-u64 p 64)) (ptr-write-u64 p 72 from) 0)
                (if (if (> from (ptr-read-u64 p 24))
                        (if (/= (logand flags 2) 0) (/= (logand f 8) 0) 0)
                      0)
                    (let* ((f2 (nl_sc_flags p (- from 1))))
                      (if (/= (logand f2 4) 0)
                          (seq (setq from (- from 1)) (setq code 12) (setq two 1)
                               (setq style (nl_sc_style f2 f))
                               (if (/= (logand f2 64) 0) (setq nested 1) 0))
                        0))
                  0)
                (if (if (/= code 12) (= (nl_sc_escaped p from) 1) 0)
                    (seq (setq from (- from 1)) (setq code 2))
                  (if (/= (logand f 16) 0) (setq skip 1) 0))
                (if (= skip 0)
                    (nl_sc_bwd_code p from code c style nested two)
                  (ptr-write-u64 p 48 from))))
           (ptr-write-u64 p 48 from)))))
    ;; One group of COUNT: characters until found, lost or out of text.
    (defun nl_sc_group (p back)
      (seq
       (while (if (= (ptr-read-u64 p 88) 0)
                  (if (= (ptr-read-u64 p 96) 0)
                      (if (= (ptr-read-u64 p 104) 0)
                          (if (= back 1)
                              (> (ptr-read-u64 p 48) (ptr-read-u64 p 24))
                            (< (ptr-read-u64 p 48) (ptr-read-u64 p 32)))
                        0)
                    0)
                0)
         (if (= back 1) (nl_sc_bwd p) (nl_sc_fwd p)))
       0))
    (defun nl_sc_loop (p)
      (let* ((go 1))
        (seq
         (while (if (= go 1) (/= (ptr-read-u64 p 120) 0) 0)
           (let* ((count (ptr-read-u64 p 120)) (back (if (< count 0) 1 0)))
             (seq
              (ptr-write-u64 p 88 0)
              (nl_sc_group p back)
              (if (/= (ptr-read-u64 p 104) 0)
                  (setq go 0)
                (if (= (ptr-read-u64 p 96) 1)
                    (seq (ptr-write-u64 p 104 5) (setq go 0))
                  (if (= (ptr-read-u64 p 88) 1)
                      (ptr-write-u64 p 120 (if (= back 1) (+ count 1) (- count 1)))
                    (seq (ptr-write-u64 p 104 (if (= (ptr-read-u64 p 56) 0) 1 5))
                         (setq go 0))))))))
         0)))
    ;; `forward-comment' (FLAGS bit 3): GNU syntax.c Fforward_comment over
    ;; COUNT comments.  STATUS as in the list scan: 0 the answer is t, 1 nil.
    ;; One comment forward; P word 88 says whether one was skipped.
    (defun nl_sc_fc_fwd (p)
      (let* ((from (ptr-read-u64 p 48)) (go 1) (code 0) (style 0) (nested 0) (c 0))
        (seq
         (while (if (= go 1) (= (ptr-read-u64 p 104) 0) 0)
           (if (>= from (ptr-read-u64 p 32)) (setq go 2)
             (let* ((raw (nl_sc_raw p from)) (f (logand (shr raw 16) 255)))
               (seq
                (setq code (logand raw 255))
                (setq c (nl_sp_ch p (- from 1)))
                (setq style (nl_sc_style f 0))
                (setq nested (if (/= (logand f 64) 0) 1 0))
                (setq from (+ from 1))
                (if (if (< from (ptr-read-u64 p 32)) (/= (logand f 1) 0) 0)
                    (let* ((f2 (nl_sc_flags p from)))
                      (if (/= (logand f2 2) 0)
                          (seq (setq code 11)
                               (setq style (nl_sc_style f2 f))
                               (if (/= (logand f2 64) 0) (setq nested 1) 0)
                               (setq from (+ from 1)))
                        0))
                  0)
                (if (if (= code 0) 1 (if (= code 12) (= c 10) 0)) 0 (setq go 0))))))
         (if (/= (ptr-read-u64 p 104) 0) 0
           (if (= go 2) (ptr-write-u64 p 48 from)
             (if (if (= code 11) 1 (= code 14))
                 (let* ((e (nl_sc_comment_end p from (if (= code 14) 256 style)
                                              (if (= code 14) 0 nested))))
                   (if (/= (ptr-read-u64 p 104) 0) 0
                     (if (> e 0) (seq (ptr-write-u64 p 48 e) (nl_sc_found p))
                       (ptr-write-u64 p 48 (ptr-read-u64 p 32)))))
               (ptr-write-u64 p 48 (- from 1))))))))
    ;; The start of the comment fence matching the one at FROM, or 0.
    (defun nl_sc_fc_fence (p from)
      (let* ((q (- from 1)) (found 0))
        (seq
         (while (if (= found 0) (>= q (ptr-read-u64 p 24)) 0)
           (if (if (= (nl_sc_code p q) 14) (= (nl_sc_escaped p q) 0) 0)
               (setq found q)
             (setq q (- q 1))))
         found)))
    ;; One comment backward.  A two-character or nested end is status 2 or 3,
    ;; as in the list scan: the caller finds its start and calls again.
    (defun nl_sc_fc_bwd (p)
      (let* ((from (ptr-read-u64 p 48)) (go 1))
        (while (if (= go 1) (= (ptr-read-u64 p 104) 0) 0)
          (if (<= from (ptr-read-u64 p 24))
              (seq (setq go 0) (ptr-write-u64 p 48 (ptr-read-u64 p 24)))
            (let* ((q (- from 1)) (quoted (nl_sc_escaped p q)) (raw (nl_sc_raw p q))
                   (code (logand raw 255)) (f (logand (shr raw 16) 255))
                   (c (nl_sp_ch p (- q 1)))
                   (style (if (= code 12) (nl_sc_style f 0) 0))
                   (nested (if (/= (logand f 64) 0) 1 0)) (two 0))
              (seq
               (setq from q)
               (if (if (> from (ptr-read-u64 p 24)) (/= (logand f 8) 0) 0)
                   (let* ((f2 (nl_sc_flags p (- from 1))))
                     (if (if (/= (logand f2 4) 0) (= (nl_sc_escaped p (- from 1)) 0) 0)
                         (seq (setq from (- from 1)) (setq code 12) (setq two 1)
                              (setq style (nl_sc_style f2 f))
                              (if (/= (logand f2 64) 0) (setq nested 1) 0))
                       0))
                 0)
               (cond
                ((= code 14)
                 (let* ((start (nl_sc_fc_fence p from)))
                   (seq (setq go 0)
                        (if (= (ptr-read-u64 p 104) 0)
                            (if (> start 0)
                                (seq (ptr-write-u64 p 48 start) (nl_sc_found p))
                              (ptr-write-u64 p 48 (+ from 1)))
                          0))))
                ((= code 12)
                 (let* ((r (if (if (= quoted 1) (/= (logand (ptr-read-u64 p 40) 16) 0) 0) 0
                             (if (if (= two 0) (= nested 0) 0)
                                 (nl_sc_comment_back p from style)
                               -1))))
                   (if (/= (ptr-read-u64 p 104) 0) 0
                     (if (> r 0)
                         (seq (setq go 0) (ptr-write-u64 p 48 r) (nl_sc_found p))
                       (if (< r 0)
                           (seq (ptr-write-u64 p 48 from) (ptr-write-u64 p 104 (+ two 2)))
                         (if (= c 10) 0
                           (seq (setq go 0)
                                (ptr-write-u64 p 48 (+ from (+ 1 two))))))))))
                ((if (= code 0) (= quoted 0) 0) 0)
                (t (seq (setq go 0) (ptr-write-u64 p 48 (+ from 1)))))))))))
    (defun nl_sc_fc_loop (p)
      (let* ((go 1))
        (seq
         (while (if (= go 1) (/= (ptr-read-u64 p 120) 0) 0)
           (let* ((count (ptr-read-u64 p 120)))
             (seq
              (ptr-write-u64 p 88 0)
              (if (< count 0) (nl_sc_fc_bwd p) (nl_sc_fc_fwd p))
              (if (/= (ptr-read-u64 p 104) 0) (setq go 0)
                (if (= (ptr-read-u64 p 88) 1)
                    (ptr-write-u64 p 120 (if (< count 0) (+ count 1) (- count 1)))
                  (seq (ptr-write-u64 p 104 1) (setq go 0)))))))
         0)))
    ;; Run P and write STATE (slot words at S).
    (defun nl_sc_run (p s)
      (seq
       (if (= (logand (ptr-read-u64 p 40) 8) 0) (nl_sc_loop p) (nl_sc_fc_loop p))
       (let* ((status (ptr-read-u64 p 104)))
         (seq
          (if (= status 4)
              (ptr-write-u64 s 72 (vw-fixnum-shl (ptr-read-u64 p 112)))
            (seq (ptr-write-u64 s 0 (vw-fixnum-shl (ptr-read-u64 p 48)))
                 (ptr-write-u64 s 8 (vw-fixnum-shl (ptr-read-u64 p 120)))
                 (ptr-write-u64 s 16 (vw-fixnum-shl (ptr-read-u64 p 56)))
                 (ptr-write-u64 s 32 (vw-fixnum-shl (ptr-read-u64 p 72)))
                 (ptr-write-u64 s 40 (vw-fixnum-shl (ptr-read-u64 p 80)))))
          (ptr-write-u64 s 64 (vw-fixnum-shl status))
          (wf_dirty_escape)
          (vw-nil)))))
    ;; 1 when the eight argument slots of STATE are fixnums.
    (defun nl_sc_fix_p (s n)
      (let* ((ok 1) (i 0))
        (seq
         (while (< i n)
           (seq (if (vw-is fixnum (ptr-read-u64 s (* i 8))) 0 (setq ok 0))
                (setq i (+ i 1))))
         ok)))
    ;; Set up P for the run vector word V; 0 when its shape is wrong.
    (defun nl_sc_runs (p v)
      (seq
       (ptr-write-u64 p 128 0)
       (ptr-write-u64 p 136 0)
       (ptr-write-u64 p 144 0)
       (ptr-write-u64 p 152 1152921504606846975)
       (if (vw-is nil v) 1
         (let* ((slots (nl_sp_vec v 4)))
           (if (= slots 0) 0
             (let* ((len (sar (ptr-read-u64 (vw-addr vectorlike-only v) 0) 8)))
               (if (= (nl_sc_fix_p slots len) 0) 0
                 (seq (ptr-write-u64 p 128 slots)
                      (ptr-write-u64 p 136 (vw-fixnum-sar len))
                      (ptr-write-u64 p 152 0)
                      1))))))))
    (defun nl_sc_start (p record args)
      (let* ((codes (nl_sp_vec (wf_arg_word args 1) 640))
             (s (nl_sp_vec (wf_arg_word args 2) 11))
             (flags (wf_arg_word args 3))
             (b (nl_gb_record record)))
        (if (if (= codes 0) 1 (if (= s 0) 1 (= b 0))) (vw-nil)
          (if (vw-isnt fixnum flags) (vw-nil)
            (if (if (= (nl_sc_fix_p s 8) 0) 1 (= (nl_sc_runs p (ptr-read-u64 s 80)) 0)) (vw-nil)
              (let* ((r (vw-addr vectorlike-only b)) (h (nl_gb_ok r))
                     (from (vw-fixnum-sar (ptr-read-u64 s 0)))
                     (lo (vw-fixnum-sar (ptr-read-u64 s 48))) (hi (vw-fixnum-sar (ptr-read-u64 s 56))))
                (if (= h 0) (vw-nil)
                  (if (if (< lo 1) 1
                        (if (< from lo) 1
                          (if (> from hi) 1 (> hi (+ (vw-fixnum-sar (ptr-read-u64 r 120)) 1)))))
                      (vw-nil)
                    (seq
                     (ptr-write-u64 p 0 (ptr-read-u64 h 24))
                     (ptr-write-u64 p 8 r)
                     (ptr-write-u64 p 16 codes)
                     (ptr-write-u64 p 24 lo)
                     (ptr-write-u64 p 32 hi)
                     (ptr-write-u64 p 40 (vw-fixnum-sar flags))
                     (ptr-write-u64 p 48 from)
                     (ptr-write-u64 p 120 (vw-fixnum-sar (ptr-read-u64 s 8)))
                     (ptr-write-u64 p 56 (vw-fixnum-sar (ptr-read-u64 s 16)))
                     (ptr-write-u64 p 64 (vw-fixnum-sar (ptr-read-u64 s 24)))
                     (ptr-write-u64 p 72 (vw-fixnum-sar (ptr-read-u64 s 32)))
                     (ptr-write-u64 p 80 (vw-fixnum-sar (ptr-read-u64 s 40)))
                     (ptr-write-u64 p 88 0)
                     (ptr-write-u64 p 96 0)
                     (ptr-write-u64 p 104 0)
                     (nl_sc_run p s))))))))))
    (defun nl_sc_run_w (args env)
      (if (/= (m5_list_len args 0) 4) (vw-nil)
        (nl_sc_start (alloc-bytes 176 8) (wf_arg_word args 0) args)))
    ;; split-string, string-lines and the identity case of mapconcat.
    ;; A separator or TRIM that is a sequence of at most eight bytes or
    ;; ASCII classes, each optionally repeated, where greedy matching never
    ;; needs to back up, is matched here; anything else answers t and the
    ;; Lisp definition runs.  Nothing is changed before t is answered.
    ;; A pattern block: +0 element count, +8 non-ASCII flag, then 56 bytes per
    ;; element: minimum, repeated, literal byte or -1, 256-bit map.
    (defun nl_ssp_has (el c)
      (logand (sar (ptr-read-u64 el (+ 24 (* 8 (sar c 6)))) (logand c 63)) 1))
    (defun nl_ssp_set (el c)
      (let* ((at (+ 24 (* 8 (sar c 6)))))
        (ptr-write-u64 el at (logior (ptr-read-u64 el at) (shl 1 (logand c 63))))))
    ;; Under case folding a letter of EL stands for both cases.
    (defun nl_ssp_fold (pat el)
      (let* ((c 65))
        (while (<= c 90)
          (seq
           (if (or (= (nl_ssp_has el c) 1) (= (nl_ssp_has el (+ c 32)) 1))
               (seq (nl_ssp_set el c) (nl_ssp_set el (+ c 32))
                    (ptr-write-u64 el 16 -1)
                    (ptr-write-u64 pat 8 (logior (ptr-read-u64 pat 8) 2)))
             0)
           (setq c (+ c 1))))))
    ;; Parse the class that starts after "[" at I; the index after "]", or -1.
    (defun nl_ssp_class (el data i n)
      (let* ((done 0) (first 1))
        (seq
         (while (= done 0)
           (if (>= i n) (setq done -1)
             (let* ((c (ptr-read-u8 data i)))
               (cond
                ((= c 93) (if (= first 1) (setq done -1) (seq (setq done 1) (setq i (+ i 1)))))
                ((or (>= c 128) (and (= c 94) (= first 1))) (setq done -1))
                ((if (and (= c 91) (< (+ i 1) n)) (= (ptr-read-u8 data (+ i 1)) 58) 0) (setq done -1))
                (t
                 (let* ((last c) (step 1))
                   (seq
                    (if (if (< (+ i 2) n)
                            (if (= (ptr-read-u8 data (+ i 1)) 45)
                                (/= (ptr-read-u8 data (+ i 2)) 93) 0) 0)
                        (seq (setq last (ptr-read-u8 data (+ i 2))) (setq step 3))
                      0)
                    (if (or (>= last 128) (< last c)) (setq done -1)
                      (while (<= c last)
                        (seq (nl_ssp_set el c)
                             (setq c (+ c 1)))))
                    (setq i (+ i step))
                    (setq first 0))))))))
         (if (= done 1) i -1))))
    (defun nl_ssp_meta_p (c)
      (or (= c 46) (= c 42) (= c 43) (= c 63) (= c 94) (= c 36)))
    (defun nl_ssp_quantifier_p (c) (or (= c 42) (= c 43) (= c 63)))
    ;; Parse one atom at I into EL; the next index, or -1.
    (defun nl_ssp_atom (pat el data i n fold)
      (let* ((c (ptr-read-u8 data i)))
        (cond
         ((= c 91)
          (seq (ptr-write-u64 el 16 -1) (nl_ssp_class el data (+ i 1) n)))
         ((= c 92)
          (if (>= (+ i 1) n) -1
            (let* ((d (ptr-read-u8 data (+ i 1))))
              (if (or (nl_ssp_meta_p d) (= d 91) (= d 93) (= d 92))
                  (seq (nl_ssp_set el d) (ptr-write-u64 el 16 d) (+ i 2))
                -1))))
         ((nl_ssp_meta_p c) -1)
         (t
          ;; Only the lead bytes of U+3000..U+9FFF have no case partner.
          (if (if (= fold 1) (if (>= c 192) (or (< c 227) (> c 233)) 0) 0) -1
            (seq (nl_ssp_set el c)
                 (if (>= c 128) (ptr-write-u64 pat 8 (logior (ptr-read-u64 pat 8) 1)) 0)
                 (ptr-write-u64 el 16 c)
                 (+ i 1)))))))
    ;; 1 when no repeated element shares a byte with what may follow it.
    (defun nl_ssp_greedy_p (pat)
      (let* ((count (ptr-read-u64 pat 0)) (i 0) (ok 1))
        (seq
         (while (< i count)
           (let* ((el (+ pat (+ 16 (* i 56)))) (j (+ i 1)))
             (seq
              (if (= (ptr-read-u64 el 8) 1)
                  (while (< j count)
                    (let* ((other (+ pat (+ 16 (* j 56)))) (k 24))
                      (seq
                       (while (< k 56)
                         (seq (if (= (logand (ptr-read-u64 el k) (ptr-read-u64 other k)) 0) 0
                                (setq ok 0))
                              (setq k (+ k 8))))
                       (setq j (if (= (ptr-read-u64 other 0) 1) count (+ j 1))))))
                0)
              (setq i (+ i 1)))))
         ok)))
    ;; Fill the pattern block PAT from the string word W; PAT, or 0.
    (defun nl_ssp_parse (w fold pat)
      (let* ((h (vw-addr string w)) (data (ptr-read-u64 h 24)) (sb (ptr-read-u64 h 8))
             (n (if (< sb 0) (logand (ptr-read-u64 h 0) 9223372036854775807) sb))
             (i 0) (count 0))
        (seq
         (ptr-write-u64 pat 0 0)
         (ptr-write-u64 pat 8 0)
         (if (if (= n 0) 1 (> n 64)) (setq i -1) 0)
         (while (if (>= i 0) (< i n) 0)
           (if (>= count 8) (setq i -1)
             (let* ((el (+ pat (+ 16 (* count 56)))) (min 1) (many 0))
               (seq
                (ptr-write-u64 el 24 0) (ptr-write-u64 el 32 0)
                (ptr-write-u64 el 40 0) (ptr-write-u64 el 48 0)
                (setq i (nl_ssp_atom pat el data i n fold))
                (if (if (>= i 0) (< i n) 0)
                    (let* ((q (ptr-read-u8 data i)))
                      (if (nl_ssp_quantifier_p q)
                          (if (if (= q 63) 1
                                (if (>= (ptr-read-u64 el 16) 128) 1
                                  (if (< (+ i 1) n)
                                      (nl_ssp_quantifier_p (ptr-read-u8 data (+ i 1))) 0)))
                              (setq i -1)
                            (seq (setq many 1)
                                 (if (= q 42) (setq min 0) 0)
                                 (setq i (+ i 1))))
                        0))
                  0)
                (if (if (= fold 1) (>= i 0) 0) (nl_ssp_fold pat el) 0)
                (ptr-write-u64 el 0 min)
                (ptr-write-u64 el 8 many)
                (setq count (+ count 1))))))
         (ptr-write-u64 pat 0 count)
         (if (= (logand (ptr-read-u64 pat 8) 1) 1) (if (< sb 0) (setq i -1) 0) 0)
         (if (< i 0) 0 (if (= (nl_ssp_greedy_p pat) 1) pat 0)))))
    ;; The last pattern analysed for each use, in `nl_split_state' so that no
    ;; call allocates one.  The key is the bytes of the pattern, not its word,
    ;; which a later string may reuse.  A slot: +0 length, +8 fold and unibyte
    ;; bits, +16 1 when the pattern is accepted, +24 its bytes, +88 the block.
    (defun nl_ssp_cached (w fold slot)
      (let* ((h (vw-addr string w)) (data (ptr-read-u64 h 24)) (sb (ptr-read-u64 h 8))
             (n (if (< sb 0) (logand (ptr-read-u64 h 0) 9223372036854775807) sb))
             (bits (+ fold (if (< sb 0) 2 0))) (i 0) (same 0))
        (if (> n 64) 0
          (seq
           (if (if (= (ptr-read-u64 slot 0) n) (= (ptr-read-u64 slot 8) bits) 0)
               (seq
                (while (if (< i n) (= (ptr-read-u8 data i) (ptr-read-u8 (+ slot 24) i)) 0)
                  (setq i (+ i 1)))
                (if (= i n) (setq same 1) 0))
             0)
           (if (= same 1) 0
             (seq
              (setq i 0)
              (while (< i n)
                (seq (ptr-write-u8 (+ slot 24) i (ptr-read-u8 data i))
                     (setq i (+ i 1))))
              (ptr-write-u64 slot 16 (if (= (nl_ssp_parse w fold (+ slot 88)) 0) 0 1))
              (ptr-write-u64 slot 8 bits)
              (ptr-write-u64 slot 0 n)))
           (if (= (ptr-read-u64 slot 16) 1) (+ slot 88) 0)))))
    (defun nl_ssp_match (pat data p end)
      (let* ((count (ptr-read-u64 pat 0)) (el (+ pat 16)) (i 0))
        (while (< i count)
          (seq
           (if (= (ptr-read-u64 el 0) 1)
               (if (if (>= p end) 1 (= (nl_ssp_has el (ptr-read-u8 data p)) 0))
                   (seq (setq p -1) (setq i count))
                 (setq p (+ p 1)))
             0)
           (if (if (< i count) (= (ptr-read-u64 el 8) 1) 0)
               (while (if (< p end) (= (nl_ssp_has el (ptr-read-u8 data p)) 1) 0)
                 (setq p (+ p 1)))
             0)
           (setq el (+ el 56))
           (setq i (+ i 1))))
        p))
    ;; The next character boundary after P; LEN + 1 at the end.
    (defun nl_ssp_next (data p len mb)
      (seq
       (setq p (+ p 1))
       (if (= mb 1)
           (while (if (< p len) (= (logand (ptr-read-u8 data p) 192) 128) 0)
             (setq p (+ p 1)))
         0)
       p))
    ;; The start of the first match at or after P, or -1; its end goes to OUT.
    (defun nl_ssp_search (pat data p len mb out)
      (let* ((el (+ pat 16)) (need (ptr-read-u64 el 0)) (lit (ptr-read-u64 el 16))
             (found -1) (go 1))
        (seq
         (while (if (= go 1) (<= p len) 0)
           (seq
            (if (= need 1)
                (if (>= lit 0)
                    (let* ((hit (nl_gb_fscan data p (- len 1) lit)))
                      (setq p (if (< hit 0) len hit)))
                  (while (if (< p len) (= (nl_ssp_has el (ptr-read-u8 data p)) 0) 0)
                    (setq p (+ p 1))))
              0)
            (if (if (= need 1) (>= p len) 0)
                (setq go 0)
              (let* ((e (nl_ssp_match pat data p len)))
                (if (>= e 0)
                    (seq (ptr-write-u64 out 0 e) (setq found p) (setq go 0))
                  (setq p (nl_ssp_next data p len mb)))))))
         found)))
    ;; Where the match of TRIM that ends at END starts, or END.
    (defun nl_ssp_trim_end (pat data beg end mb)
      (if (= (ptr-read-u64 pat 0) 1)
          (let* ((el (+ pat 16)) (q end) (many (ptr-read-u64 el 8)))
            (seq
             (while (if (> q beg) (= (nl_ssp_has el (ptr-read-u8 data (- q 1))) 1) 0)
               (seq (setq q (- q 1))
                    (if (= many 0) (setq beg q) 0)))
             q))
        (let* ((p beg) (found -1))
          (seq
           (while (if (< found 0) (<= p end) 0)
             (if (= (nl_ssp_match pat data p end) end)
                 (setq found p)
               (setq p (nl_ssp_next data p end mb))))
           (if (< found 0) end found)))))
    ;; State: +0 subject data, +8 length, +16 multibyte, +24 TRIM block or 0,
    ;; +32 KEEP-EMPTY, +40 pieces, +48 count, +56 capacity, +64 LINES,
    ;; +72 last match base (-1: none), +80 its start, +88 its end, +96 match end.
    (defun nl_ssp_match_set (p base b e)
      (seq (ptr-write-u64 p 72 base) (ptr-write-u64 p 80 b) (ptr-write-u64 p 88 e)))
    (defun nl_ssp_push (p beg end)
      (let* ((n (ptr-read-u64 p 48)) (cap (ptr-read-u64 p 56)) (v (ptr-read-u64 p 40)))
        (seq
         (if (= n cap)
             (let* ((big (alloc-bytes (* cap 32) 8)) (i 0))
               (seq
                (while (< i (* n 2))
                  (seq (ptr-write-u64 big (* i 8) (ptr-read-u64 v (* i 8)))
                       (setq i (+ i 1))))
                (setq v big)
                (ptr-write-u64 p 40 big)
                (ptr-write-u64 p 56 (* cap 2))))
           0)
         (ptr-write-u64 v (* n 16) beg)
         (ptr-write-u64 v (+ (* n 16) 8) end)
         (ptr-write-u64 p 48 (+ n 1)))))
    ;; Trim the piece [BEG, END) and record it.  FINAL marks the piece after
    ;; the last separator, WHOLE the one that is STRING itself.
    (defun nl_ssp_emit (p beg end final whole)
      (let* ((data (ptr-read-u64 p 0)) (trim (ptr-read-u64 p 24))
             (keep (ptr-read-u64 p 32)) (b beg) (e end))
        (seq
         (if (= trim 0) 0
           (let* ((m (nl_ssp_match trim data beg end)))
             (seq
              (if (>= m 0) (seq (nl_ssp_match_set p beg 0 (- m beg)) (setq b m)) 0)
              (setq e (nl_ssp_trim_end trim data b end (ptr-read-u64 p 16))))))
         (if (if (= keep 1)
                 (if (= (ptr-read-u64 p 64) 0) 1
                   (if (= final 0) 1 (if (> e b) 1 (= (ptr-read-u64 p 8) 0))))
               (if (> e b) 1 (if (= final 0) (= trim 0) 0)))
             (if (if (= whole 1) (if (= b beg) (= e end) 0) 0)
                 (nl_ssp_push p -1 -1)
               (nl_ssp_push p b e))
           0))))
    (defun nl_ssp_loop (p sep)
      (let* ((data (ptr-read-u64 p 0)) (len (ptr-read-u64 p 8)) (mb (ptr-read-u64 p 16))
             (next 0) (start 0) (go 1))
        (seq
         (while (= go 1)
           (let* ((s (nl_ssp_search sep data next len mb (+ p 96))))
             (if (< s 0) (setq go 0)
               (let* ((e (ptr-read-u64 p 96)) (after (nl_ssp_next data next len mb)))
                 (seq
                  (nl_ssp_match_set p 0 s e)
                  (if (if (= (ptr-read-u64 p 32) 1) 1 (< start s))
                      (nl_ssp_emit p start s 0 0)
                    0)
                  (setq next (if (> after e) after e))
                  (setq start e)
                  (if (< start len) 0 (setq go 0)))))))
         (nl_ssp_emit p start len 1 (if (= start 0) 1 0)))))
    (defun nl_ssp_chars (data n mb) (if (= mb 1) (nl_string_char_count data n) n))
    ;; Leave the match data of the last successful match, as `string-match' does.
    (defun nl_ssp_publish (p env)
      (let* ((base (ptr-read-u64 p 72)))
        (if (if (< base 0) 1 (= (ptr-read-u64 p 64) 1)) 0
          (let* ((data (ptr-read-u64 p 0)) (mb (ptr-read-u64 p 16))
                 (b (+ base (ptr-read-u64 p 80))) (e (+ base (ptr-read-u64 p 88)))
                 (start (nl_ssp_chars (+ data base) (- b base) mb))
                 (end (+ start (nl_ssp_chars (+ data b) (- e b) mb))))
            (seq
             (nl_sym_set_w env (ptr-read-u64 (data-addr nl_smd_cache) 8) (vw-nil))
             (nl_sym_set_w env (ptr-read-u64 (data-addr nl_smd_cache) 0)
                           (nl_imm_int (+ (shl start 31) end))))))))
    ;; The list of the recorded pieces, built from the last one.
    (defun nl_ssp_list (p w)
      (let* ((v (ptr-read-u64 p 40)) (i (ptr-read-u64 p 48)) (data (ptr-read-u64 p 0))
             (unibyte (if (= (ptr-read-u64 p 16) 1) 0 1)) (list (vw-nil)))
        (seq
         (while (> i 0)
           (seq
            (setq i (- i 1))
            (let* ((b (ptr-read-u64 v (* i 16)))
                   (s (if (< b 0) w
                        (nl_string_new (+ data b) (- (ptr-read-u64 v (+ (* i 16) 8)) b)
                                       unibyte))))
              (setq list (wf_bytecode_w_cons2 s list)))))
         list)))
    (defun nl_ssp_plain_string_p (w)
      (if (vw-is string w) (= (ptr-read-u64 (vw-addr string w) 16) 0) 0))
    ;; A non-ASCII separator needs a multibyte subject.  The built-in fold
    ;; maps no character above ASCII to an ASCII letter, so a folded letter
    ;; needs no condition.
    (defun nl_ssp_run (w sep trim keep lines env)
      (let* ((h (vw-addr string w)) (sb (ptr-read-u64 h 8))
             (p (data-addr nl_split_state)) (mb (if (< sb 0) 0 1)))
        (if (if (= mb 0)
                (= (logand (logior (ptr-read-u64 sep 8)
                                   (if (= trim 0) 0 (ptr-read-u64 trim 8)))
                           1)
                   1)
              0)
            (vw-t)
          (seq
           (ptr-write-u64 p 0 (ptr-read-u64 h 24))
           (ptr-write-u64 p 8 (if (= mb 1) sb (logand (ptr-read-u64 h 0) 9223372036854775807)))
           (ptr-write-u64 p 16 mb)
           (ptr-write-u64 p 24 trim)
           (ptr-write-u64 p 32 keep)
           (ptr-write-u64 p 40 (+ (data-addr nl_split_state) 112))
           (ptr-write-u64 p 48 0)
           (ptr-write-u64 p 56 4)
           (ptr-write-u64 p 64 lines)
           (ptr-write-u64 p 72 -1)
           (nl_ssp_loop p sep)
           (nl_ssp_publish p env)
           (nl_ssp_list p w)))))
    ;; 1 when the leaf may stand for `string-match' here: the fold in force is
    ;; the built-in one (FOLD 0: none), and neither `search-spaces-regexp' nor
    ;; `inhibit-changing-match-data' is set.
    (defun nl_ssp_context_p (env fold)
      (seq
       (nl_la_symbols 0)
       (if (/= (nl_la_value env 5) (vw-nil)) 0
         (if (/= (nl_la_value env 6) (vw-nil)) 0
           (if (= fold 0) 1 (nl_la_fold_ok_lisp env (nl_la_value env 3)))))))
    ;; (STRING SEPARATORS KEEP-EMPTY TRIM FOLD LINES): the pieces, or t.
    (defun nl_fx_view_strw (w)
      ;; The String WORD behind a legacy view (tag 5 or 14) which has one,
      ;; else W itself (nil stays nil).  Unlike `nl_gb_strw' this never
      ;; materialises a symbol's name: that allocates, and the caller holds
      ;; no root, so such a view declines as before.
      (if (vw-isnt view w) w
        (if (< w 4096) w
          (let* ((tg (heap-read-u8 w 0)))
            (if (or (= tg 5) (= tg 14))
                (let* ((v (nl_string_from_view w)))
                  (if (= v 0) w v))
              w)))))
    (defun nl_split_w (args env)
      (let* ((w (wf_arg_word args 0)) (sw (nl_fx_view_strw (wf_arg_word args 1)))
             (tw (nl_fx_view_strw (wf_arg_word args 3)))
             (fold (if (= (wf_arg_word args 4) (vw-nil)) 0 1))
             (lines (if (= (wf_arg_word args 5) (vw-nil)) 0 1)))
        (if (if (= (nl_ssp_plain_string_p w) 0) 1
              (if (vw-isnt string sw) 1
                (if (vw-is nil tw) 0 (vw-isnt string tw))))
            (vw-t)
          (if (if (= (nl_smd_symbols 0) 0) 1
                (if (= (nl_smd_plain_p (ptr-read-u64 (data-addr nl_smd_cache) 0)) 0) 1
                  (if (= (nl_smd_plain_p (ptr-read-u64 (data-addr nl_smd_cache) 8)) 0) 1
                    (if (= lines 1) 0 (= (nl_ssp_context_p env fold) 0)))))
              (vw-t)
            (let* ((sep (nl_ssp_cached sw fold (+ (data-addr nl_split_state) 176)))
                   (trim (if (vw-is nil tw) 0
                           (nl_ssp_cached tw fold (+ (data-addr nl_split_state) 728)))))
              (if (if (= sep 0) 1 (if (vw-is nil tw) 0 (= trim 0))) (vw-t)
                (nl_ssp_run w sep trim
                            (if (= (wf_arg_word args 2) (vw-nil)) 0 1)
                            lines env)))))))
    ;; The bytes of the plain string word W.
    (defun nl_ssj_bytes (w)
      (let* ((sb (ptr-read-u64 (vw-addr string w) 8)))
        (if (< sb 0) (logand (ptr-read-u64 (vw-addr string w) 0) 9223372036854775807) sb)))
    ;; 1 when no unibyte string of LIST or SW holds a byte above ASCII.
    (defun nl_ssj_ascii_p (list sw)
      (let* ((cur list) (ok 1) (w sw))
        (seq
         (while (if (= ok 1) (/= w 0) 0)
           (seq
            (if (if (vw-is nil w) 0 (< (ptr-read-u64 (vw-addr string w) 8) 0))
                (let* ((n (nl_ssj_bytes w)))
                  (if (< (nl_gb_hiscan (ptr-read-u64 (vw-addr string w) 24) 0 n) n) (setq ok 0) 0))
              0)
            (if (vw-is cons cur)
                (seq (setq w (ptr-read-u64 (vw-addr cons cur) 0))
                     (setq cur (ptr-read-u64 (vw-addr cons cur) 8)))
              (setq w 0))))
         ok)))
    ;; (LIST SEPARATOR): their concatenation, or t.  One pass checks and
    ;; measures, one copies; a unibyte string is scanned for high bytes only
    ;; when the result mixes both kinds.
    (defun nl_join_w (args env)
      (let* ((list (wf_arg_word args 0)) (sw (nl_fx_view_strw (wf_arg_word args 1)))
             (cur list) (ok 1) (count 0) (bytes 0) (chars 0) (multi 0) (uni 0)
             (slen 0) (sdata 0))
        (seq
         (while (if (= ok 1) (vw-is cons cur) 0)
           (let* ((w (ptr-read-u64 (vw-addr cons cur) 0)))
             (if (if (vw-is string w) (= (ptr-read-u64 (vw-addr string w) 16) 0) 0)
                 (let* ((c (logand (ptr-read-u64 (vw-addr string w) 0) 9223372036854775807))
                        (sb (ptr-read-u64 (vw-addr string w) 8)))
                   (seq
                    (if (< sb 0)
                        (seq (setq uni 1) (setq bytes (+ bytes c)))
                      (seq (setq multi 1) (setq bytes (+ bytes sb))))
                    (setq chars (+ chars c))
                    (setq count (+ count 1))
                    (setq cur (ptr-read-u64 (vw-addr cons cur) 8))))
               (setq ok 0))))
         (if (if (> count 1) (vw-isnt nil sw) 0)
             (if (= (nl_ssp_plain_string_p sw) 0) (setq ok 0)
               (seq
                (setq slen (nl_ssj_bytes sw))
                (setq sdata (ptr-read-u64 (vw-addr string sw) 24))
                (if (< (ptr-read-u64 (vw-addr string sw) 8) 0) (setq uni 1) (setq multi 1))
                (setq bytes (+ bytes (* slen (- count 1))))
                (setq chars (+ chars (* (logand (ptr-read-u64 (vw-addr string sw) 0) 9223372036854775807)
                                        (- count 1))))))
           0)
         (if (if (= ok 0) 1
               (if (vw-isnt nil cur) 1
                 (if (if (= multi 1) (= uni 1) 0)
                     (= (nl_ssj_ascii_p list (if (> count 1) sw (vw-nil))) 0)
                   0)))
             (vw-t)
           (let* ((out (nl_string_new 0 bytes (if (= multi 1) 0 1))))
             (if (= out 0) (vw-t)
               (let* ((dst (ptr-read-u64 (vw-addr string out) 24)) (i 0))
                 (seq
                  (setq cur list)
                  (while (< i count)
                    (let* ((w (ptr-read-u64 (vw-addr cons cur) 0))
                           (n (nl_ssj_bytes w)))
                      (seq
                       (if (if (> i 0) (> slen 0) 0)
                           (seq
                            (if (= slen 1)
                                (ptr-write-u8 dst 0 (ptr-read-u8 sdata 0))
                              (nl_string_copy_bytes sdata dst slen))
                            (setq dst (+ dst slen)))
                         0)
                       (nl_string_copy_bytes (ptr-read-u64 (vw-addr string w) 24) dst n)
                       (setq dst (+ dst n))
                       (setq cur (ptr-read-u64 (vw-addr cons cur) 8))
                       (setq i (+ i 1)))))
                  (if (= multi 1) (ptr-write-u64 (vw-addr string out) 0 chars) 0)
                  out))))))))
    ;; set-match-data natively: fixnum, marker and nil pairs with an optional
    ;; trailing buffer (GNU search.c Fset_match_data).  `nl_smd_count' answers
    ;; the number of registers times two, plus one when a trailing buffer is
    ;; there, or -1 for any other shape (a wrong type, an odd marker record, an
    ;; improper or long list), which the Lisp reference owns.  It writes
    ;; nothing, so every decline happens before the first change.  No collection
    ;; can start before the next poll, so the new objects need no root of their
    ;; own.
    ;; 1 when the record word W has the type of a marker.  The type word of an
    ;; ordinary marker is the cached symbol; any other word takes the name test.
    (defun nl_smd_marker_p (w)
      (if (/= (logand (ptr-read-u64 (vw-addr vectorlike w) 0) 63) 12) 0
        (if (= (ptr-read-u64 (vw-addr vectorlike w) 8) (ptr-read-u64 (data-addr nl_smd_cache) 24)) 1
          (if (= (bf_markerp_value_w w) (vw-t)) 1 0))))
    (defun nl_smd_position_p (w)
      ;; 1 for a fixnum, or a marker whose slots can be read and detached.
      (if (vw-is fixnum w) 1
        (if (vw-isnt vectorlike w) 0
          (if (= (nl_smd_marker_p w) 0) 0
            (let* ((buf (ptr-read-u64 (vw-addr vectorlike w) 16)))
              (if (vw-isnt fixnum (ptr-read-u64 (vw-addr vectorlike w) 24)) 0
                (if (= buf (vw-nil)) 1
                  (if (= (nl_gb_record buf) 0) 0 1))))))))
    ;; 2 for a marker start, 3 for a buffer, 0 for anything else.
    (defun nl_smd_start (s)
      (if (= (nl_smd_position_p s) 1) 2
        (if (if (vw-is vectorlike s) (= (bf_bufferp_value_w s) (vw-t)) 0) 3 0)))
    ;; Registers times four, plus two when a marker is among them and one when
    ;; a trailing buffer is there.  Fixnums are tested in line; `nl_smd_start'
    ;; and `nl_smd_position_p' see the other words only.
    (defun nl_smd_count (list)
      (let* ((p list) (k 0) (cells 0) (spine 0) (found 0) (marker 0))
        (seq
         (while (and (vw-isnt nil p) (>= k 0))
           (if (or (vw-isnt cons p) (> cells 64)) (setq k -1)
             (let* ((s (ptr-read-u64 (vw-addr cons p) 0)) (next (ptr-read-u64 (vw-addr cons p) 8)))
               (seq
                (setq cells (+ cells 1))
                (if (= spine 1) (setq p next)
                  (let* ((kind (if (vw-is fixnum s) 1
                                 (if (vw-is nil s) 1 (nl_smd_start s)))))
                    (if (= kind 3)
                        (seq (setq spine 1) (setq found 1) (setq p next))
                      (if (vw-is nil next) (setq p (vw-nil))
                        (if (if (= kind 0) 1 (vw-isnt cons next)) (setq k -1)
                          (let* ((e (if (vw-is nil s) 1 (ptr-read-u64 (vw-addr cons next) 0))))
                            (seq
                             (if (= kind 2) (setq marker 2) 0)
                             (if (vw-is fixnum e) 0
                               (if (= (nl_smd_position_p e) 1) (setq marker 2)
                                 (setq k -2)))
                             (setq k (+ k 1))
                             (setq p (ptr-read-u64 (vw-addr cons next) 8))))))))))))))
         (if (< k 0) -1 (+ (* k 4) (+ marker found)))))
    ;; Take MARKER out of TABLE.  The raw-array removal hashes the marker once;
    ;; a table without synchronized direct arrays takes the `remhash' routine.
    (defun nl_smd_unchain (marker table)
      (let* ((h (nl_ht_fast_hdr table)))
        (if (if (= h 0) 1
              (/= (nl_ht_fast_rem h table marker
                                  (- 0 (+ (vw-fixnum-sar (ptr-read-u64 h 48)) 101)))
                  0))
            (nl_ht_rem_key marker table)
          0)))
    ;; The position of the list element in CELL (fixnum word): a marker without
    ;; a buffer counts as 0.  With RESEAT the marker leaves its buffer's chain
    ;; (the routine `remhash' ends in) and the cell is cleared, as GNU does.
    ;; SOURCE is stored with the buffer of a marker that has one.
    (defun nl_smd_read (cell reseat source)
      (let* ((w (ptr-read-u64 (vw-addr cons cell) 0)))
        (if (vw-is fixnum w) w
          (let* ((r (vw-addr vectorlike w)) (buf (ptr-read-u64 r 16))
                 (pos (if (vw-is nil buf) 1 (ptr-read-u64 r 24))))
            (seq
             (if (vw-is nil buf) 0 (if (= source 0) 0 (ptr-write-u64 source 0 buf)))
             (if (= reseat (vw-nil)) 0
               (seq
                (if (vw-is nil buf) 0
                  (let* ((table (ptr-read-u64 (vw-addr vectorlike buf) 48)))
                    (seq
                     (if (= table (vw-nil)) 0 (nl_smd_unchain w table))
                     (wf_dirty_escape)
                     (ptr-write-u64 r 16 (vw-nil)))))
                (wf_dirty_fx_object cell)
                (ptr-write-u64 (vw-addr cons cell) 0 (vw-nil))))
             pos)))))
    ;; (START . END) of the pair at CELL when a marker is in it, else nil.
    (defun nl_smd_marked_pair (cell next reseat source)
      (let* ((s (nl_smd_read cell reseat source))
             (e (nl_smd_read next reseat 0)))
        (if (< s 0) (vw-nil) (nelisp_cons_construct_w s e 0))))
    ;; The capture vector of the N > 0 register pairs of LIST: (START . END), or
    ;; nil for a nil or negative start.  SOURCE receives the buffer of the last
    ;; start marker.  No collection runs before the completed vector is
    ;; installed, so each slot can be initialized directly to its value.
    (defun nl_smd_caps (list n reseat source)
      (let* ((box (alloc-bytes (+ 8 (* n 8)) 8)) (p list) (i 0))
        (seq
         (ptr-write-u64 box 0 (+ 8 (* n 256)))
         (while (< i n)
           (let* ((s (ptr-read-u64 (vw-addr cons p) 0))
                  (next (ptr-read-u64 (vw-addr cons p) 8))
                  (e (if (vw-is fixnum s) (ptr-read-u64 (vw-addr cons next) 0) 0))
                  (span (if (vw-is nil s) (vw-nil)
                          (if (vw-is fixnum e)
                              (if (< s 0) (vw-nil) (nelisp_cons_construct_w s e 0))
                            (nl_smd_marked_pair p next reseat source)))))
             (seq
              (ptr-write-u64 box (+ 8 (* i 8)) span)
              (setq p (ptr-read-u64 (vw-addr cons next) 8))
              (setq i (+ i 1)))))
         (vw-ref vectorlike box))))
    ;; The trailing buffer of a LIST `nl_smd_count' accepted, after its N
    ;; register pairs, else BUF.
    (defun nl_smd_tail (list n buf)
      (let* ((p list) (i 0))
        (seq
         (while (< i n)
           (seq (setq p (ptr-read-u64 (vw-addr cons (ptr-read-u64 (vw-addr cons p) 8)) 8))
                (setq i (+ i 1))))
         (if (vw-is nil p) buf
           (let* ((s (ptr-read-u64 (vw-addr cons p) 0)))
             (if (if (vw-is vectorlike s) (= (bf_bufferp_value_w s) (vw-t)) 0) s buf))))))
;; The register variables are written in place only while both are plain:
    ;; redirect and trapped-write bits clear (no alias, buffer-local binding,
    ;; constant or watcher) in a direct env.  A `let' binds the value cell
    ;; itself, so the store reaches it as `setq' does.
    (defun nl_smd_plain_p (sym)
      (let* ((h (ptr-read-u64 (vw-addr symbol sym) 0)))
        (if (= (logand (sar h 8) 15) 0) 1 0)))
    ;; Store match state.  A watched or buffer-local variable goes through
    ;; `set', which keeps its semantics; the search itself stays here.
    ;; 0 with nothing stored when that needs Lisp and Lisp may not run here.
    (defun nl_smd_set (env sym value)
      (if (= (nl_smd_plain_p sym) 1)
          (seq (nl_sym_set_w env sym value) 1)
        (if (= (nl_rx_lisp_ok 0) 1)
            (seq (nl_rx_lisp_set 0) (nl_smd_set_lisp env sym value) (nl_rx_lisp_set 1))
          0)))
    (defun nl_smd_set_lisp (env sym value)
      (let* ((name (alloc-bytes 8 1)))
        (seq (ptr-write-u64 name 0 7628147)
             (if (= (nl_rxentry_delegate
                     (wf_bytecode_w_cons2 sym (wf_bytecode_w_cons2 value (vw-nil)))
                     env (nl_smd_word name 3)) 0) 0 1))))
    ;; A direct call of a match leaf has no frame of its own, so nothing in it
    ;; may call Lisp.  Word 696 is 1 while an ordinary entry repeats a leaf
    ;; which asked for Lisp; word 704 records that request.  Every step which
    ;; needs Lisp is the first arm of `(if (= (nl_rx_lisp_ok 0) 1) ...)', which
    ;; the test `ndl-leaf-bodies-reach-no-collector-safepoint-or-lisp' relies on.
    (defun nl_rx_lisp_ok (_pad)
      (if (= (ptr-read-u64 (data-addr nl_smd_cache) 696) 1) 1
        (seq (ptr-write-u64 (data-addr nl_smd_cache) 704 1) 0)))
    (defun nl_rx_lisp_set (on)
      (seq (ptr-write-u64 (data-addr nl_smd_cache) 696 on) 1))
    ;; 1 when the leaf which just declined asked for Lisp: repeat it, with
    ;; Lisp allowed until `nl_rx_lisp_set' 0.
    (defun nl_rx_lisp_asked (_pad)
      (if (= (ptr-read-u64 (data-addr nl_smd_cache) 704) 0) 0
        (seq (ptr-write-u64 (data-addr nl_smd_cache) 704 0) (nl_rx_lisp_set 1))))
    ;; `nl_la_fold_ok' for a caller which has a frame.
    (defun nl_la_fold_ok_lisp (env buffer)
      (let* ((ok (seq (nl_rx_lisp_set 1) (nl_la_fold_ok env buffer))))
        (seq (nl_rx_lisp_set 0) ok)))
    (defun nl_smd_caps_symbol (_pad)
      (let* ((name (alloc-bytes 16 1)) (sym (alloc-bytes (vw-slot) 8)))
        (seq
         (ptr-write-u64 name 0 7020035592162536558) (ptr-write-u64 name 8 32493185899787379)
         (nl_alloc_symbol name 15 sym)
         (nl_symobj_of (nl_word_canon sym)))))
    (defun nl_smd_buffer_symbol (_pad)
      (let* ((name (alloc-bytes 24 1)) (sym (alloc-bytes (vw-slot) 8)))
        (seq
         (ptr-write-u64 name 0 7020035592162536558) (ptr-write-u64 name 8 7306640099799561331) (ptr-write-u64 name 16 114)
         (nl_alloc_symbol name 17 sym)
         (nl_symobj_of (nl_word_canon sym)))))
    ;; The symbols of the match state, interned once per compaction epoch:
    ;; `nl_smd_cache' +0 `nlre--last-caps', +8 `nlre--last-buffer', +16 the
    ;; epoch (`nl_mxcache_epoch'), +24 `nelisp-marker' (also the type word of
    ;; marker records), +32 `nelisp-buffer--registry', +40 `eq', +48 `key'.
    ;; BSS, zero-fresh on every start.
    ;; `nl_alloc_symbol' answers only a view (a heap box) for a name without a
    ;; symbol object yet.  A static word does not keep such a box alive, and
    ;; it differs from the word the symbol gets later: make the object here.
    (defun nl_smd_word (bytes len)
      (let* ((sym (alloc-bytes (vw-slot) 8)))
        (seq (nl_alloc_symbol bytes len sym) (nl_symobj_of (nl_word_canon sym)))))
    (defun nl_smd_marker_symbol (_pad)
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7867067765078386030) (ptr-write-u64 name 8 491327812193)
             (nl_smd_word name 13))))
    (defun nl_smd_registry_symbol (_pad)
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7074434230661178734) (ptr-write-u64 name 8 8227282063626495605) (ptr-write-u64 name 16 34184316660049765)
             (nl_smd_word name 23))))
    (defun nl_smd_eq_symbol (_pad)
      (let* ((name (alloc-bytes 8 1)))
        (seq (ptr-write-u64 name 0 29029) (nl_smd_word name 2))))
    (defun nl_smd_key_symbol (_pad)
      (let* ((name (alloc-bytes 8 1)))
        (seq (ptr-write-u64 name 0 7955819) (nl_smd_word name 3))))
    (defun nl_smd_symbols_refetch (_pad)
      (let* ((caps (nl_smd_caps_symbol 0)) (buf (nl_smd_buffer_symbol 0))
             (cache (data-addr nl_smd_cache)))
        (if (if (vw-is symbol caps) (vw-is symbol buf) 0)
            (seq (ptr-write-u64 cache 0 caps)
                 (ptr-write-u64 cache 8 buf)
                 (ptr-write-u64 cache 24 (nl_smd_marker_symbol 0))
                 (ptr-write-u64 cache 32 (nl_smd_registry_symbol 0))
                 (ptr-write-u64 cache 40 (nl_smd_eq_symbol 0))
                 (ptr-write-u64 cache 48 (nl_smd_key_symbol 0))
                 (ptr-write-u64 cache 16
                                (heap-read-u64 (data-addr nl_mxcache_epoch) 0))
                 1)
          (seq (ptr-write-u64 cache 0 0) 0))))
    ;; 1 when `nl_smd_cache' holds the two symbols.
    (defun nl_smd_symbols (_pad)
      (if (if (= (ptr-read-u64 (data-addr nl_smd_cache) 0) 0) 0
            (= (heap-read-u64 (data-addr nl_smd_cache) 16)
               (heap-read-u64 (data-addr nl_mxcache_epoch) 0)))
          1
        (nl_smd_symbols_refetch 0)))
    ;; The word nil after storing the registers of LIST, or 0 with nothing done.
    (defun nl_smd_store (list reseat shape env)
      (let* ((n (sar shape 2))
             (caps-sym (ptr-read-u64 (data-addr nl_smd_cache) 0))
             (buf-sym (ptr-read-u64 (data-addr nl_smd_cache) 8)))
        (if (if (= (nl_smd_plain_p caps-sym) 1) (= (nl_smd_plain_p buf-sym) 1) 0)
            (let* ((source (if (= (logand shape 2) 0) 0 (nl_smd_source 0)))
                   ;; A single string register uses the matcher's packed
                   ;; representation if both offsets fit in a fixnum together.
                   ;; SHAPE 4 guarantees the two cells and excludes markers
                   ;; and a trailing buffer.  A nil start is still unmatched.
                   (caps (cond
                          ((= n 0) (vw-nil))
                          ((= shape 4)
                           (let* ((start (ptr-read-u64 (vw-addr cons list) 0))
                                  (next (ptr-read-u64 (vw-addr cons list) 8))
                                  (end (ptr-read-u64 (vw-addr cons next) 0)))
                             (if (and (vw-is fixnum start)
                                      (>= start 1) (<= start (vw-fixnum-literal 1073741823))
                                      (>= end 1) (<= end 8589934589))
                                 (+ (shl (vw-fixnum-sar start) 33) end)
                               (nl_smd_caps list n reseat source))))
                          (t (nl_smd_caps list n reseat source))))
                   (buf (if (= source 0) (vw-nil) (ptr-read-u64 source 0))))
              (seq
               (nl_sym_set_w env caps-sym caps)
               ;; A marker under RESEAT has left its cell by now, but the pair
               ;; spine that `nl_smd_tail' walks has not changed.
               (nl_sym_set_w env buf-sym
                             (if (= (logand shape 1) 1) (nl_smd_tail list n buf) buf))
               (vw-nil)))
          0)))
    (defun nl_smd_source (_pad)
      (let* ((source (alloc-bytes 8 8)))
        (seq (ptr-write-u64 source 0 (vw-nil)) source)))
    (defun nl_smd_leaf (list reseat env)
      (if (= (nl_sym_direct_env_p env) 0) 0
        (if (= (nl_smd_symbols 0) 0) 0
          (let* ((shape (nl_smd_count list)))
            (if (< shape 0) 0
              (nl_smd_store list reseat shape env))))))
    (defun nl_smd_w (args env)
      (let* ((argc (m5_list_len args 0))
             (v (if (if (< argc 1) 1 (> argc 2)) 0
                  (nl_smd_leaf (wf_arg_word args 0)
                               (if (= argc 2) (wf_arg_word args 1) (vw-nil)) env))))
        (if (= v 0)
            (let* ((buf (alloc-bytes 40 8)))
              (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7166460028595234163) (ptr-write-u64 (+ buf 16) 0 8227339246753820008) (ptr-write-u64 (+ buf 24) 0 7305804402515076709)
                   (nl_buf_delegate args env buf 32)))
          v)))
    ;; match-data natively for integers (GNU search.c Fmatch_data with no REUSE):
    ;; the capture vector or the packed whole match as a flat list, with the
    ;; buffer when one is recorded.  Markers, REUSE and every other register
    ;; shape go to the Lisp reference.  No collection can start before the next
    ;; poll, so the new conses need no root of their own.
    (defun nl_md_span (a b tail)
      (nelisp_cons_construct_w a (nelisp_cons_construct_w b tail 0) 0))
    ;; The list of the spans of vector CAPS before index N, ahead of TAIL, or 0
    ;; for an element that is neither nil nor a pair.
    (defun nl_md_vector (caps n tail)
      (let* ((out tail) (i n))
        (seq
         (while (> i 0)
           (seq
            (setq i (- i 1))
            (let* ((s (ptr-read-u64 (vw-addr vectorlike caps) (+ 8 (* i 8)))))
              (if (vw-is nil s) (setq out (nl_md_span (vw-nil) (vw-nil) out))
                (if (vw-is cons s)
                    (setq out (nl_md_span (ptr-read-u64 (vw-addr cons s) 0) (ptr-read-u64 (vw-addr cons s) 8) out))
                  (if (vw-is fixnum s)
                      (setq out (nl_md_span (nl_rxentry_span_start s) (nl_rxentry_span_end s) out))
                    (seq (setq out 0) (setq i 0))))))))
         out)))
    ;; The number of registers of vector CAPS without its trailing nils.
    (defun nl_md_count (caps)
      (let* ((n (sar (ptr-read-u64 (vw-addr vectorlike caps) 0) 8)))
        (seq (while (if (> n 0) (= (ptr-read-u64 (vw-addr vectorlike caps) (* n 8)) (vw-nil)) 0) (setq n (- n 1)))
             n)))
    ;; Markers for match-data without INTEGERS (GNU search.c Fmatch_data).  The
    ;; records, their slots and their registration in the buffer's weak table
    ;; are those of `nelisp-copy-marker'.  Nothing is written before the last
    ;; test, and native allocation never collects, so the new markers need no
    ;; root before the result list holds them.
    (defun nl_md_live_p (buffer)
      ;; 1 when BUFFER is the registry's buffer of its name and has a fixnum size.
      (let* ((sym (ptr-read-u64 (data-addr nl_smd_cache) 32)))
        (if (= (nl_gb_record buffer) 0) 0
          (if (= (nl_smd_plain_p sym) 0) 0
            (let* ((registry (ptr-read-u64 (vw-addr symbol sym) 16)))
              (if (= (nl_ht_obj registry) 0) 0
                (if (vw-isnt fixnum (ptr-read-u64 (vw-addr vectorlike buffer) 120)) 0
                  (let* ((entry (nl_ht_find_in registry (ptr-read-u64 (vw-addr vectorlike buffer) 16))))
                    (if (= entry 0) 0
                      (if (= (nl_ht_entry_value registry entry) buffer) 1 0))))))))))
    ;; The number of pairs in vector CAPS before index N, or -1 for another shape.
    (defun nl_md_pairs (caps n)
      (let* ((i 0) (k 0))
        (seq
         (while (< i n)
           (let* ((s (ptr-read-u64 (vw-addr vectorlike caps) (+ 8 (* i 8)))))
             (seq
              (setq i (+ i 1))
              (if (vw-is nil s) 0
                (if (if (vw-is fixnum s) 1
                      (if (vw-is cons s)
                          (vw-is fixnum (logand (ptr-read-u64 (vw-addr cons s) 0) (ptr-read-u64 (vw-addr cons s) 8))) 0))
                    (setq k (+ k 1))
                  (seq (setq k -1) (setq i n)))))))
         k)))
    ;; BUFFER's marker table, made when it has none.
    (defun nl_md_table (buffer)
      (let* ((r (vw-addr vectorlike buffer)) (table (ptr-read-u64 r 48)))
        (if (/= table (vw-nil)) table
          (let* ((new (nl_ht_make_w 0)) (meta (nl_ht_meta_slot new))
                 (cache (data-addr nl_smd_cache)))
            (seq (nl_ht_marker_word_set meta 2 (ptr-read-u64 cache 40))
                 (nl_ht_marker_word_set meta 4 (ptr-read-u64 cache 48))
                 (nl_ht_set_int meta 5 -102)
                 (wf_dirty_escape)
                 (ptr-write-u64 r 48 new)
                 new)))))
    (defun nl_md_marker (buffer table position)
      ;; POSITION is a fixnum word, clamped into BUFFER as the Lisp body does.
      (let* ((box (nl_alloc_record_uninit (ptr-read-u64 (data-addr nl_smd_cache) 24) 2))
             (limit (+ (ptr-read-u64 (vw-addr vectorlike buffer) 120) 4))
             (m (vw-ref vectorlike box)))
        (seq (ptr-write-u64 box 16 buffer)
             (ptr-write-u64 box 24 (if (< position 5) 5 (if (> position limit) limit position)))
             (nl_ht_put_public_w m (vw-t) table)
             m)))
    (defun nl_md_markers (buffer table a b tail)
      (nl_md_span (nl_md_marker buffer table a) (nl_md_marker buffer table b) tail))
    (defun nl_md_marker_list (caps n buffer table)
      (let* ((out (vw-nil)) (i n))
        (seq
         (while (> i 0)
           (seq
            (setq i (- i 1))
            (let* ((s (ptr-read-u64 (vw-addr vectorlike caps) (+ 8 (* i 8)))))
              (if (vw-is nil s) (setq out (nl_md_span (vw-nil) (vw-nil) out))
                (if (vw-is fixnum s)
                    (setq out (nl_md_markers buffer table
                                             (nl_rxentry_span_start s) (nl_rxentry_span_end s) out))
                  (setq out (nl_md_markers buffer table (ptr-read-u64 (vw-addr cons s) 0)
                                           (ptr-read-u64 (vw-addr cons s) 8) out)))))))
         out)))
    ;; The marker list for CAPS and BUFFER, or 0 with nothing done.
    (defun nl_md_marked (caps buffer)
      (if (= (nl_md_live_p buffer) 0) 0
        (let* ((old (ptr-read-u64 (vw-addr vectorlike buffer) 48)))
          (if (if (= old (vw-nil)) 0 (= (nl_ht_obj old) 0)) 0
            (if (vw-is fixnum caps)
                (let* ((v (vw-fixnum-sar caps)) (table (nl_md_table buffer)))
                  (nl_md_markers buffer table (vw-fixnum (shr v 31))
                                 (vw-fixnum (logand v 2147483647)) (vw-nil)))
              (if (vw-isnt vectorlike caps) 0
                (if (/= (logand (ptr-read-u64 (vw-addr vectorlike caps) 0) 63) 8) 0
                  (let* ((n (nl_md_count caps)) (k (nl_md_pairs caps n)))
                    (if (< k 0) 0
                      (nl_md_marker_list caps n buffer
                                         (if (= k 0) (vw-nil) (nl_md_table buffer))))))))))))
    ;; REUSE (GNU Fmatch_data): a proper list whose cells receive the result,
    ;; extended when it is too short.  With RESEAT its markers are detached
    ;; first, so each marker must be one `nl_smd_read' accepts.
    (defun nl_md_reusable_p (reuse reseat)
      (let* ((p reuse) (cells 0) (ok 1))
        (seq
         (while (if (= ok 1) (vw-is cons p) 0)
           (let* ((w (ptr-read-u64 (vw-addr cons p) 0)))
             (seq
              (if (= reseat (vw-nil)) 0
                (if (vw-isnt vectorlike w) 0
                  (if (= (nl_smd_marker_p w) 0) 0
                    (if (= (nl_smd_position_p w) 1) 0 (setq ok 0)))))
              (setq cells (+ cells 1))
              (if (> cells 128) (setq ok 0) 0)
              (setq p (ptr-read-u64 (vw-addr cons p) 8)))))
         (if (vw-is nil p) ok 0))))
    (defun nl_md_detach (reuse)
      (let* ((p reuse))
        (seq
         (while (vw-is cons p)
           (let* ((w (ptr-read-u64 (vw-addr cons p) 0)))
             (seq
              (if (vw-isnt vectorlike w) 0
                (if (= (nl_smd_marker_p w) 0) 0 (nl_smd_read p 1 0)))
              (setq p (ptr-read-u64 (vw-addr cons p) 8)))))
         0)))
    ;; Store the list DATA into the cells of REUSE and answer REUSE.
    (defun nl_md_fill (reuse data)
      (let* ((p reuse) (d data) (last 0))
        (seq
         (while (vw-is cons p)
           (seq
            (wf_dirty_fx_object p)
            (if (vw-is nil d) (ptr-write-u64 (vw-addr cons p) 0 (vw-nil))
              (seq (ptr-write-u64 (vw-addr cons p) 0 (ptr-read-u64 (vw-addr cons d) 0))
                   (setq d (ptr-read-u64 (vw-addr cons d) 8))))
            (setq last p)
            (setq p (ptr-read-u64 (vw-addr cons p) 8))))
         (if (vw-is nil d) 0
           (seq (wf_dirty_fx_cdr last) (ptr-write-u64 (vw-addr cons last) 8 d)))
         reuse)))
    ;; A nil result still empties the cells of REUSE, as GNU does; a decline
    ;; of `nl_md_leaf' goes to the Lisp reference.  `nl_md_leaf' writes nothing to REUSE, so a decline is clean.
    (defun nl_md_reused (integers reuse reseat env)
      (if (= (nl_md_reusable_p reuse reseat) 0) 0
        (let* ((data (nl_md_leaf integers (vw-nil) 3 env)))
          (if (if (vw-is nil data) 0 (vw-isnt cons data)) 0
            (seq
             (if (= reseat (vw-nil)) 0 (nl_md_detach reuse))
             (nl_md_fill reuse data))))))
    ;; The list, or 0 with nothing done.
    (defun nl_md_leaf (integers reuse reseat env)
      (if (vw-isnt nil reuse)
          (if (vw-is cons reuse) (nl_md_reused integers reuse reseat env) 0)
        (if (= (nl_sym_direct_env_p env) 0) 0
          (if (= (nl_smd_symbols 0) 0) 0
            (let* ((caps-sym (ptr-read-u64 (data-addr nl_smd_cache) 0))
                   (buf-sym (ptr-read-u64 (data-addr nl_smd_cache) 8)))
              (if (if (= (nl_smd_plain_p caps-sym) 1) (= (nl_smd_plain_p buf-sym) 1) 0)
                  (let* ((caps (ptr-read-u64 (vw-addr symbol caps-sym) 16))
                         (buffer (ptr-read-u64 (vw-addr symbol buf-sym) 16))
                         (marked (if (= integers (vw-nil)) (if (/= buffer (vw-nil)) 1 0) 0))
                         (tail (if (= buffer (vw-nil)) (vw-nil)
                                 (if (= marked 1) (vw-nil)
                                   (nelisp_cons_construct_w buffer (vw-nil) 0)))))
                    (if (if (vw-is nil caps) (= buffer (vw-nil)) 0) (vw-nil)
                     (if (= marked 1) (nl_md_marked caps buffer)
                      (if (vw-is fixnum caps)
                          (let* ((v (vw-fixnum-sar caps)))
                            (nl_md_span (vw-fixnum (shr v 31))
                                        (vw-fixnum (logand v 2147483647)) tail))
                        (if (vw-is vectorlike caps)
                            (if (= (logand (ptr-read-u64 (vw-addr vectorlike caps) 0) 63) 8)
                                (nl_md_vector caps (nl_md_count caps) tail)
                              0)
                          0)))))
                0))))))
    (defun nl_md_w (args env)
      (let* ((integers (vw-nil)) (reuse (vw-nil)) (reseat (vw-nil)) (rest args) (argc 0))
        (seq
         (while (vw-is cons rest)
           (seq
            (if (= argc 0) (setq integers (ptr-read-u64 (vw-addr cons rest) 0))
              (if (= argc 1) (setq reuse (ptr-read-u64 (vw-addr cons rest) 0))
                (if (= argc 2) (setq reseat (ptr-read-u64 (vw-addr cons rest) 0)) 0)))
            (setq argc (+ argc 1))
            (setq rest (ptr-read-u64 (vw-addr cons rest) 8))))
         (let* ((v (if (> argc 3) 0 (nl_md_leaf integers reuse reseat env))))
           (if (= v 0)
               (let* ((buf (alloc-bytes (vw-slot) 8)))
                 (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7017784045718495597) (ptr-write-u64 (+ buf 16) 0 8243107278864867700) (ptr-write-u64 (+ buf 24) 0 1701015141)
                      (nl_buf_delegate args env buf 28)))
             v)))))
    ;; Native `looking-at' (GNU search.c Flooking_at).  Lisp fills
    ;; `nlre--la-memo': 256 rows of 8 slots and one slot for the row the leaf
    ;; missed.  A row is [REGEXP-COPY FOLD PROGRAM KIND ...]; the index is a
    ;; hash of the regexp's bytes and the fold setting, so equal fresh strings
    ;; share a row.  A regexp is in that row or, after a later one took it, in
    ;; the row with the lowest bit flipped.  KIND 1 is a program that reads no
    ;; syntax, KIND 2 one which reads it (`nl_la_syntax_row'); any other
    ;; kind declines.
    ;; `nl_smd_cache' +64 holds the symbols' compaction epoch, +72.. the symbols.
    (defun nl_la_name0 (_pad)
      ;; `nlre--la-memo'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7020035592162536558) (ptr-write-u64 name 8 478576733485)
             (nl_smd_word name 13))))
    (defun nl_la_name1 (_pad)
      ;; `nlre--nat-caps'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 126926507421044)
             (nl_smd_word name 14))))
    (defun nl_la_name2 (_pad)
      ;; `nlre--nat-scratch'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 7166460050975960436) (ptr-write-u64 name 16 104)
             (nl_smd_word name 17))))
    (defun nl_la_name3 (_pad)
      ;; `nelisp--current-buffer'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 3275364210996049251) (ptr-write-u64 name 16 125779835254114)
             (nl_smd_word name 22))))
    (defun nl_la_name4 (_pad)
      ;; `case-fold-search'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7813576223672721763) (ptr-write-u64 name 8 7521981565278301540)
             (nl_smd_word name 16))))
    (defun nl_la_name5 (_pad)
      ;; `search-spaces-regexp'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 8299404464643728755) (ptr-write-u64 name 8 7309955118821237104) (ptr-write-u64 name 16 1886938471)
             (nl_smd_word name 20))))
    (defun nl_la_name6 (_pad)
      ;; `inhibit-changing-match-data'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 3275358700401356393) (ptr-write-u64 name 8 7453010326299175011) (ptr-write-u64 name 16 7218540554108366125) (ptr-write-u64 name 24 6386785)
             (nl_smd_word name 27))))
    (defun nl_la_name7 (_pad)
      ;; `nlre--nat-layout'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 8391736047790992756)
             (nl_smd_word name 16))))
    (defun nl_la_name8 (_pad)
      ;; `nlre--nat-have'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 111559114763636)
             (nl_smd_word name 14))))
    (defun nl_la_name9 (_pad)
      ;; `nlre--translate-memo'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 8247266490620996718) (ptr-write-u64 name 8 3271148666134687329) (ptr-write-u64 name 16 1869440365)
             (nl_smd_word name 20))))
    (defun nl_la_name10 (_pad)
      ;; `nlre--translate-memo-buffer'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 8247266490620996718) (ptr-write-u64 name 8 3271148666134687329) (ptr-write-u64 name 16 7382915111426286957) (ptr-write-u64 name 24 7497062)
             (nl_smd_word name 27))))
    (defun nl_la_name11 (_pad)
      ;; `nlre--translate-memo-epoch'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 8247266490620996718) (ptr-write-u64 name 8 3271148666134687329) (ptr-write-u64 name 16 8030029381418968429) (ptr-write-u64 name 24 26723)
             (nl_smd_word name 26))))
    (defun nl_la_name12 (_pad)
      ;; `nelisp-casetab--epoch'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7146491824699106670) (ptr-write-u64 name 8 3255366276362892129) (ptr-write-u64 name 16 448344846437)
             (nl_smd_word name 21))))
    (defun nl_la_name13 (_pad)
      ;; `nlre--translate-memo-function-epoch'
      (let* ((name (alloc-bytes 40 1)))
        (seq (ptr-write-u64 name 0 8247266490620996718) (ptr-write-u64 name 8 3271148666134687329) (ptr-write-u64 name 16 7959380261776221549) (ptr-write-u64 name 24 8098929457234539619) (ptr-write-u64 name 32 6841199)
             (nl_smd_word name 35))))
    (defun nl_la_name14 (_pad)
      ;; `nlre--have-function-epoch'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7018909692255693934) (ptr-write-u64 name 8 8386668381598475638) (ptr-write-u64 name 16 7165069112025968489) (ptr-write-u64 name 24 104)
             (nl_smd_word name 25))))
    (defun nl_la_name15 (_pad)
      ;; `nelisp--looking-at-reference'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 3271705053361041260) (ptr-write-u64 name 16 8243107278864872545) (ptr-write-u64 name 24 1701015141)
             (nl_smd_word name 28))))
    (defun nl_la_name16 (_pad)
      ;; `nlre--la-call'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7020035592162536558) (ptr-write-u64 name 8 465674789677)
             (nl_smd_word name 13))))
    (defun nl_la_name18 (_pad)
      ;; `parse-sexp-lookup-properties'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7310236533904269680) (ptr-write-u64 name 8 8460978849292578936) (ptr-write-u64 name 16 8243118316935196016) (ptr-write-u64 name 24 1936025972)
             (nl_smd_word name 28))))
    (defun nl_la_name19 (_pad)
      ;; `syntax-propertize-function'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 8083249266160466291) (ptr-write-u64 name 8 8820709379858788210) (ptr-write-u64 name 16 7598807797348052325) (ptr-write-u64 name 24 28271)
             (nl_smd_word name 26))))
    (defun nl_la_name20 (_pad)
      ;; `syntax-propertize--done'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 8083249266160466291) (ptr-write-u64 name 8 8820709379858788210) (ptr-write-u64 name 16 28550397348883813)
             (nl_smd_word name 23))))
    (defun nl_la_name21 (_pad)
      ;; `char-property-alias-alist'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 8030604426049841251) (ptr-write-u64 name 8 7809573228505097584) (ptr-write-u64 name 16 8316297351546495337) (ptr-write-u64 name 24 116)
             (nl_smd_word name 25))))
    (defun nl_la_name22 (_pad)
      ;; `default-text-properties'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 3275362080406267236) (ptr-write-u64 name 8 8030604426084902260) (ptr-write-u64 name 16 32481125921351024)
             (nl_smd_word name 23))))
    (defun nl_la_name23 (_pad)
      ;; `emacs-syntax-table--current'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 8751388474522824037) (ptr-write-u64 name 8 7089075027099874414) (ptr-write-u64 name 16 8246782936488961388) (ptr-write-u64 name 24 7630437)
             (nl_smd_word name 27))))
    (defun nl_la_name24 (_pad)
      ;; `emacs-syntax-table--buffer-local'
      (let* ((name (alloc-bytes 40 1)))
        (seq (ptr-write-u64 name 0 8751388474522824037) (ptr-write-u64 name 8 7089075027099874414) (ptr-write-u64 name 16 7378714104018330988) (ptr-write-u64 name 24 7809632559044588133)
             (nl_smd_word name 32))))
    (defun nl_la_name25 (_pad)
      ;; `emacs-syntax-table--standard-char-table'
      (let* ((name (alloc-bytes 40 1)))
        (seq (ptr-write-u64 name 0 8751388474522824037) (ptr-write-u64 name 8 7089075027099874414) (ptr-write-u64 name 16 7953766454941017452) (ptr-write-u64 name 24 7018969065866813796) (ptr-write-u64 name 32 28548142445374834)
             (nl_smd_word name 39))))
    (defun nl_la_name26 (_pad)
      ;; `nlre--nat-cls-key'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 7307984794101689716) (ptr-write-u64 name 16 121)
             (nl_smd_word name 17))))
    (defun nl_la_name27 (_pad)
      ;; `nlre--nat-cls-gen'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 7306858894194847092) (ptr-write-u64 name 16 110)
             (nl_smd_word name 17))))
    (defun nl_la_name28 (_pad)
      ;; `nlre--syntax-cache-generation'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 8751388173909781614) (ptr-write-u64 name 8 7161113929440130158) (ptr-write-u64 name 16 8243116074773341544) (ptr-write-u64 name 24 474315584609)
             (nl_smd_word name 29))))
    (defun nl_la_name29 (_pad)
      ;; `nlre--ct-seen'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 8386596604092771438) (ptr-write-u64 name 8 474147549997)
             (nl_smd_word name 13))))
    (defun nl_la_name30 (_pad)
      ;; `nelisp--chartab-lisp-epoch'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 3270283432187488355) (ptr-write-u64 name 16 8030029381436139884) (ptr-write-u64 name 24 26723)
             (nl_smd_word name 26))))
    (defun nl_la_name31 (_pad)
      ;; `nlre--nat-syntax-state'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 8674342375125101940) (ptr-write-u64 name 16 111550525633325)
             (nl_smd_word name 22))))
    (defun nl_rxsm_ring_symbol (_pad)
      ;; `nlre--entry-string-ring'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7954813989818625134)
             (ptr-write-u64 name 8 7598263559360442996)
             (ptr-write-u64 name 16 29113321767397230)
             (nl_smd_word name 23))))
    (defun nl_rxsm_table_epoch_symbol (_pad)
      ;; `nelisp--chartab-lisp-epoch'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126)
             (ptr-write-u64 name 8 3270283432187488355)
             (ptr-write-u64 name 16 8030029381436139884)
             (ptr-write-u64 name 24 26723)
             (nl_smd_word name 26))))
    (defun nl_rxsm_tracking_symbol (_pad)
      ;; `nlre--cap-track'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7017502317372140654)
             (ptr-write-u64 name 8 30227092691234160)
             (nl_smd_word name 15))))
    (defun nl_rxsm_reference_symbol (_pad)
      ;; `nlre--string-match-entry'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 8391100203720141934)
             (ptr-write-u64 name 8 8386104022916819314)
             (ptr-write-u64 name 16 8751185043426994275)
             (nl_smd_word name 24))))
    (defun nl_rxsm_predicate_reference_symbol (_pad)
      ;; `nlre--string-match-p-entry'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 8391100203720141934)
             (ptr-write-u64 name 8 8386104022916819314)
             (ptr-write-u64 name 16 8389754401667770467)
             (ptr-write-u64 name 24 31090)
             (nl_smd_word name 26))))
    (defun nl_rxsm_last_symbol (_pad)
      ;; `nlre--nat-string-last'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870)
             (ptr-write-u64 name 8 7453010373645643124)
             (ptr-write-u64 name 16 500151970861)
             (nl_smd_word name 21))))
    (defun nl_rxsm_folded_symbol (_pad)
      ;; `nlre--nat-string-last-fold'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870)
             (ptr-write-u64 name 8 7453010373645643124)
             (ptr-write-u64 name 16 8027153364009708589)
             (ptr-write-u64 name 24 25708)
             (nl_smd_word name 26))))
    (defun nl_la_predicate_reference_symbol (_pad)
      ;; `nlre--looking-at-p-entry'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 8028841908693527662)
             (ptr-write-u64 name 8 8386033903397858159)
             (ptr-write-u64 name 16 8751185043426996269)
             (nl_smd_word name 24))))
    (defun nl_la_public_symbol (_pad)
      ;; `looking-at'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 3271705053361041260)
             (ptr-write-u64 name 8 29793)
             (nl_smd_word name 10))))
    (defun nl_la_primitive_symbol (_pad)
      ;; `nelisp--looking-at'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126)
             (ptr-write-u64 name 8 3271705053361041260)
             (ptr-write-u64 name 16 29793)
             (nl_smd_word name 18))))
    (defun nl_rxbuf_ring_symbol (_pad)
      ;; `nlre--entry-buffer-ring'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7954813989818625134)
             (ptr-write-u64 name 8 7378714104023315060)
             (ptr-write-u64 name 16 29113321767400037)
             (nl_smd_word name 23))))
    (defun nl_rxbuf_search_symbol (_pad)
      ;; `nlre--nat-last-search'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870)
             (ptr-write-u64 name 8 8299417727218232692)
             (ptr-write-u64 name 16 448345039205)
             (nl_smd_word name 21))))
    (defun nl_rxbuf_forward_symbol (_pad)
      ;; `nlre--re-search-forward-cls'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7309954818174512238)
             (ptr-write-u64 name 8 3271974472196125485)
             (ptr-write-u64 name 16 3270864992319205222)
             (ptr-write-u64 name 24 7564387)
             (nl_smd_word name 27))))
    (defun nl_rxbuf_backward_symbol (_pad)
      ;; `nlre--re-search-backward'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7309954818174512238)
             (ptr-write-u64 name 8 3271974472196125485)
             (ptr-write-u64 name 16 7237954716668485986)
             (nl_smd_word name 24))))
    (defun nl_rxbuf_last_symbol (_pad)
      ;; `nlre--nat-last'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870)
             (ptr-write-u64 name 8 128038904540532)
             (nl_smd_word name 14))))
    (defun nl_rxsm_case_reader_symbol (_pad)
      ;; `nelisp-casetab--native-range'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7146491824699106670)
             (ptr-write-u64 name 8 3255366276362892129)
             (ptr-write-u64 name 16 8227343653525545326)
             (ptr-write-u64 name 24 1701277281)
             (nl_smd_word name 28))))
    (defun nl_rxbuf_syn_cache_symbol (_pad)
      ;; `nlre--nat-sprogs'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870)
             (ptr-write-u64 name 8 8315737774266461556)
             (nl_smd_word name 16))))
    (defun nl_rxbuf_fold_cache_symbol (_pad)
      ;; `nlre--nat-sprogs-fold'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870)
             (ptr-write-u64 name 8 8315737774266461556)
             (ptr-write-u64 name 16 431315969581)
             (nl_smd_word name 21))))
    (defun nl_rxbuf_std_cache_symbol (_pad)
      ;; `nlre--nat-sprogs-fold-std'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870)
             (ptr-write-u64 name 8 8315737774266461556)
             (ptr-write-u64 name 16 8391100440060585517)
             (ptr-write-u64 name 24 100)
             (nl_smd_word name 25))))
    (defun nl_rxbuf_class_cache_symbol (_pad)
      ;; `nlre--nat-cprogs'
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870)
             (ptr-write-u64 name 8 8315737774265412980)
             (nl_smd_word name 16))))
    (defun nl_rxbuf_fold_class_cache_symbol (_pad)
      ;; `nlre--nat-cprogs-fold'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870)
             (ptr-write-u64 name 8 8315737774265412980)
             (ptr-write-u64 name 16 431315969581)
             (nl_smd_word name 21))))
    (defun nl_rxreplace_context_symbol (_pad)
      (let* ((name (alloc-bytes 48 1)))
        (seq
         (ptr-write-u64 name 0 8458373023767031141)
         (ptr-write-u64 name 8 7599087893589878374)
         (ptr-write-u64 name 16 8227282068072658028)
         (ptr-write-u64 name 24 7867055601596788837)
         (ptr-write-u64 name 32 7957688113262982241)
         (ptr-write-u64 name 40 1954047348)
         (nl_smd_word name 44))))
    (defun nl_la_name56 (_pad)
      ;; `nlre--nat-category-leaf'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 8027496411335699828) (ptr-write-u64 name 16 28817535858997618)
             (nl_smd_word name 23))))
    (defun nl_la_name57 (_pad)
      ;; `nelisp--category-current-table'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 8751179515808735587) (ptr-write-u64 name 16 8389754698058785581) (ptr-write-u64 name 24 111516181427245)
             (nl_smd_word name 30))))
    (defun nl_la_name58 (_pad)
      ;; `nelisp--category-standard-table'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 8751179515808735587) (ptr-write-u64 name 16 8241979218308920109) (ptr-write-u64 name 24 28548142445374820)
             (nl_smd_word name 31))))
    (defun nl_la_name59 (_pad)
      ;; `nlre--nat-canon-last'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 3273676499015904628) (ptr-write-u64 name 16 1953718636)
             (nl_smd_word name 20))))
    (defun nl_rx_propertize_symbol (_pad)
      ;; `nelisp--syntax-propertize-step'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 8083249266160466291) (ptr-write-u64 name 16 8820709379858788210) (ptr-write-u64 name 24 123581047713125)
             (nl_smd_word name 30))))
    (defun nl_la_name60 (_pad)
      ;; `nelisp-casetab--builtin-canon'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7146491824699106670) (ptr-write-u64 name 8 3255366276362892129) (ptr-write-u64 name 16 3273669927900902754) (ptr-write-u64 name 24 474315907427)
             (nl_smd_word name 29))))
    (defun nl_rx_string_properties_symbol (_pad)
      ;; `nelisp--tp-string-properties'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 7956016061200822388) (ptr-write-u64 name 16 8243118316935196007) (ptr-write-u64 name 24 1936025972)
             (nl_smd_word name 28))))
    (defun nl_rx_syn_key_symbol (_pad)
      ;; `nlre--nat-syn-key'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 7307984772846005620) (ptr-write-u64 name 16 121)
             (nl_smd_word name 17))))
    (defun nl_rx_spaces_prepare_symbol (_pad)
      ;; `nlre--nat-spaces-prepare'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7020598542115957870) (ptr-write-u64 name 8 8315161557159062900) (ptr-write-u64 name 16 7310012280541966381) (ptr-write-u64 name 24 0)
             (nl_smd_word name 24))))
    (defun nl_la_refetch (_pad)
      (seq
             (ptr-write-u64 (data-addr nl_smd_cache) 72 (nl_la_name0 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 80 (nl_la_name1 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 88 (nl_la_name2 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 96 (nl_la_name3 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 104 (nl_la_name4 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 112 (nl_la_name5 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 120 (nl_la_name6 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 128 (nl_la_name7 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 136 (nl_la_name8 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 144 (nl_la_name9 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 152 (nl_la_name10 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 160 (nl_la_name11 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 168 (nl_la_name12 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 176 (nl_la_name13 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 184 (nl_la_name14 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 192 (nl_la_name15 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 200 (nl_la_name16 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 216 (nl_la_name18 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 224 (nl_la_name19 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 232 (nl_la_name20 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 240 (nl_la_name21 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 248 (nl_la_name22 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 256 (nl_la_name23 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 264 (nl_la_name24 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 272 (nl_la_name25 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 280 (nl_la_name26 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 288 (nl_la_name27 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 296 (nl_la_name28 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 304 (nl_la_name29 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 312 (nl_la_name30 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 320 (nl_la_name31 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 328 (nl_rxsm_ring_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 336 (nl_rxsm_table_epoch_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 344 (nl_rxsm_tracking_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 352 (nl_rxsm_reference_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 360 (nl_rxsm_predicate_reference_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 384 (nl_rxsm_last_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 392 (nl_rxsm_folded_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 400 (nl_la_predicate_reference_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 408 (nl_la_public_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 416 (nl_la_primitive_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 424 (nl_rxbuf_ring_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 432 (nl_rxbuf_search_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 440 (nl_rxbuf_forward_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 448 (nl_rxbuf_backward_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 456 (nl_rxbuf_last_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 464 (nl_rxsm_case_reader_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 472 (nl_rxbuf_syn_cache_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 480 (nl_rxbuf_fold_cache_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 488 (nl_rxbuf_std_cache_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 496 (nl_rxbuf_class_cache_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 504 (nl_rxbuf_fold_class_cache_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 512 (nl_rxreplace_context_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 520 (nl_la_name56 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 528 (nl_la_name57 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 536 (nl_la_name58 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 544 (nl_la_name59 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 552 (nl_la_name60 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 600 (nl_rx_propertize_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 624 (nl_rx_string_properties_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 632 (nl_rx_syn_key_symbol 0))
             (ptr-write-u64 (data-addr nl_smd_cache) 664 (nl_rx_spaces_prepare_symbol 0))
             ;; A regexp may publish before any match-data function runs.
             (nl_smd_symbols 0)
             ;; Before symbol objects exist the words are views: use them once.
             (ptr-write-u64 (data-addr nl_smd_cache) 64
                            (if (= (nl_symcells_mirror) 0) -1
                              (heap-read-u64 (data-addr nl_mxcache_epoch) 0)))
             1))
    (defun nl_la_symbols_current (_pad)
      (if (= (ptr-read-u64 (data-addr nl_smd_cache) 72) 0) 0
        (= (ptr-read-u64 (data-addr nl_smd_cache) 64)
           (heap-read-u64 (data-addr nl_mxcache_epoch) 0))))
    (defun nl_la_symbols (_pad)
      (if (= (nl_la_symbols_current 0) 1) 1 (nl_la_refetch 0)))
    ;; A search after a collection resolves the cached symbols again; one
    ;; that skipped this ran in Lisp.
    (defun nl_rxsm_symbols (_regexp)
      (seq (nl_la_symbols 0) 1))
    (defun nl_rxsm_reference (predicate)
      (if (= (nl_la_symbols_current 0) 1)
          (ptr-read-u64 (data-addr nl_smd_cache) (if (= predicate 1) 360 352))
        (if (= predicate 1) (nl_rxsm_predicate_reference_symbol 0)
          (nl_rxsm_reference_symbol 0))))
    (defun nl_rxentry_value (env sym)
      (let* ((plain (logand (ptr-read-u64 (vw-addr symbol sym) 0) 831)))
        (if (if (= plain 4) 1 (= plain 16))
            (ptr-read-u64 sym (vw-off symbol 16))
          (nl_sym_find_value_general_w env sym))))
    ;; The value word of cached symbol I.
    (defun nl_la_value (env i)
      (nl_rxentry_value env (ptr-read-u64 (data-addr nl_smd_cache) (+ 72 (* 8 i)))))
    ;; Two fixnum positions in one fixnum word.
    (defun nl_rxentry_span_start (word)
      (vw-fixnum (shr (vw-fixnum-sar word) 31)))
    (defun nl_rxentry_span_end (word)
      (vw-fixnum (logand (vw-fixnum-sar word) 2147483647)))
    ;; 1 when W is a vector word.
    (defun nl_la_vector_p (w)
      (if (vw-is vectorlike-only w) (if (= (logand (ptr-read-u64 (vw-addr vectorlike-only w) 0) 63) 8) 1 0) 0))
    ;; FOLD is the word of the fold setting: 3 (nil) or 7 (t).  The product
    ;; with a 62-bit odd constant carries every byte into the top 8 bits.
    (defun nl_la_hash (data n fold)
      (let* ((i 0) (h n))
        (seq
         (while (<= (+ i 8) n)
           (seq (setq h (+ (* h 1000003) (ptr-read-u64 (+ data i) 0))) (setq i (+ i 8))))
         (while (< i n)
           (seq (setq h (+ (* h 31) (ptr-read-u8 (+ data i) 0))) (setq i (+ i 1))))
         (logand (shr (* (+ h fold) 2870177450012600261) 56) 255))))
    ;; 1 when COPY is a string of REGEXP's kind with the N bytes at DATA.
    (defun nl_la_same (regexp data n copy)
      (if (/= (nl_val_tag copy) (nl_val_tag regexp)) 0
        (if (/= (m5_strlen copy) n) 0
          (let* ((other (nl_bi_strptr copy)) (i 0) (same 1))
            (seq
             (while (if (= same 1) (<= (+ i 8) n) 0)
               (if (= (ptr-read-u64 (+ data i) 0) (ptr-read-u64 (+ other i) 0))
                   (setq i (+ i 8))
                 (setq same 0)))
             (while (if (= same 1) (< i n) 0)
               (if (= (ptr-read-u8 (+ data i) 0) (ptr-read-u8 (+ other i) 0))
                   (setq i (+ i 1))
                 (setq same 0)))
             same)))))
    ;; 1 when the row at BASE holds REGEXP for the FOLD setting.
    (defun nl_la_holds (regexp data n box base fold)
      (if (/= (ptr-read-u64 box (+ base 8)) fold) 0
        (nl_la_same regexp data n (ptr-read-u64 box base))))
    ;; 1 when the translation memo describes BUFFER and the current epochs.
    (defun nl_la_memo_current (env buffer)
      (if (/= (nl_la_value env 10) buffer) 0
        (if (/= (nl_la_value env 11) (nl_la_value env 12)) 0
          (if (= (nl_la_value env 13)
                 (nl_imm_int (heap-read-u64 (data-addr nl_function_epoch) 0)))
              1 0))))
    ;; `symbol-function'
    (defun nl_la_word0 (_pad)
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7362660191469140339) (ptr-write-u64 name 8 31084746153094773)
             (nl_smd_word name 15))))
    ;; `set-case-table'
    (defun nl_la_word1 (_pad)
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7310293698744706419) (ptr-write-u64 name 8 111516181427245)
             (nl_smd_word name 14))))
    ;; `nelisp-casetab--epoch-owner'
    (defun nl_la_word2 (_pad)
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7146491824699106670) (ptr-write-u64 name 8 3255366276362892129) (ptr-write-u64 name 16 8606147339296403557) (ptr-write-u64 name 24 7497070)
             (nl_smd_word name 27))))
    ;; `nelisp--closure-cons'
    (defun nl_la_word3 (_pad)
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 3271146553127955555) (ptr-write-u64 name 16 1936617315)
             (nl_smd_word name 20))))
    ;; `nelisp-casetab--buffer-tables'
    (defun nl_la_word4 (_pad)
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7146491824699106670) (ptr-write-u64 name 8 3255366276362892129) (ptr-write-u64 name 16 8371473062186874210) (ptr-write-u64 name 24 495622840929)
             (nl_smd_word name 29))))
    ;; `nelisp-casetab--standard'
    (defun nl_la_word5 (_pad)
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 7146491824699106670) (ptr-write-u64 name 8 3255366276362892129) (ptr-write-u64 name 16 7237954635114312819)
             (nl_smd_word name 24))))
    ;; `nelisp-casetab--builtin-canon'
    (defun nl_la_word6 (_pad)
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7146491824699106670) (ptr-write-u64 name 8 3255366276362892129) (ptr-write-u64 name 16 3273669927900902754) (ptr-write-u64 name 24 474315907427)
             (nl_smd_word name 29))))
    ;; `gethash'
    (defun nl_la_word7 (_pad)
      (let* ((name (alloc-bytes 8 1)))
        (seq (ptr-write-u64 name 0 29400259779388775)
             (nl_smd_word name 7))))
    ;; `puthash'
    (defun nl_la_word8 (_pad)
      (let* ((name (alloc-bytes 8 1)))
        (seq (ptr-write-u64 name 0 29400259779392880)
             (nl_smd_word name 7))))
    ;; `nelisp-casetab--native-extra'
    (defun nl_la_word9 (_pad)
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7146491824699106670) (ptr-write-u64 name 8 3255366276362892129) (ptr-write-u64 name 16 7290594931032482158) (ptr-write-u64 name 24 1634890872)
             (nl_smd_word name 28))))
    ;; `char-table-p'
    (defun nl_la_word10 (_pad)
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7089075026999208035) (ptr-write-u64 name 8 1882023276)
             (nl_smd_word name 12))))
    ;; `nlre--translate-cache'
    (defun nl_la_word11 (_pad)
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 8247266490620996718) (ptr-write-u64 name 8 3271148666134687329) (ptr-write-u64 name 16 435543040355)
             (nl_smd_word name 21))))
    ;; `char-table-range'
    (defun nl_la_word12 (_pad)
      (let* ((name (alloc-bytes 16 1)))
        (seq (ptr-write-u64 name 0 7089075026999208035) (ptr-write-u64 name 8 7306930285238379884)
             (nl_smd_word name 16))))
    ;; `nelisp-casetab--native-range'
    (defun nl_la_word13 (_pad)
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7146491824699106670) (ptr-write-u64 name 8 3255366276362892129) (ptr-write-u64 name 16 8227343653525545326) (ptr-write-u64 name 24 1701277281)
             (nl_smd_word name 28))))
    ;; `vector'
    (defun nl_la_word14 (_pad)
      (let* ((name (alloc-bytes 8 1)))
        (seq (ptr-write-u64 name 0 125823019607414)
             (nl_smd_word name 6))))
    ;; `nlre--refresh-translate-memo'
    (defun nl_la_word15 (_pad)
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 7309954818174512238) (ptr-write-u64 name 8 8247266744258097766) (ptr-write-u64 name 16 3271148666134687329) (ptr-write-u64 name 24 1869440365)
             (nl_smd_word name 28))))
    ;; A list of up to four words.
    (defun nl_la_list1 (a) (nelisp_cons_construct_w a (vw-nil) 0))
    (defun nl_la_list2 (a b) (nelisp_cons_construct_w a (nl_la_list1 b) 0))
    (defun nl_la_list3 (a b c) (nelisp_cons_construct_w a (nl_la_list2 b c) 0))
    ;; The value of the global variable SYM, nil when it is unbound.
    (defun nl_la_global (env sym)
      (let* ((value (nl_rxentry_value env sym)))
        (if (= (nl_la_bound env value) 1) value (vw-nil))))
    ;; 1 when `set-case-table' is still the epoch-aware one, as
    ;; `nlre--translate-owner-p' tests it.
    (defun nl_la_case_owner (env)
      (let* ((owner (nl_la_global env (nl_la_word2 0))))
        (if (= owner (vw-nil)) 0
          (let* ((current (nl_rxentry_delegate (nl_la_list1 (nl_la_word1 0))
                                              env (nl_la_word0 0))))
            (if (= current owner) 1
              (let* ((closure (nl_rxentry_delegate (nl_la_list1 owner)
                                                   env (nl_la_word3 0))))
                (if (= closure (vw-nil)) 0
                  (if (= closure (nl_rxentry_delegate (nl_la_list1 current)
                                                      env (nl_la_word3 0)))
                      1 0))))))))
    ;; Lisp prepares a table which this code cannot read (no canon yet, or a
    ;; foundation-adapter table).  It is counted with the delegated calls.
    (defun nl_la_refresh_lisp (env buffer)
      (seq
       (nl_rx_count 1)
       (nl_rxentry_delegate
        (nl_la_list2 buffer (nl_imm_int (heap-read-u64 (data-addr nl_function_epoch) 0)))
        env (nl_la_word15 0))))
    ;; Store VALUE in the cached variable I.
    (defun nl_la_store (env i value)
      (let* ((sym (ptr-read-u64 (data-addr nl_smd_cache) (+ 72 (* 8 i)))))
        (if (= (nl_smd_plain_p sym) 1) (seq (nl_sym_set_w env sym value) 1)
          (nl_smd_set_lisp env sym value))))
    (defun nl_la_memo_store (env buffer value)
      ;; A collection during the read leaves the cached symbols to refetch.
      (seq (nl_la_symbols 0)
           (nl_la_store env 10 buffer)
           (nl_la_store env 11 (nl_la_value env 12))
           (nl_la_store env 13 (nl_imm_int (heap-read-u64 (data-addr nl_function_epoch) 0)))
           (nl_la_store env 9 value)))
    ;; The memo entry for the custom table TABLE, whose canon is CANON and
    ;; which is the standard table when STD is t; the one already in
    ;; `nlre--translate-cache' when it still describes them.  As
    ;; `nlre--read-translate-table', without its two fold shortcuts.
    (defun nl_la_case_entry (env table canon std)
      (let* ((cache (nl_la_global env (nl_la_word11 0)))
             (kept (nl_rxentry_delegate (nl_la_list2 table cache) env (nl_la_word7 0)))
             (lookup (nl_rxentry_delegate (nl_la_list1 (nl_la_word12 0))
                                          env (nl_la_word0 0))))
        (if (and (= (nl_la_vector_p kept) 1) (= (nl_vector_length kept) 8)
                 (= (ptr-read-u64 kept (vw-off vectorlike 8)) canon) (= (ptr-read-u64 kept (vw-off vectorlike 40)) lookup)
                 (= (ptr-read-u64 kept (vw-off vectorlike 64)) std))
            kept
          (let* ((entry (nl_rxentry_delegate
                         (nelisp_cons_construct_w
                          canon
                          (nelisp_cons_construct_w
                           (if (= (nl_rxentry_delegate (nl_la_list1 canon)
                                                       env (nl_la_word10 0)) (vw-nil))
                               (nl_la_global env (nl_la_word13 0))
                             lookup)
                           (nelisp_cons_construct_w
                            (vw-nil) (nelisp_cons_construct_w
                                      (vw-nil) (nelisp_cons_construct_w
                                                lookup (nelisp_cons_construct_w
                                                        canon (nl_la_list2 (vw-nil) std) 0) 0) 0) 0) 0) 0)
                         env (nl_la_word14 0))))
            (seq (nl_rxentry_delegate (nl_la_list3 table entry cache) env (nl_la_word8 0))
                 entry)))))
    ;; `nlre--builtin-equal-cache'
    (defun nl_la_word16 (_pad)
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 8458372723153988718) (ptr-write-u64 name 8 8170987051172523113) (ptr-write-u64 name 16 7521962881230594421) (ptr-write-u64 name 24 101)
             (nl_smd_word name 25))))
    ;; `car'
    (defun nl_la_word17 (_pad)
      (let* ((name (alloc-bytes 8 1)))
        (seq (ptr-write-u64 name 0 7496035)
             (nl_smd_word name 3))))
    ;; `cdr'
    (defun nl_la_word18 (_pad)
      (let* ((name (alloc-bytes 8 1)))
        (seq (ptr-write-u64 name 0 7496803)
             (nl_smd_word name 3))))
    ;; 1 when CANON maps every character as the built-in canon BUILTIN does:
    ;; `nlre--canon-builtin-equal-p', with its verdict for this case epoch
    ;; kept in the same table.
    (defun nl_la_canon_same (canon builtin)
      (let* ((c 0) (same 1))
        (seq
         (while (and (= same 1) (< c 4194304))
           (let* ((a (nl_char_table_get_raw_w canon c 0))
                  (b (nl_char_table_get_raw_w builtin c 0))
                  (self (nl_imm_int c)))
             (seq (if (= (if (= a (vw-nil)) self a) (if (= b (vw-nil)) self b)) 0 (setq same 0))
                  ;; No case table maps the planes between the last assigned
                  ;; characters and the raw bytes.
                  (setq c (if (= c 1114111) 4194176 (+ c 1))))))
         same)))
    (defun nl_la_canon_builtin (env canon)
      (let* ((builtin (nl_la_global env (nl_la_word6 0))))
        (if (= canon builtin) 1
          (if (= builtin (vw-nil)) 0
            ;; A verdict holds for its canon object whatever the case epoch: a
            ;; table rebuild makes a new object.  The runtime dump carries the
            ;; standard table's, so this compares only a rebuilt one, once.
            (let* ((cache (nl_la_global env (nl_la_word16 0)))
                   (kept (nl_rxentry_delegate (nl_la_list2 canon cache) env (nl_la_word7 0))))
              (if (/= kept (vw-nil))
                  (if (= (nl_rxentry_delegate (nl_la_list1 kept) env (nl_la_word18 0)) (vw-nil)) 0 1)
                (let* ((same (nl_la_canon_same canon builtin))
                       (epoch (seq (nl_la_symbols 0) (nl_la_value env 12))))
                  (seq (nl_rxentry_delegate
                        (nl_la_list3 canon
                                     (nelisp_cons_construct_w epoch (if (= same 1) (vw-t) (vw-nil)) 0)
                                     cache)
                        env (nl_la_word8 0))
                       same))))))))
    ;; `nlre--refresh-translate-memo' without Lisp: read BUFFER's case table as
    ;; `current-case-table' does and store the four memo variables.
    (defun nl_la_refresh_memo (env buffer)
      (if (= (nl_la_case_owner env) 0)
          (seq (nl_la_symbols 0) (nl_la_store env 10 (vw-nil)))
        (let* ((tables (nl_la_global env (nl_la_word4 0)))
               (standard (nl_la_global env (nl_la_word5 0)))
               (own (nl_rxentry_delegate (nl_la_list2 buffer tables) env (nl_la_word7 0)))
               (table (if (= own (vw-nil)) standard own)))
          ;; No standard table yet: the built-in fold is in force.
          (if (= table (vw-nil)) (nl_la_memo_store env buffer (vw-nil))
            (seq
             (if (= own (vw-nil))
                 (nl_rxentry_delegate (nl_la_list3 buffer table tables) env (nl_la_word8 0))
               0)
             ;; A foundation-adapter table satisfies `char-table-p' but is no
             ;; native char-table (tag 9), which the primitives below need.
             (if (/= (nl_val_tag table) 9)
                 (nl_la_refresh_lisp env buffer)
               (let* ((canon (nl_apply_function_w
                              (nl_la_global env (nl_la_word9 0))
                              (nl_la_list2 table (nl_imm_int 1)) env 0)))
                 (if (= canon (vw-nil))
                     (nl_la_refresh_lisp env buffer)
                   (nl_la_memo_store
                    env buffer
                    (if (and (= table standard) (= (nl_la_canon_builtin env canon) 1))
                        (vw-nil)
                      (nl_la_case_entry env table canon
                                        (if (= table standard) (vw-t) (vw-nil)))))))))))))
    (defun nl_la_memo_ready (env buffer)
      (if (= (nl_la_value env 14) (vw-nil)) 0
        (if (= (nl_la_memo_current env buffer) 1) 1
          (if (= (nl_rx_lisp_ok 0) 1)
              (seq (nl_rx_lisp_set 0)
                   (nl_la_refresh_memo env buffer)
                   ;; The refresh allocates: refetch before any cached read.
                   (nl_la_symbols 0)
                   (nl_rx_lisp_set 1)
                   (nl_la_memo_current env buffer))
            0))))
    ;; 1 when the fold translation in force is the built-in one, as
    ;; `nlre--nat-searchable-text' tests it.
    (defun nl_la_fold_ok (env buffer)
      (if (= (nl_la_memo_ready env buffer) 0) 0
        (if (= (nl_la_value env 9) (vw-nil)) 1 0)))
    ;; The register vector of the N > 1 groups the matcher left in CAPS, shifted
    ;; to buffer positions.  As `nlre--nat-publish': nil for an unmatched group.
    (defun nl_la_caps (caps n bias)
      (let* ((box (alloc-bytes (+ 8 (* n 8)) 8)) (i 0))
        (seq
         (ptr-write-u64 box 0 (+ 8 (* n 256)))
         (while (< i n)
           (let* ((s (ptr-read-u64 (vw-addr vectorlike caps) (+ 8 (* i 16))))
                  (e (ptr-read-u64 (vw-addr vectorlike caps) (+ 16 (* i 16)))))
             (seq
              (ptr-write-u64 box (+ 8 (* i 8))
                             (if (if (= i 0) 0 (< s 0)) (vw-nil)
                               (nelisp_cons_construct_w (+ s bias) (+ e bias) 0)))
              (setq i (+ i 1)))))
         (vw-ref vectorlike box))))
    ;; Buffer registers use one fixnum per participating group. The existing
    ;; vector is immutable and can be reused when every capture is unchanged.
    (defun nl_rxentry_packed_caps (caps n old)
      (let* ((same (if (= (nl_la_vector_p old) 1) (= (nl_vector_length old) n) 0))
             (i 0) (span (vw-nil)) (answer old))
        (seq
         (while (< i n)
           (let* ((start (ptr-read-u64 caps (+ (vw-off vectorlike-only 8) (* i 16))))
                  (end (ptr-read-u64 caps (+ (vw-off vectorlike-only 16) (* i 16)))))
             (seq
              (setq span (if (< start 0) (vw-nil)
                           (vw-fixnum (+ (* (+ (vw-fixnum-sar start) 1) 2147483648) (+ (vw-fixnum-sar end) 1)))))
              (if (if (= same 1) (= span (ptr-read-u64 old (+ (vw-off vectorlike-only 8) (* i 8)))) 0) 0
                (seq
                 (if (= answer old)
                     (seq (setq answer (vw-ref vectorlike (alloc-bytes (+ 8 (* n 8)) 8)))
                          (ptr-write-u64 (vw-addr vectorlike-only answer) 0 (+ 8 (* n 256)))
                          (let* ((j 0))
                            (while (< j i)
                              (seq (ptr-write-u64 answer (+ (vw-off vectorlike-only 8) (* j 8)) (ptr-read-u64 old (+ (vw-off vectorlike-only 8) (* j 8))))
                                   (setq j (+ j 1))))))
                   0)
                 (setq same 0)
                 (ptr-write-u64 answer (+ (vw-off vectorlike-only 8) (* i 8)) span)))
              (setq i (+ i 1)))))
         answer)))
    ;; Store the registers of hit R; 7, or 0 when the leaf has to decline.
    (defun nl_la_publish (env r ng chars caps buffer)
      (let* ((caps-sym (ptr-read-u64 (data-addr nl_smd_cache) 0))
             (buf-sym (ptr-read-u64 (data-addr nl_smd_cache) 8)))
        (if 1
            ;; The final 1-based position must fit in 30 bits, including
            ;; an empty match just beyond the last character.
            (let* ((small (< chars 1073741823))
                   (capture-word
                    (if (= small 0) (nl_la_caps caps ng 4)
                      (if (= ng 1) (vw-fixnum (+ r 2147483649))
                        (nl_rxentry_packed_caps caps ng (if (= (nl_smd_plain_p caps-sym) 1) (ptr-read-u64 caps-sym (vw-off symbol 16)) (vw-nil)))))))
              (if (= (if (if (= (nl_smd_plain_p caps-sym) 1) (= (ptr-read-u64 caps-sym (vw-off symbol 16)) capture-word) 0) 1
                       (nl_smd_set env caps-sym capture-word)) 0) 0
                (if (= (if (if (= (nl_smd_plain_p buf-sym) 1) (= (ptr-read-u64 buf-sym (vw-off symbol 16)) buffer) 0) 1
                         (nl_smd_set env buf-sym buffer)) 0) 0
                  (vw-t))))
          0)))
    ;; Match PROGRAM at point of the whole buffer.  7, nil (3), or 0.
    (defun nl_la_match (inhibit env buffer program)
      (let* ((caps (nl_la_value env 1))
             (scratch (nl_la_value env 2)))
        (if (/= (nl_la_vector_p caps) 1) 0
          (if (/= (m5_string_tag_p (nl_val_tag scratch)) 1) 0
            (nl_la_match_at inhibit env buffer program (nl_bi_strptr program) caps scratch)))))
    ;; The same for a caller which has checked CAPS and SCRATCH and holds the
    ;; bytes of PROGRAM.
    (defun nl_la_match_at (inhibit env buffer program program-data caps scratch)
      (let* ((r (vw-addr vectorlike buffer))
             (chars (vw-fixnum-sar (ptr-read-u64 r 120)))
             (pend (ptr-read-u64 r 104))
             (start (if (= pend (vw-nil)) (vw-fixnum-sar (ptr-read-u64 r 112)) (- (vw-fixnum-sar pend) 1))))
            (let* ((quick (if (= (m5_rx_w program-data (m5_rx_w program-data 3)) 15)
                              (m5_rx_buffer_ascii_class program-data buffer start chars 2 caps) -2))
                   (found (if (= quick -2)
                              (m5_rx_buffer_search program buffer start chars
                                                   (+ (* 2 chars) 1) caps scratch env) quick)))
              (if (= found -1) (vw-nil)
                (if (< found 0) 0
                  (if (if (= inhibit (vw-nil)) (= (nl_la_value env 6) (vw-nil)) 0)
                      (nl_la_publish env found (m5_rx_w program-data 1)
                                     chars caps buffer)
                    (vw-t)))))))
    ;; The same in a narrowed buffer: the accessible portion is the subject,
    ;; so positions move back by BEGV - 1 before they are stored.
    (defun nl_la_narrow (inhibit env buffer program)
      (let* ((caps (nl_la_value env 1))
             (scratch (nl_la_value env 2))
             (r (vw-addr vectorlike buffer))
             (chars (vw-fixnum-sar (ptr-read-u64 r 120)))
             (pend (ptr-read-u64 r 104))
             (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
             (cb (if (vw-is nil ns) 0 (if (vw-is fixnum ns) (- (vw-fixnum-sar ns) 1) -1)))
             (ce (if (vw-is nil ne) chars (if (vw-is fixnum ne) (- (vw-fixnum-sar ne) 1) -1)))
             (start (if (= pend (vw-nil)) (vw-fixnum-sar (ptr-read-u64 r 112)) (- (vw-fixnum-sar pend) 1))))
        (if (/= (nl_la_vector_p caps) 1) 0
          (if (/= (m5_string_tag_p (nl_val_tag scratch)) 1) 0
            (if (if (< cb 0) 1 (if (> ce chars) 1 (if (< start cb) 1 (> start ce)))) 0
              (let* ((found (m5_rx_region_match program buffer cb ce (- start cb)
                                                caps scratch env)))
                (if (= found -1) (vw-nil)
                  (if (< found 0) 0
                    (if (if (= inhibit (vw-nil)) (= (nl_la_value env 6) (vw-nil)) 0)
                        (let* ((ng (m5_rx_w (nl_bi_strptr program) 1)))
                          (seq
                           (nl_la_shift caps ng cb)
                           (nl_la_publish env (+ found (* cb 2147483649)) ng
                                          chars caps buffer)))
                      (vw-t))))))))))
    ;; Add DELTA characters to the matched registers in CAPS (fixnum words).
    (defun nl_la_shift (caps ng delta)
      (let* ((i 0))
        (seq
         (while (< i ng)
           (let* ((s (ptr-read-u64 (vw-addr vectorlike caps) (+ 8 (* i 16))))
                  (e (ptr-read-u64 (vw-addr vectorlike caps) (+ 16 (* i 16)))))
             (seq
              (if (< s 0) 0
                (seq (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* i 16)) (+ s (* 4 delta)))
                     (ptr-write-u64 (vw-addr vectorlike caps) (+ 16 (* i 16)) (+ e (* 4 delta)))))
              (setq i (+ i 1)))))
         1)))
    ;; A memo row of kind 1 for the fold setting in force: test what the Lisp
    ;; path tests.  7, nil (3) or 0 (decline).
    (defun nl_la_row (inhibit env box base)
      (let* ((fold (ptr-read-u64 box (+ base 8))))
        (if (/= (nl_la_value env 5) (vw-nil)) 0
          (if (/= (nl_la_value env 7) (vw-t)) 0
            (if (= (nl_la_value env 8) (vw-nil)) 0
              (let* ((buffer (nl_la_value env 3)))
                (if (= (nl_gb_record buffer) 0) 0
                  (let* ((r (vw-addr vectorlike buffer)))
                    (if (if (= fold (vw-nil)) 1 (= (nl_la_fold_ok env buffer) 1))
                        (if (if (= (ptr-read-u64 r 64) (vw-nil)) (= (ptr-read-u64 r 72) (vw-nil)) 0)
                            (nl_la_match inhibit env buffer (ptr-read-u64 box (+ base 16)))
                          (nl_la_narrow inhibit env buffer (ptr-read-u64 box (+ base 16))))
                      0)))))))))
    ;; A row of kind 2 is a program which reads syntax.  Everything the Lisp
    ;; path would consult is read live here, so nothing is stamped or cached.
    ;; 1 when value word V is that of a bound variable.
    (defun nl_la_bound (env v)
      (if (if (= v 0) 1 (= v 2)) 0
        (if (= (wf_bytecode_w_unbound_p env v) 1) 0 1)))
    ;; 1 when the class maps in the capture vector are those of the current
    ;; buffer's syntax table and nothing moved since `nlre--nat-cls-fill'.
    ;; The table is chosen as `emacs-syntax-table-current' chooses it.
    ;; 1 when the maps Lisp filled are those of TABLE and nothing moved.
    (defun nl_rx_maps_lisp (env table)
      (if (/= (nl_la_value env 26) table) 0
        (if (/= (nl_la_value env 27) (nl_la_value env 28)) 0
          (let* ((lisp (nl_la_value env 30)))
            (if (vw-isnt fixnum lisp) 0
              (= (nl_la_value env 29)
                 (nl_imm_int (+ (logand (atomic-fetch-add 268436312 0) 1099511627775)
                                (vw-fixnum-sar lisp)))))))))
    ;; Fill the assertion map (slots 204..331: 1 word, 2 symbol, 0 other),
    ;; the class map (slots 332..459) and the syntax slot 465 of the
    ;; capture vector from TABLE.  The keys Lisp checks are cleared, so it
    ;; refills before its own next use; the native words remember the fill.
    ;; TABLE, or 0 when it is not a char-table.
    (defun nl_rx_maps_native (env table)
      (let* ((caps (nl_la_value env 1))
             (cache (data-addr nl_smd_cache))
             (epoch (nl_rx_epoch env)))
        (if (= (nl_la_vector_p caps) 0) 0
          (if (< (sar (ptr-read-u64 (vw-addr vectorlike caps) 0) 8) 472) 0
            (if (and (= (ptr-read-u64 cache 640) table) (= (ptr-read-u64 cache 648) epoch)
                     (= (ptr-read-u64 cache 656) caps) (= (nl_la_value env 26) (vw-nil)))
                table
              (if (and (/= (nl_val_tag table) 9) (/= (nl_val_tag table) 8)) 0
                (if (if (= (nl_smd_set env (ptr-read-u64 cache 280) (vw-nil)) 0) 1
                      (= (nl_smd_set env (ptr-read-u64 cache 632) (vw-nil)) 0)) 0
                (let* ((c 0) (ok 1) (codes (alloc-bytes 128 8)))
                  (seq
                   (nk_chars_ascii_codes table env codes)
                   (wf_dirty_fx_vector caps)
                   (while (< c 128)
                     (let* ((code (ptr-read-u8 codes c)))
                       (seq
                        (if (= code 255) (setq ok 0) 0)
                        (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* 8 (+ 332 c)))
                                       (nl_imm_int (if (= code 255) 16 code)))
                        (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* 8 (+ 204 c)))
                                       (nl_imm_int (if (= code 2) 1 (if (= code 3) 2 0))))
                        (setq c (+ c 1)))))
                   (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* 8 465)) table)
                   (ptr-write-u64 cache 640 table)
                   (ptr-write-u64 cache 648 epoch)
                   (ptr-write-u64 cache 656 caps)
                   (if (= ok 1) table 0))))))))))
    (defun nl_la_maps_current (env)
      (if (/= (seq (nl_rx_unspill (nl_la_value env 1)) (nl_la_value env 23)) (vw-nil)) 0
        (let* ((local (nl_la_value env 24))
               (table (if (= (nl_la_bound env local) 1) local (nl_la_value env 25))))
          (if (if (= table (vw-nil)) 1 (= (nl_la_bound env table) 0)) 0
            (if (= (nl_rx_maps_lisp env table) 1) table
              (nl_rx_maps_native env table))))))
    ;; 3 when BUFFER needs no syntax context, the context vector filled for
    ;; one run when it does, 0 to leave the question to Lisp.
    (defun nl_la_context (env buffer table)
      (let* ((r (vw-addr vectorlike buffer)))
        ;; Without `parse-sexp-lookup-properties' the answer is nil: do not
        ;; look up the buffer-local `syntax-propertize-function' for it.
        (if (= (nl_la_value env 18) (vw-nil)) (vw-nil)
          (nl_rx_context env (ptr-read-u64 r 80) (nl_la_value env 19) table))))
    ;; 3 when the subject with interval tree ROOT needs no syntax context, the
    ;; context vector filled for one run when it does, 0 when it cannot be.
    (defun nl_rx_context (env root function table)
      (if (= (nl_la_value env 18) (vw-nil)) (vw-nil)
        (let* ((defaults (nl_la_value env 22))
               (fallback (if (vw-is cons defaults) (nl_rx_default_syntax defaults) (vw-nil))))
          (if (if (= function (vw-nil)) (if (= root (vw-nil)) (= fallback (vw-nil)) 0) 0) (vw-nil)
            (let* ((done (if (= function (vw-nil)) (vw-nil) (nl_la_value env 20)))
                   (state (nl_la_value env 31)))
              (if (if (= function (vw-nil)) 0 (vw-isnt fixnum done)) 0
                (if (/= (nl_la_vector_p state) 1) 0
                  (if (< (sar (ptr-read-u64 (vw-addr vectorlike state) 0) 8) 10) 0
                    (let* ((slots (+ (vw-addr vectorlike state) 8))
                           (generation (+ (vw-fixnum-sar (ptr-read-u64 slots 48)) 1)))
                      (seq
                       (if (< generation 16777215) 0
                         (let* ((codes (ptr-read-u64 slots 40)) (i 0))
                           (seq (wf_dirty_fx_vector codes)
                                (while (< i 128)
                                  (seq (ptr-write-u64 (vw-addr vectorlike codes) (+ 8 (* 8 i)) (vw-nil)) (setq i (+ i 1))))
                                (setq generation 1))))
                       (wf_dirty_fx_vector state)
                       ;; A subject without a tree is t, as in Lisp.
                       (ptr-write-u64 slots 0 (if (= root (vw-nil)) (vw-t) root))
                       (ptr-write-u64 slots 24 table)
                       (ptr-write-u64 slots 32 fallback)
                       (ptr-write-u64 slots 48 (vw-fixnum generation))
                       (ptr-write-u64 slots 56 (if (= function (vw-nil))
                                                   (vw-fixnum 1099511627776)
                                                 (- done (vw-fixnum-delta 1))))
                       (ptr-write-u64 slots 64 (vw-nil))
                       (ptr-write-u64 slots 72 (nl_rx_syntax_aliases (nl_la_value env 21)))
                       state))))))))))
    ;; Put CONTEXT into capture slot 471.
    (defun nl_rx_install (caps context)
      (seq (nl_rx_unspill caps)
           (ptr-write-u64 (+ (vw-addr vectorlike caps) 8) (* 8 471) (if (= context (vw-nil)) (vw-fixnum-literal -1) context))))
    ;; Release CONTEXT after a run; the position it asked to have propertized,
    ;; or 3.
    (defun nl_rx_release (caps context)
      (if (vw-is nil context) (vw-nil)
        (let* ((slots (+ (vw-addr vectorlike context) 8))
               (asked (ptr-read-u64 slots 64)))
          (seq (if (= (nl_rx_spilled caps) 1) 0
                 (ptr-write-u64 (+ (vw-addr vectorlike caps) 8) (* 8 471) (vw-fixnum-literal -1)))
               (ptr-write-u64 slots 0 (vw-nil))
               (ptr-write-u64 slots 24 (vw-nil))
               (ptr-write-u64 slots 32 (vw-nil))
               (ptr-write-u64 slots 56 (vw-fixnum 1099511627776))
               (ptr-write-u64 slots 72 (vw-nil))
               (if (= asked (vw-nil)) 0 (ptr-write-u64 (data-addr nl_smd_cache) 592 asked))
               asked))))
    ;; The interval tree of the string SUBJECT, nil when it has no properties.
    (defun nl_rx_subject_root (env subject)
      (let* ((table (nl_rxentry_value env (ptr-read-u64 (data-addr nl_smd_cache) 624))))
        (if (= (nl_la_bound env table) 0) (vw-nil) (nl_rx_table_get table subject))))

    ;; As `nl_la_match', after the class maps and the context are ready.
    ;; A run which needed unpropertized text declines.
    (defun nl_la_syntax_run (inhibit env buffer program context)
      (let* ((caps (nl_la_value env 1))
             (scratch (nl_la_value env 2))
             (r (vw-addr vectorlike buffer))
             (chars (vw-fixnum-sar (ptr-read-u64 r 120)))
             (pend (ptr-read-u64 r 104))
             (start (if (= pend (vw-nil)) (vw-fixnum-sar (ptr-read-u64 r 112)) (- (vw-fixnum-sar pend) 1)))
             (slot (+ (+ (vw-addr vectorlike caps) 8) (* 8 471)))
             (slots (if (vw-is nil context) 0 (+ (vw-addr vectorlike context) 8))))
        (seq
         ;; Without a context the slot is written too: an earlier run may
         ;; have left its context there (-3 is the fixnum -1, none).
         (ptr-write-u64 slot 0 (if (vw-is nil context) (vw-fixnum-literal -1) context))
         (let* ((found (m5_rx_buffer_search program buffer start chars
                                            (+ (* 2 chars) 1) caps scratch env))
                (asked (if (vw-is nil context) (vw-nil) (ptr-read-u64 slots 64))))
           (seq
            (if (vw-is nil context) 0
              (seq
               ;; The matcher releases a context it borrowed. If it declined
               ;; before borrowing this one, release it here.
               (if (= (ptr-read-u64 slot 0) (vw-fixnum-literal -1)) 0
                 (seq (if (= (nl_rx_spilled caps) 1) 0 (ptr-write-u64 slot 0 (vw-fixnum-literal -1)))
                      (ptr-write-u64 slots 0 (vw-nil))
                      (ptr-write-u64 slots 24 (vw-nil))
                      (ptr-write-u64 slots 32 (vw-nil))))
               (ptr-write-u64 slots 56 (vw-fixnum 1099511627776))))
            (if (/= asked (vw-nil)) (seq (ptr-write-u64 (data-addr nl_smd_cache) 592 asked) 0)
              (if (= found -1) (vw-nil)
                (if (< found 0) 0
                  (if (if (= inhibit (vw-nil)) (= (nl_la_value env 6) (vw-nil)) 0)
                      (nl_la_publish env found (m5_rx_w (nl_bi_strptr program) 1)
                                     chars caps buffer)
                    (vw-t))))))))))
    (defun nl_la_narrow_syntax (inhibit env buffer program table)
      (let* ((caps (nl_la_value env 1))
             (context (nl_la_context env buffer table)))
        (if (= context 0) 0
          (seq (nl_rx_install caps context)
               (let* ((answer (nl_la_narrow inhibit env buffer program)))
                 (if (= (nl_rx_release caps context) (vw-nil)) answer 0))))))
    (defun nl_la_syntax_row (inhibit env box base)
      (let* ((fold (ptr-read-u64 box (+ base 8))))
        (if (/= (nl_la_value env 5) (vw-nil)) 0
          (if (/= (nl_la_value env 7) (vw-t)) 0
            (if (= (nl_la_value env 8) (vw-nil)) 0
              (let* ((table (nl_la_maps_current env)))
                (if (= table 0) 0
                  (let* ((caps (nl_la_value env 1))
                         (buffer (nl_la_value env 3)))
                    (if (/= (nl_la_vector_p caps) 1) 0
                      (if (< (sar (ptr-read-u64 (vw-addr vectorlike caps) 0) 8) 472) 0
                        (if (/= (m5_string_tag_p (nl_val_tag (nl_la_value env 2))) 1) 0
                          (if (= (nl_gb_record buffer) 0) 0
                            (let* ((r (vw-addr vectorlike buffer)))
                              (if (if (= (ptr-read-u64 r 64) (vw-nil)) (= (ptr-read-u64 r 72) (vw-nil)) 0)
                                  (if (if (= fold (vw-nil)) 1 (= (nl_la_fold_ok env buffer) 1))
                                      (let* ((context (nl_la_context env buffer table)))
                                        (if (= context 0) 0
                                          (nl_la_syntax_run inhibit env buffer
                                                            (ptr-read-u64 box (+ base 16))
                                                            context)))
                                    0)
                                (if (if (= fold (vw-nil)) 1 (= (nl_la_fold_ok env buffer) 1))
                                    (nl_la_narrow_syntax inhibit env buffer
                                                         (ptr-read-u64 box (+ base 16)) table)
                                  0)))))))))))))))
    (defun nl_la_kind (inhibit env box base)
      (let* ((kind (ptr-read-u64 box (+ base 24))))
        (if (= kind 5)
            (nl_la_row inhibit env box base)
          (if (= kind 9)
              (nl_la_syntax_row inhibit env box base)
            0))))
    ;; Old memo vectors have only the 2048 row slots and the miss slot.
    ;; The extended memo roots its last regexp across collection. The escape
    ;; epoch covers public string writes and stores that replace a memo row.
    (defun nl_la_identity_run (regexp inhibit env box len base fold refresh)
      (let* ((answer (nl_la_kind inhibit env box base)))
        (seq
         (if (if (= len 2053) (or (= answer (vw-nil)) (= answer (vw-t))) 0)
             (seq
              (if (= refresh 1)
                  (seq
                   (wf_dirty_fx_vector_header (ptr-read-u64 box 0))
                   (ptr-write-u64 box 16400 regexp)
                   (ptr-write-u64 box 16408 fold)
                   (ptr-write-u64 box 16416 (nl_imm_int base)))
                0)
              ;; Publication itself can advance the epoch. Cache the value
              ;; after the run has finished.
              (ptr-write-u64 box 16424 (nl_imm_int (ptr-read-u64 268435544 0))))
           0)
         answer)))
    (defun nl_la_lookup (regexp inhibit env box len fold)
      (let* ((saved (if (= len 2053)
                        (if (= regexp (ptr-read-u64 box 16400))
                            (if (= fold (ptr-read-u64 box 16408))
                                (vw-fixnum-sar (ptr-read-u64 box 16416)) 0) 0) 0)))
        (if (if (= saved 0) 0
              (= (nl_imm_int (ptr-read-u64 268435544 0))
                 (ptr-read-u64 box 16424)))
            (nl_la_identity_run regexp inhibit env box len saved fold 0)
          (let* ((data (nl_bi_strptr regexp))
                 (n (m5_strlen regexp)))
            ;; A point move also advances the escape epoch. In that case
            ;; check the saved row's snapshot before hashing the pattern.
            (if (if (= saved 0) 0 (= (nl_la_holds regexp data n box saved fold) 1))
                (nl_la_identity_run regexp inhibit env box len saved fold 0)
              (let* ((row (nl_la_hash data n fold))
                     (base (+ 8 (* row 64))))
                (if (= (nl_la_holds regexp data n box base fold) 1)
                    (nl_la_identity_run regexp inhibit env box len base fold 1)
                  (let* ((other (if (= (logand row 1) 0) (+ base 64) (- base 64))))
                    (if (= (nl_la_holds regexp data n box other fold) 1)
                        (nl_la_identity_run regexp inhibit env box len other fold 1)
                      (seq (ptr-write-u64 box 16392 (vw-fixnum row)) 1))))))))))
    ;; 7 or nil (3) when answered; 0 to run the Lisp definition; 1 to run it
    ;; and fill the memo row.
    (defun nl_la_lookup_live (regexp inhibit env)
      (let* ((memo (nl_la_value env 0)))
        (if (= (nl_la_vector_p memo) 1)
            (let* ((box (vw-addr vectorlike memo)) (len (sar (ptr-read-u64 box 0) 8)))
              (if (or (= len 2049) (= len 2053))
                  (nl_la_lookup regexp inhibit env box len (if (= (nl_la_value env 4) (vw-nil)) (vw-nil) (vw-t)))
                0))
          0)))
    ;; The shared table's program for REGEXP, anchored at point: 7, nil (3),
    ;; or 0 when there is none or it cannot run here.
    (defun nl_la_shared (regexp inhibit env)
      (let* ((fold (nl_la_value env 4))
             (program (if (= (nl_la_bound env fold) 1)
                          (nl_rx_table_program regexp (if (= fold (vw-nil)) (vw-nil) (vw-t)) (nl_la_value env 44) env)
                        (vw-nil)))
             (buffer (nl_la_value env 3))
             (caps (nl_la_value env 1)) (scratch (nl_la_value env 2)))
        (if (or (= program 0) (= program (vw-t)) (= program (vw-nil)) (= (nl_gb_record buffer) 0) (= (nl_la_vector_p caps) 0)
                (< (sar (ptr-read-u64 (vw-addr vectorlike caps) 0) 8) 472)
                ;; A validated string WORD already identifies its class in
                ;; the low bits.  Keep the semantic-tag fallback for views.
                (if (vw-is string scratch) 0
                  (/= (m5_string_tag_p (nl_val_tag scratch)) 1))) 0
          (let* ((data (nl_bi_strptr program))
                 (r (vw-addr vectorlike buffer))
                 (narrow (if (= (ptr-read-u64 r 64) (vw-nil)) (/= (ptr-read-u64 r 72) (vw-nil)) 1)))
            (if (= (nl_rx_tables_ready env data caps) 0) 0
              (if (= (logand (m5_rx_w data 2) 48) 0)
                  (if (= narrow 1) (nl_la_narrow inhibit env buffer program)
                    (nl_la_match_at inhibit env buffer program data caps scratch))
                (let* ((table (nl_la_maps_current env)))
                  (if (= table 0) 0
                    (if (= narrow 1)
                        (nl_la_narrow_syntax inhibit env buffer program table)
                      (let* ((context (nl_la_context env buffer table)))
                        (if (= context 0) 0
                          (nl_la_syntax_run inhibit env buffer program context))))))))))))
    ;; Publish the program the Lisp `looking-at' just compiled, when its fold
    ;; setting is certain: a folded program says so in its flags.
    (defun nl_la_prime (regexp env)
      (if (= (m5_string_tag_p (nl_val_tag regexp)) 0) 0
        (let* ((known (nl_la_symbols 0))
               (folded (if (= (nl_la_value env 4) (vw-nil)) (vw-nil) (vw-t)))
               (buffer (if (= folded (vw-nil)) (vw-nil) (nl_la_value env 3)))
               (cached (nl_la_value env 48)))
          ;; Under `search-spaces-regexp' the cached program is not the one the
          ;; row key names; `nl_rxbuf_prime' compiles the expanded pattern.
          (if (if (/= (nl_rx_spaces env regexp) (vw-nil)) 1
                (if (= folded (vw-nil)) 0 (= (nl_la_fold_ok_lisp env buffer) 0)))
              (nl_rxbuf_prime regexp env)
            (if (if (= (nl_la_vector_p cached) 1) (< (nl_vector_length cached) 3) 1) 0
              (let* ((entry (ptr-read-u64 cached (vw-off vectorlike 24))))
                (if (if (vw-isnt cons entry) 1
                      (= (nl_la_same regexp (nl_bi_strptr regexp) (m5_strlen regexp)
                                     (ptr-read-u64 cached (vw-off vectorlike 16))) 0)) 0
                  (let* ((program (ptr-read-u64 (vw-addr cons entry) 0)))
                    (if (= (m5_unibyte_tag_p (nl_val_tag program)) 0) 0
                      (let* ((pflags (m5_rx_w (nl_bi_strptr program) 2)))
                        (if (if (if (= folded (vw-nil)) (/= (logand pflags 4) 0)
                                  (if (= (logand pflags 4) 0)
                                      (= (nl_rxbuf_cache_match cached regexp folded env) 0) 0)) 1
                              (= (nl_rx_entry_syntax_ok env cached pflags) 0)) 0
                          (nl_rxentry_ring_store (nl_la_value env 44) regexp
                                                 (ptr-read-u64 cached (vw-off vectorlike 16))
                                                 program folded buffer env))))))))))))
    (defun nl_la_leaf (regexp inhibit env)
      (if (and (= (nl_sym_direct_env_p env) 1)
               (if (vw-is string regexp) 1
                 (= (m5_string_tag_p (nl_val_tag regexp)) 1))
               (/= (nl_smd_symbols 0) 0))
          (let* ((known (nl_la_symbols 0))
                 (shared (nl_la_shared regexp inhibit env)))
            (if (/= shared 0) shared (nl_la_lookup_live regexp inhibit env)))
        0))
    (defun nl_la_predicate_leaf (regexp env)
      (if (and (= (nl_sym_direct_env_p env) 1)
               (= (m5_string_tag_p (nl_val_tag regexp)) 1)
               (/= (nl_smd_symbols 0) 0))
          (let* ((known (nl_la_symbols 0))
                 (public (ptr-read-u64 (data-addr nl_smd_cache) 408))
                 (primitive (ptr-read-u64 (data-addr nl_smd_cache) 416))
                 (fn (ptr-read-u64 (vw-addr vectorlike primitive) 24)))
            ;; The Lisp predicate calls the live public looking-at.
            (if (and (/= fn (vw-nil)) (= (ptr-read-u64 (vw-addr vectorlike public) 24) fn))
                (nl_la_leaf regexp 7 env)
              0))
        0))
    (defun nl_rxentry_delegate (args env symbol)
      (let* ((slot (alloc-bytes (vw-slot) 8)))
        (seq
         (nl_sym_view_into symbol slot)
         (let* ((function-word (nl_lookup_fn_autoload_w (+ env 0) (+ env 64) slot 0)))
           (if (and (/= function-word (vw-exit)) (/= function-word (vw-decline)))
               (nl_apply_function_w function-word args env 0)
             (nl_abi_fail (nl_cons_stash_void_function env slot) 0))))))
    ;; Apply the Lisp function of cached symbol I to ARGS.
    (defun nl_la_delegate (args env i)
      (seq (nl_la_symbols 0)
           (nl_rxentry_delegate args env
                               (ptr-read-u64 (data-addr nl_smd_cache) (+ 72 (* 8 i))))))
    ;; Count a call Lisp answered: COMPILE 1 for a program still missing.
    (defun nl_rx_count (compile)
      (let* ((at (+ (data-addr nl_smd_cache) (if (= compile 1) 568 560))))
        (seq (ptr-write-u64 at 0 (+ (ptr-read-u64 at 0) 1)) 1)))
    ;; A declined leaf that read past `syntax-propertize--done' recorded the
    ;; character: propertize there and answer 1, so the leaf runs again.
    ;; The same for a leaf which asked for Lisp.
    (defun nl_rx_propertize (env)
      (let* ((asked (ptr-read-u64 (data-addr nl_smd_cache) 592)))
        (if (= asked 0) (nl_rx_lisp_asked 0)
          (let* ((known (nl_la_symbols 0))
                 (args (wf_bytecode_w_cons2 (+ asked (vw-fixnum-delta 1)) (vw-nil))))
            (seq (ptr-write-u64 (data-addr nl_smd_cache) 592 0)
                 (if (= (nl_rxentry_delegate
                         args env (ptr-read-u64 (data-addr nl_smd_cache) 600)) 0) 0 1))))))
    (defun nl_la_w (args env)
      (let* ((argc (m5_list_len args 0))
             (ok (if (< argc 1) 0 (<= argc 2)))
             (regexp (if (= ok 1) (wf_arg_word args 0) (vw-nil)))
             (inhibit (if (= argc 2) (wf_arg_word args 1) (vw-nil)))
             (v (if (= ok 1) (nl_la_leaf regexp inhibit env) 0)))
        (seq
         (while (and (/= v (vw-nil)) (/= v (vw-t)) (= (nl_rx_propertize env) 1))
           (seq (setq v (nl_la_leaf regexp inhibit env)) (nl_rx_lisp_set 0)))
         (cond
          ((or (= v (vw-nil)) (= v (vw-t))) v)
          ((= (nl_rx_overflowed 0) 1) 0)
          (t (let* ((result (nl_la_delegate args env (if (= v 1) 16 15))))
               (seq (if (if (/= result 0) (= ok 1) 0)
                        (seq (nl_rx_count v) (nl_la_prime regexp env))
                      0)
                    result)))))))
    (defun nl_la_p_w (args env)
      (let* ((regexp (wf_arg_word args 0))
             (word (nl_la_predicate_leaf regexp env)))
        (seq
         (while (and (/= word (vw-nil)) (/= word (vw-t)) (= (nl_rx_propertize env) 1))
           (seq (setq word (nl_la_predicate_leaf regexp env)) (nl_rx_lisp_set 0)))
         (cond
          ((or (= word (vw-nil)) (= word (vw-t))) word)
          ((= (nl_rx_overflowed 0) 1) 0)
          (t (let* ((known (nl_la_symbols 0))
                    (result (nl_la_delegate args env 41)))
               (seq (if (/= result 0) (seq (nl_rx_count word) (nl_la_prime regexp env)) 0)
                    result)))))))
;; The compiled string regexp ring is a vector of 3073 slots:
    ;; slot 0 holds a regexp whose program the Lisp entry is asked to compile,
    ;; slots 1..2048 are 1024 two-way sets indexed by the regexp word, and
    ;; slots 2049..3072 are indexed by a hash of the content.  A row's program
    ;; is a string, 3 (declined) or 7 (seen once, not compiled yet).
    (defun nl_rxsm_set_slot (regexp)
      (+ 1 (* 2 (logand (+ (shr regexp 4) (shr regexp 14)) 1023))))
    (defun nl_rxsm_content_slot (regexp folded)
      (let* ((n (m5_strlen regexp)))
        (+ 2049 (logand (+ (* (nl_la_hash (nl_bi_strptr regexp) n folded) 4) n) 1023))))
    ;; A fast identity hit uses the generation written by string mutations.
    ;; A generation change or a fresh object requires the private snapshot.
    ;; Programs which depend on tables.  Each row or run names what it read, so a
    ;; changed table misses (rows) or is read again (category words).
    ;; The char-table write epoch, as `nlre--ct-epoch', as a fixnum word.
    (defun nl_rx_epoch (env)
      (nl_imm_int (+ (logand (heap-read-u64 268436312 0) 1099511627775)
                     (vw-fixnum-sar (nl_la_value env 33)))))
    ;; The current buffer's own syntax table, or the unbound marker.  A buffer
    ;; without one has no binding of the variable anywhere else, so the walk of
    ;; the dynamic frames that `nl_la_value' makes for it is left out.
    (defun nl_rx_syntax_local (env)
      (let* ((sym (ptr-read-u64 (data-addr nl_smd_cache) 264)) (out (alloc-bytes 8 8)))
        (if (= (wf_bytecode_w_local_read_s env sym out) 0) (ptr-read-u64 out 0)
          (nl_la_value env 24))))
    ;; The syntax table in force, chosen as `nl_la_maps_current' does; 0 when
    ;; it cannot be read here.
    (defun nl_rx_syntax_table (env)
      (if (/= (nl_la_value env 23) (vw-nil)) 0
        (let* ((local (nl_rx_syntax_local env))
               (table (if (= (nl_la_bound env local) 1) local (nl_la_value env 25))))
          (if (if (= table (vw-nil)) 1 (= (nl_la_bound env table) 0)) 0 table))))
    ;; A program with flag 64 holds a bitmap made from the syntax table: its
    ;; row (elements 9 and 10) names that table and the syntax cache
    ;; generation.  As in GNU, a raw `aset' on the table leaves it in use;
    ;; `modify-syntax-entry' raises the generation.
    (defun nl_rx_syntax_live (env row)
      (if (= (ptr-read-u64 row (vw-off vectorlike 80)) (vw-nil)) 1
        (and (= (ptr-read-u64 row (vw-off vectorlike 80)) (nl_rx_syntax_table env))
             (= (ptr-read-u64 row (vw-off vectorlike 88)) (nl_la_value env 28)))))
    ;; Wide characters of such a program's sets read the table through the
    ;; case owner in capture slot 470 (`nlre--nat-publish-syntax').
    (defun nl_rx_publish_syntax (env caps)
      (let* ((table (nl_rx_syntax_table env))
             (owner (ptr-read-u64 (vw-addr vectorlike caps) (+ 8 (* 8 470)))))
        (if (or (= table 0) (= (nl_la_vector_p owner) 0)) 0
          (seq (wf_dirty_fx_vector owner)
               (ptr-write-u64 (vw-addr vectorlike owner) (+ 8 (* 8 3)) table)
               1))))
    ;; The category table of the current buffer; 0 when it cannot be read.
    (defun nl_rx_category_table (env)
      (let* ((local (nl_la_value env 57))
             (table (if (= local (vw-nil)) (nl_la_value env 58) local)))
        (if (if (= table (vw-nil)) 1 (= (nl_la_bound env table) 0)) 0 table)))
    ;; Fill MEMO ([table epoch ascii-sets wide-sets]) from TABLE.
    (defun nl_rx_category_refill (env memo table epoch)
      (let* ((sets (ptr-read-u64 memo (vw-off vectorlike 24)))
             (wide (ptr-read-u64 memo (vw-off vectorlike 32)))
             (i 0))
        (seq
         (wf_dirty_fx_vector wide)
         (while (< i 40960)
           (seq (ptr-write-u64 wide (+ (vw-off vectorlike 8) (* i 8)) (vw-nil)) (setq i (+ i 1))))
         (setq i 0)
         (while (< i 128)
           (let* ((set (m5_rx_category_set table (= (nl_val_tag table) 9) wide i env)))
             (seq (wf_dirty_fx_vector sets)
                  (ptr-write-u64 sets (+ (vw-off vectorlike 8) (* i 8)) (if (= set 0) (vw-nil) set))
                  (setq i (+ i 1)))))
         (wf_dirty_fx_vector memo)
         (ptr-write-u64 memo (vw-off vectorlike 8) table)
         (ptr-write-u64 memo (vw-off vectorlike 16) epoch)
         1)))
    ;; Capture slots 461..464 for a category PROGRAM-DATA, as
    ;; `nlre--nat-category-ensure' fills them; validated by table identity
    ;; and write epoch.  The canonical word is read on every run.  1, or 0
    ;; when the Lisp entry has to prepare them.
    (defun nl_rx_category (env program-data caps)
      (let* ((memo (nl_la_value env 56))
             (table (nl_rx_category_table env)))
        (if (or (= table 0) (= (nl_la_vector_p caps) 0) (= (nl_la_vector_p memo) 0)) 0
          (if (or (< (sar (ptr-read-u64 (vw-addr vectorlike caps) 0) 8) 465)
                  (/= (nl_vector_length memo) 4)) 0
            (let* (;; A program compiled for a custom case table already has
                   ;; its canon in slot 464 (`nl_rx_tables_ready').
                   (own (if (= (logand (m5_rx_w program-data 2) 524288) 0) 0 1))
                   (canon (if (= (logand (m5_rx_w program-data 2) 4) 0) (vw-nil) (nl_la_value env 60)))
                   (epoch (nl_rx_epoch env)))
              (if (and (= own 0) (/= (logand (m5_rx_w program-data 2) 4) 0)
                       (or (= canon (vw-nil)) (= (nl_la_bound env canon) 0))) 0
                (seq
                 (if (and (= (ptr-read-u64 memo (vw-off vectorlike 8)) table) (= (ptr-read-u64 memo (vw-off vectorlike 16)) epoch)) 0
                   (nl_rx_category_refill env memo table epoch))
                 (wf_dirty_fx_vector caps)
                 (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* 8 461)) table)
                 (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* 8 462)) (ptr-read-u64 memo (vw-off vectorlike 24)))
                 (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* 8 463)) (ptr-read-u64 memo (vw-off vectorlike 32)))
                 (if (= own 1) 0 (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* 8 464)) canon))
                 1)))))))
    ;; 1 when the per-run state of PROGRAM-DATA's tables is ready in CAPS.
    (defun nl_rx_tables_read (env program-data caps)
      (seq
       (if (= (logand (m5_rx_w program-data 2) 524288) 0) 0
         (let* ((memo (nl_la_value env 9))
                (kept (ptr-read-u64 (data-addr nl_smd_cache) 616)))
           (if (/= kept (vw-nil))
               (if (< (sar (ptr-read-u64 (vw-addr vectorlike caps) 0) 8) 472) 0
                 (seq (wf_dirty_fx_vector caps)
                      (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* 8 464)) kept)))
           (if (if (= (nl_la_vector_p memo) 1)
                   (if (= (nl_la_value env 10) (nl_la_value env 3))
                       (= (nl_la_value env 11) (nl_la_value env 12)) 0) 0)
               (if (< (sar (ptr-read-u64 (vw-addr vectorlike caps) 0) 8) 472) 0
                 (seq (wf_dirty_fx_vector caps)
                      (ptr-write-u64 (vw-addr vectorlike caps) (+ 8 (* 8 464)) (ptr-read-u64 memo (vw-off vectorlike 8)))))
             ;; A stale memo: a program which cannot run is left to Lisp.
             (ptr-write-u64 (data-addr nl_smd_cache) 608 1)))))
       (if (= (logand (m5_rx_w program-data 2) 64) 0) 0
         (if (< (sar (ptr-read-u64 (vw-addr vectorlike caps) 0) 8) 472) 0 (nl_rx_publish_syntax env caps)))
       (if (/= (ptr-read-u64 (data-addr nl_smd_cache) 608) 0)
           (seq (ptr-write-u64 (data-addr nl_smd_cache) 608 0) 0)
         (if (= (logand (m5_rx_w program-data 2) 16384) 0) 1
           (nl_rx_category env program-data caps)))))
    ;; Most programs name no table (flags 64, 16384 and 524288).
    (defun nl_rx_tables_ready (env program-data caps)
      (seq
       (nl_rx_unspill caps)
       (if (if (= (logand (heap-read-u32 program-data 8) 540736) 0)
               (= (ptr-read-u64 (data-addr nl_smd_cache) 608) 0) 0)
           1
         (nl_rx_tables_read env program-data caps))))
    ;; 1 when a flag-64 program from cache entry CACHED (generation at element
    ;; 3, table at 4) was compiled for the table in force.
    (defun nl_rx_entry_syntax_ok (env cached pflags)
      (if (= (logand pflags 64) 0) 1
        (if (< (nl_vector_length cached) 5) 0
          (and (= (ptr-read-u64 cached (vw-off vectorlike 32)) (nl_la_value env 28))
               (= (ptr-read-u64 cached (vw-off vectorlike 40)) (nl_rx_syntax_table env))))))
    ;; The program `nlre--nat-canon-prepare' compiled for REGEXP under the
    ;; buffer's case table, when it is not the built-in one.  It compares raw
    ;; characters, each literal and set widened to its case class.  Answer the
    ;; cache entry, or 0.
    (defun nl_rx_canon_entry (env regexp buffer)
      (let* ((memo (nl_la_value env 9))
             (entry (nl_la_value env 59)))
        (if (or (= memo (vw-nil)) (= (nl_la_value env 14) (vw-nil))
                (/= (nl_la_value env 10) buffer)
                (/= (nl_la_value env 11) (nl_la_value env 12))
                (/= (nl_la_value env 13)
                    (nl_imm_int (heap-read-u64 (data-addr nl_function_epoch) 0)))
                (= (nl_la_vector_p entry) 0)) 0
          (if (or (/= (nl_vector_length entry) 6) (/= (ptr-read-u64 entry (vw-off vectorlike 8)) memo)
                  (/= (ptr-read-u64 entry (vw-off vectorlike 48)) (nl_rx_epoch env))) 0
            (if (= (nl_la_same regexp (nl_bi_strptr regexp) (m5_strlen regexp)
                               (ptr-read-u64 entry (vw-off vectorlike 16))) 1)
                entry 0)))))
    (defun nl_rx_canon_program (env entry)
      (let* ((answer (ptr-read-u64 entry (vw-off vectorlike 24)))
             (program (if (vw-is cons answer) (ptr-read-u64 (vw-addr cons answer) 0) (vw-nil))))
        (if (= program (vw-nil)) (vw-nil)
          (if (= (m5_unibyte_tag_p (nl_val_tag program)) 0) (vw-nil)
            (if (= (nl_rx_entry_syntax_ok env entry (m5_rx_w (nl_bi_strptr program) 2)) 1)
                program (vw-nil))))))
    ;; The `search-spaces-regexp' which changes what REGEXP compiles to, or nil.
    (defun nl_rx_spaces (env regexp)
      (let* ((spaces (nl_la_value env 5)))
        (if (= spaces (vw-nil)) (vw-nil)
          (if (= (nl_rxentry_no_literal_spaces regexp) 1) (vw-nil) spaces))))
    ;; Compile REGEXP with its space runs replaced, and store the row.
    (defun nl_rx_prime_spaces (regexp folded buffer env)
      (let* ((program (nl_rxentry_delegate
                       (wf_bytecode_w_cons2 regexp
                                            (wf_bytecode_w_cons2 (if (= folded (vw-nil)) (vw-nil) (vw-t)) (vw-nil)))
                       env (ptr-read-u64 (data-addr nl_smd_cache) 664))))
        (if (if (= program 0) 1 (= (m5_unibyte_tag_p (nl_val_tag program)) 0)) 0
          ;; The row keys on SPACES itself and on the text of REGEXP, as
          ;; GNU's compiled-pattern cache does.
          (let* ((copy (nl_rx_compile_copy regexp (m5_strlen regexp))))
            (if (= copy 0) 0
              (nl_rxentry_ring_store (nl_la_value env 44) regexp copy program folded buffer env))))))
    ;; The compiler's arena, grown as needed and kept.
    (defun nl_rx_compile_arena (need)
      (if (>= (ptr-read-u64 (data-addr nl_smd_cache) 688) need)
          (ptr-read-u64 (data-addr nl_smd_cache) 680)
        (let* ((size (if (< need 8388608) 8388608 need))
               (new (nl_os_alloc_chunk size)))
          (if (= new 0) 0
            (seq (ptr-write-u64 (data-addr nl_smd_cache) 680 new)
                 (ptr-write-u64 (data-addr nl_smd_cache) 688 size)
                 new)))))
    ;; A copy of string S, which holds LEN bytes.
    (defun nl_rx_compile_copy (s len)
      (let* ((unibyte (if (= (m5_unibyte_tag_p (nl_val_tag s)) 0) 0 1))
             (w (nl_string_new 0 len unibyte)))
        (if (= w 0) 0
          (seq (if (> len 0) (nl_gb_mcopy (nl_bi_strptr s) (ptr-read-u64 (vw-addr string w) 24) len) 0)
               (if (= unibyte 0)
                   (seq (ptr-write-u64 (vw-addr string w) 0 (nl_rxsm_chars s))
                        (ptr-write-u64 (vw-addr string w) 8 len))
                 0)
               w))))
    ;; Compile REGEXP natively and publish it in RING.  1 when a row was
    ;; stored; 0 leaves the regexp to Lisp: a custom case table, a construct
    ;; the compiler does not handle, or an invalid regexp.
;; The canon table the compiler needs for REGEXP searched FOLDED: 0 for
    ;; the built-in fold, a char-table word for a custom case table whose memo
    ;; is current, 3 when Lisp has to read it first.
    (defun nl_rx_custom_canon (env regexp folded buffer)
      (if (= folded (vw-nil)) 0
        (if (= (nl_la_fold_ok env buffer) 1) 0
          (let* ((memo (nl_la_value env 9)))
            (if (if (= (nl_la_vector_p memo) 1)
                    (if (= (nl_la_value env 10) buffer)
                        (if (= (nl_la_value env 11) (nl_la_value env 12))
                            1 0) 0) 0)
                (let* ((canon (ptr-read-u64 memo (vw-off vectorlike 8))))
                  (if (= (nl_val_tag canon) 9) canon (vw-nil)))
              (vw-nil))))))
    (defun nl_rx_compile (regexp folded ring env)
      (let* ((known (nl_la_symbols 0))
             (buffer (if (= folded (vw-nil)) (vw-nil) (nl_la_value env 3)))
             (table (nl_rx_syntax_table env))
             (spaces (nl_rx_spaces env regexp)))
        (if (or (= table 0)
                (= (m5_string_tag_p (nl_val_tag regexp)) 0)
                (= (nl_rx_custom_canon env regexp folded buffer) (vw-nil))) 0
          ;; A `search-spaces-regexp' which is no string changes nothing.
          (if (if (= spaces (vw-nil)) 1 (= (m5_string_tag_p (nl_val_tag spaces)) 0))
              (nl_rx_compile_bytes regexp (nl_bi_strptr regexp) (m5_strlen regexp)
                                   folded ring env)
            (let* ((len (m5_strlen regexp)) (slen (m5_strlen spaces))
                   (multibyte (if (= (m5_unibyte_tag_p (nl_val_tag regexp)) 0) 1 0)))
              ;; Raw bytes of a unibyte SPACES are recoded for a multibyte
              ;; pattern.  The arena grows with the pattern and SPACES.
              (let* ((recode (if (= multibyte 1)
                                 (if (= (m5_unibyte_tag_p (nl_val_tag spaces)) 0) 0
                                   (if (= (nl_gb_ascii_p (nl_bi_strptr spaces) 0 slen) 0) 1 0))
                               0))
                     (rlen (if (= recode 1) (nl_rxc_recode (nl_bi_strptr spaces) slen 0) slen))
                     (full (nl_rxc_spaces (nl_bi_strptr regexp) len
                                          (nl_bi_strptr spaces) rlen 0))
                     (arena (nl_rx_compile_arena
                             (+ (nl_rxc_arena_bytes full) (+ 256 (+ full rlen))))))
                (if (= arena 0) 0
                  (let* ((src (+ arena (+ (nl_rxc_arena_bytes full) 256)))
                         (sp (if (= recode 1) (+ src full) (nl_bi_strptr spaces))))
                    (seq (if (= recode 1)
                             (nl_rxc_recode (nl_bi_strptr spaces) slen sp)
                           0)
                         (nl_rxc_spaces (nl_bi_strptr regexp) len sp rlen src)
                         (nl_rx_compile_bytes regexp src full folded ring env))))))))))
    ;; 1 when the N bytes at SRC may name a character class.
    (defun nl_rx_names_class (src n)
      (let* ((i 0) (classes 0))
        (seq
         (while (if (= classes 0) (< (+ i 1) n) 0)
           (seq (if (if (= (heap-read-u8 src i) 91) (= (heap-read-u8 src (+ i 1)) 58) 0)
                    (setq classes 1) 0)
                (setq i (+ i 1))))
         classes)))
    ;; The case bytes of the standard letters.
    (defun nl_rx_case_std (out)
      (let* ((c 0))
        (while (< c 128)
          (seq (ptr-write-u8 out c (if (if (>= c 97) (<= c 122) 0) 1
                                     (if (if (>= c 65) (<= c 90) 0) 2 0)))
               (setq c (+ c 1))))))
    ;; Write the 128 case bytes of the compiler to OUT: 1 lowercasep, 2
    ;; uppercasep, as GNU's buffer.h defines them, under the current buffer's
    ;; case table; the standard letters when no table can be read.
    (defun nl_rx_case_fill (env out)
      (let* ((c 0))
        (seq
         (nl_rx_case_std out)
         (if (= (nl_la_case_owner env) 0) 0
           (seq
            (nl_la_symbols 0)
            (let* ((tables (nl_la_global env (nl_la_word4 0)))
                   (own (nl_rxentry_delegate (nl_la_list2 (nl_la_value env 3) tables)
                                             env (nl_la_word7 0)))
                   (table (if (= own (vw-nil)) (nl_la_global env (nl_la_word5 0)) own))
                   (down (if (= table (vw-nil)) (vw-nil) (nk_chars_case_table table 0)))
                   (up (if (= table (vw-nil)) (vw-nil) (nk_chars_case_table table 1))))
              (if (if (= down (vw-nil)) 1 (= up (vw-nil))) 0
                (seq
                 (setq c 0)
                 (while (< c 128)
                   (let* ((lower (nk_chars_fold down c env))
                          (upper (nk_chars_fold up c env)))
                     (seq (if (if (< lower 0) 1 (< upper 0)) 0
                            (ptr-write-u8 out c (if (/= lower c) 2 (if (/= upper c) 1 0))))
                          (setq c (+ c 1)))))))))))))
    ;; Compile the N bytes at SRC, the text REGEXP stands for.
    (defun nl_rx_compile_bytes (regexp src n folded ring env)
      (let* ((bytes (nl_rxc_arena_bytes n))
             (buffer (if (= folded (vw-nil)) (vw-nil) (nl_la_value env 3)))
             (table (nl_rx_syntax_table env))
             ;; SRC may already lie after the arena proper, which then is
             ;; large enough and does not move.
             (arena (nl_rx_compile_arena (+ bytes (+ 256 n)))))
        (if (= arena 0) 0
          (let* ((c 0) (classes (nl_rx_names_class src n)))
            (if (= (if (= classes 0) 1
                     (if (= (nl_la_fold_ok env (nl_la_value env 3)) 1)
                         (seq (nl_rx_case_std (+ arena (+ bytes 128))) 1)
                       (if (= (nl_rx_lisp_ok 0) 1)
                           (seq (nl_rx_lisp_set 0)
                                (nl_rx_case_fill env (+ arena (+ bytes 128)))
                                (nl_la_symbols 0)
                                (nl_rx_lisp_set 1))
                         0))) 0) 0
            (seq
             (ptr-write-u64 arena (- bytes 8)
                            (nl_rx_custom_canon env regexp folded buffer))
             ;; Only `nl_rxc_inclass_in' reads the codes and the case bytes.
             (if (= classes 0) 0
               (seq
                (nk_chars_ascii_codes table env (+ arena bytes))
                (while (< c 128)
                  (seq (if (= (ptr-read-u8 (+ arena bytes) c) 255) (ptr-write-u8 (+ arena bytes) c 16) 0)
                       (setq c (+ c 1))))))
             (let* ((size (nl_rxc_compile
                           src n
                           (+ 4 (+ (if (if (= (m5_unibyte_tag_p (nl_val_tag regexp)) 0) 1
                                        (/= (ptr-read-u64 arena (- bytes 8)) 0))
                                      1 0)
                                   (+ (if (= folded (vw-t)) 2 0)
                                      ;; Under a custom table: 16 marks a
                                      ;; unibyte regexp.
                                      (if (= (ptr-read-u64 arena (- bytes 8)) 0) 0
                                        (if (= (m5_unibyte_tag_p (nl_val_tag regexp)) 0)
                                            8 24)))))
                           arena)))
               (if (<= size 0)
                   ;; -100 is unsupported; the other negative answers are
                   ;; compile errors, signalled by `nl_rx_overflowed'.
                   (seq
                    (if (if (< size 0) (> size -100) 0)
                        (seq (ptr-write-u64 (data-addr nl_smd_cache) 672
                                            (vw-fixnum (- 0 size)))
                             (ptr-write-u64 (data-addr nl_smd_cache) 576 (vw-nil)))
                      0)
                    0)
                 (let* ((copy (nl_rx_compile_copy regexp (m5_strlen regexp)))
                        (program (nl_string_new 0 size 1)))
                   (if (or (= copy 0) (= program 0)) 0
                     (seq (nl_gb_mcopy (+ arena (ptr-read-u64 arena 80))
                                       (ptr-read-u64 (vw-addr string program) 24) size)
                          (nl_rxentry_ring_store ring regexp copy program folded buffer env)
                          1)))))))))))
    ;; The table's program for REGEXP, compiled now when it has none.
    (defun nl_rx_table_program (regexp folded ring env)
      (let* ((program (nl_rxsm_program regexp folded ring env)))
        (if (if (= program 0) 1 (= program (vw-t)))
            (if (if (= (nl_rxsm_renew ring regexp folded env) 1) 1
                  (= (nl_rx_compile regexp folded ring env) 1))
                (nl_rxsm_program regexp folded ring env)
              program)
          program)))
    (defun nl_rxsm_ring_find (ring regexp folded snapshot env)
      (let* ((base (nl_rxsm_set_slot regexp)) (k 0)
             (offset (+ 2 (shl base 3)))
             (limit (if (= snapshot 0) 2 3))
             (answer 0) (epoch (nl_string_content_epoch 0))
             (spaces (nl_rx_spaces env regexp))
             (buffer (if (= folded (vw-nil)) (vw-nil) (nl_la_value env 3)))
             (case-epoch (if (= folded (vw-nil)) (vw-nil) (nl_la_value env 12)))
             (functions (if (= folded (vw-nil)) (vw-nil) (nl_imm_int (heap-read-u64 (data-addr nl_function_epoch) 0)))))
        (while (and (= answer 0) (< k limit))
          (let* ((row (ptr-read-u64 ring offset)))
            ;; On an identity probe reject a collision or stale string before
            ;; checking any of its buffer, case and syntax-table context.
            (if (and (= (nl_la_vector_p row) 1)
                     (if (= snapshot 0)
                         (and (= (ptr-read-u64 row (vw-off vectorlike 8)) regexp)
                              (= (ptr-read-u64 row (vw-off vectorlike 32)) epoch))
                       1))
                (if (and (= (ptr-read-u64 row (vw-off vectorlike 40)) folded)
                         (if (= folded (vw-nil))
                             ;; A row without folding names its buffer only
                             ;; when the program depends on the case table.
                             (if (= (ptr-read-u64 row (vw-off vectorlike 48)) (vw-nil)) 1
                               (and (= (ptr-read-u64 row (vw-off vectorlike 48)) (nl_la_value env 3))
                                    (= (ptr-read-u64 row (vw-off vectorlike 56)) (nl_la_value env 12))))
                           (and (= (ptr-read-u64 row (vw-off vectorlike 48)) buffer) (= (ptr-read-u64 row (vw-off vectorlike 56)) case-epoch)
                                (= (ptr-read-u64 row (vw-off vectorlike 64)) functions)
                                (or (= (ptr-read-u64 row (vw-off vectorlike 72)) (vw-nil))
                                    ;; Only a program that reads tables expires with them.
                                    (= (ptr-read-u64 row (vw-off vectorlike 72))
                                       (nl_imm_int (+ (logand (heap-read-u64 268436312 0) 1099511627775)
                                                      (vw-fixnum-sar (nl_la_value env 33))))))))
                         (= (nl_rx_syntax_live env row) 1)
                         (= (ptr-read-u64 row (vw-off vectorlike 104)) spaces))
                    (if (= snapshot 0)
                        (seq (ptr-write-u64 (data-addr nl_smd_cache) 616 (ptr-read-u64 row (vw-off vectorlike 96)))
                             (setq answer (ptr-read-u64 row (vw-off vectorlike 24))))
                      (if (if (if (< k 2) (= (ptr-read-u64 row (vw-off vectorlike 8)) regexp) 1)
                              (= (nl_la_same regexp (nl_bi_strptr regexp)
                                             (m5_strlen regexp) (ptr-read-u64 row (vw-off vectorlike 16))) 1)
                            0)
                          (seq
                           ;; A content hit for another string object moves
                           ;; the entry to this object's identity slot, so
                           ;; its next call takes the identity path.
                           (if (if (= k 2) (/= (ptr-read-u64 row (vw-off vectorlike 8)) regexp) 0)
                               (seq (wf_dirty_fx_vector row)
                                    (wf_dirty_fx_vector ring)
                                    (ptr-write-u64 row (vw-off vectorlike 8) regexp)
                                    (ptr-write-u64 ring (+ (vw-off vectorlike 16) (* base 8))
                                                   (ptr-read-u64 ring (+ (vw-off vectorlike 8) (* base 8))))
                                    (ptr-write-u64 ring (+ (vw-off vectorlike 8) (* base 8)) row))
                             0)
                           (if (= (ptr-read-u64 row (vw-off vectorlike 8)) regexp)
                               (ptr-write-u64 row (vw-off vectorlike 32) epoch) 0)
                           (ptr-write-u64 (data-addr nl_smd_cache) 616 (ptr-read-u64 row (vw-off vectorlike 96)))
                           (setq answer (ptr-read-u64 row (vw-off vectorlike 24)))) 0))
                  0) 0))
          (if (= answer 0)
              (seq (setq k (+ k 1))
                   (if (< k limit)
                       (setq offset (if (= k 2)
                                        (+ 2 (shl (nl_rxsm_content_slot regexp folded) 3))
                                      (+ offset 8)))
                     0))
            0))
        answer))
    (defun nl_rxsm_program (regexp folded ring env)
      (if (if (= (nl_la_vector_p ring) 1) (/= (nl_vector_length ring) 3073) 1) (vw-nil)
        (let* ((fast (nl_rxsm_ring_find ring regexp folded 0 env)))
          (if (/= fast 0) fast
            (if (= (m5_string_tag_p (nl_val_tag regexp)) 0) (vw-nil)
              (nl_rxsm_ring_find ring regexp folded 1 env))))))
    ;; 1 when SLOT is free or already holds REGEXP for FOLDED.
    (defun nl_rxsm_slot_free (ring slot regexp folded)
      (let* ((row (ptr-read-u64 ring (+ (vw-off vectorlike 8) (* slot 8)))))
        (if (= (nl_la_vector_p row) 0) 1
          (and (= (ptr-read-u64 row (vw-off vectorlike 8)) regexp) (= (ptr-read-u64 row (vw-off vectorlike 40)) folded)))))
    ;; The canon table a row for BUFFER names, 3 without a current memo.
    (defun nl_rxsm_canon (env folded buffer)
      (let* ((memo (if (= folded (vw-nil)) (vw-nil) (nl_la_value env 9))))
        (if (if (= (nl_la_vector_p memo) 1) (= (nl_la_value env 10) buffer) 0)
            (ptr-read-u64 memo (vw-off vectorlike 8)) (vw-nil))))
    ;; A program made under the built-in fold (word 13 of its row) depends on
    ;; the text, the fold, the spaces and the syntax the row names, but on no
    ;; buffer, function or case table.  While the built-in fold is in force
    ;; such a row is brought up to date instead of compiling the same program
    ;; again: 1 when REGEXP has a current row now.
    (defun nl_rxsm_renew (ring regexp folded env)
      (if (or (= (nl_la_vector_p ring) 0) (/= (nl_vector_length ring) 3073)
              (= (m5_string_tag_p (nl_val_tag regexp)) 0)) 0
        (let* ((buffer (nl_la_value env 3)))
          (if (/= (nl_la_fold_ok env buffer) 1) 0
            (let* ((base (nl_rxsm_set_slot regexp)) (k 0) (done 0)
                   (spaces (nl_rx_spaces env regexp)))
              (seq
               (while (and (= done 0) (< k 3))
                 (let* ((slot (if (< k 2) (+ base k) (nl_rxsm_content_slot regexp folded)))
                        (row (ptr-read-u64 ring (+ (vw-off vectorlike 8) (* slot 8)))))
                   (seq
                    (if (if (= (nl_la_vector_p row) 1) (= (nl_vector_length row) 14) 0)
                        (if (and (= (ptr-read-u64 row (vw-off vectorlike 112)) (vw-t))
                                 (= (ptr-read-u64 row (vw-off vectorlike 40)) folded)
                                 (= (ptr-read-u64 row (vw-off vectorlike 104)) spaces)
                                 (if (< k 2) (= (ptr-read-u64 row (vw-off vectorlike 8)) regexp) 1)
                                 (= (nl_rx_syntax_live env row) 1)
                                 (= (nl_la_same regexp (nl_bi_strptr regexp)
                                                (m5_strlen regexp) (ptr-read-u64 row (vw-off vectorlike 16))) 1))
                            (seq
                             (wf_dirty_fx_vector row)
                             (if (if (= folded (vw-nil)) (= (ptr-read-u64 row (vw-off vectorlike 48)) (vw-nil)) 0) 0
                               (seq (ptr-write-u64 row (vw-off vectorlike 48) buffer)
                                    (ptr-write-u64 row (vw-off vectorlike 56) (nl_la_value env 12))))
                             (if (= folded (vw-nil)) 0
                               (seq
                                (ptr-write-u64 row (vw-off vectorlike 64)
                                               (nl_imm_int (heap-read-u64 (data-addr nl_function_epoch) 0)))
                                (if (= (ptr-read-u64 row (vw-off vectorlike 72)) (vw-nil)) 0
                                  (ptr-write-u64 row (vw-off vectorlike 72)
                                                 (nl_imm_int (+ (logand (heap-read-u64 268436312 0) 1099511627775)
                                                                (vw-fixnum-sar (nl_la_value env 33))))))
                                (ptr-write-u64 row (vw-off vectorlike 96) (nl_rxsm_canon env folded buffer))))
                             (setq done 1))
                          0)
                      0)
                    (setq k (+ k 1)))))
               done))))))
    (defun nl_rxentry_ring_store (ring regexp snapshot program folded buffer env)
      (if (if (= (nl_la_vector_p ring) 1) (= (nl_vector_length ring) 3073) 0)
            (let* ((base (nl_rxsm_set_slot regexp))
                   (casey (if (= (m5_string_tag_p (nl_val_tag program)) 0) 0
                            (logand (m5_rx_w (nl_bi_strptr program) 2) 1048576)))
                   (owner (if (= folded (vw-nil)) (if (= casey 0) (vw-nil) (nl_la_value env 3)) buffer))
                   (case-epoch (if (= owner (vw-nil)) (vw-nil) (nl_la_value env 12)))
                   (functions (if (= folded (vw-nil)) (vw-nil) (nl_imm_int (heap-read-u64 (data-addr nl_function_epoch) 0))))
                   (tables (if (= folded (vw-nil)) (vw-nil)
                             (nl_imm_int (+ (logand (heap-read-u64 268436312 0) 1099511627775)
                                            (vw-fixnum-sar (nl_la_value env 33))))))
                   (flagged (if (= (m5_string_tag_p (nl_val_tag program)) 0) 0
                              (logand (m5_rx_w (nl_bi_strptr program) 2) 64)))
                   (syntax (if (= flagged 0) (vw-nil) (nl_rx_syntax_table env)))
                   (canon (nl_rxsm_canon env folded buffer))
                   (spaces (nl_rx_spaces env regexp))
                   (row (alloc-bytes 120 8)))
              (if (or (= row 0) (= syntax 0)) 0
                (seq (ptr-write-u64 row 0 (+ 8 (* 14 256)))
                     (ptr-write-u64 row 8 regexp)
                     (ptr-write-u64 row 16 snapshot)
                     (ptr-write-u64 row 24 program)
                     (ptr-write-u64 row 32 (nl_string_content_epoch 0))
                     (ptr-write-u64 row 40 folded)
                     (ptr-write-u64 row 48 owner)
                     (ptr-write-u64 row 56 case-epoch)
                     (ptr-write-u64 row 64 functions)
                     ;; A bitmap program does not expire with table writes.
                     (ptr-write-u64 row 72 (if (= flagged 0) tables (vw-nil)))
                     (ptr-write-u64 row 80 syntax)
                     (ptr-write-u64 row 88 (if (= flagged 0) (vw-nil) (nl_la_value env 28)))
                     (ptr-write-u64 row 96 canon)
                     (ptr-write-u64 row 104 spaces)
                     (ptr-write-u64 row 112
                                    (if (= (nl_la_fold_ok env (nl_la_value env 3)) 1) (vw-t) (vw-nil)))
                     (wf_dirty_fx_vector ring)
                     (let* ((slot (if (= (nl_rxsm_slot_free ring base regexp folded) 1) base
                                    (if (= (nl_rxsm_slot_free ring (+ base 1) regexp folded) 1)
                                        (+ base 1)
                                      (seq (ptr-write-u64 ring (+ (vw-off vectorlike 16) (* base 8))
                                                          (ptr-read-u64 ring (+ (vw-off vectorlike 8) (* base 8))))
                                           base)))))
                       (ptr-write-u64 ring (+ (vw-off vectorlike 8) (* slot 8)) (vw-ref vectorlike row)))
                     (if (= (m5_string_tag_p (nl_val_tag snapshot)) 1)
                         (ptr-write-u64 ring (+ (vw-off vectorlike 8) (* (nl_rxsm_content_slot snapshot folded) 8))
                                        (vw-ref vectorlike row))
                       0)
                     0)))
          0))
    ;; Publish a program only after the ordinary entry has returned. It may
    ;; have used its quick path, in which case LAST can belong to another key.
    (defun nl_rxsm_prime (regexp env)
      (let* ((known (nl_la_symbols 0))
             (fold (nl_la_value env 4))
             (folded (if (= fold (vw-nil)) (vw-nil) (vw-t)))
             (buffer (if (= folded (vw-nil)) (vw-nil) (nl_la_value env 3)))
             (last (nl_la_value env (if (= folded (vw-nil)) 39 40)))
             (ring (nl_la_value env 32))
             (copy (if (if (= (nl_la_vector_p last) 1) (>= (nl_vector_length last) 3) 0)
                       (ptr-read-u64 last (vw-off vectorlike 16)) (vw-nil))))
        (if (and (/= (nl_rx_spaces env regexp) (vw-nil))
                 (if (= folded (vw-nil)) 1 (= (nl_la_fold_ok_lisp env buffer) 1)))
            (nl_rx_prime_spaces regexp folded buffer env)
        (if (if (= folded (vw-nil)) 1 (nl_la_fold_ok_lisp env buffer))
            (if (= (nl_la_same regexp (nl_bi_strptr regexp) (m5_strlen regexp) copy) 1)
                (let* ((entry (ptr-read-u64 last (vw-off vectorlike 24)))
                       (program (if (vw-is cons entry) (ptr-read-u64 (vw-addr cons entry) 0) (vw-nil)))
                       (program (if (= program (vw-nil)) (vw-nil)
                                  (if (= (m5_unibyte_tag_p (nl_val_tag program)) 0) (vw-nil)
                                    (if (= (nl_rx_entry_syntax_ok
                                            env last (m5_rx_w (nl_bi_strptr program) 2)) 1)
                                        program (vw-nil))))))
                  (nl_rxentry_ring_store ring regexp copy program folded buffer env))
              ;; No program was published: remember the regexp.  When one was
              ;; already asked for, the Lisp entry never compiles it.
              (if (= (nl_la_vector_p ring) 1)
                  (nl_rxentry_ring_store ring regexp (vw-nil)
                                         (if (= (ptr-read-u64 ring (vw-off vectorlike 8)) regexp) (vw-nil) (vw-t))
                                         folded buffer env)
                0))
          (let* ((entry (nl_rx_canon_entry env regexp buffer)))
            (if (= entry 0) 0
              (nl_rxentry_ring_store ring regexp (ptr-read-u64 entry (vw-off vectorlike 16))
                                     (nl_rx_canon_program env entry) folded buffer env)))))))
    (defun nl_rxsm_reuse_registers (old caps n)
      (if (if (= (nl_la_vector_p old) 1) (= (nl_vector_length old) n) 0)
          (let* ((i 0) (same 1))
            (while (and (= same 1) (< i n))
              (let* ((pair (ptr-read-u64 old (+ (vw-off vectorlike 8) (* i 8))))
                     (start (ptr-read-u64 caps (+ (vw-off vectorlike 8) (* i 16))))
                     (end (ptr-read-u64 caps (+ (vw-off vectorlike 16) (* i 16)))))
                (setq same (if (< start 0) (vw-is nil pair)
                             (if (vw-is cons pair)
                                 (and (= (ptr-read-u64 (vw-addr cons pair) 0) start)
                                      (= (ptr-read-u64 (vw-addr cons pair) 8) end))
                               0))))
              (setq i (+ i 1)))
            same)
        0))
    ;; 1 when a string search with a syntax or category program can run on
    ;; CAPS.  Syntax programs run without text property lookups only.
    (defun nl_rxsm_tables (env program-data caps subject)
      (if (= (nl_la_vector_p caps) 0) 0
        (if (< (sar (ptr-read-u64 (vw-addr vectorlike caps) 0) 8) 472) 0
          (let* ((table (if (= (logand (m5_rx_w program-data 2) 112) 0) (vw-nil)
                          (nl_la_maps_current env)))
                 (context (if (= table 0) 0
                            (if (= table (vw-nil)) (vw-nil)
                              (nl_rx_context env (nl_rx_subject_root env subject) 3 table)))))
            (if (= context 0) 0
              (seq
               (wf_dirty_fx_vector caps)
               (nl_rx_install caps context)
               (nl_rx_tables_ready env program-data caps)))))))
    (defun nl_rxsm_run (program subject start n quiet predicate env)
      (let* ((publish (if (or (= predicate 1) (/= quiet (vw-nil))) 0 1))
             (caps (if (= publish 1) (nl_la_value env 1) (vw-nil)))
             (scratch (nl_la_value env 2))
             (caps-sym (ptr-read-u64 (data-addr nl_smd_cache) 0))
             (buf-sym (ptr-read-u64 (data-addr nl_smd_cache) 8))
             (program-data (nl_bi_strptr program))
             ;; Syntax (48, 64), category (16384) and canon (524288) programs
             ;; need the capture vector whether or not a result is published.
             (tabled (if (= (logand (m5_rx_w program-data 2) 671856) 0) 0 1))
             (work (if (= tabled 1) (nl_la_value env 1) caps)))
        (if (and (if (= publish 1)
                     (= (nl_la_vector_p caps) 1)
                   1)
                 (if (= tabled 0) 1 (= (nl_rxsm_tables env program-data work subject) 1)))
            (let* ((found (if (= tabled 0)
                              (m5_rx_short_string program program-data subject start n caps scratch env)
                            (m5_rx_search program subject start n
                                          (if (= (logand (m5_rx_w program-data 2) 16384) 0)
                                              (* 2 n) (- -1 (* 2 n)))
                                          work scratch env))))
              (if (< found -1) 0
                (if (= (if (= publish 1)
                           (if (= (if (if (= (nl_smd_plain_p buf-sym) 1) (= (ptr-read-u64 buf-sym (vw-off symbol 16)) (vw-nil)) 0) 1
                                    (nl_smd_set env buf-sym (vw-nil))) 0) 0
                             (if (>= found 0)
                                 (let* ((ng (m5_rx_w program-data 1))
                                        (old (if (= (nl_smd_plain_p caps-sym) 1) (ptr-read-u64 caps-sym (vw-off symbol 16)) -1))
                                        (value (if (= ng 1) (nl_imm_int found)
                                                 (if (= (nl_rxsm_reuse_registers old caps ng) 1)
                                                     old (nl_la_caps caps ng 0)))))
                                   (if (= old value) 1 (nl_smd_set env caps-sym value)))
                               1))
                         1) 0) 0
                  (if (< found 0) (vw-nil)
                    (nl_imm_int (if (= work (vw-nil)) found (shr found 31)))))))
          0)))
    (defun nl_rxentry_no_literal_spaces (regexp)
      (if (= (m5_string_tag_p (nl_val_tag regexp)) 0) 0
        (let* ((bytes (m5_strlen regexp)) (data (nl_bi_strptr regexp)) (i 0))
          (while (if (< i bytes) (/= (ptr-read-u8 data i) 32) 0) (setq i (+ i 1)))
          (= i bytes))))
    (defun nl_rxsm_ascii_lower (c)
      (if (and (>= c 65) (<= c 90)) (+ c 32) c))
    (defun nl_rxsm_canon_char (table c)
      (let* ((value (nl_char_table_get_raw_w table c 0)))
        (if (vw-is nil value) c (if (vw-is fixnum value) (vw-fixnum-sar value) -1))))
    ;; Case equivalence for a byte is all a class-free, ASCII program can
    ;; observe. Check each input byte against each possible literal, rejecting
    ;; character sets and escaped alphanumerics (including backreferences).
    (defun nl_rxsm_case_compatible (regexp subject table)
      (let* ((n (m5_strlen regexp)) (m (nl_string_nbytes (vw-addr string subject)))
             (pattern (nl_bi_strptr regexp)) (text (heap-read-u64 (vw-addr string subject) 24))
             (i 0) (previous 0) (matches (if (and (<= n 64) (<= m 64)) 1 0)))
        (while (and (= matches 1) (< i n))
          (let* ((p (ptr-read-u8 pattern i)) (j 0)
                 (syntactic (if (= previous 92)
                                (or (and (>= p 48) (<= p 57))
                                    (and (>= (nl_rxsm_ascii_lower p) 97)
                                         (<= (nl_rxsm_ascii_lower p) 122))) 0)))
            (if (or (>= p 128) (= p 91) syntactic) (setq matches 0)
              (let* ((canon (nl_rxsm_canon_char table p)) (lower (nl_rxsm_ascii_lower p)))
                (if (< canon 0) (setq matches 0)
                  (while (and (= matches 1) (< j m))
                    (let* ((c (ptr-read-u8 text j)))
                      (if (>= c 128) (setq matches 0)
                        (if (/= (= canon (nl_rxsm_canon_char table c))
                                (= lower (nl_rxsm_ascii_lower c)))
                            (setq matches 0) 0)))
                    (setq j (+ j 1))))))
            (setq previous p))
          (setq i (+ i 1)))
        matches))
    (defun nl_rxsm_custom_program (regexp subject ring env)
      (let* ((memo (nl_la_value env 9))
             (functions (nl_imm_int (heap-read-u64 (data-addr nl_function_epoch) 0))))
        (if (and (= (nl_la_vector_p memo) 1) (= (nl_vector_length memo) 8)
                 (= (ptr-read-u64 memo (vw-off vectorlike 16)) (nl_la_value env 49))
                 (= (nl_la_value env 3) (nl_la_value env 10))
                 (= (nl_la_value env 11) (nl_la_value env 12))
                 (= (nl_la_value env 13) functions))
            (let* ((canon (ptr-read-u64 memo (vw-off vectorlike 8)))
                   (base (nl_rxsm_set_slot regexp)) (k 0)
                   (answer 0) (epoch (nl_string_content_epoch 0)))
              (if (= (nl_val_tag canon) 9)
                  (while (and (= answer 0) (< k 2))
                    (let* ((row (ptr-read-u64 ring (+ (vw-off vectorlike 8) (* (+ base k) 8)))))
                      (if (and (= (nl_la_vector_p row) 1)
                               (= (ptr-read-u64 row (vw-off vectorlike 40)) (vw-t)) (= (ptr-read-u64 row (vw-off vectorlike 64)) functions)
                               (= (ptr-read-u64 row (vw-off vectorlike 8)) regexp) (= (ptr-read-u64 row (vw-off vectorlike 32)) epoch)
                               (/= (ptr-read-u64 row (vw-off vectorlike 24)) (vw-nil)) (/= (ptr-read-u64 row (vw-off vectorlike 24)) (vw-t))
                               (= (nl_rxsm_case_compatible regexp subject canon) 1))
                          (setq answer (ptr-read-u64 row (vw-off vectorlike 24))) 0))
                    (setq k (+ k 1))) 0)
              answer)
          0)))
    ;; On a cache miss, the reference may recognize an absolute-start
    ;; literal without producing a native program to put in the ring.
    (defun nl_rxsm_literal_prefix_p (pattern end)
      (let* ((i 2) (ok 1))
        (seq
         (while (and (= ok 1) (< i end))
           (let* ((c (nl_rxsm_ascii_lower (ptr-read-u8 pattern i))))
             (seq
              (setq ok (if (or (and (>= c 97) (<= c 122))
                               (and (>= c 48) (<= c 57)) (= c 45) (= c 95)) 1 0))
              (setq i (+ i 1)))))
         ok)))
    ;; Return 1 for a match, 0 for a miss, and -1 when case folding
    ;; requires a character lookup outside the ASCII byte range.
    (defun nl_rxsm_match_prefix (pattern text count fold)
      (let* ((i 0) (answer 1))
        (seq
         (while (and (= answer 1) (< i count))
           (let* ((p (ptr-read-u8 pattern i)) (c (ptr-read-u8 text i)))
             (seq
              (setq answer (if (= p c) 1
                             (if (= fold (vw-nil)) 0
                               (if (>= c 128) -1
                                 (= (nl_rxsm_ascii_lower p) (nl_rxsm_ascii_lower c))))))
              (setq i (+ i 1)))))
         answer)))
    (defun nl_rxsm_prefix_result (found count quiet env)
      (if (< found 0) 0
        (if (/= quiet (vw-nil)) (if (= found 1) 1 (vw-nil))
          (let* ((caps-sym (ptr-read-u64 (data-addr nl_smd_cache) 0))
                 (buf-sym (ptr-read-u64 (data-addr nl_smd_cache) 8)))
            (if 1
                (if (= (if (if (= (nl_smd_plain_p buf-sym) 1) (= (ptr-read-u64 buf-sym (vw-off symbol 16)) (vw-nil)) 0) 1
                         (nl_smd_set env buf-sym (vw-nil))) 0) 0
                 (if (= found 0) (vw-nil)
                   (let* ((word (nl_imm_int count)))
                     (if (if (= (nl_smd_plain_p caps-sym) 1) (= (ptr-read-u64 caps-sym (vw-off symbol 16)) word) 0) 1
                       (nl_smd_set env caps-sym word)))))
              0)))))
    (defun nl_rxsm_absolute_prefix (regexp subject n fold inhibit predicate env)
      (if (= (m5_string_tag_p (nl_val_tag regexp)) 0) 0
        (let* ((size (m5_strlen regexp)))
          (if (or (< size 3) (> size 66)) 0
            (let* ((pattern (nl_bi_strptr regexp)) (count (- size 2)))
              (if (or (/= (ptr-read-u8 pattern 0) 92) (/= (ptr-read-u8 pattern 1) 96)
                      (= (nl_rxsm_literal_prefix_p pattern size) 0)
                      (if (= fold (vw-nil)) 0 (= (nl_la_fold_ok env (nl_la_value env 3)) 0))) 0
                (let* ((quiet (if (= predicate 1) (vw-t) (if (= inhibit (vw-nil)) (nl_la_value env 6) inhibit))))
                  (if (if (or (= quiet (vw-nil)) (= quiet (vw-t))) 0 (= (nl_la_bound env quiet) 0)) 0
                    (let* ((found (if (< n count) 0
                                    (nl_rxsm_match_prefix (+ pattern 2) (nl_bi_strptr subject) count fold))))
                      (nl_rxsm_prefix_result found count quiet env))))))))))
    ;; The character count of the string SUBJECT of any representation.
    (defun nl_rxsm_chars (subject)
      (if (vw-is string subject)
          (logand (heap-read-u64 (vw-addr string subject) 0) 9223372036854775807)
        (if (= (m5_unibyte_tag_p (nl_val_tag subject)) 1) (m5_strlen subject)
          ;; A by-value Str has no count in itself.  SCHARS remembers it (cleared
          ;; by GC and by mutation), so a search loop does not recount the text.
          (nl_str_charlen_c subject))))
    (defun nl_rxsm_leaf (regexp subject start inhibit predicate env)
      (cond
       ((= (nl_sym_direct_env_p env) 0) 0)
       ((= (m5_string_tag_p (nl_val_tag subject)) 0) 0)
       ((if (vw-is nil start) 0 (vw-isnt fixnum start)) 0)
       (t
        (let* ((n (nl_rxsm_chars subject))
               (offset (if (vw-is nil start) 0 (vw-fixnum-sar start)))
               (offset (if (< offset 0) (+ n offset) offset)))
          (if (or (>= n 1073741823) (or (< offset 0) (> offset n))) 0
            (if (= (nl_rxsm_symbols regexp) 0) 0
              (cond
                  ((/= (nl_la_value env 34) (vw-nil)) 0)
                  ((/= (nl_la_value env 8) (vw-t)) 0)
                  (t
                   (let* ((fold (nl_la_value env 4))
                          (folded (if (= fold (vw-nil)) (vw-nil) (vw-t))))
                     (cond
                      ((if (or (= fold (vw-nil)) (= fold (vw-t))) 0 (= (nl_la_bound env fold) 0)) 0)
                      (t
                       (let* ((ring (nl_la_value env 32))
                              (program (nl_rx_table_program regexp folded ring env))
                              (program (if (and (= folded (vw-t)) (= program 0) (vw-is string subject))
                                           (nl_rxsm_custom_program regexp subject ring env) program)))
                         (if (or (= program 0) (= program (vw-t)))
                             (let* ((prefix (if (if (= (ptr-read-u64 (data-addr nl_smd_cache) 576) (vw-nil)) 0
                                               (or (vw-is nil start) (= start 1)))
                                                (nl_rxsm_absolute_prefix regexp subject n folded inhibit predicate env) 0)))
                               (cond
                                ((/= prefix 0) prefix)
                                (t
                                 (seq
                                  (if (= program (vw-t))
                                      (seq (wf_dirty_fx_vector ring) (ptr-write-u64 ring (vw-off vectorlike 8) regexp))
                                    0)
                                  2))))
                           (if (= program (vw-nil)) 0
                             (let* ((quiet (if (= predicate 1) (vw-t)
                                           (if (= inhibit (vw-nil)) (nl_la_value env 6) inhibit))))
                             (if (if (or (= quiet (vw-nil)) (= quiet (vw-t))) 0 (= (nl_la_bound env quiet) 0)) 0
                               (nl_rxsm_run program subject offset n quiet predicate env)))))))))))))))))
    (defun nl_rxsm_w (args env predicate)
      (let* ((argc (m5_list_len args 0)) (regexp (wf_arg_word args 0))
             (answer (nl_rxsm_leaf regexp (wf_arg_word args 1)
                                   (if (>= argc 3) (wf_arg_word args 2) (vw-nil))
                                   (if (= argc 4) (wf_arg_word args 3) (vw-nil)) predicate env)))
        (seq
         (while (and (or (= answer 0) (= answer 2)) (= (nl_rx_lisp_asked 0) 1))
           (seq (setq answer (nl_rxsm_leaf regexp (wf_arg_word args 1)
                                           (if (>= argc 3) (wf_arg_word args 2) (vw-nil))
                                           (if (= argc 4) (wf_arg_word args 3) (vw-nil)) predicate env))
                (nl_rx_lisp_set 0)))
        (cond
         ((and (/= answer 0) (/= answer 2)) answer)
         ((= (nl_rx_overflowed 0) 1) 0)
         (t (let* ((result (nl_rxentry_delegate args env (nl_rxsm_reference predicate))))
              (seq (if (/= result 0)
                       (seq (nl_rx_count (if (= answer 2) 1 0))
                            (if (= answer 2) (nl_rxsm_prime regexp env) 0))
                     0)
                   result)))))))
    (defun nl_rxbuf_cache_match (cached regexp folded env)
      (if (if (= (nl_la_vector_p cached) 1) (>= (nl_vector_length cached) 3) 0)
          (let* ((entry (ptr-read-u64 cached (vw-off vectorlike 24))) (table (ptr-read-u64 cached (vw-off vectorlike 8))))
            (if (if (= folded (vw-nil))
                    (or (= table (nl_la_value env 50)) (= table (nl_la_value env 53)))
                  (or (= table (nl_la_value env 51)) (= table (nl_la_value env 52))
                      (= table (nl_la_value env 54))))
                (if (and (vw-is cons entry)
                         (= (nl_la_same regexp (nl_bi_strptr regexp) (m5_strlen regexp)
                                        (ptr-read-u64 cached (vw-off vectorlike 16))) 1))
                    (let* ((prog (ptr-read-u64 (vw-addr cons entry) 0)))
                      (if (= (m5_unibyte_tag_p (nl_val_tag prog)) 0) 0
                        (let* ((pflags (m5_rx_w (nl_bi_strptr prog) 2)))
                          ;; Under case folding a program without letters is compiled
                          ;; unfolded; the folded caches' tables identify it.
                          (if (and (if (= folded (vw-t)) 1 (= (logand pflags 4) 0))
                                   (= (nl_rx_entry_syntax_ok env cached pflags) 1))
                              cached 0))))
                  0) 0))
        0))
    (defun nl_rxbuf_prime (regexp env)
      (let* ((known (nl_la_symbols 0))
             (folded (if (= (nl_la_value env 4) (vw-nil)) (vw-nil) (vw-t)))
             (buffer (if (= folded (vw-nil)) (vw-nil) (nl_la_value env 3)))
             (search (nl_rxbuf_cache_match (nl_la_value env 45) regexp folded env))
             (cached (if (= search 0) (nl_rxbuf_cache_match (nl_la_value env 48) regexp folded env) search)))
        (if (and (/= (nl_rx_spaces env regexp) (vw-nil))
                 (if (= folded (vw-nil)) 1 (= (nl_la_fold_ok_lisp env buffer) 1)))
            (nl_rx_prime_spaces regexp folded buffer env)
        (if (if (= folded (vw-nil)) 1 (nl_la_fold_ok_lisp env buffer))
            (if (= cached 0) 0
              (let* ((program (ptr-read-u64 (vw-addr cons (ptr-read-u64 cached (vw-off vectorlike 24))) 0))
                     (program (if (= (m5_unibyte_tag_p (nl_val_tag program)) 0) (vw-nil) program)))
                (nl_rxentry_ring_store (nl_la_value env 44) regexp (ptr-read-u64 cached (vw-off vectorlike 16))
                                       program folded buffer env)))
          (let* ((entry (nl_rx_canon_entry env regexp buffer)))
            (if (= entry 0) 0
              (nl_rxentry_ring_store (nl_la_value env 44) regexp (ptr-read-u64 entry (vw-off vectorlike 16))
                                     (nl_rx_canon_program env entry) folded buffer env)))))))
    ;; An accepted result uses the same pending point representation as goto-char.
    (defun nl_rxbuf_point (record position)
      (let* ((word (nl_imm_int position)))
        (seq (ptr-write-u64 record 104 (if (= word (+ (ptr-read-u64 record 112) (vw-fixnum-delta 1))) (vw-nil) word)) word)))
    (defun nl_rxbuf_match_context (program buffer start limit caps scratch env table)
      (let* ((context (nl_la_context env buffer table)))
        (if (= context 0) -2
          (let* ((slot (+ (vw-addr vectorlike caps) 8 (* 8 471)))
                 (slots (if (vw-is nil context) 0 (+ (vw-addr vectorlike context) 8)))
                 (chars (vw-fixnum-sar (ptr-read-u64 (vw-addr vectorlike buffer) 120))))
            (seq
             (ptr-write-u64 slot 0 (if (vw-is nil context) (vw-fixnum-literal -1) context))
             (let* ((found (m5_rx_buffer_search program buffer start limit (* 2 chars) caps scratch env))
                    (asked (if (vw-is nil context) (vw-nil) (ptr-read-u64 slots 64))))
               (seq
                (if (vw-is nil context) 0
                  (seq (if (= (nl_rx_spilled caps) 1) 0 (ptr-write-u64 slot 0 (vw-fixnum-literal -1)))
                       (ptr-write-u64 slots 0 (vw-nil))
                       (ptr-write-u64 slots 24 (vw-nil))
                       (ptr-write-u64 slots 56 (vw-fixnum 1099511627776))))
                (if (= asked (vw-nil)) found
                  (seq (ptr-write-u64 (data-addr nl_smd_cache) 592 asked) -2)))))))))
    (defun nl_rxbuf_run (program buffer start bound noerror backward env)
      (let* ((record (vw-addr vectorlike buffer)) (chars (vw-fixnum-sar (ptr-read-u64 record 120)))
             (limit (if (= backward 1) (- -1 bound) bound))
             (program-data (nl_bi_strptr program))
             (flags (m5_rx_w program-data 2))
             (caps (nl_la_value env 1)) (scratch (nl_la_value env 2))
             (quiet (nl_la_value env 6))
             (narrow (if (= (ptr-read-u64 record 64) (vw-nil)) (/= (ptr-read-u64 record 72) (vw-nil)) 1)))
        (if (or (= (nl_la_vector_p caps) 0) (= (nl_la_bound env quiet) 0)) 0
          (let* ((found (cond
                         ((= (nl_rx_tables_ready env program-data caps) 0) -2)
                         ((= narrow 1)
                          (if (= (logand flags 48) 0)
                              (nl_rxbuf_narrow_run program buffer start limit caps scratch env)
                            (let* ((table (nl_la_maps_current env))
                                   (context (if (= table 0) 0 (nl_la_context env buffer table))))
                              (if (= context 0) -2
                                (seq (nl_rx_install caps context)
                                     (let* ((hit (nl_rxbuf_narrow_run program buffer start limit
                                                                      caps scratch env)))
                                       (if (= (nl_rx_release caps context) (vw-nil)) hit -2)))))))
                         ((= (logand flags 48) 0)
                          (let* ((quick (m5_rx_buffer_ascii_class program-data buffer start bound backward caps)))
                            (if (= quick -2)
                                (m5_rx_buffer_search program buffer start limit (* 2 chars) caps scratch env)
                              quick)))
                         (t
                          (let* ((table (nl_la_maps_current env)))
                            (if (= table 0) -2
                              (nl_rxbuf_match_context program buffer start limit caps scratch env table)))))))
            (cond
             ((< found -1) 0)
             ((= found -1)
              (cond ((= noerror (vw-nil)) 4) ((= noerror (vw-t)) (vw-nil))
                    (t (seq (nl_rxbuf_point record (+ bound 1)) (vw-nil)))))
             (t
              (let* ((published (if (/= quiet (vw-nil)) (vw-t)
                                  (nl_la_publish env found (m5_rx_w program-data 1) chars caps buffer))))
                (if (= published 0) 0
                  (nl_rxbuf_point record (+ 1 (if (= backward 1) (shr found 31)
                                               (logand found 2147483647))))))))))))
    ;; Record slot WORD (6 or 7) as a 0-based position, OPEN when it is nil,
    ;; -1 when it is not a fixnum.
    (defun nl_rxbuf_edge (word open)
      (if (vw-is nil word) open (if (vw-is fixnum word) (- (vw-fixnum-sar word) 1) -1)))
    ;; A search of the accessible portion of a narrowed buffer, whose edges
    ;; are the ends of the text.  START, LIMIT and the answer count from the
    ;; start of the whole buffer.  -2 declines.
    (defun nl_rxbuf_narrow_run (program buffer start limit caps scratch env)
      (let* ((r (vw-addr vectorlike buffer))
             (cb (nl_rxbuf_edge (ptr-read-u64 r 64) 0))
             (rel (if (< limit 0) (- -1 (- (- -1 limit) cb)) (- limit cb)))
             (found (if (< cb 0) -2
                      (m5_rx_region_search program buffer (- start cb) rel caps scratch env))))
        (if (< found 0) found
          (seq (nl_la_shift caps (m5_rx_w (nl_bi_strptr program) 1) cb)
               (+ found (* cb 2147483649))))))
    ;; The bound word as a fixnum word when it is a marker pointing somewhere;
    ;; otherwise unchanged, so that the caller declines.
    (defun nl_rxbuf_bound_word (w)
      (let* ((w (nl_rxbuf_record_word w)))
        (if (vw-isnt vectorlike w) w
          (if (= (nl_smd_marker_p w) 0) w
            (if (= (ptr-read-u64 (vw-addr vectorlike w) 16) (vw-nil)) w
              (ptr-read-u64 (vw-addr vectorlike w) 24))))))
    ;; An argument may arrive as a view slot of a record (tag byte 12,
    ;; object address at +8), which `nl_word_canon' leaves as it is.
    (defun nl_rxbuf_record_word (w)
      (if (if (vw-is view w) (> w 4095) 0)
          ;; An untagged word is the address of the box.
          (let* ((box w))
            (if (= (ptr-read-u8 box 0) 12)
                (let* ((object (ptr-read-u64 box 8)))
                  (if (= (logand (ptr-read-u8 object 0) 63) 12) (vw-ref vectorlike object) w))
              w))
        w))
    ;; COUNT 0: the empty match at point.  Point does not move.
    (defun nl_rxbuf_empty (r start env)
      (let* ((caps (nl_la_value env 1)) (quiet (nl_la_value env 6)))
        (if (or (= (nl_la_vector_p caps) 0) (= (nl_la_bound env quiet) 0)) 0
          (if (if (/= quiet (vw-nil)) 0
                (= (nl_la_publish env (+ (* start 2147483648) start) 1
                                  (vw-fixnum-sar (ptr-read-u64 r 120)) caps (vw-ref vectorlike r))
                   0))
              0
            (nl_imm_int (+ start 1))))))
    ;; R is the untagged record address.
    ;; N repetitions, each from the end of the one before.  Point is restored
    ;; when one fails; the match data keeps the last success, as GNU's does.
    ;; With NOERROR nil the answer is 4: not found, signal.
    (defun nl_rxbuf_repeat (program r start bound noerror backward env n)
      (let* ((saved (ptr-read-u64 r 104)) (left n) (at start) (answer (vw-t)))
        (seq
         (while (and (> left 0) (/= answer 0) (/= answer (vw-nil)))
           (seq
            (setq answer (nl_rxbuf_run program (vw-ref vectorlike r) at bound 7 backward env))
            (if (if (= answer 0) 1 (= answer (vw-nil))) 0
              (setq at (- (vw-fixnum-sar answer) 1)))
            (setq left (- left 1))))
         (if (if (= answer 0) 1 (= answer (vw-nil)))
             (seq
              (ptr-write-u64 r 104 saved)
              (cond
               ((= answer 0) 0)
               ((= noerror (vw-nil)) 4)
               ((= noerror (vw-t)) (vw-nil))
               (t (seq (nl_rxbuf_point r (+ bound 1)) (vw-nil)))))
           answer))))
    ;; Leave a `search-failed' signal of REGEXP for `nl_rx_overflowed', which
    ;; every caller asks before delegating.  Always 0.
    (defun nl_rx_search_failed (regexp)
      (seq (ptr-write-u64 (data-addr nl_smd_cache) 672 regexp)
           (ptr-write-u64 (data-addr nl_smd_cache) 576 2)
           0))
    ;; 1 when GNU's `trivial_regexp_p' accepts the N bytes at P.
    (defun nl_rx_trivial_p (p n)
      (let* ((i 0) (ok 1))
        (seq
         (while (if (= ok 1) (< i n) 0)
           (let* ((c (heap-read-u8 p i)))
             (if (or (= c 46) (= c 42) (= c 43) (= c 63) (= c 91) (= c 94) (= c 36))
                 (setq ok 0)
               (if (= c 92)
                   (let* ((d (if (< (+ i 1) n) (heap-read-u8 p (+ i 1)) 124)))
                     (if (or (= d 124) (= d 40) (= d 41) (= d 96) (= d 39) (= d 98) (= d 66)
                             (= d 60) (= d 62) (= d 119) (= d 87) (= d 115) (= d 83)
                             (= d 61) (= d 123) (= d 125) (= d 95) (= d 99) (= d 67)
                             (if (>= d 49) (<= d 57) 0))
                         (setq ok 0)
                       (setq i (+ i 2))))
                 (setq i (+ i 1))))))
         ok)))
    ;; Append byte B at offset O of OUT (0: only count).  The new offset.
    (defun nl_rx_low_put (out o b)
      (seq (if (= out 0) 0 (ptr-write-u8 out o b)) (+ o 1)))
    ;; Append the pattern matching the unibyte character B as GNU's trivial
    ;; search does.  Under the standard case table the regexp matcher folds
    ;; ASCII itself, so only the Latin-1 pairs need a set; a custom table
    ;; CANON lists every byte with the same image.
    (defun nl_rx_low_char (out o b folded canon env)
      ;; CANON is 0 under the standard fold.
      (if (if (= folded (vw-t))
              (if (/= canon 0) (if (= (nl_val_tag canon) 9) (/= b 94) 0) 0)
            0)
          (let* ((want (nk_chars_fold canon b env)) (k 0))
            (seq
             (setq o (nl_rx_low_put out o 91))
             (setq o (nl_rx_low_put out o b))
             (while (< k 256)
               (seq (if (if (/= k b) (= (nk_chars_fold canon k env) want) 0)
                        ;; Members ] - ^ keep their place after B only as
                        ;; ordinary characters, so leave out the meta ones.
                        (if (or (= k 93) (= k 45)) 0 (setq o (nl_rx_low_put out o k)))
                      0)
                    (setq k (+ k 1))))
             (nl_rx_low_put out o 93)))
        (let* ((other (if (if (>= b 192) (if (<= b 254) (if (= b 215) 0 (/= b 247)) 0) 0)
                          (if (< b 224) (+ b 32) (- b 32))
                        0)))
          (if (if (= folded (vw-t)) (/= other 0) 0)
              (nl_rx_low_put out (nl_rx_low_put out (nl_rx_low_put out (nl_rx_low_put out o 91) b)
                                                other) 93)
            (seq
             (if (or (= b 46) (= b 42) (= b 43) (= b 63) (= b 91) (= b 94) (= b 36) (= b 92))
                 (setq o (nl_rx_low_put out o 92))
               0)
             (nl_rx_low_put out o b))))))
    ;; The low bytes of the characters of the trivial pattern at P (N bytes,
    ;; MULTI 1: multibyte), written to OUT.  The length of the result.
    (defun nl_rx_low_bytes (out p n multi folded canon env)
      (let* ((i 0) (o 0))
        (seq
         (while (< i n)
           (let* ((c (seq (if (= (heap-read-u8 p i) 92) (setq i (+ i 1)) 0)
                          (heap-read-u8 p i)))
                  (len (if (if (= multi 1) (>= c 128) 0) (nl_u8_clen_at c) 1))
                  (b (if (= len 1) c
                       (+ (logior (* (logand (heap-read-u8 p (+ i (- len 2))) 3) 64)
                                  (logand (heap-read-u8 p (+ i (- len 1))) 63))
                          ;; C0 and C1 lead the raw bytes.
                          (if (or (= c 192) (= c 193)) 128 0)))))
             (seq (setq o (nl_rx_low_char out o b folded canon env))
                  (setq i (+ i len)))))
         o)))
    ;; The pattern GNU's `search_buffer' really looks for in the unibyte
    ;; buffer BUFFER: REGEXP itself unless it is trivial and has characters
    ;; beyond ASCII, whose low bytes then count.
    (defun nl_rxbuf_low_regexp (regexp folded buffer env)
      (if (= (m5_string_tag_p (nl_val_tag regexp)) 0) regexp
        (let* ((p (nl_bi_strptr regexp)) (n (m5_strlen regexp))
               (multi (if (= (m5_unibyte_tag_p (nl_val_tag regexp)) 1) 0 1))
               (i 0) (high 0))
          (seq
           (while (if (= high 0) (< i n) 0)
             (seq (if (>= (heap-read-u8 p i) 128) (setq high 1) 0) (setq i (+ i 1))))
           (if (if (= high 0) 1
                 (if (if (= multi 0) (= folded (vw-nil)) 0) 1 (= (nl_rx_trivial_p p n) 0)))
               regexp
             (let* ((canon (if (= folded (vw-t)) (nl_rx_custom_canon env regexp folded buffer) 0)))
              ;; No regexp at all (3) makes the leaf decline.
              (if (= (ptr-read-u64 (data-addr nl_smd_cache) 704) 1) (vw-nil)
              (let* ((size (nl_rx_low_bytes 0 p n multi folded canon env))
                    (low (nl_string_new 0 size 1)))
               (if (= low 0) regexp
                 (seq (nl_rx_low_bytes (ptr-read-u64 (vw-addr string low) 24) (nl_bi_strptr regexp)
                                       n multi folded canon env)
                      low))))))))))
    ;; The pattern GNU's `search_buffer' looks for in a multibyte BUFFER.  A
    ;; trivial regexp is searched as a string there, and pattern and text are
    ;; both translated; a unibyte regexp would keep a character whose image is
    ;; no byte.  Its multibyte copy is translated like the text.
    (defun nl_rxbuf_both_regexp (regexp folded buffer env)
      ;; The caller has a folded, unibyte regexp that may need translation.
      (let* ((canon (nl_rx_custom_canon env regexp folded buffer)))
        (if (= (ptr-read-u64 (data-addr nl_smd_cache) 704) 1) (vw-nil)
          (if (or (= canon 0) (= canon (vw-nil)) (/= (nl_rx_spaces env regexp) (vw-nil))) regexp
            (let* ((p (nl_bi_strptr regexp)) (n (m5_strlen regexp)))
              (if (or (= (nl_gb_ascii_p p 0 n) 0) (= (nl_rx_trivial_p p n) 0)) regexp
                (let* ((copy (nl_string_new p n 0)))
                  (if (= copy 0) regexp copy))))))))
    (defun nl_rxbuf_leaf (regexp bound noerror count backward env)
      (if (or (= (nl_sym_direct_env_p env) 0)
              (if (vw-is nil count) 0 (vw-isnt fixnum count))) 0
        (seq (nl_la_symbols 0)
             (if (or (/= (nl_la_value env 34) (vw-nil))
                     (/= (nl_la_value env 8) (vw-t))) 0
               (let* ((buffer (nl_la_value env 3)) (record (nl_gb_record buffer))
                      (word (nl_rxbuf_bound_word bound)))
                 (if (or (= record 0) (if (vw-is nil word) 0 (vw-isnt fixnum word))) 0
                   (let* ((r (vw-addr vectorlike record)) (pend (ptr-read-u64 r 104))
                          (start (if (= pend (vw-nil)) (vw-fixnum-sar (ptr-read-u64 r 112)) (- (vw-fixnum-sar pend) 1)))
                          (chars (vw-fixnum-sar (ptr-read-u64 r 120)))
                          (times (if (vw-is nil count) 1 (vw-fixnum-sar count)))
                          ;; A negative COUNT reverses the direction.
                          (back (if (< times 0) (- 1 backward) backward))
                          (times (if (< times 0) (- 0 times) times))
                          (cb (nl_rxbuf_edge (ptr-read-u64 r 64) 0))
                          (ce (nl_rxbuf_edge (ptr-read-u64 r 72) chars))
                          (limit (if (vw-is nil word) (if (= back 1) cb ce) (- (vw-fixnum-sar word) 1))))
                     (if (or (< cb 0) (< ce cb) (> ce chars) (>= chars 1073741824)
                             (< start cb) (> start ce)
                             ;; As GNU, COUNT 0 rejects a bound after point.
                             (if (= times 0)
                                 (if (vw-is nil word) 0 (> limit start))
                               (if (= back 1) (> limit start) (< limit start)))) 0
                       (let* ((clip (if (< limit cb) cb (if (> limit ce) ce limit)))
                              (fold (nl_la_value env 4))
                              (folded (if (= fold (vw-nil)) (vw-nil) (vw-t)))
                              (both (= (ptr-read-u64 r 32) (vw-nil)))
                              (program (if (= (nl_la_bound env fold) 1)
                                           (nl_rx_table_program
                                            (if (= both 1) regexp
                                              (nl_rxbuf_low_regexp regexp folded buffer env))
                                            folded (nl_la_value env 44) env)
                                         (vw-nil)))
                              ;; Only a program for a custom case table asks
                              ;; whether an unibyte regexp has to be translated.
                              ;; The multibyte path already has its program;
                              ;; looking it up again cannot change the result.
                              (program (if (if (and (= both 1) (= folded (vw-t)))
                                               (if (or (= program 0) (vw-is nil program) (vw-is t program)) 0
                                                 (and (/= (logand (heap-read-u32 (ptr-read-u64 (vw-addr string program) 24) 8) 524288) 0)
                                                      (= (m5_unibyte_tag_p (nl_val_tag regexp)) 1)))
                                             0)
                                           (nl_rx_table_program
                                            (nl_rxbuf_both_regexp regexp folded buffer env)
                                            folded (nl_la_value env 44) env)
                                         program)))
                         (cond
                          ((= program 0) 2)
                          ((vw-is nil program) 0)
                          ((= times 0) (nl_rxbuf_empty r start env))
                          (t
                           (let* ((answer (if (= times 1)
                                              (nl_rxbuf_run program record start clip noerror back env)
                                            (nl_rxbuf_repeat program r start clip noerror back env times))))
                             (if (= answer 4) (nl_rx_search_failed regexp) answer)))))))))))))
    ;; Replace a capture with identical, unpropertized text on a plain buffer.
    ;; The range and the remaining registers must survive the normal change
    ;; adjustment. Move the gap and account for both halves of the replacement
    ;; in the modified tick (one modification covering twice the span length).
    (defun nl_rxreplace_registers_p (caps n lo hi)
      (let* ((i 1) (ok 1))
        (seq
         (while (and (= ok 1) (< i n))
           (let* ((span (ptr-read-u64 caps (+ (vw-off vectorlike 8) (* i 8)))))
             (seq
              (if (vw-is nil span) 0
                (if (vw-isnt fixnum span) (setq ok 0)
                  (let* ((start (nl_rxentry_span_start span)) (end (nl_rxentry_span_end span)))
                    (if (or (and (> start lo) (< start hi)) (and (> end lo) (< end hi)))
                        (setq ok 0) 0))))
              (setq i (+ i 1)))))
         ok)))
    (defun nl_rxreplace_write (record caps index)
      (let* ((r (vw-addr vectorlike record)) (n (nl_vector_length caps))
             (span (ptr-read-u64 caps (vw-off vectorlike 8)))
             (start (nl_rxentry_span_start span)) (end (nl_rxentry_span_end span))
             (from (- (vw-fixnum-sar start) 1)) (to (- (vw-fixnum-sar end) 1))
             (h (nl_gb_ok r)))
        (if (or (= h 0) (>= index n) (vw-isnt fixnum span)
                (/= (ptr-read-u64 caps (+ (vw-off vectorlike 8) (* index 8))) span)
                (< from 0) (>= from to) (> to (vw-fixnum-sar (ptr-read-u64 r 120)))
                (/= (ptr-read-u64 r 64) (vw-nil)) (/= (ptr-read-u64 r 72) (vw-nil))
                (/= (ptr-read-u64 r 40) (vw-t)) (vw-isnt fixnum (ptr-read-u64 r 96))
                (= (nl_rxreplace_registers_p caps n start end) 0)) (vw-nil)
          (seq (wf_dirty_escape)
               (if (= (vw-fixnum-sar (ptr-read-u64 r 112)) to) 0 (nl_gb_move r h to))
               (ptr-write-u64 r 96 (+ (ptr-read-u64 r 96) (nl_gb_modiff (* 2 (- to from)))))
               (nl_rxbuf_point r (vw-fixnum-sar end))
               (vw-t)))))
    (defun nl_rxreplace_normal_accessor_p (sym primitive)
      (if (and (vw-is symbol sym) (vw-is symbol primitive)
               (= (logand (ptr-read-u64 (vw-addr symbol sym) 0) 63) 4)
               (= (logand (ptr-read-u64 (vw-addr symbol primitive) 0) 63) 4))
          (let* ((function (ptr-read-u64 sym (vw-off symbol 24))))
            (if (= (nl_k23_name function) sym) 1
              (if (and (vw-is vectorlike function)
                       (= (logand (ptr-read-u64 (vw-addr vectorlike function) 0) 63) 20))
                  (= function (ptr-read-u64 primitive (vw-off symbol 24)))
                0)))
        0))
    (defun nl_rxreplace_cell (env sym)
      (if (if (vw-is symbol sym) (= (logand (ptr-read-u64 (vw-addr symbol sym) 0) 63) 4) 0)
          (nl_rxentry_value env sym)
        0))
    (defun nl_rxreplace_context_p (env ctx)
      (if (if (= (nl_la_vector_p ctx) 1) (= (nl_vector_length ctx) 11) 0)
          (let* ((i 1) (ok (= (nl_rxreplace_cell env (ptr-read-u64 ctx (vw-off vectorlike 8))) (vw-t))))
            (seq
             (while (and (= ok 1) (< i 7))
               (seq (setq ok (= (nl_rxreplace_cell env (ptr-read-u64 ctx (+ (vw-off vectorlike 8) (* i 8)))) (vw-nil)))
                    (setq i (+ i 1))))
             (and (= ok 1)
                  (= (nl_rxreplace_normal_accessor_p (ptr-read-u64 ctx (vw-off vectorlike 64)) (ptr-read-u64 ctx (vw-off vectorlike 80))) 1)
                  (= (nl_rxreplace_normal_accessor_p (ptr-read-u64 ctx (vw-off vectorlike 72)) (ptr-read-u64 ctx (vw-off vectorlike 88))) 1))))
        0))
    (defun nl_rxreplace_w (args env)
      (let* ((text (wf_arg_word args 0)))
        (if (or (= (nl_sym_direct_env_p env) 0)
                (= (m5_string_tag_p (nl_val_tag text)) 0)
                (/= (m5_strlen text) 2)) (vw-nil)
          (let* ((data (nl_bi_strptr text)) (byte (ptr-read-u8 data 1)))
            (if (or (/= (ptr-read-u8 data 0) 92)
                    (and (/= byte 38) (or (< byte 49) (> byte 57)))) (vw-nil)
              (seq (nl_la_symbols 0)
                   (let* ((buffer (nl_la_value env 3))
                          (record (nl_gb_record buffer))
                          (caps-sym (ptr-read-u64 (data-addr nl_smd_cache) 0))
                          (buf-sym (ptr-read-u64 (data-addr nl_smd_cache) 8)))
                     (if (or (= record 0) (= (nl_smd_plain_p caps-sym) 0)
                             (= (nl_smd_plain_p buf-sym) 0)
                             (/= (ptr-read-u64 buf-sym (vw-off symbol 16)) buffer)
                             (= (nl_rxreplace_context_p env (nl_la_value env 55)) 0)) (vw-nil)
                       (let* ((caps (ptr-read-u64 caps-sym (vw-off symbol 16)))
                              (r (vw-addr vectorlike record)))
                         (if (or (= (nl_la_vector_p caps) 0) (= (nl_vector_length caps) 0)
                                 (= (nl_ec_no_markers (ptr-read-u64 r 48)) 0) (/= (ptr-read-u64 r 56) (vw-nil))
                                 (/= (ptr-read-u64 r 80) (vw-nil))) (vw-nil)
                           (nl_rxreplace_write record caps (if (= byte 38) 0 (- byte 48)))))))))))))
    (defun nl_rxbuf_w (args env backward)
      (let* ((argc (m5_list_len args 0)) (regexp (wf_arg_word args 0))
             (bound (if (>= argc 2) (wf_arg_word args 1) (vw-nil)))
             (noerror (if (>= argc 3) (wf_arg_word args 2) (vw-nil)))
             (count (if (>= argc 4) (wf_arg_word args 3) (vw-nil)))
             (answer (nl_rxbuf_leaf regexp bound noerror count backward env)))
        (seq
         ;; Each propertization moves `syntax-propertize--done' or signals.
         (while (and (or (= answer 0) (= answer 2)) (= (nl_rx_propertize env) 1))
           (seq (setq answer (nl_rxbuf_leaf regexp bound noerror count backward env))
                (nl_rx_lisp_set 0)))
         (cond
          ((and (/= answer 0) (/= answer 2)) answer)
          ((= (nl_rx_overflowed 0) 1) 0)
          (t (let* ((known (nl_la_symbols 0))
                    (result (nl_la_delegate args env (if (= backward 1) 47 46))))
               (seq (if (/= result 0)
                        (seq (nl_rx_count (if (= answer 2) 1 0))
                             (if (= answer 2) (nl_rxbuf_prime regexp env) 0))
                      0)
                    result)))))))
    ;; `search-forward' and `-backward' (GNU search.c search_command).  A string
    ;; without regexp specials is what GNU's trivial regexp is, so the regexp
    ;; leaf answers it, conversions and case tables included.  Any other string
    ;; is compared byte for byte in the gap buffer; nothing quotes it.
    (defun nl_ls_plain_p (p n spaces)
      (let* ((i 0) (ok 1))
        (seq
         (while (if (= ok 1) (< i n) 0)
           (let* ((c (ptr-read-u8 p i)))
             (seq (if (or (= c 46) (= c 42) (= c 43) (= c 63) (= c 91) (= c 94)
                          (= c 36) (= c 92) (and (= c 32) (= spaces 1)))
                      (setq ok 0) 0)
                  (setq i (+ i 1)))))
         ok)))
    ;; The byte position of the N bytes at P which lie between LO and HI, the
    ;; first from LO, or with BACK 1 the last below HI; -1 when there is none.
    ;; FOLD 1 compares ASCII letters without case.
    (defun nl_ls_find (r d p n lo hi back fold)
      (let* ((gb (vw-fixnum-sar (ptr-read-u64 r 144)))
             (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807)
                      (vw-fixnum-sar (ptr-read-u64 r 152))))
             (b (if (= back 1) (- hi n) lo))
             ;; The byte to look for: the lead byte of a non-ASCII character is
             ;; common in its script, so take the last byte of such a string.
             (a (if (>= (ptr-read-u8 p 0) 128) (- n 1) 0))
             (c (ptr-read-u8 p a))
             (found -1) (go 1))
        (seq
         (while (if (= go 1)
                    (if (if (= fold 1) 0 (if (>= b lo) (<= (+ b n) hi) 0))
                        (let* ((q (if (= back 1) (nl_gb_rfindb d gb gapb (+ b a) (+ lo a) c)
                                    (nl_gb_ffindb d gb gapb (+ b a) (+ (- hi n) a) c))))
                          (if (< q 0) 0 (seq (setq b (- q a)) 1)))
                      (if (>= b lo) (<= (+ b n) hi) 0))
                  0)
           (let* ((k 0) (same 1))
             (seq
              (while (if (= same 1) (< k n) 0)
                (let* ((q (+ b k))
                       (x (ptr-read-u8 d (if (< q gb) q (+ q gapb))))
                       (y (ptr-read-u8 p k)))
                  (seq
                   (if (= x y) 0
                     (if (= fold 1)
                         (let* ((l (logior x 32)))
                           (if (if (= l (logior y 32)) (if (>= l 97) (<= l 122) 0) 0) 0
                             (setq same 0)))
                       (setq same 0)))
                   (setq k (+ k 1)))))
              (if (= same 1) (seq (setq found b) (setq go 0))
                (setq b (if (= back 1) (- b 1) (+ b 1)))))))
         found)))
    ;; 1 when the ASCII letters may be folded as ASCII: an ASCII letter is in P.
    (defun nl_ls_letters_p (p n)
      (let* ((i 0) (found 0))
        (seq
         (while (if (= found 0) (< i n) 0)
           (let* ((l (logior (ptr-read-u8 p i) 32)))
             (seq (if (if (>= l 97) (<= l 122) 0) (setq found 1) 0)
                  (setq i (+ i 1)))))
         found)))
    ;; 1 when every non-ASCII character of P is kana or an ideograph, which
    ;; have no case.
    (defun nl_ls_caseless_p (p n)
      (let* ((i 0) (ok 1))
        (seq
         (while (if (= ok 1) (< i n) 0)
           (let* ((x (ptr-read-u8 p i)))
             (if (< x 128) (setq i (+ i 1))
               (if (if (>= x 224) (if (< x 240) (<= (+ i 3) n) 0) 0)
                   (let* ((c (+ (shl (logand x 15) 12)
                                (+ (shl (logand (ptr-read-u8 p (+ i 1)) 63) 6)
                                   (logand (ptr-read-u8 p (+ i 2)) 63)))))
                     (if (if (>= c 12353) (<= c 12438) 0) (setq i (+ i 3))
                       (if (if (>= c 12449) (<= c 12538) 0) (setq i (+ i 3))
                         (if (if (>= c 19968) (<= c 40959) 0) (setq i (+ i 3))
                           (setq ok 0)))))
                 (setq ok 0)))))
         ok)))
    ;; The literal scan: the answer word, or 0 with nothing done when this
    ;; cannot say, or when the failed search has to be signalled.
    (defun nl_ls_scan (string bound noerror count backward env)
      (let* ((buffer (nl_la_value env 3)) (record (nl_gb_record buffer))
             (word (nl_rxbuf_bound_word bound))
             (p (nl_bi_strptr string)) (n (m5_strlen string))
             (caps (nl_la_value env 1)) (quiet (nl_la_value env 6))
             (fold-symbol (nl_la_value env 4)))
        (if (or (< n 1) (= record 0) (if (vw-is nil word) 0 (vw-isnt fixnum word))
                (= (nl_la_vector_p caps) 0) (= (nl_la_bound env quiet) 0)
                (= (nl_la_bound env fold-symbol) 0)) 0
          (let* ((r (vw-addr vectorlike record)) (pend (ptr-read-u64 r 104))
                 (start (if (= pend (vw-nil)) (vw-fixnum-sar (ptr-read-u64 r 112)) (- (vw-fixnum-sar pend) 1)))
                 (chars (vw-fixnum-sar (ptr-read-u64 r 120)))
                 (times (if (= count 3) 1 (vw-fixnum-sar count)))
                 (back (if (< times 0) (- 1 backward) backward))
                 (times (if (< times 0) (- 0 times) times))
                 (cb (nl_rxbuf_edge (ptr-read-u64 r 64) 0))
                 (ce (nl_rxbuf_edge (ptr-read-u64 r 72) chars))
                 (limit (if (vw-is nil word) (if (= back 1) cb ce) (- (vw-fixnum-sar word) 1)))
                 (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                 (ascii (nl_gb_ascii_p p 0 n))
                 (fold (if (= fold-symbol (vw-nil)) 0 (nl_ls_letters_p p n)))
                 (h (nl_gb_ok r)))
            (if (or (= h 0) (< cb 0) (< ce cb) (> ce chars) (< start cb) (> start ce)
                    (if (= times 0)
                        (if (vw-is nil word) 0 (> limit start))
                      (if (= back 1) (> limit start) (< limit start)))
                    ;; Beyond ASCII the bytes compare only without folding or
                    ;; when the characters have no case, in one representation.
                    (and (= ascii 0)
                         (or (= uni 1)
                             (= (m5_unibyte_tag_p (nl_val_tag string)) 1)
                             (if (= fold-symbol (vw-nil)) 0
                               (or (= (nl_ls_caseless_p p n) 0)
                                   (/= (nl_la_fold_ok env (nl_la_value env 3)) 1)))))
                    (and (= fold 1) (/= (nl_la_fold_ok env (nl_la_value env 3)) 1))) 0
              (if (= times 0) (nl_rxbuf_empty r start env)
                (let* ((d (ptr-read-u64 h 24))
                       (clip (if (< limit cb) cb (if (> limit ce) ce limit)))
                       (from (nl_gb_c2b r d start)) (edge (nl_gb_c2b r d clip))
                       (at from) (hit -1) (left times) (length 0) (i 0))
                  (seq
                   (while (> left 0)
                     (let* ((b (nl_ls_find r d p n (if (= back 1) edge at)
                                           (if (= back 1) at edge) back fold)))
                       (if (< b 0) (setq left (- 0 1))
                         (seq (setq hit b)
                              (setq at (if (= back 1) b (+ b n)))
                              (setq left (- left 1))))))
                   (while (< i n)
                     (seq (if (= (logand (ptr-read-u8 p i) 192) 128) 0 (setq length (+ length 1)))
                          (setq i (+ i 1))))
                   (if (= uni 1) (setq length n) 0)
                   ;; As in GNU the match data keeps the last success.
                   (let* ((s (if (< hit 0) -1 (nl_gb_b2c r d hit)))
                          (e (+ s length))
                          (published
                           (if (if (< hit 0) 1 (/= quiet (vw-nil))) (vw-t)
                             (nl_la_publish env (+ (* s 2147483648) e) 1 chars caps buffer))))
                     (if (= published 0) 0
                       (if (= left 0)
                           (nl_rxbuf_point r (+ 1 (if (= back 1) s e)))
                         (cond ((= noerror (vw-nil)) (nl_rx_search_failed string))
                               ((= noerror (vw-t)) (vw-nil))
                               (t (seq (nl_rxbuf_point r (+ clip 1)) (vw-nil)))))))))))))))
    ;; 1 for a multibyte STRING with a non-ASCII character in a unibyte
    ;; buffer: GNU searches for its low bytes, the regexp leaf does not.
    (defun nl_ls_foreign_p (string env)
      (if (= (m5_unibyte_tag_p (nl_val_tag string)) 1) 0
        (if (= (nl_gb_ascii_p (nl_bi_strptr string) 0 (m5_strlen string)) 1) 0
          (let* ((record (nl_gb_record (nl_la_value env 3))))
            (if (= record 0) 0 (if (= (ptr-read-u64 (vw-addr vectorlike record) 32) (vw-nil)) 0 1))))))
    ;; 1 when the COUNT word asks for more than one occurrence.  A failure
    ;; after some were found leaves match data that only `nl_ls_scan' and the
    ;; Lisp reference get right; the regexp leaf keeps the last one found.
    (defun nl_ls_repeats_p (count)
      (if (= count 3) 0
        (let* ((n (vw-fixnum-sar count))) (if (> n 1) 1 (if (< n -1) 1 0)))))
    ;; The `search-forward' and `-backward' entries (BACKWARD 1).
    (defun nl_ls_leaf (string bound noerror count backward env)
      (if (or (= (m5_string_tag_p (nl_val_tag string)) 0)
              (= (nl_sym_direct_env_p env) 0)
              (if (vw-is nil count) 0 (vw-isnt fixnum count))) 0
        (seq
         (nl_la_symbols 0)
         (if (or (/= (nl_la_value env 34) (vw-nil)) (/= (nl_la_value env 8) (vw-t))) 0
           (let* ((spaces (nl_rx_spaces env string)))
             (if (= (nl_ls_foreign_p string env) 1) 0
               (let* ((special (if (= (nl_ls_plain_p (nl_bi_strptr string) (m5_strlen string)
                                                    (if (= spaces (vw-nil)) 0 1))
                                     1)
                                  (nl_ls_repeats_p count)
                                1))
                      ;; The scan is faster beyond ASCII, where the leaf runs a
                      ;; general program.
                      (answer (if (if (= special 1) 1
                                    (= (nl_gb_ascii_p (nl_bi_strptr string) 0 (m5_strlen string)) 0))
                                  (nl_ls_scan string bound noerror count backward env)
                                0)))
                 (if (if (= special 0) (= answer 0) 0)
                     (nl_rxbuf_leaf string bound noerror count backward env)
                   answer))))))))
    (defun nl_ls_delegate (args env backward)
      (let* ((buf (alloc-bytes 40 8))
             (at (+ (data-addr nl_smd_cache) 712)))
        (seq
         (ptr-write-u64 at 0 (+ (ptr-read-u64 at 0) 1))
         (ptr-write-u64 (+ buf 0) 0 3255381746650998126)
         (if (= backward 1)
             (seq (ptr-write-u64 (+ buf 8) 0 7074425365998953843)
                  (ptr-write-u64 (+ buf 16) 0 3270864992318743393)
                  (ptr-write-u64 (+ buf 24) 0 7164775599194924402)
                  (ptr-write-u64 (+ buf 32) 0 101)
                  (nl_buf_delegate args env buf 33))
           (seq (ptr-write-u64 (+ buf 8) 0 7362655742150665587)
                (ptr-write-u64 (+ buf 16) 0 8227342536700031599)
                (ptr-write-u64 (+ buf 24) 0 7305804402515076709)
                (nl_buf_delegate args env buf 32))))))
    (defun nl_ls_w (args env backward)
      (let* ((argc (m5_list_len args 0)))
        (if (or (< argc 1) (> argc 4)) (nl_ls_delegate args env backward)
          (let* ((string (wf_arg_word args 0))
                 (answer (nl_ls_leaf string
                                     (if (>= argc 2) (wf_arg_word args 1) (vw-nil))
                                     (if (>= argc 3) (wf_arg_word args 2) (vw-nil))
                                     (if (>= argc 4) (wf_arg_word args 3) (vw-nil))
                                     backward env)))
            (cond
             ((and (/= answer 0) (/= answer 2)) answer)
             ((= (nl_rx_overflowed 0) 1) 0)
             (t (let* ((result (nl_ls_delegate args env backward)))
                  ;; The regexp leaf answered 2: its program is still missing.
                  (seq (if (if (/= result 0) (= answer 2) 0) (nl_rxbuf_prime string env) 0)
                       result))))))))
    ;; bufnative: the buffer read path as leaf WORD bodies (native-surface clause 1: tagged
    ;; object access, a record's slots).  GNU buffer.h/editfns.c: PT is the buffer's point,
    ;; BEGV/ZV its narrowing, Z its size; here the `nelisp-buffer' record keeps the pending
    ;; point (slot 11, nil = the gap position BLEN+1), BLEN (12), the text length LEN (13)
    ;; and the narrowing bounds (6, 7), all fixnum words or nil.  Slot K of the record is the
    ;; word at payload + 16 + 8K (Lisp `aref' index K+1).  Ids: 40 point, 41 point-min,
    ;; 42 point-max, 43 goto-char, 45 buffer-size, 46 bobp, 47 eobp, 48 narrow-to-region,
    ;; 49 widen.  The Lisp references
    ;; are the prelude's nelisp--NAME-reference defuns.  Every body answers 0 with RESW
    ;; written or -3 with nothing written (not a buffer, an argument shape the Lisp owns).
    ;; `nl_symview_object' with the entry validated first: a symbol whose cell vector slot was
    ;; not yet written by a Lisp access (a defun compiled before the first buffer call) can
    ;; answer a small even word, which that function then dereferences.  An object word is a
    ;; tag-6 heap address, so anything else is no object (the Lisp reference route runs and
    ;; makes the cell).
    (defun nl_buf_symobj (view)
      (let* ((mp (nl_symcells_mirror)))
        (if (= mp 0) 0
          (let* ((e (nl_symcell_entry mp view)))
            (if (<= e 4096) 0
              (if (vw-isnt symbol e) 0
                (if (= (heap-read-u64 (vw-addr symbol e) 8) (vw-nil)) 0
                  (let* ((u (heap-read-u64 268436336 0)))
                    (if (= u 0) e
                      (if (= (heap-read-u64 view 16) (heap-read-u64 u 16)) 0 e))))))))))
;; The symbol OBJECT of `nelisp--current-buffer', kept with the compaction epoch it was read at in
    ;; the two words of the BSS block `nl_buf_cache' (zero-fresh on every start, never in the cold
    ;; image: the low-address control page is restored from the image and holds other tables, which
    ;; is what made the first version read a stale 16 there): `nl_gc_compact' bumps
    ;; `nl_mxcache_epoch' before it moves objects, so a stale object is never used.  Cache the
    ;; symbol, never the buffer: a let-binding changes the value cell, not the symbol.  The name
    ;; view needed to find the object is a temporary of this slow path.
    (defun nl_buf_refetch (env)
      (let* ((buf (alloc-bytes 24 1)) (view (alloc-bytes (vw-slot) 8)))
        (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126)
             (ptr-write-u64 (+ buf 8) 0 3275364210996049251)
             (ptr-write-u64 (+ buf 16) 0 125779835254114)
             (nl_alloc_symbol buf 22 view)
             (let* ((obj (nl_buf_symobj view)))
               (if (= obj 0) 0
                 (seq (ptr-write-u64 (data-addr nl_buf_cache) 0 obj)
                      (ptr-write-u64 (data-addr nl_buf_cache) 16 0)
                      (ptr-write-u64 (data-addr nl_buf_cache) 8 (heap-read-u64 (data-addr nl_mxcache_epoch) 0))
                      obj))))))
    
    ;; The value of `nelisp--current-buffer' when it is a record of at least the 16 slots of
    ;; `nelisp-buffer' (GNU current_buffer), else 0.  The symbol object's value cell is read
    ;; as `nl_gv_fast' reads it (GNU find_symbol_value on a PLAINVAL: kind 4, redirect 0, no
    ;; worker, no root pin); a let-binding of the variable is a shallow binding, so the cell
    ;; is the current value.  A value that is a record cannot be the unbound marker.
    (defun nl_buf_current (env)
      (let* ((obj (heap-read-u64 (data-addr nl_buf_cache) 0))
             (sym (if (= obj 0) (nl_buf_refetch env)
                    (if (= (heap-read-u64 (data-addr nl_buf_cache) 8) (heap-read-u64 (data-addr nl_mxcache_epoch) 0)) obj
                      (nl_buf_refetch env)))))
        (if (= sym 0) 0
          (if (/= (logand (ptr-read-u64 (vw-addr symbol sym) 0) 831) 4) 0
            (if (/= (ptr-read-u64 env 168) 0) 0
              (if (/= (ptr-read-u64 (data-addr nl_thread_registry) 0) 0) 0
                (if (= (ptr-read-u64 (data-addr nl_root_pin_control) 48) 2) 0
                  (let* ((g (ptr-read-u64 (vw-addr symbol sym) 16)))
                    (if (vw-is vectorlike-only g)
                        (if (> g 4096)
                            (if (= (logand (ptr-read-u64 (vw-addr vectorlike-only g) 0) 63) 12)
                                (if (>= (nl_record_length g) 20) g 0)
                              0)
                          0)
                      0)))))))))
    (defun nl_buf_opcode_owner_symbol ()
      ;; The current-buffer read has already checked the cache's epoch.
      (let* ((cache (data-addr nl_buf_cache))
             (obj (ptr-read-u64 cache 16)))
        (if (/= obj 0) obj
          (let* ((name (alloc-bytes 32 1)) (view (alloc-bytes (vw-slot) 8)))
            (seq
             ;; nelisp--bytecode-buffer-owners
             (ptr-write-u64 name 0 3255381746650998126)
             (ptr-write-u64 name 8 7306086968196364642)
             (ptr-write-u64 name 16 3274791369531810349)
             (ptr-write-u64 name 24 126935165204335)
             (nl_alloc_symbol name 30 view)
             (setq obj (nl_buf_symobj view))
             (ptr-write-u64 cache 16 obj)
             obj)))))
    (defun nl_buf_opcode_owned (owners index)
      (let* ((entry (nl_vector_slot_word owners index))
             (expected (nl_vector_slot_word owners (+ index 1))))
        (if (= (nl_val_tag entry) 4)
            (if (vw-is vectorlike entry)
                (= (ptr-read-u64 entry (vw-off symbol 24)) expected) 0)
          (if (= (nl_val_tag entry) 12)
              (= (nl_record_slot_word entry 1) expected) 0))))
    (defun nl_buf_opcode_plain_p (sym)
      (and (vw-is symbol sym)
           (= (logand (ptr-read-u64 sym (vw-off symbol 0)) 36671) 4)))
    (defun nl_buf_opcode_plain_value (sym buffer)
      (and (= (nl_buf_opcode_plain_p sym) 1)
           (= (ptr-read-u64 sym (vw-off symbol 16)) buffer)))
    (defun nl_buf_opcode_owners (env)
      (let* ((cache (data-addr nl_buf_cache))
             (owner (ptr-read-u64 cache 16))
             (value
              (if (and (/= owner 0)
                       (= (ptr-read-u64 cache 8)
                          (ptr-read-u64 (data-addr nl_mxcache_epoch) 0)))
                  (nl_gv_fast env owner) 0)))
        (if (and (/= value 0) (= (nl_val_tag value) 8) (= (nl_vector_length value) 16))
            value 0)))
    (defun nl_buf_opcode_select (env owners slot current)
      (let* ((next (ptr-read-u64 slot 0))
             (primary (nl_vector_slot_word owners 4))
             (ambient (nl_vector_slot_word owners 5)))
        ;; Same plain-write restrictions as Bvarset. Repeated selections
        ;; must still notify watchers on any non-plain tracker.
        (if (and (= (nl_buf_opcode_owned owners 2) 1)
                 (= (nl_buf_opcode_plain_p primary) 1)
                 (= (nl_buf_opcode_plain_p ambient) 1))
            (if (and (= next current) (= (ptr-read-u64 ambient (vw-off symbol 16)) next))
                0
              (if (and (vw-is vectorlike next) (= (nl_val_tag next) 12)
                       (>= (nl_record_length next) 20))
                  (let* ((registry (nl_gv_fast env (nl_vector_slot_word owners 11)))
                         (name (ptr-read-u64 next (vw-off vectorlike 16))))
                    (if (and (vw-is string name)
                             (= (nl_directcall_hash_get_leaf_w name registry (vw-nil)) next))
                        (seq (wf_dirty_escape)
                             (ptr-write-u64 primary (vw-off symbol 16) next)
                             (ptr-write-u64 ambient (vw-off symbol 16) next) 0)
                      1))
                1))
          1)))
    ;; save-excursion without Lisp.  The marker is an ordinary nelisp-marker
    ;; record in the buffer's weak marker table, so every edit path moves it.
    ;; 0 with nothing changed when declined.
    (defun nl_exc_save (env owners)
      (let* ((cur (nl_buf_current env))
             (b (if (= cur 0) 0 (nl_gb_record cur))))
        (if (= b 0) 0
          (let* ((r (vw-addr vectorlike b)))
            (if (= (nl_gb_ok r) 0) 0
              (let* ((table (ptr-read-u64 r 48)) (pend (ptr-read-u64 r 104))
                     (pos (if (vw-is nil pend) (vw-fixnum-shl (+ (vw-fixnum-sar (ptr-read-u64 r 112)) 1))
                            (if (vw-is fixnum pend) pend 0))))
                (if (if (= table (vw-nil)) 1 (= pos 0)) 0
                  ;; The table is weak: the marker sits in a root slot while the
                  ;; insertion may collect.
                  (let* ((mark (nl_root_mark env))
                         (roots (nl_root_frame env 1)))
                    (if (= roots 0) 0
                      (let* ((type (ptr-read-u64 (vw-addr vectorlike (nl_vector_slot_word owners 12)) 8))
                             (box (alloc-bytes (vw-slot) 8)))
                        (seq
                         (ptr-write-u64 box 0 524)
                         (ptr-write-u64 box 8 type)
                         (ptr-write-u64 box 16 cur)
                         (ptr-write-u64 box 24 pos)
                         (ptr-write-u64 roots 0 (vw-ref vectorlike box))
                         (ptr-write-u64 (data-addr nl_gc_policy) 40
                                        (+ (heap-read-u64 (data-addr nl_gc_policy) 40) 32))
                         (extern-call nl_ht_put_public_w (vw-ref vectorlike box) (vw-t) table)
                         (nl_root_release env mark)
                         (vw-ref vectorlike box))))))))))))
    ;; The byte op's pair recycles one idle marker.  Only the byte code holds
    ;; the markers it saves, so a restored one can serve the next save: it
    ;; stays in the weak table with buffer nil and position 0, before every
    ;; position, so no edit moves it.  `nl_ed_words': +8 the idle marker, +16
    ;; its table, +32 the innermost saved marker, +40 the tick at its save.  A
    ;; collection clears all four.  A marker whose buffer changed meanwhile is
    ;; unlinked: undo records may name it.
    (defun nl_exc_save_byte (env owners)
      (let* ((words (data-addr nl_ed_words))
             (idle (heap-read-u64 words 8))
             (m (if (= idle 0) 0 (nl_exc_reuse env idle (heap-read-u64 words 16))))
             (marker (if (= m 0) (nl_exc_save env owners) m)))
        (if (= marker 0) 0
          (let* ((b (nl_gb_record (ptr-read-u64 (vw-addr vectorlike marker) 16))))
            (seq
             (if (= b 0) 0
               (seq (ptr-write-u64 (data-addr nl_ed_words) 32 marker)
                    (ptr-write-u64 (data-addr nl_ed_words) 40 (ptr-read-u64 (vw-addr vectorlike b) 96))))
             marker)))))
    ;; MARKER, idle in TABLE, saved anew; 0 when TABLE is not the current buffer's.
    (defun nl_exc_reuse (env marker table)
      (let* ((cur (nl_buf_current env))
             (b (if (= cur 0) 0 (nl_gb_record cur))))
        (if (= b 0) 0
          (let* ((r (vw-addr vectorlike b)))
            (if (= (nl_gb_ok r) 0) 0
              (if (/= (ptr-read-u64 r 48) table) 0
                (let* ((m (vw-addr vectorlike marker))
                       (pend (ptr-read-u64 r 104))
                       (pos (if (vw-is nil pend) (vw-fixnum-shl (+ (vw-fixnum-sar (ptr-read-u64 r 112)) 1))
                              (if (vw-is fixnum pend) pend 0))))
                  (if (= pos 0) 0
                    (seq
                     (wf_dirty_escape)
                     (ptr-write-u64 m 16 cur)
                     (ptr-write-u64 m 24 pos)
                     (ptr-write-u64 (data-addr nl_ed_words) 8 0)
                     marker)))))))))
    ;; 1 when MARKER, leaving TABLE of record R, becomes the idle one.
    (defun nl_exc_recycle (r table marker)
      (let* ((words (data-addr nl_ed_words)))
        (if (/= (heap-read-u64 words 32) marker) 0
          (seq
           (ptr-write-u64 words 32 0)
           (if (/= (heap-read-u64 words 40) (ptr-read-u64 r 96)) 0
             (if (/= (heap-read-u64 words 8) 0) 0
               (seq (ptr-write-u64 words 8 marker)
                    (ptr-write-u64 words 16 table)
                    1)))))))
    ;; 1 when TABLE holds no marker that an edit would have to move.
    (defun nl_ec_no_markers (table)
      (if (= table (vw-nil)) 1
        (if (/= (heap-read-u64 (data-addr nl_ed_words) 16) table) 0
          (if (= (heap-read-u64 (data-addr nl_ed_words) 8) 0) 0
            (let* ((meta (nl_ht_raw_meta table)))
              (if (= meta 0) 0
                (= (nl_vector_slot_word meta 1) (vw-fixnum-literal 1))))))))
    ;; Restore and unlink MARKER: 7 done, 0 declined with nothing changed.
    (defun nl_exc_restore (env owners marker)
      (if (vw-isnt vectorlike marker) 0
        (if (/= (ptr-read-u64 (vw-addr vectorlike marker) 0) 524)
            (if (/= (logand (ptr-read-u64 (vw-addr vectorlike marker) 0) 63) 12) 0
              (if (/= (nl_record_length marker) 2) 0
                (nl_exc_restore_1 env owners (vw-addr vectorlike marker) marker)))
          (nl_exc_restore_1 env owners (vw-addr vectorlike marker) marker))))
    (defun nl_exc_restore_1 (env owners m marker)
      (let* ((buf (ptr-read-u64 m 16)))
        (if (= buf (vw-nil)) (vw-t)
          (let* ((b (nl_gb_record buf))
                 (cur (nl_buf_current env)))
            (if (if (= b 0) 1 (= cur 0)) 0
              (let* ((r (vw-addr vectorlike b)) (table (ptr-read-u64 r 48)))
                (if (if (= table (vw-nil)) 1 (= (nl_gb_ok r) 0)) 0
                  (if (/= (nl_buf_opcode_select env owners (+ m 16) cur) 0) 0
                    (let* ((pos (vw-fixnum-sar (ptr-read-u64 m 24))))
                      (seq
                       (if (= (nl_exc_recycle r table marker) 1)
                           (ptr-write-u64 m 24 1)
                         (extern-call nl_ht_rem_key marker table))
                       (wf_dirty_escape)
                       (ptr-write-u64 m 16 (vw-nil))
                       (nl_exc_goto r pos)
                       (vw-t)))))))))))
    (defun nl_exc_goto (r pos)
      (let* ((blen (vw-fixnum-sar (ptr-read-u64 r 112))) (len (vw-fixnum-sar (ptr-read-u64 r 120)))
             (pend (ptr-read-u64 r 104)) (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
             (pt (if (= pend (vw-nil)) (+ blen 1) (vw-fixnum-sar pend)))
             (lo (if (= ns (vw-nil)) 1 (vw-fixnum-sar ns)))
             (hi (if (= ne (vw-nil)) (+ len 1) (vw-fixnum-sar ne)))
             (p (if (< pos lo) lo (if (> pos hi) hi pos))))
        (if (= p pt) 0 (nl_gm_goto r p))))
    ;; save-current-buffer exit: 0 when BUFFER is selected again, 1 declined.
    (defun nl_exc_select (env owners buffer)
      (let* ((cur (nl_buf_current env)))
        (if (if (= cur 0) 1 (if (vw-isnt vectorlike buffer) 1 (/= (nl_val_tag buffer) 12))) 1
          (let* ((slot (alloc-bytes 8 8)))
            (seq (ptr-write-u64 slot 0 buffer)
                 (nl_buf_opcode_select env owners slot cur))))))
    ;; (nelisp--gb-excursion ARG): ARG nil saves and returns a marker; a marker
    ;; restores it and a buffer selects it, returning t.  nil when declined.
    (defun nl_exc_prim_w (args env)
      (if (/= (m5_list_len args 0) 1) (vw-nil)
        (let* ((x (wf_arg_word args 0))
               (cur (nl_buf_current env))
               (owners (if (= cur 0) 0
                         (seq (nl_buf_opcode_owner_symbol) (nl_buf_opcode_owners env)))))
          (if (= owners 0) (vw-nil)
            (if (vw-is nil x)
                (let* ((m (nl_exc_save env owners))) (if (= m 0) (vw-nil) m))
              (if (vw-isnt vectorlike x) (vw-nil)
                (if (/= (nl_val_tag x) 12) (vw-nil)
                  (if (= (nl_record_length x) 2)
                      (if (= (nl_exc_restore env owners x) 7) (vw-t) (vw-nil))
                    (if (= (nl_exc_select env owners x) 0) (vw-t) (vw-nil))))))))))
    (defun nl_hk_name_run (_pad)
      ;; `nelisp--run-hooks-lisp'
      (let* ((name (alloc-bytes 24 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 7741528777702667634) (ptr-write-u64 name 16 123640992247155)
             (nl_smd_word name 22))))
    (defun nl_hk_name_args (_pad)
      ;; `nelisp--run-hook-with-args-lisp'
      (let* ((name (alloc-bytes 32 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 7741528777702667634) (ptr-write-u64 name 16 8241918719717635885) (ptr-write-u64 name 24 31652094015271783)
             (nl_smd_word name 31))))
    (defun nl_hk_name_succ (_pad)
      ;; `nelisp--run-hook-until-success-lisp'
      (let* ((name (alloc-bytes 40 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 7741528777702667634) (ptr-write-u64 name 16 8299408888494454061) (ptr-write-u64 name 24 7795013469507642229) (ptr-write-u64 name 32 7369577)
             (nl_smd_word name 35))))
    (defun nl_hk_name_fail (_pad)
      ;; `nelisp--run-hook-until-failure-lisp'
      (let* ((name (alloc-bytes 40 1)))
        (seq (ptr-write-u64 name 0 3255381746650998126) (ptr-write-u64 name 8 7741528777702667634) (ptr-write-u64 name 16 7362660166001390893) (ptr-write-u64 name 24 7794998072318912865) (ptr-write-u64 name 32 7369577)
             (nl_smd_word name 35))))
    ;; run-hooks and run-hook-with-args*, eval.c run_hook_with_args.  Only the
    ;; hook functions themselves leave the leaf.  MODE 0 runs all, 1 stops at
    ;; the first non-nil value, 2 at the first nil one.  ROOTS: value cursor 0,
    ;; default cursor 8, arguments 16, hook 24, result 32.
    (defun nl_hk_value (env sym)
      (let* ((v (nl_gv_fast env sym))
             (w (if (= v -1) (nl_sym_find_value_general_w env sym) v)))
        (if (if (= w 0) 1 (= w 2)) (vw-nil) w)))
    ;; (nelisp--keymap-modes-off-p ALIST): t when ALIST is a proper list whose
    ;; entries (VAR . MAP) all have a symbol VAR that is unbound or nil, so
    ;; keymap.c current_minor_maps would take no map from it.  nil declines to
    ;; the Lisp walker, which also handles every other shape.
    (defun nl_km_off (env alist)
      (let* ((cur alist) (n 0) (off 1))
        (seq (while (if (= off 1) (= (nl_val_tag cur) 7) 0)
               (let* ((entry (nl_cons_car_word cur)))
                 (seq (if (= (nl_val_tag entry) 7)
                          (let* ((var (nl_cons_car_word entry)))
                            (if (= (nl_val_tag var) 4)
                                (if (= (nl_hk_value env var) (vw-nil)) 0 (setq off 0))
                              (setq off 0)))
                        0)
                      (setq cur (nl_cons_cdr_word cur))
                      (setq n (+ n 1))
                      (if (> n 1000) (setq off 0) 0))))
             (if (if (= off 1) (= cur (vw-nil)) 0) (vw-t) (vw-nil)))))
    (defun nl_km_off_prim_w (args env)
      (if (= (m5_list_len args 0) 1) (nl_km_off env (wf_arg_word args 0)) (vw-nil)))
    ;; 1 when the cons value V is itself a function.
    (defun nl_hk_lambda_p (owners v)
      (let* ((head (nl_cons_car_word v)))
        (if (= head (nl_vector_slot_word owners 13)) 1
          (= head (nl_vector_slot_word owners 14)))))
    (defun nl_hk_listp (owners v)
      (if (= (wf_bytecode_w_consp v) 1) (= (nl_hk_lambda_p owners v) 0) 0))
    ;; 0 signalled, 1 go on, 2 stop.
    (defun nl_hk_call (env roots fn mode)
      (let* ((r (nl_apply_function_w fn (ptr-read-u64 roots 16) env 0)))
        (if (= r (vw-exit)) 0
          (if (= mode 1) (if (= r (vw-nil)) 1 (seq (ptr-write-u64 roots 32 r) 2))
            (if (= mode 2) (if (= r (vw-nil)) (seq (ptr-write-u64 roots 32 (vw-nil)) 2) 1)
              1)))))
    (defun nl_hk_global (env roots owners mode)
      (let* ((v (nl_apply_function_w (nl_vector_slot_word owners 15)
                                     (wf_bytecode_w_cons2 (ptr-read-u64 roots 24) (vw-nil)) env 0))
             (rc 1))
        (if (= v (vw-exit)) 0
          (if (= v (vw-nil)) 1
            (seq
             (ptr-write-u64 roots 8 v)
             (if (= (nl_hk_listp owners v) 0) (nl_hk_call env roots v mode)
               (seq
                (while (if (= rc 1) (= (wf_bytecode_w_consp (ptr-read-u64 roots 8)) 1) 0)
                  (let* ((cur (ptr-read-u64 roots 8))
                         (fn (nl_cons_car_word cur)))
                    (seq (if (= fn (vw-t)) 0 (setq rc (nl_hk_call env roots fn mode)))
                         (ptr-write-u64 roots 8 (nl_cons_cdr_word cur)))))
                rc)))))))
    ;; 1 done, 0 signalled.
    (defun nl_hk_run (env roots owners sym mode)
      (let* ((v (nl_hk_value env sym))
             (rc 1))
        (if (= v (vw-nil)) 1
          (seq
           (ptr-write-u64 roots 0 v)
           (ptr-write-u64 roots 24 sym)
           (if (= (nl_hk_listp owners v) 0)
               (setq rc (nl_hk_call env roots v mode))
             (while (if (= rc 1) (= (wf_bytecode_w_consp (ptr-read-u64 roots 0)) 1) 0)
               (let* ((cur (ptr-read-u64 roots 0))
                      (fn (nl_cons_car_word cur)))
                 (seq (setq rc (if (= fn (vw-t))
                                   (nl_hk_global env roots owners mode)
                                 (nl_hk_call env roots fn mode)))
                      (ptr-write-u64 roots 0 (nl_cons_cdr_word (ptr-read-u64 roots 0)))))))
           (if (= rc 0) 0 1)))))
    ;; 1 when every element of the list is a symbol the leaf reads itself.
    ;; A boxed float, bignum or string is not a symbol, and a keyword's value
    ;; is itself: both take the Lisp path, which signals as GNU does.
    (defun nl_hk_symbol_p (s)
      (if (vw-isnt symbol s) 0
        (let* ((kind (logand (heap-read-u64 (vw-addr symbol s) 0) 63)))
          (if (if (= kind 4) 1 (= kind 16))
              (= (nl_sym_object_keyword_p s) 0)
            0))))
    (defun nl_hk_symbols_p (list)
      (let* ((ok 1))
        (seq (while (if (= ok 1) (= (wf_bytecode_w_consp list) 1) 0)
               (let* ((s (nl_cons_car_word list)))
                 (seq (if (= s (vw-nil)) 0 (if (= (nl_hk_symbol_p s) 1) 0 (setq ok 0)))
                      (setq list (nl_cons_cdr_word list)))))
             ok)))
    (defun nl_hk_owners (env)
      (if (= (nl_buf_current env) 0) 0
        (seq (nl_buf_opcode_owner_symbol) (nl_buf_opcode_owners env))))
    ;; 1 when every element of the list is nil or a symbol whose value is nil.
    (defun nl_hk_nil_p (env list)
      (let* ((ok 1))
        (seq (while (if (= ok 1) (= (wf_bytecode_w_consp list) 1) 0)
               (let* ((s (nl_cons_car_word list)))
                 (seq (if (= s (vw-nil)) 0
                        (if (= (nl_hk_symbol_p s) 0) (setq ok 0)
                          (if (= (nl_hk_value env s) (vw-nil)) 0 (setq ok 0))))
                      (setq list (nl_cons_cdr_word list)))))
             ok)))
    (defun nl_hk_hooks_w (args env)
      (if (= (nl_hk_nil_p env args) 1) (vw-nil) (nl_hk_hooks_run args env)))
    (defun nl_hk_hooks_run (args env)
      (let* ((owners (if (= (nl_hk_symbols_p args) 1) (nl_hk_owners env) 0))
             (mark (if (= owners 0) 0 (nl_root_mark env)))
             (roots (if (= owners 0) 0 (nl_root_frame env 6))))
        (if (= roots 0) (nl_apply_function_w (nl_hk_name_run 0) args env 0)
          (let* ((rc 1))
            (seq
             (ptr-write-u64 roots 16 (vw-nil))
             (ptr-write-u64 roots 40 args)
             (while (if (= rc 1) (= (wf_bytecode_w_consp (ptr-read-u64 roots 40)) 1) 0)
               (let* ((s (nl_cons_car_word (ptr-read-u64 roots 40))))
                 (seq (if (= s (vw-nil)) 0 (setq rc (nl_hk_run env roots owners s 0)))
                      (ptr-write-u64 roots 40 (nl_cons_cdr_word (ptr-read-u64 roots 40))))))
             (nl_root_release env mark)
             (if (= rc 0) 0 (vw-nil)))))))
    (defun nl_hk_args_w (args env mode)
      (let* ((sym (if (= (wf_bytecode_w_consp args) 1) (nl_cons_car_word args) 0)))
        (if (if (= (nl_hk_symbol_p sym) 1) (= (nl_hk_value env sym) (vw-nil)) 0)
            (if (= mode 2) (vw-t) (vw-nil))
          (nl_hk_args_run args env mode sym))))
    (defun nl_hk_args_run (args env mode sym)
      (let* ((owners (if (= (nl_hk_symbol_p sym) 1) (nl_hk_owners env) 0))
             (mark (if (= owners 0) 0 (nl_root_mark env)))
             (roots (if (= owners 0) 0 (nl_root_frame env 6))))
        (if (= roots 0)
            (nl_apply_function_w (if (= mode 0) (nl_hk_name_args 0)
                                   (if (= mode 1) (nl_hk_name_succ 0) (nl_hk_name_fail 0)))
                                 args env 0)
          (seq
           (ptr-write-u64 roots 16 (nl_cons_cdr_word args))
           (ptr-write-u64 roots 32 (if (= mode 2) (vw-t) (vw-nil)))
           (let* ((rc (nl_hk_run env roots owners sym mode))
                  (result (ptr-read-u64 roots 32)))
             (seq (nl_root_release env mark)
                  (if (= rc 0) 0 result)))))))
    (defun nl_hk_with_args_w (args env) (nl_hk_args_w args env 0))
    (defun nl_hk_success_w (args env) (nl_hk_args_w args env 1))
    (defun nl_hk_failure_w (args env) (nl_hk_args_w args env 2))
    (defun nl_buf_opcode_select_or_current (env slot setp)
      (let* ((buffer (nl_buf_current env))
             (owner (ptr-read-u64 (data-addr nl_buf_cache) 16)))
        (if (= buffer 0) 1
          ;; Leave the first operation to the ordinary path after refilling
          ;; the cache. The current-buffer word is not kept across allocation.
          (if (= owner 0) (seq (nl_buf_opcode_owner_symbol) 1)
          (let* ((owners (nl_buf_opcode_owners env)))
            (if (/= owners 0)
                (if (= setp 0)
                    (if (= (nl_buf_opcode_owned owners 0) 1)
                        (seq (ptr-write-u64 slot 0 buffer) 0)
                      1)
                  (nl_buf_opcode_select env owners slot buffer))
              1))))))
    ;; Bforward_char's in-range path. Point is a character position;
    ;; the gap and cached character/byte pair are independent of it.
    ;; Decline before changing point when Lisp must signal an error.
    (defun nl_buf_forward_char (stk sp resw b)
      (let* ((a (heap-read-u64 stk (* (- sp 1) 8))))
        (if (if (vw-is nil a) 0 (vw-isnt fixnum a)) -3
          (let* ((r (vw-addr vectorlike-only b))
                 (gap (ptr-read-u64 r 112)) (pend (ptr-read-u64 r 104))
                 (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
                 (lo (if (= ns (vw-nil)) (vw-fixnum-literal 1) ns))
                 (hi (if (= ne (vw-nil)) (+ (ptr-read-u64 r 120) (vw-fixnum-delta 1)) ne))
                 (pt (if (= pend (vw-nil)) (+ gap (vw-fixnum-delta 1)) pend)))
            (if (or (vw-isnt fixnum gap) (vw-isnt fixnum lo)
                    (vw-isnt fixnum hi) (vw-isnt fixnum pt))
                -3
              (let* ((target (+ (vw-fixnum-sar pt) (if (vw-is nil a) 1 (vw-fixnum-sar a)))))
                (if (if (< target (vw-fixnum-sar lo)) 1 (> target (vw-fixnum-sar hi)))
                    -3
                  (let* ((pos (vw-fixnum-shl target)))
                    (seq
                     (wf_dirty_escape)
                     (ptr-write-u64 r 104 (if (= pos (+ gap (vw-fixnum-delta 1))) (vw-nil) pos))
                     (ptr-write-u64 resw 0 (vw-nil))
                     0)))))))))
    ;; Consume bytes in one physical span, stopping at the first nonmember.
    ;; An ASCII member always consumes one character regardless of encoding.
    (defun nl_gb_skip_ascii_span (d start end low high)
      (let* ((i start) (go 1))
        (seq
         (while (if (= go 1) (< i end) 0)
           (let* ((c (ptr-read-u8 d i))
                  (hit (if (< c 64) (logand low (shl 1 c))
                         (if (< c 128) (logand high (shl 1 (- c 64))) 0))))
             (if (= hit 0) (setq go 0) (setq i (+ i 1)))))
         (- i start))))
    ;; skip-chars-forward and -backward (GNU syntax.c skip_chars).  OUT is the
    ;; parsed spec: ASCII members of 0..63 and 64..127 (0, 8), bytes 128..255
    ;; of a unibyte spec (16, 24), leading bytes C0..FF of the multibyte
    ;; characters (32), class bits (40), 1 when a multibyte spec has
    ;; characters beyond ASCII (48), 1 for `^' (56).  Class bits follow
    ;; `nelisp-nk-class-bits' (1 alpha, 2 alnum, 4 word, 8 upper, 16 lower, 32
    ;; space, 64 punct, 128 nonascii, 512 graph, 1024 print, 2048 blank), and
    ;; 256 multibyte, 4096 digit, 8192 xdigit, 16384 ascii, 32768 cntrl,
    ;; 65536 unibyte.
    (defun nl_sk_class_bit (len w)
      (cond ((= len 4) (if (= w 1685221239) 4 0))
            ((= len 5)
             (cond ((= w 470121606241) 2) ((= w 418364025953) 1) ((= w 435459027059) 32)
                   ((= w 499984591204) 4096) ((= w 461413379170) 2048) ((= w 491328139381) 8)
                   ((= w 491328597868) 16) ((= w 499884389744) 64) ((= w 452739691361) 16384)
                   ((= w 448562033255) 512) ((= w 500068610672) 1024) ((= w 465776701027) 32768)
                   (t 0)))
            ((= len 6) (if (= w 127996055348344) 8192 0))
            ((= len 7) (if (= w 28557037338717813) 65536 0))
            ((= len 8) (if (= w 7595711593744068462) 128 0))
            ((= len 9) (if (= w 8392847585645983085) 256 0))
            (t 0)))
    ;; The end of the "[:name:]" starting at byte I, as `re_wctype_parse': the
    ;; byte index of its ":]", or -1 when there is none.
    (defun nl_sk_class_end (p n i)
      (if (or (> (+ i 4) n) (/= (ptr-read-u8 p i) 91) (/= (ptr-read-u8 p (+ i 1)) 58)) -1
        (let* ((j (+ i 2)) (at -1))
          (seq
           (while (and (< at 0) (<= j (- n 2)))
             (if (and (= (ptr-read-u8 p j) 58) (= (ptr-read-u8 p (+ j 1)) 93))
                 (setq at j)
               (setq j (+ j 1))))
           at))))
    ;; The class bit of the name between the bytes START and END, 0 when unknown.
    (defun nl_sk_class_name (p start end)
      (let* ((len (- end start)) (w 0) (i 0))
        (seq
         (while (and (< i len) (< i 8))
           (seq (setq w (logior w (shl (ptr-read-u8 p (+ start i)) (* i 8))))
                (setq i (+ i 1))))
         (nl_sk_class_bit len w))))
    ;; The character at byte I of the spec, as `nl_gb_dec' answers: code*8+width.
    (defun nl_sk_char (p n i multi)
      (if (= multi 1) (nl_gb_dec p i n) (+ (shl (ptr-read-u8 p i) 3) 1)))
    ;; Set the members LO..HI (byte codes, 0..255) in OUT.
    (defun nl_sk_add (out lo hi)
      (let* ((c lo))
        (seq
         (while (<= c hi)
           (let* ((at (+ out (cond ((< c 64) 0) ((< c 128) 8) ((< c 192) 16) (t 24)))))
             (seq (ptr-write-u64 at 0 (logior (ptr-read-u64 at 0) (shl 1 (logand c 63))))
                  (setq c (+ c 1)))))
         1)))
    ;; Enable the leading bytes FROM..TO.
    (defun nl_sk_lead (out from to)
      (let* ((b from))
        (seq
         (while (<= b to)
           (seq (if (>= b 192)
                    (ptr-write-u64 out 32 (logior (ptr-read-u64 out 32) (shl 1 (- b 192))))
                  0)
                (setq b (+ b 1))))
         1)))
    ;; The leading byte of the multibyte form of C.
    (defun nl_sk_leading (c)
      (cond ((>= c 4194176) (+ 192 (logand (sar (- c 4194176) 6) 1)))
            ((< c 2048) (+ 192 (sar c 6)))
            ((< c 65536) (+ 224 (sar c 12)))
            ((< c 2097152) (+ 240 (sar c 18)))
            (t 248)))
    ;; Walk the N bytes of the spec at P (MULTI 1 for a multibyte string with
    ;; characters beyond ASCII).  With QUERY negative fill OUT; otherwise
    ;; answer 1 when the character QUERY is in a range of the spec.  -3 for an
    ;; unknown class name.
    (defun nl_sk_walk (p n multi out query)
      (let* ((i 0) (res 0))
        (seq
         (if (and (< 0 n) (= (ptr-read-u8 p 0) 94))
             (seq (setq i 1) (if (< query 0) (ptr-write-u64 out 56 1) 0))
           0)
         (while (and (= res 0) (< i n))
           (let* ((end (nl_sk_class_end p n i)))
             (if (>= end 0)
                 (let* ((bit (nl_sk_class_name p (+ i 2) end)))
                   (if (= bit 0) (setq res -3)
                     (seq (if (< query 0) (ptr-write-u64 out 40 (logior (ptr-read-u64 out 40) bit)) 0)
                          (setq i (+ end 2)))))
               (let* ((lead (ptr-read-u8 p i)) (go 1))
                 (seq
                  (if (= lead 92)
                      (seq (setq i (+ i 1))
                           (if (>= i n) (setq go 0) (setq lead (ptr-read-u8 p i))))
                    0)
                  (if (= go 1)
                      (let* ((d (nl_sk_char p n i multi)) (c (sar d 3)))
                        (seq
                         (setq i (+ i (logand d 7)))
                         (if (and (< (+ i 1) n) (= (ptr-read-u8 p i) 45))
                             (let* ((lead2 (ptr-read-u8 p (+ i 1)))
                                    (d2 (nl_sk_char p n (+ i 1) multi))
                                    (c2 (sar d2 3)))
                               (seq
                                (setq i (+ i 1 (logand d2 7)))
                                (if (and (= c2 92) (< i n))
                                    (seq (setq lead2 (ptr-read-u8 p i))
                                         (setq d2 (nl_sk_char p n i multi))
                                         (setq c2 (sar d2 3))
                                         (setq i (+ i (logand d2 7))))
                                  0)
                                (cond
                                 ((> c c2) 0)
                                 ((= multi 0) (if (< query 0) (nl_sk_add out c c2) 0))
                                 (t
                                  (seq
                                   (if (< c 128)
                                       (seq (if (< query 0) (nl_sk_add out c (if (< c2 127) c2 127)) 0)
                                            (setq c 128)
                                            (setq lead 194))
                                     0)
                                   (if (>= c2 128)
                                       (if (< query 0)
                                           (seq (nl_sk_lead out lead lead2)
                                                (if (<= c c2) (ptr-write-u64 out 48 1) 0))
                                         (if (and (>= query c) (<= query c2)) (setq res 1) 0))
                                     0))))))
                           (if (or (= multi 0) (< c 128))
                               (if (< query 0) (nl_sk_add out c c) 0)
                             (if (< query 0)
                                 (seq (nl_sk_lead out lead lead) (ptr-write-u64 out 48 1))
                               (if (= query c) (setq res 1) 0))))))
                    0))))))
         res)))
    ;; Add to the ASCII words of OUT the members of the fixed classes of MASK,
    ;; and, with standard case tables, of [:upper:] and [:lower:].
    (defun nl_sk_fixed_classes (out mask)
      (seq
       (if (/= (logand mask (logior 1 2 4096 8192)) 0)
           (seq (if (/= (logand mask (logior 2 4096 8192)) 0) (nl_sk_add out 48 57) 0)
                (if (/= (logand mask (logior 1 2)) 0)
                    (seq (nl_sk_add out 65 90) (nl_sk_add out 97 122)) 0)
                (if (/= (logand mask 8192) 0)
                    (seq (nl_sk_add out 65 70) (nl_sk_add out 97 102)) 0))
         0)
       (if (/= (logand mask 8) 0) (nl_sk_add out 65 90) 0)
       (if (/= (logand mask 16) 0) (nl_sk_add out 97 122) 0)
       (if (/= (logand mask 2048) 0) (seq (nl_sk_add out 9 9) (nl_sk_add out 32 32)) 0)
       (if (/= (logand mask 32768) 0) (nl_sk_add out 0 31) 0)
       (if (/= (logand mask 512) 0) (nl_sk_add out 33 126) 0)
       (if (/= (logand mask 1024) 0) (nl_sk_add out 32 126) 0)
       (if (/= (logand mask 64) 0)
           (seq (nl_sk_add out 33 47) (nl_sk_add out 58 64)
                (nl_sk_add out 91 96) (nl_sk_add out 123 126))
         0)
       (if (/= (logand mask (logior 16384 65536)) 0) (nl_sk_add out 0 127) 0)
       1))
    ;; CTX: OUT 0, spec bytes 8, length 16, multi 24, syntax table 32, case
    ;; table 40, env 48, unibyte buffer 56.  1 when the character C is skipped,
    ;; 0 when not, -1 when this cannot say.
    (defun nl_sk_match (ctx c)
      (let* ((out (ptr-read-u64 ctx 0)) (mask (ptr-read-u64 out 40))
             (negate (ptr-read-u64 out 56)) (hit 0) (bad 0))
        (seq
         (if (< c 128)
             (seq
              (setq hit (if (< c 64) (logand (ptr-read-u64 out 0) (shl 1 c))
                          (logand (ptr-read-u64 out 8) (shl 1 (- c 64)))))
              (if (/= hit 0) (setq hit 1)
                (if (/= (logand mask (logior 4 32)) 0)
                    (let* ((code (nk_chars_syntax_code (ptr-read-u64 ctx 32) c (ptr-read-u64 ctx 48))))
                      (if (< code 0) (setq bad 1)
                        (if (or (and (/= (logand mask 4) 0) (= code 2))
                                (and (/= (logand mask 32) 0) (= code 0)))
                            (setq hit 1) 0)))
                  0)))
           (let* ((raw (if (>= c 4194176) 1 0))
                  (ubuf (ptr-read-u64 ctx 56))
                  (multi (ptr-read-u64 ctx 24)))
             (seq
              (if (or (/= (logand mask 128) 0)
                      (and (/= (logand mask 256) 0) (>= c 256))
                      (and (/= (logand mask 65536) 0) (< c 256)))
                  (setq hit 1) 0)
              (if (and (= hit 0) (< c 256)
                       (or (and (/= (logand mask 512) 0) (> c 160))
                           (and (/= (logand mask 1024) 0) (>= c 160))))
                  (setq hit 1) 0)
              (if (= hit 0)
                  (if (= raw 1)
                      (if (/= (logand mask (logior 4 32 64)) 0)
                          (let* ((code (nk_chars_syntax_code (ptr-read-u64 ctx 32) c (ptr-read-u64 ctx 48))))
                            (if (< code 0) (setq bad 1)
                              (if (or (and (/= (logand mask 4) 0) (= code 2))
                                      (and (/= (logand mask 32) 0) (= code 0))
                                      (and (/= (logand mask 64) 0) (/= code 2)))
                                  (setq hit 1) 0)))
                        0)
                    (let* ((bits (logand mask (logior 1 2 4 8 16 32 64 2048
                                                      (if (< c 256) 0 (logior 512 1024))))))
                      (if (= bits 0) 0
                        (let* ((r (nk_chars_posix c bits 0 (ptr-read-u64 ctx 32) 3
                                                  (ptr-read-u64 ctx 40) (ptr-read-u64 ctx 48))))
                          (if (< r 0) (setq bad 1) (setq hit r))))))
                0)
              (if (= hit 0)
                  (if (= multi 0)
                      (let* ((byte (if (= ubuf 1) c (if (= raw 1) (- c 4194048) -1))))
                        (if (< byte 128) 0
                          (if (/= (logand (ptr-read-u64 out (if (< byte 192) 16 24))
                                          (shl 1 (logand byte 63)))
                                  0)
                              (setq hit 1) 0)))
                    (if (= (ptr-read-u64 out 48) 1)
                        (if (= ubuf 1)
                            (setq hit (nl_sk_walk (ptr-read-u64 ctx 8) (ptr-read-u64 ctx 16) 1 out
                                                  (+ c 4194048)))
                          (if (or (= negate 1)
                                  (/= (logand (ptr-read-u64 out 32)
                                              (shl 1 (- (nl_sk_leading c) 192)))
                                      0))
                              (setq hit (nl_sk_walk (ptr-read-u64 ctx 8) (ptr-read-u64 ctx 16) 1 out c))
                            0))
                      0))
                0))))
         (if (= bad 1) -1 (if (= hit negate) 0 1)))))
    ;; Bytes from I down to LO (physical, exclusive of I) that are members.
    (defun nl_gb_skip_ascii_back (d lo end low high)
      (let* ((i end) (go 1))
        (seq
         (while (if (= go 1) (> i lo) 0)
           (let* ((c (ptr-read-u8 d (- i 1)))
                  (hit (if (< c 64) (logand low (shl 1 c))
                         (if (< c 128) (logand high (shl 1 (- c 64))) 0))))
             (if (= hit 0) (setq go 0) (setq i (- i 1)))))
         (- end i))))
    ;; Count the characters skipped from PT towards LIMIT (0-based positions of
    ;; the record R, store data D).  LOW and HIGH are the ASCII members when no
    ;; class needs a lookup (FAST 1).  -1 when a character cannot be decided.
    (defun nl_sk_scan (ctx r d pt limit back fast)
      (let* ((out (ptr-read-u64 ctx 0))
             (flip (if (= (ptr-read-u64 out 56) 1) -1 0))
             (low (logxor (ptr-read-u64 out 0) flip))
             (high (logxor (ptr-read-u64 out 8) flip))
             (ubuf (ptr-read-u64 ctx 56))
             (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
             (zb (vw-fixnum-sar (ptr-read-u64 r 152)))
             (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807) zb))
             (bi (nl_gb_c2b r d pt))
             (max (if (= back 1) (- pt limit) (- limit pt)))
             (n 0) (go 1))
        (seq
         (while (if (= go 1) (< n max) 0)
           (if (= back 0)
               (let* ((p (if (< bi gb) bi (+ bi gapb)))
                      (b (ptr-read-u8 d p)))
                 (if (and (< b 128) (= fast 1))
                     (let* ((seg (- (if (< bi gb) gb zb) bi))
                            (room (- max n))
                            (run (nl_gb_skip_ascii_span d p (+ p (if (< seg room) seg room)) low high)))
                       (seq (setq n (+ n run)) (setq bi (+ bi run))
                            (if (= run 0) (setq go 0) 0)))
                   (let* ((dec (if (= ubuf 1) (+ (shl b 3) 1) (nl_gb_dec d p (+ p 8))))
                          (m (nl_sk_match ctx (sar dec 3))))
                     (if (= m 1) (seq (setq n (+ n 1)) (setq bi (+ bi (logand dec 7))))
                       (setq go m)))))
             (let* ((q (- bi 1))
                    (p (if (< q gb) q (+ q gapb)))
                    (b (ptr-read-u8 d p)))
               (if (and (< b 128) (= fast 1))
                   (let* ((seg (- bi (if (<= bi gb) 0 gb)))
                          (room (- max n))
                          (run (nl_gb_skip_ascii_back d (- (+ p 1) (if (< seg room) seg room)) (+ p 1) low high)))
                     (seq (setq n (+ n run)) (setq bi (- bi run))
                          (if (= run 0) (setq go 0) 0)))
                 (seq
                  (if (= ubuf 1) 0
                    (while (and (> q 0) (= (logand (ptr-read-u8 d (if (< q gb) q (+ q gapb))) 192) 128))
                      (setq q (- q 1))))
                  (let* ((pq (if (< q gb) q (+ q gapb)))
                         (c (if (= ubuf 1) b (sar (nl_gb_dec d pq (+ pq 8)) 3)))
                         (m (nl_sk_match ctx c)))
                    (if (= m 1) (seq (setq n (+ n 1)) (setq bi q))
                      (setq go m))))))))
         (if (< go 0) -1 n))))
    ;; The standard downcase table, for [:upper:] and [:lower:] beyond ASCII.
    (defun nl_sk_case_table (env)
      (let* ((name (alloc-bytes 24 1)) (view (alloc-bytes (vw-slot) 8)))
        (seq (ptr-write-u64 name 0 7146491824699106670)
             (ptr-write-u64 name 8 3255366276362892129)
             (ptr-write-u64 name 16 7237954635114312819)
             (nl_alloc_symbol name 24 view)
             (nl_sym_find_value_w env view 0))))
    ;; Skip over SPEC from point towards LIM in the buffer record word B, BACK
    ;; 1 for backward: 0 with the distance word in RESW, -3 with nothing done.
    (defun nl_skip_chars (env b spec lim resw back)
      (if (= (m5_string_tag_p (nl_val_tag spec)) 0) -3
        (let* ((out (alloc-bytes 64 8))
               (ctx (alloc-bytes 64 8))
               (p (nl_bi_strptr spec))
               (n (m5_strlen spec))
               (multi (if (= (m5_unibyte_tag_p (nl_val_tag spec)) 1) 0
                        (if (= (nl_gb_ascii_p p 0 n) 1) 0 1))))
          (seq
           (ptr-write-u64 out 0 0) (ptr-write-u64 out 8 0) (ptr-write-u64 out 16 0)
           (ptr-write-u64 out 24 0) (ptr-write-u64 out 32 0) (ptr-write-u64 out 40 0)
           (ptr-write-u64 out 48 0) (ptr-write-u64 out 56 0)
           (if (/= (nl_sk_walk p n multi out -1) 0) -3
             (let* ((mask (ptr-read-u64 out 40))
                    (syntax (if (= (logand mask (logior 4 32 64)) 0) (vw-nil)
                              (seq (nl_la_symbols 0) (nl_rx_syntax_table env))))
                    (casetbl (if (= (logand mask (logior 8 16)) 0) (vw-nil)
                               (seq (nl_la_symbols 0)
                                    (if (= (nl_la_fold_ok env (nl_la_value env 3)) 0) 0
                                      (nl_sk_case_table env))))))
               (if (or (= syntax 0) (or (= casetbl 0) (= casetbl (vw-exit))) (= casetbl (vw-decline))
                       (and (/= (logand mask (logior 8 16)) 0) (= casetbl (vw-nil))))
                   -3
                 (let* ((r (vw-addr vectorlike b))
                        (h (nl_gb_ok r))
                        (l (nl_rxbuf_bound_word lim)))
                   (if (or (= h 0) (if (vw-is nil l) 0 (vw-isnt fixnum l))) -3
                     (let* ((ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
                            (pend (ptr-read-u64 r 104)))
                       (if (or (if (vw-is nil ns) 0 (vw-isnt fixnum ns))
                               (if (vw-is nil ne) 0 (vw-isnt fixnum ne))
                               (if (vw-is nil pend) 0 (vw-isnt fixnum pend)))
                           -3
                         (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120)))
                                (gap (vw-fixnum-sar (ptr-read-u64 r 112)))
                                (pt (if (vw-is nil pend) gap (- (vw-fixnum-sar pend) 1)))
                                (begv (if (vw-is nil ns) 0 (- (vw-fixnum-sar ns) 1)))
                                (zv (if (vw-is nil ne) len (- (vw-fixnum-sar ne) 1)))
                                (want (if (vw-is nil l) (if (= back 1) begv zv) (- (vw-fixnum-sar l) 1)))
                                (limit (if (< want begv) begv (if (> want zv) zv want))))
                           (if (or (< pt 0) (> pt len) (< begv 0) (> zv len)) -3
                             (seq
                              (nl_sk_fixed_classes out mask)
                              (ptr-write-u64 ctx 0 out) (ptr-write-u64 ctx 8 p)
                              (ptr-write-u64 ctx 16 n) (ptr-write-u64 ctx 24 multi)
                              (ptr-write-u64 ctx 32 syntax) (ptr-write-u64 ctx 40 casetbl)
                              (ptr-write-u64 ctx 48 env)
                              (ptr-write-u64 ctx 56 (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                              (let* ((moved (if (if (= back 1) (< limit pt) (> limit pt))
                                                (nl_sk_scan ctx r (ptr-read-u64 h 24) pt limit back
                                                            (if (= (logand mask (logior 4 32)) 0) 1 0))
                                              0)))
                                (if (< moved 0) -3
                                  (let* ((new (if (= back 1) (- pt moved) (+ pt moved))))
                                    (seq
                                     (if (> moved 0)
                                         (seq (wf_dirty_escape)
                                              (ptr-write-u64 r 104 (if (= new gap) (vw-nil) (vw-fixnum-shl (+ new 1)))))
                                       0)
                                     (ptr-write-u64 resw 0
                                                    (vw-fixnum-shl (if (= back 1) (- 0 moved) moved)))
                                     0))))))))))))))))))
    ;; The `skip-chars-forward' and `-backward' entries (BACK 1): the Lisp
    ;; reference answers what `nl_skip_chars' declines, and signals.
    (defun nl_skip_w (args env back)
      (let* ((argc (m5_list_len args 0))
             (primed (if (>= argc 1) (nl_skip_prime (wf_arg_word args 0) env) 0))
             (b (nl_buf_current env))
             (res (alloc-bytes 8 8)))
        (if (and (>= argc 1) (<= argc 2) (/= b 0)
                 (= (nl_skip_chars env b (wf_arg_word args 0)
                                   (if (= argc 2) (wf_arg_word args 1) (vw-nil)) res back)
                    0))
            (heap-read-u64 res 0)
          (let* ((buf (alloc-bytes 40 8)))
            (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126)
                 (ptr-write-u64 (+ buf 8) 0 8299411113103355757)
                 (if (= back 1)
                     (seq (ptr-write-u64 (+ buf 16) 0 7738135659049675115)
                          (ptr-write-u64 (+ buf 24) 0 1685217655)
                          (nl_buf_delegate args env buf 28))
                   (seq (ptr-write-u64 (+ buf 16) 0 8607064322498128235)
                        (ptr-write-u64 (+ buf 24) 0 6582881)
                        (nl_buf_delegate args env buf 27))))))))
    ;; [:upper:] and [:lower:] need the current buffer's case memo; an entry
    ;; with a frame may fill it, a byte-op leaf may not.
    (defun nl_skip_prime (spec env)
      (if (= (m5_string_tag_p (nl_val_tag spec)) 0) 0
        (let* ((p (nl_bi_strptr spec)) (n (m5_strlen spec)) (i 0) (cased 0))
          (seq
           (while (and (= cased 0) (< (+ i 2) n))
             (seq (if (and (= (ptr-read-u8 p i) 91) (= (ptr-read-u8 p (+ i 1)) 58)
                           (or (= (ptr-read-u8 p (+ i 2)) 117) (= (ptr-read-u8 p (+ i 2)) 108)))
                      (setq cased 1) 0)
                  (setq i (+ i 1))))
           (if (= cased 0) 0
             (seq (nl_la_symbols 0)
                  (nl_la_fold_ok_lisp env (nl_la_value env 3))
                  0))))))
    ;; skip-syntax-forward and -backward (GNU syntax.c skip_syntaxes).  The
    ;; class of the designator byte B as `syntax_spec_code': 16 stands for its
    ;; 0377 (no class), and the bytes above 127 are 0, whitespace.
    (defun nl_ss_letter (b)
      (cond ((= b 119) 2) ((= b 32) 0) ((= b 95) 3) ((= b 45) 0) ((= b 62) 12)
            ((= b 40) 4) ((= b 41) 5) ((= b 46) 1) ((= b 34) 7) ((= b 39) 6)
            ((= b 60) 11) ((= b 92) 9) ((= b 47) 10) ((= b 36) 8) ((= b 33) 14)
            ((= b 124) 15) ((= b 64) 13) ((= b 87) 2) ((>= b 128) 0) (t 16)))
    ;; The class set of the N bytes at P (MULTI 1: characters beyond ASCII,
    ;; each read as its low byte like string_make_unibyte): bits 0..15 the
    ;; classes, 16 the class 0377, 17 a leading `^'.
    (defun nl_ss_spec (p n multi)
      (let* ((i 0) (mask 0))
        (seq
         (while (< i n)
           (let* ((d (nl_sk_char p n i multi))
                  (b (logand (sar d 3) 255)))
             (seq
              (if (and (= i 0) (= b 94)) (setq mask 131072)
                (setq mask (logior mask (shl 1 (nl_ss_letter b)))))
              (setq i (+ i (logand d 7))))))
         mask)))
    ;; 1 when the raw class CODE (0..255) is skipped by the class set MASK.
    (defun nl_ss_member (mask code)
      (let* ((bit (if (< code 16) code (if (= code 255) 16 31))))
        (if (= (logand (sar mask bit) 1) (logand (sar mask 17) 1)) 0 1)))
    ;; What a `syntax-table' property VALUE means: 0 the buffer's table, 1 a
    ;; raw descriptor, 2 a syntax table, -1 left to Lisp.
    (defun nl_ss_kind (value)
      (if (= value (vw-nil)) 0
        (let* ((tag (nl_val_tag value)))
          (cond ((= tag 7) 1)
                ((= tag 8) (nl_rx_syntax_table_kind value))
                ((or (= tag 9) (= tag 12)) -1)
                (t 0)))))
    ;; Within a scan, retain the validated ASCII slot of each visited owned
    ;; table.  A nil entry still inherits according to the live default and
    ;; parent.  No Lisp runs while scanning; the cache dies before a fallback
    ;; can run syntax-propertize or any table mutation.  Property-supplied
    ;; tables and non-ASCII characters use the ordinary lookup.
    ;; Each of eight lazy cache records holds entry, contents, default, parent.
    (defun nl_ss_ascii_ref (ctx table c env depth)
      (if (>= depth 8)
          (if (= (bf_nemacs_char_table_owned_vector_p table) 1)
              (nl_lct_owner_ref_depth table c depth env)
            (nk_chars_table_ref table c env))
        (let* ((slot (+ ctx (+ 104 (shl depth 5))))
               (count (ptr-read-u64 ctx 96)))
          (if (and (>= depth count)
                   (= (bf_nemacs_char_table_owned_vector_p table) 0))
              (nk_chars_table_ref table c env)
            (let* ((state (if (< depth count) 0 (nl_lct_owner_state table))))
              (if (and (>= depth count) (= state 0)) 0
                (seq
                 (if (>= depth count)
                     (let* ((entry (nl_record_slot_word state 1)))
                       (seq (ptr-write-u64 slot 0 entry)
                            (ptr-write-u64 slot 8 (nl_lct_node_contents entry 128 env))
                            (ptr-write-u64 slot 16 (nl_vector_slot_word table 2))
                            (ptr-write-u64 slot 24 (nl_vector_slot_word table 3))
                            (ptr-write-u64 ctx 96 (+ depth 1))))
                   0)
                 (let* ((cont (ptr-read-u64 slot 8))
                        (entry (if (= cont 0) (ptr-read-u64 slot 0)
                                 (nl_vector_slot_word cont c))))
                   (if (or (= entry 0) (/= (nl_val_tag entry) 0)) entry
                     (let* ((dflt (ptr-read-u64 slot 16))
                            (parent (ptr-read-u64 slot 24)))
                       (if (/= (nl_val_tag dflt) 0) dflt
                         (if (= (nl_val_tag parent) 0) (vw-nil)
                           (nl_ss_ascii_ref ctx parent c env (+ depth 1))))))))))))))
    ;; CTX: class set 0, syntax table 8, env 16, 1 with syntax properties 24,
    ;; interval tree 32, default property 40, interval memo 48, unibyte buffer
    ;; 56; ASCII characters already looked up in the buffer's table 64 and 72,
    ;; and those of them that are skipped 80 and 88; ASCII parent cache count
    ;; 96, records from 104.  1 when the character C at
    ;; the 0-based position POS is skipped, 0 when not, -1 when this cannot say.
    (defun nl_ss_match (ctx c pos)
      (let* ((env (ptr-read-u64 ctx 16))
             (value (if (= (ptr-read-u64 ctx 24) 0) (vw-nil)
                      (nl_syntax_override_at (ptr-read-u64 ctx 32) pos (ptr-read-u64 ctx 40)
                                             env (ptr-read-u64 ctx 48))))
             (kind (nl_ss_kind value))
             (code (cond ((< kind 0) -1)
                         ((= kind 1)
                          (let* ((w (nl_cons_car_word value)))
                            (if (vw-is fixnum w) (logand (vw-fixnum-sar w) 255) -1)))
                         ((and (= kind 0) (< c 128))
                          (let* ((entry (nl_ss_ascii_ref ctx (ptr-read-u64 ctx 8) c env 0)))
                            (if (= entry 0) -2
                              (if (= (nl_val_tag entry) 7)
                                  (let* ((w (nl_cons_car_word entry)))
                                    (if (= (nl_val_tag w) 2) (logand (nl_word_payload w) 255) -2))
                                0))))
                         (t (nk_chars_syntax_code (if (= kind 2) value (ptr-read-u64 ctx 8)) c env)))))
        (if (< code 0) -1
          (let* ((hit (nl_ss_member (ptr-read-u64 ctx 0) code)))
            (seq
             (if (and (= kind 0) (< c 128))
                 (let* ((at (if (< c 64) 64 72)) (bit (shl 1 (logand c 63))))
                   (seq (ptr-write-u64 ctx at (logior (ptr-read-u64 ctx at) bit))
                        (if (= hit 1)
                            (ptr-write-u64 ctx (+ at 16) (logior (ptr-read-u64 ctx (+ at 16)) bit)) 0)))
               0)
             hit)))))
    ;; Count the characters skipped from PT towards LIMIT (0-based positions of
    ;; the record R, store data D); -1 when a character cannot be decided.
    (defun nl_ss_scan (ctx r d pt limit back)
      (let* ((ubuf (ptr-read-u64 ctx 56))
             (props (ptr-read-u64 ctx 24))
             (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
             (zb (vw-fixnum-sar (ptr-read-u64 r 152)))
             (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807) zb))
             (bi (nl_gb_c2b r d pt))
             (max (if (= back 1) (- pt limit) (- limit pt)))
             (n 0) (go 1))
        (seq
         (while (if (= go 1) (< n max) 0)
           (let* ((q (if (= back 1) (- bi 1) bi)))
             (seq
              (if (and (= back 1) (= ubuf 0))
                  (while (and (> q 0) (= (logand (ptr-read-u8 d (if (< q gb) q (+ q gapb))) 192) 128))
                    (setq q (- q 1)))
                0)
              (let* ((p (if (< q gb) q (+ q gapb)))
                     (b (ptr-read-u8 d p))
                     (bit (shl 1 (logand b 63)))
                     (at (if (< b 64) 64 72)))
                (if (and (= props 0) (< b 128) (/= (logand (ptr-read-u64 ctx at) bit) 0))
                    (if (= (logand (ptr-read-u64 ctx (+ at 16)) bit) 0) (setq go 0)
                      (seq (setq n (+ n 1)) (setq bi (if (= back 1) q (+ q 1)))))
                  (let* ((dec (if (or (< b 128) (= ubuf 1)) (+ (shl b 3) 1) (nl_gb_dec d p (+ p 8))))
                         (m (nl_ss_match ctx (sar dec 3) (if (= back 1) (- (- pt n) 1) (+ pt n)))))
                    (if (= m 1)
                        (seq (setq n (+ n 1))
                             (setq bi (if (= back 1) q (+ q (logand dec 7)))))
                      (setq go m))))))))
         (if (< go 0) -1 n))))
    ;; OUT: point 0, BEGV 8, ZV 16, length 24 of the record R, 0-based.  1, or
    ;; 0 when a slot has an unusual value.
    (defun nl_ss_bounds (r out)
      (let* ((ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72)) (pend (ptr-read-u64 r 104)))
        (if (or (if (vw-is nil ns) 0 (vw-isnt fixnum ns))
                (if (vw-is nil ne) 0 (vw-isnt fixnum ne))
                (if (vw-is nil pend) 0 (vw-isnt fixnum pend)))
            0
          (let* ((len (vw-fixnum-sar (ptr-read-u64 r 120)))
                 (pt (if (vw-is nil pend) (vw-fixnum-sar (ptr-read-u64 r 112)) (- (vw-fixnum-sar pend) 1)))
                 (begv (if (vw-is nil ns) 0 (- (vw-fixnum-sar ns) 1)))
                 (zv (if (vw-is nil ne) len (- (vw-fixnum-sar ne) 1))))
            (seq (ptr-write-u64 out 0 pt) (ptr-write-u64 out 8 begv)
                 (ptr-write-u64 out 16 zv) (ptr-write-u64 out 24 len)
                 (if (or (< pt 0) (> pt len) (< begv 0) (> zv len) (< zv begv)) 0 1))))))
    ;; Prepare the property part of CTX for the record R of LEN characters,
    ;; with `parse-sexp-lookup-properties' non-nil.  1, or 0 to decline.
    (defun nl_ss_props (ctx r len env)
      (let* ((root (ptr-read-u64 r 80))
             (defaults (nl_la_value env 22))
             (aliases (nl_la_value env 21))
             (fallback (if (vw-is cons defaults) (nl_rx_default_syntax defaults) (vw-nil)))
             (memo (alloc-bytes (vw-slot) 8)))
        (if (if (= root (vw-nil)) 0
              (if (/= (nl_tp_vec_len root) 6) 1 (/= (nl_tp_slot root 4) (vw-fixnum-shl len))))
            0
          (seq
           (ptr-write-u64 memo 0 0) (ptr-write-u64 memo 8 0) (ptr-write-u64 memo 16 (vw-nil))
           (ptr-write-u64 memo 24 (if (vw-is cons aliases) (nl_rx_syntax_aliases aliases) (vw-nil)))
           (ptr-write-u64 ctx 32 root) (ptr-write-u64 ctx 40 fallback) (ptr-write-u64 ctx 48 memo)
           (ptr-write-u64 ctx 24 (if (and (= root (vw-nil)) (= fallback (vw-nil))) 0 1))
           1))))
    ;; How far a scan from PT to LIMIT may go before `syntax-propertize' has
    ;; to run (GNU parse_sexp_propertize), or -1 when it has to run first.
    (defun nl_ss_ready (env pt limit zv back)
      (let* ((function (nl_la_value env 19)) (done (nl_la_value env 20)))
        (if (or (= function (vw-nil)) (= (nl_la_bound env function) 0) (= (nl_la_bound env done) 0)) limit
          (if (vw-isnt fixnum done) -1
            (let* ((edge (- (vw-fixnum-sar done) 1)))
              (if (>= edge zv) limit
                (if (= back 1) (if (> pt edge) -1 limit)
                  (if (>= pt edge) -1 (if (< limit edge) limit edge)))))))))
    ;; Skip the classes SPEC from point towards LIM in the buffer record word
    ;; B, BACK 1 for backward: 0 with the distance word in RESW, -3 with
    ;; nothing done.
    (defun nl_skip_syntax (env b spec lim resw back)
      (let* ((ready (nl_la_symbols 0)) (r (vw-addr vectorlike b)) (h (nl_gb_ok r)) (l (nl_rxbuf_bound_word lim))
             (edges (alloc-bytes (vw-slot) 8)))
        (if (or (= ready 0) (= h 0) (= (m5_string_tag_p (nl_val_tag spec)) 0)
                (if (vw-is nil l) 0 (vw-isnt fixnum l))
                (= (nl_ss_bounds r edges) 0))
            -3
          (let* ((pt (ptr-read-u64 edges 0)) (begv (ptr-read-u64 edges 8)) (zv (ptr-read-u64 edges 16))
                 (want (if (vw-is nil l) (if (= back 1) begv zv) (- (vw-fixnum-sar l) 1)))
                 (limit (if (< want begv) begv (if (> want zv) zv want))))
            (if (if (= back 1) (<= pt limit) (>= pt limit))
                (seq (ptr-write-u64 resw 0 1) 0)
              (let* ((lookup (nl_la_value env 18)) (table (nl_rx_syntax_table env))
                     (ctx (alloc-bytes 360 8)) (i 24))
                (if (or (= table 0) (= (nl_la_bound env lookup) 0)) -3
                  (seq
                   (while (< i 104) (seq (ptr-write-u64 ctx i 0) (setq i (+ i 8))))
                   (let* ((p (nl_bi_strptr spec)) (n (m5_strlen spec)))
                     (ptr-write-u64 ctx 0
                                    (nl_ss_spec p n (if (= (m5_unibyte_tag_p (nl_val_tag spec)) 1) 0
                                                      (if (= (nl_gb_ascii_p p 0 n) 1) 0 1)))))
                   (ptr-write-u64 ctx 8 table) (ptr-write-u64 ctx 16 env)
                   (ptr-write-u64 ctx 56 (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                   (let* ((stop (if (= lookup (vw-nil)) limit
                                  (if (= (nl_ss_props ctx r (ptr-read-u64 edges 24) env) 0) -1
                                    (nl_ss_ready env pt limit zv back))))
                          (moved (if (< stop 0) -1
                                   (nl_ss_scan ctx r (ptr-read-u64 h 24) pt stop back))))
                     ;; A scan that reached unpropertized text starts again in Lisp.
                     (if (or (< moved 0)
                             (and (= back 0) (< stop limit) (= (+ pt moved) stop)))
                         -3
                       (let* ((new (if (= back 1) (- pt moved) (+ pt moved))))
                         (seq
                          (if (> moved 0)
                              (seq (wf_dirty_escape)
                                   (ptr-write-u64 r 104 (if (= new (vw-fixnum-sar (ptr-read-u64 r 112))) (vw-nil)
                                                          (vw-fixnum-shl (+ new 1)))))
                            0)
                          (ptr-write-u64 resw 0 (vw-fixnum-shl (if (= back 1) (- 0 moved) moved)))
                          0))))))))))))
    ;; The `skip-syntax-forward' and `-backward' entries (BACK 1): the Lisp
    ;; reference answers what `nl_skip_syntax' declines, and signals.
    (defun nl_skip_syntax_w (args env back)
      (let* ((argc (m5_list_len args 0)) (b (nl_buf_current env)) (res (alloc-bytes 8 8)))
        (if (and (>= argc 1) (<= argc 2) (/= b 0)
                 (= (nl_skip_syntax env b (wf_arg_word args 0)
                                    (if (= argc 2) (wf_arg_word args 1) (vw-nil)) res back)
                    0))
            (heap-read-u64 res 0)
          (let* ((buf (alloc-bytes (vw-slot) 8)))
            (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126)
                 (ptr-write-u64 (+ buf 8) 0 7960520455350741875)
                 (if (= back 1)
                     (seq (ptr-write-u64 (+ buf 16) 0 7738135659050197364)
                          (ptr-write-u64 (+ buf 24) 0 1685217655)
                          (nl_buf_delegate args env buf 28))
                   (seq (ptr-write-u64 (+ buf 16) 0 8607064322498650484)
                        (ptr-write-u64 (+ buf 24) 0 6582881)
                        (nl_buf_delegate args env buf 27))))))))
    ;; The character that stands for the syntax class CODE (0..15), as a word.
    (defun nl_ss_designator (code)
      (vw-fixnum-shl (logand (sar (if (< code 8) 2460980974758342176 8944500970976402468)
                                  (* (logand code 7) 8))
                             255)))
    ;; char-syntax (GNU syntax.c Fchar_syntax): the designator of the class of
    ;; the character word W in the syntax table of the buffer record word B.
    ;; 0 with the word in RESW, or -3.
    (defun nl_ss_char_syntax (w resw b env)
      (let* ((c (vw-fixnum-sar w)) (ready (nl_la_symbols 0)) (table (if (= ready 0) 0 (nl_rx_syntax_table env))))
        (if (or (vw-isnt fixnum w) (< c 0) (> c 4194303) (= table 0)) -3
          (let* ((code (nk_chars_syntax_code
                        table
                        (if (and (> c 127) (< c 256) (/= (ptr-read-u64 (vw-addr vectorlike b) 32) (vw-nil))) (+ c 4194048) c)
                        env)))
            (if (or (< code 0) (> code 15)) -3
              (seq (ptr-write-u64 resw 0 (nl_ss_designator code)) 0))))))
    ;; The character at the 0-based position POS of the record R, store data D.
    (defun nl_ss_char_at (r d pos)
      (let* ((bi (nl_gb_c2b r d pos))
             (cap (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807))
             (p (if (< bi (vw-fixnum-sar (ptr-read-u64 r 144))) bi (+ bi (- cap (vw-fixnum-sar (ptr-read-u64 r 152))))))
             (c (ptr-read-u8 d p)))
        (if (or (< c 128) (/= (ptr-read-u64 r 32) (vw-nil))) c (sar (nl_gb_dec d p (+ p 8)) 3))))
    ;; syntax-after (GNU subr.el): the raw descriptor of the character after
    ;; the position word POSW, nil outside the accessible text.  0 with the
    ;; word in RESW, or -3.
    (defun nl_ss_after (env b posw resw)
      (let* ((ready (nl_la_symbols 0)) (r (vw-addr vectorlike b)) (h (nl_gb_ok r)) (at (nl_rxbuf_bound_word posw))
             (edges (alloc-bytes (vw-slot) 8)))
        (if (or (= ready 0) (= h 0) (vw-isnt fixnum at) (= (nl_ss_bounds r edges) 0)) -3
          (let* ((pos (- (vw-fixnum-sar at) 1)))
            (if (or (< pos (ptr-read-u64 edges 8)) (>= pos (ptr-read-u64 edges 16)))
                (seq (ptr-write-u64 resw 0 (vw-nil)) 0)
              (let* ((lookup (nl_la_value env 18)) (table (nl_rx_syntax_table env))
                     (ctx (alloc-bytes 96 8)) (value (vw-nil)) (ok 1))
                (if (or (= table 0) (= (nl_la_bound env lookup) 0)) -3
                  (seq
                   (if (= lookup (vw-nil)) 0
                     ;; get-char-property sees overlays, which are left to Lisp.
                     (seq
                      (ptr-write-u64 ctx 24 0)
                      (if (or (/= (ptr-read-u64 r 56) (vw-nil))
                              (= (nl_ss_props ctx r (ptr-read-u64 edges 24) env) 0))
                          (setq ok 0)
                        (if (= (ptr-read-u64 ctx 24) 0) 0
                          (setq value (nl_syntax_override_at (ptr-read-u64 ctx 32) pos (ptr-read-u64 ctx 40)
                                                             env (ptr-read-u64 ctx 48)))))))
                   (if (= ok 0) -3
                     (if (and (/= value (vw-nil)) (= (nl_val_tag value) 7)) (seq (ptr-write-u64 resw 0 value) 0)
                       (if (and (/= value (vw-nil)) (/= (nl_ss_kind value) 2)) -3
                         (let* ((entry (nk_chars_table_ref (if (= value (vw-nil)) table value)
                                                           (nl_ss_char_at r (ptr-read-u64 h 24) pos) env)))
                           (if (= entry 0) -3
                             (seq (ptr-write-u64 resw 0 entry) 0))))))))))))))
    ;; The entries of `char-syntax' (KIND 0), `syntax-class-to-char' (1),
    ;; `syntax-table' (2) and `nelisp--syntax-after' (3).  Their Lisp
    ;; references answer what is declined here, and signal.
    (defun nl_syntax_w (args env kind)
      (let* ((argc (m5_list_len args 0)) (b (nl_buf_current env)) (res (alloc-bytes 8 8))
             (w (if (= argc 1) (wf_arg_word args 0) (vw-nil)))
             (done (if (/= argc (if (= kind 2) 0 1)) -3
                     (cond ((= kind 0) (if (= b 0) -3 (nl_ss_char_syntax w res b env)))
                           ((= kind 1) (if (and (vw-is fixnum w) (< (vw-fixnum-shr w) 16))
                                           (seq (ptr-write-u64 res 0 (nl_ss_designator (vw-fixnum-sar w))) 0)
                                         -3))
                           ((= kind 2)
                            (let* ((table (if (= (nl_la_symbols 0) 0) 0 (nl_rx_syntax_table env))))
                              (if (= table 0) -3 (seq (ptr-write-u64 res 0 table) 0))))
                           (t (if (= b 0) -3 (nl_ss_after env b w res)))))))
        (if (= done 0) (heap-read-u64 res 0)
          (let* ((buf (alloc-bytes 48 8)))
            (seq
             (ptr-write-u64 (+ buf 0) 0 3255381746650998126)
             (cond
              ((= kind 0)
               (seq (ptr-write-u64 (+ buf 8) 0 7960520455383771235)
                    (ptr-write-u64 (+ buf 16) 0 7306638986518749556)
                    (ptr-write-u64 (+ buf 24) 0 435459876210)
                    (nl_buf_delegate args env buf 29)))
              ((= kind 1)
               (seq (ptr-write-u64 (+ buf 8) 0 7146500543667403123)
                    (ptr-write-u64 (+ buf 16) 0 3273963192680931692)
                    (ptr-write-u64 (+ buf 24) 0 7378429104034506851)
                    (ptr-write-u64 (+ buf 32) 0 111477728309861)
                    (nl_buf_delegate args env buf 38)))
              ((= kind 2)
               (seq (ptr-write-u64 (+ buf 8) 0 8371479642312178035)
                    (ptr-write-u64 (+ buf 16) 0 7378429103817122401)
                    (ptr-write-u64 (+ buf 24) 0 111477728309861)
                    (nl_buf_delegate args env buf 30)))
              (t
               (seq (ptr-write-u64 (+ buf 8) 0 7002385355591547251)
                    (ptr-write-u64 (+ buf 16) 0 7378429104034772070)
                    (ptr-write-u64 (+ buf 24) 0 111477728309861)
                    (nl_buf_delegate args env buf 30)))))))))
    ;; The byte ops: STK holds SPEC and LIM.
    (defun nl_buf_skip (stk sp resw b env back)
      (nl_skip_chars env b (heap-read-u64 stk (* (- sp 2) 8))
                     (heap-read-u64 stk (* (- sp 1) 8)) resw back))
    (defun nl_buf_leaf_run (id stk sp argc resw env)
      (if (>= id 69) (if (= id 69) (nl_tp_find_run stk sp resw) (if (= id 70) (nl_tp_attach_run stk sp resw) (if (= id 71) (nl_tp_span_run stk sp resw) (nl_tp_seek_run stk sp resw))))
      (let* ((b (nl_buf_current env)))
        (if (= b 0) -3
          (if (= id 67) (nl_buf_forward_char stk sp resw b)
          (if (= id 68) (nl_buf_skip stk sp resw b env 0)
          (if (= id 63) (nl_buf_skip stk sp resw b env 1)
          (if (= id 44) (nl_ss_char_syntax (heap-read-u64 stk (* (- sp 1) 8)) resw b env)
          (if (>= id 50) (nl_gb_leaf_run id stk sp argc resw b)
          (let* ((r (vw-addr vectorlike b)))
            (if (<= id 42)
                ;; 40 point, 41 point-min, 42 point-max
                (if (= id 40)
                    (let* ((pend (ptr-read-u64 r 104)))
                      (if (vw-is nil pend)
                          (let* ((blen (ptr-read-u64 r 112)))
                            (if (vw-is fixnum blen) (seq (ptr-write-u64 resw 0 (+ blen (vw-fixnum-delta 1))) 0) -3))
                        (if (vw-is fixnum pend) (seq (ptr-write-u64 resw 0 pend) 0) -3)))
                  (if (= id 41)
                      (let* ((ns (ptr-read-u64 r 64)))
                        (if (vw-is nil ns) (seq (ptr-write-u64 resw 0 (vw-fixnum-literal 1)) 0)
                          (if (vw-is fixnum ns) (seq (ptr-write-u64 resw 0 ns) 0) -3)))
                    (let* ((ne (ptr-read-u64 r 72)))
                      (if (vw-is nil ne)
                          (let* ((len (ptr-read-u64 r 120)))
                            (if (vw-is fixnum len) (seq (ptr-write-u64 resw 0 (+ len (vw-fixnum-delta 1))) 0) -3))
                        (if (vw-is fixnum ne) (seq (ptr-write-u64 resw 0 ne) 0) -3)))))
              (if (= id 45)
                  (let* ((len (ptr-read-u64 r 120)))
                    (if (= argc 0)
                        (if (vw-is fixnum len) (seq (ptr-write-u64 resw 0 len) 0) -3)
                      -3))
                (nl_buf_leaf_more id stk sp argc resw b)))))))))))))
    ;; 43 goto-char, 46 bobp, 47 eobp, 48 narrow-to-region, 49 widen: B the buffer record.
    (defun nl_buf_leaf_more (id stk sp argc resw b)
      (let* ((pend (ptr-read-u64 (vw-addr vectorlike b) 104)) (blen (ptr-read-u64 (vw-addr vectorlike b) 112))
             (len (ptr-read-u64 (vw-addr vectorlike b) 120)) (ns (ptr-read-u64 (vw-addr vectorlike b) 64))
             (ne (ptr-read-u64 (vw-addr vectorlike b) 72)))
        (if (vw-isnt fixnum blen) -3
          (if (vw-isnt fixnum len) -3
            (let* ((pt (if (= pend (vw-nil)) (+ blen (vw-fixnum-delta 1)) pend))
                   (pmin (if (= ns (vw-nil)) (vw-fixnum-literal 1) ns))
                   (pmax (if (= ne (vw-nil)) (+ len (vw-fixnum-delta 1)) ne)))
              (if (vw-isnt fixnum pt) -3
                (if (vw-isnt fixnum pmin) -3
                  (if (vw-isnt fixnum pmax) -3
                    (if (= id 46) (seq (ptr-write-u64 resw 0 (if (= pt pmin) (vw-t) (vw-nil))) 0)
                      (if (= id 47) (seq (ptr-write-u64 resw 0 (if (= pt pmax) (vw-t) (vw-nil))) 0)
                        (if (= id 43)
                            ;; Fgoto_char on an integer: clamp into BEGV..ZV and record the
                            ;; pending point (nil when it is the gap position, which
                            ;; `nelisp-buffer--settle' relies on); the value is the
                            ;; argument, not the clamp.
                            (let* ((a (if (= argc 1) (heap-read-u64 (+ stk (* (- sp 1) 8)) 0) (vw-nil))))
                              (if (vw-is fixnum a)
                                  (let* ((c (if (< a pmin) pmin (if (> a pmax) pmax a))))
                                    (seq (wf_dirty_escape)
                                         (ptr-write-u64 (vw-addr vectorlike b) 104 (if (= c (+ blen (vw-fixnum-delta 1))) (vw-nil) c))
                                         (ptr-write-u64 resw 0 a)
                                         0))
                                -3))
                          (if (= id 48)
                              ;; Fnarrow_to_region on two fixnums inside the whole buffer:
                              ;; START and END swap into order, the bounds are stored and
                              ;; point is moved into them (pend nil when it is the gap
                              ;; position).  Markers, other types and out-of-range positions
                              ;; are the Lisp's (args-out-of-range data).
                              (let* ((x (if (= argc 2) (heap-read-u64 (+ stk (* (- sp 2) 8)) 0) (vw-nil)))
                                     (y (if (= argc 2) (heap-read-u64 (+ stk (* (- sp 1) 8)) 0) (vw-nil))))
                                (if (vw-is fixnum x)
                                    (if (vw-is fixnum y)
                                        (let* ((lo (if (< y x) y x)) (hi (if (< y x) x y)))
                                          (if (< lo (vw-fixnum-literal 1)) -3
                                            (if (> hi (+ len (vw-fixnum-delta 1))) -3
                                              (let* ((np (if (< pt lo) lo (if (> pt hi) hi pt))))
                                                (seq (wf_dirty_escape)
                                                     (ptr-write-u64 (vw-addr vectorlike b) 64 lo)
                                                     (ptr-write-u64 (vw-addr vectorlike b) 72 hi)
                                                     (ptr-write-u64 (vw-addr vectorlike b) 104 (if (= np (+ blen (vw-fixnum-delta 1))) (vw-nil) np))
                                                     (ptr-write-u64 resw 0 (vw-nil))
                                                     0)))))
                                      -3)
                                  -3))
                            (if (= id 49)
                                (if (= argc 0)
                                    (seq (wf_dirty_escape)
                                         (ptr-write-u64 (vw-addr vectorlike b) 64 (vw-nil))
                                         (ptr-write-u64 (vw-addr vectorlike b) 72 (vw-nil))
                                         (ptr-write-u64 resw 0 (vw-nil))
                                         0)
                                  -3)
                              -3)))))))))))))
    ;; The reference route of the seven names (the list entry (builtin NAME)): the same leaf
    ;; body on the argument words, else the Lisp reference defun of the prelude on ARGS.
    ;; Keep the source providers for arity, index and unsupported-state
    ;; errors. Well-formed registers are read without building Lisp pairs.
    (defun nl_rxentry_match_position_w (args env opcode)
      (let* ((value (nl_rxentry_match_position env (wf_arg_word args 0) opcode)))
        (if (/= value 0) value
          (let* ((name (alloc-bytes 24 1)))
            (seq
             (if (= opcode 148)
                 (seq
                  (ptr-write-u64 name 0 8386104022883527790)
                  (ptr-write-u64 name 8 7956003901863192675)
                  (ptr-write-u64 name 16 1735289198)
                  (nl_buf_delegate args env name 20))
                 (seq
                  (ptr-write-u64 name 0 8386104022883527790)
                  (ptr-write-u64 name 8 110425306654819)
                  (nl_buf_delegate args env name 14))))))))
    (defun nl_buf_delegate (args env buf len)
      (let* ((sym_slot (alloc-bytes (vw-slot) 8)))
        (seq (nl_alloc_symbol buf len sym_slot)
             (let* ((function-word (nl_lookup_fn_autoload_w (+ env 0) (+ env 64) sym_slot 0)))
               (if (and (/= function-word (vw-exit)) (/= function-word (vw-decline)))
                   (nl_apply_function_w function-word args env 0)
                 (nl_abi_fail (nl_cons_stash_void_function env sym_slot) 0))))))
    (defun nl_buf_slow_w (id args env)
      (let* ((buf (alloc-bytes 48 8)))
        (if (= id 40)
            (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7309955123267596144) (ptr-write-u64 (+ buf 16) 0 28538298447324518)
                 (nl_buf_delegate args env buf 23))
          (if (= id 41)
              (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7596778124535754608) (ptr-write-u64 (+ buf 16) 0 7310016635638787438) (ptr-write-u64 (+ buf 24) 0 6644590)
                   (nl_buf_delegate args env buf 27))
            (if (= id 42)
                (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7020317372232331120) (ptr-write-u64 (+ buf 16) 0 7310016635638787448) (ptr-write-u64 (+ buf 24) 0 6644590)
                     (nl_buf_delegate args env buf 27))
              (if (= id 43)
                  (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7018969066051497831) (ptr-write-u64 (+ buf 16) 0 7310016635638787442) (ptr-write-u64 (+ buf 24) 0 6644590)
                       (nl_buf_delegate args env buf 27))
                (if (= id 45)
                    (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8299415468148946274) (ptr-write-u64 (+ buf 16) 0 7306638986517510761) (ptr-write-u64 (+ buf 24) 0 435459876210)
                         (nl_buf_delegate args env buf 29))
                  (if (= id 46)
                      (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7378429104001019746) (ptr-write-u64 (+ buf 16) 0 111477728309861)
                           (nl_buf_delegate args env buf 22))
                    (if (= id 47)
                        (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7378429104001019749) (ptr-write-u64 (+ buf 16) 0 111477728309861)
                             (nl_buf_delegate args env buf 22))
                      (if (= id 48)
                          (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8371478602896793966) (ptr-write-u64 (+ buf 16) 0 7957694959391485295) (ptr-write-u64 (+ buf 24) 0 7954890096655036973) (ptr-write-u64 (+ buf 32) 0 25955)
                               (nl_buf_delegate args env buf 34))
                        (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 7309955097346468215) (ptr-write-u64 (+ buf 16) 0 28538298447324518)
                             (nl_buf_delegate args env buf 23))))))))))))
    ;; proptree: the text-property tree descent as a leaf WORD body (native-surface clause 1:
    ;; tagged-object access, the slots of a vector).  GNU find_interval (intervals.c).  A tree
    ;; node is a six-slot vector: 0 left, 1 right, 2 length, 3 plist, 4 subtree total, 5 priority;
    ;; slot I is the word at payload + 8 + 8I.  The body answers the node containing offset K of
    ;; the tree ROOT (the last node when K is the total length) and stores the node's start offset
    ;; in slot 0 of the one-slot vector BOX (nil: not stored), as the Lisp reference
    ;; `nelisp--tp-find-reference' does.  It calls nothing and allocates nothing, so it holds raw words.  Every node is
    ;; checked to be a six-slot vector with fixnum length and total; any other shape or a
    ;; negative or non-fixnum K answers -3 with nothing written and the Lisp reference runs.
    ;; Id 69.
    (defun nl_tp_vec_len (w)
      (if (vw-isnt vectorlike-only w) -1
        (if (< w 4096) -1
          (let* ((h (ptr-read-u64 (vw-addr vectorlike-only w) 0)))
            (if (= (logand h 63) 8) (sar h 8) -1)))))
    (defun nl_tp_find_run (stk sp resw)
      (let* ((root (heap-read-u64 stk (* (- sp 3) 8)))
             (kw (heap-read-u64 stk (* (- sp 2) 8)))
             (box (heap-read-u64 stk (* (- sp 1) 8))))
        (if (vw-isnt fixnum kw) -3
          (if (< kw 1) -3
            (if (if (vw-is nil box) 0 (< (nl_tp_vec_len box) 1)) -3
              (let* ((k (vw-fixnum-sar kw)) (n root) (base 0) (fs 0) (res (vw-nil)) (found 0) (bad 0))
                (seq
                 (while (if (= found 0) (if (= bad 0) (vw-isnt nil n) 0) 0)
                   (if (/= (nl_tp_vec_len n) 6) (setq bad 1)
                     (let* ((p (vw-addr vectorlike-only n)) (l (ptr-read-u64 p 8)) (r (ptr-read-u64 p 16))
                            (lenw (ptr-read-u64 p 24)) (len (vw-fixnum-sar lenw))
                            (lt (if (vw-is nil l) 0
                                  (if (/= (nl_tp_vec_len l) 6) -1
                                    (let* ((tw (ptr-read-u64 (vw-addr vectorlike-only l) 40)))
                                      (if (vw-is fixnum tw) (vw-fixnum-sar tw) -1))))))
                       (if (if (< lt 0) 1 (vw-isnt fixnum lenw)) (setq bad 1)
                         (if (< k (+ base lt)) (setq n l)
                           (if (if (< k (+ base lt len)) 1 (= r (vw-nil)))
                               (seq (setq fs (+ base lt)) (setq res n) (setq found 1))
                             (seq (setq base (+ base lt len)) (setq n r))))))))
                 (if (= bad 1) -3
                   (seq
                    (if (if (= found 1) (vw-isnt nil box) 0)
                        (let* ((bp (vw-addr vectorlike-only box)))
                          (seq
                           (if (= (logand (ptr-read-u64 bp 0) 192) 192)
                               (wf_dirty)
                             (atomic-fetch-add 268435544 1))
                           (ptr-write-u64 bp 8 (vw-fixnum-shl fs))))
                      0)
                    (ptr-write-u64 resw 0 res)
                    0)))))))))
    ;; proptree2: the interval split and the plist add of the text-property tree, as WORD
    ;; bodies after `nl_tp_find_run' (same node layout).  `nl_tp_attach_run' (id 70,
    ;; `nelisp--tp-attach' ROOT K M) attaches the node M, built by the caller, as the in-order
    ;; successor of the interval that contains offset K (GNU split_interval_right): it
    ;; allocates nothing.  `nl_tp_span_run' (id 71, `nelisp--tp-span' ROOT S E PROPS) adds
    ;; the plist PROPS to every node overlapping [S, E) without splitting (GNU add_properties,
    ;; `eq' values); it conses new plist entries, so every node, plist and list it still needs
    ;; is held in a local word and a node pointer is re-read from its word after any call.
    ;; Both check the shape of every node they touch before they change anything and answer
    ;; -3 (the Lisp reference runs) otherwise.
    (defun nl_tp_slot (n i) (ptr-read-u64 (vw-addr vectorlike-only n) (+ 8 (* 8 i))))
    (defun nl_tp_vset (n i w)
      (seq (wf_dirty_fx_vector_header (ptr-read-u64 (vw-addr vectorlike-only n) 0))
           (vector-slot-set n i (nl_word_canon w))))
    (defun nl_tp_total (n) (if (= n (vw-nil)) 0 (vw-fixnum-sar (nl_tp_slot n 4))))
    (defun nl_tp_fix (n)
      (let* ((l (nl_tp_slot n 0)) (r (nl_tp_slot n 1)))
        (nl_tp_vset n 4 (vw-fixnum-shl (+ (+ (vw-fixnum-sar (nl_tp_slot n 2)) (nl_tp_total l)) (nl_tp_total r))))))
    ;; The total of the left child L (a node word or nil), or -1 when it is not a sound node.
    (defun nl_tp_left_total (l)
      (if (= l (vw-nil)) 0
        (if (/= (nl_tp_vec_len l) 6) -1
          (let* ((tw (nl_tp_slot l 4))) (if (vw-is fixnum tw) (vw-fixnum-sar tw) -1)))))
    ;; textentry: the public text primitives of fill.el and its kin (GNU indent.c, cmds.c,
    ;; editfns.c, insdel.c, textprop.c, category.c, charset.c, syntax.c) as entries of their
    ;; own (native-surface clause 1: tagged-object access, the buffer record, its store and its
    ;; interval tree; clause 3: raw bytes of the store).  Each answers the ordinary case and
    ;; otherwise applies the Lisp definition it replaced, which stays the reference: slot 24 +
    ;; ID of the vector `nelisp--fl-state' (emacs-cc-z-textentry-1.el), whose other slots are
    ;; the gate of `nelisp--gb-edit' 0, the function epoch of the last undo check 1, that check
    ;; 2, the special property names 3, `plain' 4 and variable symbols 5-24 (21 is `ascii').  OUT: 0 the value
    ;; of a variable read, 8 point, 16 BEGV, 24 ZV, 32 length (all 0-based), 48 the end of the
    ;; interval found last.  2 declines, with nothing changed that the Lisp would not redo.
    ;; The symbol is kept in `nl_ed_words' +48, which every collection clears.
    (defun nl_fl_state (env)
      (let* ((sym (heap-read-u64 (data-addr nl_ed_words) 48)))
        (seq
         (if (/= sym 0) 0
           (let* ((name (alloc-bytes 24 8)))
             (seq (ptr-write-u64 name 0 3255381746650998126)
                  (ptr-write-u64 name 8 7310575247905614950)
                  (setq sym (nl_smd_word name 16))
                  (if (vw-is symbol sym) (ptr-write-u64 (data-addr nl_ed_words) 48 sym) 0))))
         (if (vw-isnt symbol sym) 0
           (let* ((v (nl_rxentry_value env sym)))
             (if (/= (nl_val_tag v) 8) 0
               (if (< (nl_vector_length v) 52) 0 v)))))))
    ;; `nl_fl_w' for the insert family and `delete-region' (ids 7 to 11), which
    ;; run the change hooks and so assign variables.  Kept apart so that the
    ;; other entries stay watcher-safe, as before the hooks.
    (defun nl_fl_edit_w (args env id)
      (let* ((st (nl_fl_state env)))
        (if (= st 0)
            (let* ((name (alloc-bytes 24 8)))
              (seq (ptr-write-u64 name 0 3255381746650998126)
                   (ptr-write-u64 name 8 7310575247905614950)
                   (nl_buf_delegate args env name 16)))
          (let* ((cur (nl_buf_current env))
                 (b (if (= cur 0) 0 (nl_gb_record cur)))
                 (answer (if (= b 0) 2
                           (if (= (nl_gb_ok (vw-addr vectorlike b)) 0) 2
                             (let* ((out (alloc-bytes 64 8)))
                               (if (= (nl_ss_bounds (vw-addr vectorlike b) (+ out 8)) 0) 2
                                 (if (or (< (ptr-read-u64 out 8) (ptr-read-u64 out 16))
                                         (> (ptr-read-u64 out 8) (ptr-read-u64 out 24)))
                                     2
                                   (if (if (> id 6)
                                           (if (< id 12)
                                               (= (nl_si_hooks_p env (nl_vector_slot_word st 0) out) 1)
                                             0)
                                         0)
                                       (nl_fl_hooked id st env b (vw-addr vectorlike b) out args (m5_list_len args 0))
                                     (nl_fl_run id st env b (vw-addr vectorlike b) out args (m5_list_len args 0))))))))))
            (if (/= answer 2) (if (= answer 0) (vw-exit) answer)
              (nl_apply_function_w (nl_vector_slot_word st (+ 24 id)) args env 0))))))
    (defun nl_fl_w (args env id)
      (let* ((st (nl_fl_state env)))
        (if (= st 0)
            (let* ((name (alloc-bytes 24 8)))
              (seq (ptr-write-u64 name 0 3255381746650998126)
                   (ptr-write-u64 name 8 7310575247905614950)
                   (nl_buf_delegate args env name 16)))
          (let* ((cur (nl_buf_current env))
                 (b (if (= cur 0) 0 (nl_gb_record cur)))
                 (answer (if (= b 0) 2
                           (if (= (nl_gb_ok (vw-addr vectorlike b)) 0) 2
                             (let* ((out (alloc-bytes 64 8)))
                               (if (= (nl_ss_bounds (vw-addr vectorlike b) (+ out 8)) 0) 2
                                 (if (or (< (ptr-read-u64 out 8) (ptr-read-u64 out 16))
                                         (> (ptr-read-u64 out 8) (ptr-read-u64 out 24)))
                                     2
                                   (nl_fl_run id st env b (vw-addr vectorlike b) out args (m5_list_len args 0)))))))))
            (if (/= answer 2) (if (= answer 0) (vw-exit) answer)
              (nl_apply_function_w (nl_vector_slot_word st (+ 24 id)) args env 0))))))
    (defun nl_fl_arg (args argc i) (if (< i argc) (wf_arg_word args i) (vw-nil)))
    ;; insdel.c signal_before_change and signal_after_change around one `insert' (7, 8, 9),
    ;; `insert-char' (10) or `delete-region' (11) of the ordinary kind: a modified buffer
    ;; without overlays, indirect buffers, combined changes or modification properties at
    ;; the change.  Every other case answers 2, so the Lisp protocol
    ;; (`emacs-buffer-builtins--public-change', the reference) runs it.  The edit runs
    ;; through `nl_fl_w' again with the hooks inhibited: what the native edit declines, the
    ;; previous Lisp definition does between the same two notifications.
    (defun nl_fl_hook_kind (id out args argc)
      (let* ((x (nl_fl_arg args argc 0)) (y (nl_fl_arg args argc 1)))
        (cond
         ((< id 10)
          (if (/= argc 1) 0
            (if (vw-is fixnum x) (if (if (< x 0) 1 (> (vw-fixnum-sar x) 1114111)) 0 1)
              (if (vw-isnt string x) 0
                (if (= (logand (ptr-read-u64 (vw-addr string x) 0) 9223372036854775807) 0) 0 1)))))
         ((= id 10)
          (if (or (< argc 1) (> argc 3) (vw-isnt fixnum x) (< x 0) (> (vw-fixnum-sar x) 1114111)) 0
            (if (vw-is nil y) 1 (if (vw-isnt fixnum y) 0 (if (or (< (vw-fixnum-sar y) 1) (> (vw-fixnum-sar y) 4000)) 0 1)))))
         (t
          (if (/= argc 2) 0
            (let* ((s (nl_fl_pos x)) (e (nl_fl_pos y)))
              (if (or (< s 1) (< e 1) (= s e)) 0
                (seq (ptr-write-u64 out 40 (if (< s e) s e))
                     (ptr-write-u64 out 56 (if (< s e) e s))
                     (if (or (<= (ptr-read-u64 out 40) (ptr-read-u64 out 16))
                             (> (ptr-read-u64 out 56) (+ (ptr-read-u64 out 24) 1)))
                         0 2))))))))) 
    ;; 1 when the notifications of a change of KIND at point, or of the text from OUT+40 to
    ;; OUT+56, are the two change hooks alone.
    (defun nl_fl_hook_plain (kind st env b r out)
      (let* ((pt (ptr-read-u64 out 8))
             (from (if (= kind 2) (- (ptr-read-u64 out 40) 1)
                     (if (> pt (ptr-read-u64 out 16)) (- pt 1) pt)))
             (to (if (= kind 2) (- (ptr-read-u64 out 56) 1)
                   (if (< pt (ptr-read-u64 out 24)) (+ pt 1) pt))))
        (if (/= (ptr-read-u64 r 56) (vw-nil)) 0
          (if (= (nl_ec_quiet env (nl_vector_slot_word st 0) 2 out b) 0) 0
            (if (= (nl_ec_modified env (nl_vector_slot_word st 0) out b r) 0) 0
              (if (= (nl_fl_tame st env r out from to) 0) 0
                (nl_fl_undo_ok st env out)))))))
    ;; Run the hook in slot I of the edit gate, if any, with the arguments A B and, unless
    ;; -1, C (words), `inhibit-modification-hooks' bound.  A hook function which does not
    ;; return leaves the hook nil.  1 done, 0 signalled.  ROOTS is a frame of `nl_hk_run'.
    (defun nl_fl_signal (env st roots i a b c)
      (let* ((gate (nl_vector_slot_word st 0))
             (hook (nl_vector_slot_word gate i)))
        (if (= (nl_hk_value env hook) (vw-nil)) 1
          (let* ((owners (nl_hk_owners env))
                 (name (alloc-bytes (vw-slot) 8)))
            (if (= owners 0) 1
              (seq
               (ptr-write-u64 roots 16 (vw-nil))
               (if (= c -1) 0 (ptr-write-u64 roots 16 (nl_ec_cons c (vw-nil))))
               (ptr-write-u64 roots 16 (nl_ec_cons b (ptr-read-u64 roots 16)))
               (ptr-write-u64 roots 16 (nl_ec_cons a (ptr-read-u64 roots 16)))
               (nl_sym_view_into (nl_vector_slot_word gate 8) name)
               (if (/= (extern-call wf_bytecode_varbind env name (vw-t)) 0) 0
                 (let* ((rc (nl_hk_run env roots owners hook 0)))
                   (seq
                    (extern-call wf_bytecode_unbind (+ env 32) 1)
                    (if (/= rc 0) 0
                      (if (= (extern-call wf_bytecode_w_local_set env hook (vw-nil)) 0) 0
                        (extern-call nl_sym_set_plain_w env hook (vw-nil))))
                    rc)))))))))
    ;; Point of record R as a 1-based position.
    (defun nl_fl_point (r)
      (let* ((pend (ptr-read-u64 r 104)))
        (if (= pend (vw-nil)) (+ (vw-fixnum-sar (ptr-read-u64 r 112)) 1) (vw-fixnum-sar pend))))
    ;; The marker which keeps the start of a deletion across the hooks, or 0.  A buffer
    ;; without a marker table gets one from `copy-marker', whose argument list ROOTS keeps.
    (defun nl_fl_hold (env st r pos roots)
      (let* ((owners (nl_hk_owners env))
             (pend (ptr-read-u64 r 104)))
        (if (= owners 0) 0
          (seq
           (if (/= (ptr-read-u64 r 48) (vw-nil)) 0
             (seq
              (ptr-write-u64 roots 56 (nl_ec_cons (vw-fixnum-shl pos) (vw-nil)))
              (nl_apply_function_w (nl_vector_slot_word st 50)
                                   (ptr-read-u64 roots 56) env 0)))
           (nl_fl_goto r (- pos 1))
           (let* ((marker (nl_exc_save env owners)))
             (seq (wf_dirty_escape) (ptr-write-u64 r 104 pend) marker))))))
    ;; The position of MARKER, which leaves TABLE.
    (defun nl_fl_release (marker table)
      (if (= marker 0) 0
        (let* ((m (vw-addr vectorlike marker))
               (pos (vw-fixnum-sar (ptr-read-u64 m 24))))
          (seq (extern-call nl_ht_rem_key marker table)
               (wf_dirty_escape)
               (ptr-write-u64 m 16 (vw-nil))
               (ptr-write-u64 m 24 1)
               pos))))
    (defun nl_fl_hooked (id st env b r out args argc)
      (let* ((kind (nl_fl_hook_kind id out args argc)))
        (if (= kind 0) 2
          (if (= (nl_fl_hook_plain kind st env b r out) 0) 2
            (let* ((mark (nl_root_mark env))
                   (roots (nl_root_frame env 8))
                   (answer (if (= roots 0) 2
                             (nl_fl_bracket id kind st env r out args roots))))
              (seq (nl_root_release env mark) answer))))))
    ;; The before hooks, the change, the after hooks.  ROOTS: 0..40 `nl_hk_run', 48 the
    ;; marker, 56 the arguments of the change.
    (defun nl_fl_bracket (id kind st env r out args roots)
      (let* ((from (if (= kind 2) (ptr-read-u64 out 40) (+ (ptr-read-u64 out 8) 1)))
             (to (if (= kind 2) (ptr-read-u64 out 56) from))
             (marker (if (= kind 2) (nl_fl_hold env st r from roots) 0))
             ;; Read after the marker, which may have made the table.
             (table (ptr-read-u64 r 48)))
        (if (if (= kind 2) (= marker 0) 0) 2
          (seq
           (ptr-write-u64 roots 56 args)
           (ptr-write-u64 roots 48 (if (= marker 0) (vw-nil) marker))
           (if (= (nl_fl_signal env st roots 9 (vw-fixnum-shl from) (vw-fixnum-shl to) -1) 0)
               (seq (nl_fl_release marker table) 0)
             (let* ((st (nl_fl_state env))
                    (cur (nl_buf_current env))
                    (b (if (= cur 0) 0 (nl_gb_record cur))))
               (if (if (= st 0) 1 (= b 0))
                   (seq (nl_fl_release marker table) 0)
                 (nl_fl_change id kind st env (vw-addr vectorlike b) out marker table
                               (nl_fl_hook_len id kind args from to) roots))))))))
    ;; The length to delete; for an insertion where the after notification starts: the point
    ;; before the hooks for a string (insdel.c `insert_from_string' keeps its `opoint'), or
    ;; minus the number of characters, counted back from the new point, for characters
    ;; (`insert' of a character and `insert-char' report PT - LEN).
    (defun nl_fl_hook_len (id kind args from to)
      (if (= kind 2) (- to from)
        (if (= id 10)
            (let* ((n (nl_fl_arg args (m5_list_len args 0) 1)))
              (if (= n (vw-nil)) -1 (- 0 (vw-fixnum-sar n))))
          (if (vw-is fixnum (nl_fl_arg args 1 0)) -1 from))))
    (defun nl_fl_change (id kind st env r out marker table len roots)
      ;; LEN as `nl_fl_hook_len' gives it.
      (let* ((from (if (= kind 2) (nl_fl_release marker table) len))
             ;; del_range_1: `to' stays within the accessible text.
             (zv (if (= (ptr-read-u64 r 72) (vw-nil)) (+ (vw-fixnum-sar (ptr-read-u64 r 120)) 1)
                   (vw-fixnum-sar (ptr-read-u64 r 72))))
             (to (if (< zv (+ from len)) zv (+ from len)))
             ;; The read-only check is made before the before hooks: one which
             ;; sets `buffer-read-only' does not stop this change.
             (readonly (= (nl_ec_nil env (nl_vector_slot_word st 0) 1 out) 0))
             (name (alloc-bytes (vw-slot) 8)))
        (seq
         (if (/= kind 2) 0
           (seq (ptr-write-u64 roots 56 (nl_ec_cons (vw-fixnum-shl to) (vw-nil)))
                (ptr-write-u64 roots 56 (nl_ec_cons (vw-fixnum-shl from) (ptr-read-u64 roots 56)))))
         ;; del_range_1: a hook which left for a buffer where nothing of
         ;; the range remains deletes nothing and reports nothing.
         (if (if (= kind 2) (<= to from) 0) (vw-nil)
           (seq
            (nl_sym_view_into (nl_vector_slot_word (nl_vector_slot_word st 0) 8) name)
            (if (/= (extern-call wf_bytecode_varbind env name (vw-t)) 0) 0
              (let* ((binds (if (= readonly 0) 1
                              (seq
                               (nl_sym_view_into (nl_vector_slot_word st 51) name)
                               (if (/= (extern-call wf_bytecode_varbind env name (vw-t)) 0) 1 2))))
                     (answer (nl_fl_w (ptr-read-u64 roots 56) env id)))
                (seq
                 (extern-call wf_bytecode_unbind (+ env 32) binds)
                 (if (= answer (vw-exit)) 0
                   (if (= (nl_fl_after kind env out from to roots) 0) 0 answer))))))))))
    ;; The after notifications of the change which started at FROM.
    (defun nl_fl_after (kind env out from to roots)
      (let* ((st (nl_fl_state env))
             (cur (nl_buf_current env))
             (b (if (= cur 0) 0 (nl_gb_record cur))))
        (if (if (= st 0) 1 (= b 0)) 1
          (let* ((r (vw-addr vectorlike b))
                 (gate (nl_vector_slot_word st 0))
                 (beg (vw-fixnum-shl (if (< from 0) (+ (nl_fl_point r) from) from)))
                 (end (if (= kind 2) beg (vw-fixnum-shl (nl_fl_point r))))
                 (len (vw-fixnum-shl (if (= kind 2) (- to from) 0))))
            (if (= (nl_ec_nil env gate 8 out) 0) 1
              (if (if (= (ptr-read-u64 r 56) (vw-nil))
                      (if (= (nl_ec_nil env gate 2 out) 1)
                          (if (= (nl_ec_nil env gate 3 out) 1)
                              (if (= (nl_ec_nil env gate 5 out) 1) (= (nl_ec_nil env gate 6 out) 1) 0)
                            0)
                        0)
                    0)
                  (nl_fl_signal env st roots 10 beg end len)
                (seq
                 (ptr-write-u64 roots 56 (nl_ec_cons len (vw-nil)))
                 (ptr-write-u64 roots 56 (nl_ec_cons end (ptr-read-u64 roots 56)))
                 (ptr-write-u64 roots 56 (nl_ec_cons beg (ptr-read-u64 roots 56)))
                 (if (= (nl_apply_function_w (nl_vector_slot_word st 49)
                                             (ptr-read-u64 roots 56) env 0)
                        (vw-exit))
                     0 1))))))))
    (defun nl_fl_run (id st env b r out args argc)
      (cond
       ((= id 1) (if (= argc 0) (nl_fl_column st env r out) 2))
       ((= id 2) (nl_fl_move_column st env r out args argc))
       ((< id 7) (if (< argc 2) (nl_fl_line id st env r out (nl_fl_arg args argc 0)) 2))
       ((< id 10) (if (= argc 1) (nl_fl_insert id st env b r out (wf_arg_word args 0)) 2))
       ((= id 10) (nl_fl_insert_char st env b r out args argc))
       ((= id 11) (if (= argc 2) (nl_fl_delete st env b r out (wf_arg_word args 0) (wf_arg_word args 1)) 2))
       ((= id 12) (nl_fl_subst st env b r out args argc))
       ((= id 13) (nl_fl_indent_to st env b r out args argc))
       ((< id 19) (nl_fl_prop_range id b r out args argc))
       ((= id 19) (if (or (< argc 1) (> argc 2)) 2
                    (nl_fl_props_at b r out (wf_arg_word args 0) (nl_fl_arg args argc 1))))
       ((= id 20) (nl_fl_get_prop st env b r out args argc))
       ((= id 21) (if (= argc 1) (nl_fl_category st env out (wf_arg_word args 0)) 2))
       ((= id 22) (if (< argc 2) (nl_fl_charset st r out (nl_fl_arg args argc 0)) 2))
       ((= id 23) (if (= argc 0) (nl_fl_prefix_chars st env r out) 2))
       ((= id 24) (nl_fl_minibufferp st env r out args argc))
       (t 2)))
    ;; A buffer position argument, 1-based, or -1 when it is no fixnum or marker with one.
    (defun nl_fl_pos (w)
      (let* ((p (nl_rxbuf_bound_word w)))
        (if (vw-isnt fixnum p) -1 (if (< p 1) -1 (vw-fixnum-sar p)))))
    ;; The interval of offset K of the tree ROOT, its end in OUT+48; 0 when it is not found.
    (defun nl_fl_node (root k out)
      (let* ((n root) (base 0) (res 0) (go 1))
        (seq
         (while (if (= go 1) (/= n (vw-nil)) 0)
           (if (/= (nl_tp_vec_len n) 6) (setq go 0)
             (let* ((l (nl_tp_slot n 0)) (lt (nl_tp_left_total l)) (len (vw-fixnum-sar (nl_tp_slot n 2))))
               (if (or (< lt 0) (< len 0)) (setq go 0)
                 (if (< k (+ base lt)) (setq n l)
                   (if (< k (+ (+ base lt) len))
                       (seq (ptr-write-u64 out 48 (+ (+ base lt) len))
                            (setq res n) (setq go 0))
                     (seq (setq base (+ (+ base lt) len)) (setq n (nl_tp_slot n 1)))))))))
         res)))
    ;; 1 when KEY is one of the names in the vector KEYS.
    (defun nl_fl_special (keys key)
      (let* ((n (nl_vector_length keys)) (k (nl_word_canon key)) (i 0) (hit 0))
        (seq
         (while (if (= hit 0) (< i n) 0)
           (seq (if (= (nl_word_canon (nl_vector_slot_word keys i)) k) (setq hit 1) 0)
                (setq i (+ i 1))))
         hit)))
    ;; 1 when `default-text-properties' is nil and `char-property-alias-alist' names no key of KEYS.
    (defun nl_fl_plain_vars (st env out)
      (if (= (nl_ec_nil env st 5 out) 0) 0
        (let* ((l (nl_ec_val env st 6 out)) (ok 1))
          (seq
           (if (= l 0) (setq ok 0) 0)
           (while (if (= ok 1) (= (nl_ec_consp l) 1) 0)
             (let* ((e (nl_cons_car_word l)))
               (seq (if (= (nl_ec_consp e) 1)
                        (if (= (nl_fl_special (nl_vector_slot_word st 3) (nl_cons_car_word e)) 1)
                            (setq ok 0) 0)
                      0)
                    (setq l (nl_cons_cdr_word l)))))
           ok))))
    ;; 1 when no text property from FROM to TO (0-based) has a name of slot 3, directly, by
    ;; alias or by default.  Overlays are the caller's.
    (defun nl_fl_tame (st env r out from to)
      (let* ((root (ptr-read-u64 r 80)))
        (if (= (nl_fl_plain_vars st env out) 0) 0
          (if (= root (vw-nil)) 1
            (let* ((keys (nl_vector_slot_word st 3)) (at from) (ok 1))
              (seq
               (while (if (= ok 1) (< at to) 0)
                 (let* ((node (nl_fl_node root at out))
                        (p (if (= node 0) (vw-nil) (nl_tp_slot node 3))))
                   (seq
                    (if (= node 0) (setq ok 0) (setq at (ptr-read-u64 out 48)))
                    (while (if (= ok 1) (= (nl_ec_consp p) 1) 0)
                      (seq (if (= (nl_fl_special keys (nl_cons_car_word p)) 1) (setq ok 0) 0)
                           (setq p (nl_cons_cdr_word p))
                           (setq p (if (= (nl_ec_consp p) 1) (nl_cons_cdr_word p) (vw-nil))))))))
               ok))))))
    ;; Set point of the record R to the 0-based position POS.
    (defun nl_fl_goto (r pos)
      (seq (wf_dirty_escape)
           (ptr-write-u64 r 104 (if (= pos (vw-fixnum-sar (ptr-read-u64 r 112))) (vw-nil) (vw-fixnum-shl (+ pos 1))))
           0))
    ;; `tab-width' as SANE_TAB_WIDTH has it, or 0 when it cannot be read.
    (defun nl_fl_tab_width (st env out)
      (let* ((w (nl_ec_val env st 9 out)))
        (if (= w 0) 0
          (if (vw-isnt fixnum w) 8
            (if (or (< w (vw-fixnum-literal 1)) (> w (vw-fixnum-literal 1000))) 8 (vw-fixnum-sar w))))))
    ;; indent.c scan_for_column from the start of the line of point to the 0-based END or to the
    ;; column GOAL: the column word, point where the scan stopped; 0 when declined.
    (defun nl_fl_scan (st env r out goal end)
      (if (/= (ptr-read-u64 r 56) (vw-nil)) 0
        (if (= (nl_ec_nil env st 11 out) 0) 0
          (let* ((d (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 24))
                 (pt (ptr-read-u64 out 8))
                 (bol (- (nl_gb_bol r d (+ pt 1) (+ (ptr-read-u64 out 16) 1)) 1))
                 (last (if (= (ptr-read-u64 r 80) (vw-nil)) bol
                         (if (= end pt) end (- (nl_gb_eol r d (+ pt 1) (+ end 1)) 1)))))
            (if (= (nl_fl_tame st env r out bol last) 0) 0
              (let* ((tw (nl_fl_tab_width st env out))
                     (ctl (nl_ec_val env st 10 out))
                     (own (nl_ec_val env st 12 out))
                     (table (if (= own (vw-nil)) (nl_ec_val env st 13 out) own))
                     (cwt (if (= (nl_ec_val env st 15 out) 0) (vw-nil) (nl_ec_val env st 14 out))))
                (if (or (= tw 0) (= ctl 0) (= table 0) (= cwt 0)) 0
                  (nl_gb_move_column_scan r d goal (if (= ctl (vw-nil)) (- 0 tw) tw) bol end pt table cwt env))))))))
    (defun nl_fl_column (st env r out)
      (let* ((c (nl_fl_scan st env r out 1152921504606846975 (ptr-read-u64 out 8))))
        (if (= c 0) 2 c)))
    (defun nl_fl_move_column (st env r out args argc)
      (let* ((goal (nl_fl_arg args argc 0)))
        (if (or (< argc 1) (> argc 2) (vw-isnt fixnum goal) (< goal 0)) 2
          (let* ((c (nl_fl_scan st env r out (vw-fixnum-sar goal) (ptr-read-u64 out 24))))
            ;; FORCE splits a tab or extends the line: the Lisp scans again.
            (if (= c 0) 2 (if (= c goal) c (if (= (nl_fl_arg args argc 1) (vw-nil)) c 2)))))))
    ;; 1 when no field can stop a motion: the lazy flag of the buffer says so, or the buffer has
    ;; neither properties nor overlays.
    (defun nl_fl_fieldless (st env r out)
      (if (= (nl_fl_plain_vars st env out) 0) 0
        (if (= (nl_word_canon (ptr-read-u64 r 88)) (nl_word_canon (nl_vector_slot_word st 4))) 1
          (if (/= (ptr-read-u64 r 56) (vw-nil)) 0 (= (ptr-read-u64 r 80) (vw-nil))))))
    ;; 1 when the newline cache note of search.c line motion needs no change.
    (defun nl_fl_cache_noted (st env out)
      (if (= (nl_ec_nil env (nl_vector_slot_word st 0) 4 out) 0) 0
        (let* ((want (nl_ec_val env st 7 out)) (have (nl_ec_val env st 8 out)))
          (if (or (= want 0) (= have 0)) 0
            (= (if (= want (vw-nil)) 1 0) (if (= have (vw-nil)) 1 0))))))
    ;; `beginning-of-line' 3, `end-of-line' 4, `line-beginning-position' 5, `line-end-position' 6.
    (defun nl_fl_line (id st env r out n)
      (if (if (vw-is nil n) 0 (vw-isnt fixnum n)) 2
        (if (= (nl_fl_fieldless st env r out) 0) 2
          (if (= (nl_fl_cache_noted st env out) 0) 2
            (let* ((d (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 24))
                   (at (nl_gm_line_position r d (if (< id 5) id (- id 2)) (if (vw-is nil n) 1 (vw-fixnum-sar n))
                                            (+ (ptr-read-u64 out 8) 1) (+ (ptr-read-u64 out 16) 1)
                                            (+ (ptr-read-u64 out 24) 1))))
              (if (> id 4) (vw-fixnum-shl at)
                (seq (nl_gm_goto r at) (vw-nil))))))))
    ;; insdel.c run_undoable_change: 1 when undo is off or simple.el's two functions are the
    ;; ones whose effect `nl_ec_run' knows.  The Lisp check runs once per function epoch.
    (defun nl_fl_undo_ok (st env out)
      (let* ((list (nl_ec_val env (nl_vector_slot_word st 0) 12 out)))
        (if (= list 0) 0
          (if (= list (vw-t)) 1
            (let* ((epoch (nl_imm_int (heap-read-u64 (data-addr nl_function_epoch) 0))))
              (if (= (nl_vector_slot_word st 1) epoch) 1
                (if (/= (nl_apply_function_w (nl_vector_slot_word st 2) (vw-nil) env 0) (vw-t)) 0
                  (let* ((live (nl_fl_state env)))
                    (if (= live 0) 0 (seq (nl_tp_vset live 1 epoch) 1))))))))))
    ;; One edit of the current buffer B behind the gates of `nelisp--gb-edit': 7, or 3 declined.
    (defun nl_fl_edit (st env b out from to str)
      (let* ((gate (nl_vector_slot_word st 0)))
        (if (= (nl_fl_undo_ok st env out) 0) (vw-nil)
          (if (= (nl_ec_quiet env gate 0 out b) 0) (vw-nil)
            (nl_ec_run env gate out b (vw-fixnum-shl from) (vw-fixnum-shl to) str)))))
    ;; 1 when the string W has text properties of its own, or that cannot be told.
    (defun nl_fl_string_props (st env out w)
      (let* ((table (nl_ec_val env st 17 out)))
        (if (= table (vw-nil)) 0
          (let* ((h (if (= table 0) 0 (nl_ht_fast_hdr table))))
            (if (= h 0) 1
              (let* ((mode (- -101 (vw-fixnum-sar (ptr-read-u64 h 48)))))
                (if (< (nl_ht_find_index table w (nl_ht_hash w mode) mode) 0) 0 1)))))))
    ;; A string of N copies of the ASCII character C, or 0.
    (defun nl_fl_repeat (c n)
      (let* ((w (nl_string_new 0 n 1)))
        (if (= w 0) 0
          (let* ((d (ptr-read-u64 (vw-addr string w) 24)) (i 0))
            (seq (while (< i n) (seq (ptr-write-u8 d i c) (setq i (+ i 1)))) w)))))
    ;; `insert' 7, `insert-and-inherit' 8, `insert-before-markers-and-inherit' 9 of one string or
    ;; character.  Without intervals nothing is inherited, and `nl_ec_run' declines with them.
    (defun nl_fl_insert (id st env b r out w)
      (let* ((c (vw-fixnum-sar w)))
        (if (or (/= (ptr-read-u64 r 80) (vw-nil)) (/= (ptr-read-u64 r 56) (vw-nil))) 2
          (if (or (= (nl_ec_nil env st 18 out) 0) (= (nl_fl_undo_ok st env out) 0)) 2
            (let* ((str (if (vw-is fixnum w)
                            (if (or (< c 0) (> c 1114111) (= (sar c 11) 27)
                                    (if (< c 128) 0 (/= (ptr-read-u64 r 32) (vw-nil))))
                                0 (nl_si_string c))
                          (if (vw-isnt string w) 0
                            (if (= (nl_fl_string_props st env out w) 1) 0 w)))))
              (if (= str 0) 2
                (let* ((n (logand (ptr-read-u64 (vw-addr string str) 0) 9223372036854775807))
                       (at (+ (ptr-read-u64 out 8) 1)))
                  (if (= n 0) (vw-nil)
                    (if (/= (nl_fl_edit st env b out at at str) (vw-t)) 2
                      (seq (if (= id 9) (nl_fl_advance_markers r at n) 0) (vw-nil)))))))))))
    ;; insdel.c adjust_markers_for_insert with BEFORE_MARKERS: the markers still at AT move on.
    (defun nl_fl_advance_markers (r at n)
      (let* ((table (ptr-read-u64 r 48))
             (pairs (if (= table (vw-nil)) 1 (nl_gb_marker_pairs table))))
        (if (<= pairs 1) 0
          (let* ((off 8) (end (+ 8 (shl (sar (ptr-read-u64 pairs 0) 8) 3))) (old (vw-fixnum-shl at)))
            (while (< off end)
              (let* ((key (ptr-read-u64 pairs off)))
                (seq
                 (if (= key (vw-nil)) 0
                   (let* ((m (nl_gb_marker_address key)))
                     (if (= (ptr-read-u64 m 24) old) (ptr-write-u64 m 24 (+ old (vw-fixnum-scale-shl n))) 0)))
                 (setq off (+ off 16)))))))))
    (defun nl_fl_insert_char (st env b r out args argc)
      (let* ((w (nl_fl_arg args argc 0)) (nw (nl_fl_arg args argc 1))
             (n (if (vw-is nil nw) 1 (vw-fixnum-sar nw))))
        (if (or (< argc 1) (> argc 3) (vw-isnt fixnum w) (< w 0) (> w 511)
                (if (vw-is nil nw) 0 (vw-isnt fixnum nw)) (< n 1) (> n 4000)
                (/= (ptr-read-u64 r 80) (vw-nil)) (/= (ptr-read-u64 r 56) (vw-nil))
                (= (nl_fl_undo_ok st env out) 0))
            2
          (let* ((str (nl_fl_repeat (vw-fixnum-sar w) n)) (at (+ (ptr-read-u64 out 8) 1)))
            (if (= str 0) 2
              (if (= (nl_fl_edit st env b out at at str) (vw-t)) (vw-nil) 2))))))
    (defun nl_fl_delete (st env b r out x y)
      (let* ((s (nl_fl_pos x)) (e (nl_fl_pos y)) (lo (if (< s e) s e)) (hi (if (< s e) e s)))
        (if (or (< s 1) (< e 1) (<= lo (ptr-read-u64 out 16)) (> hi (+ (ptr-read-u64 out 24) 1))) 2
          (if (= s e) (vw-nil)
            (if (or (/= (ptr-read-u64 r 80) (vw-nil)) (/= (ptr-read-u64 r 56) (vw-nil))) 2
              (if (= (nl_fl_edit st env b out lo hi (vw-nil)) (vw-t)) (vw-nil) 2))))))
    ;; indent.c Findent_to: tabs, then spaces, each an insertion of its own.  When the second one
    ;; declines the Lisp goes on from the column reached.
    (defun nl_fl_indent_to (st env b r out args argc)
      (let* ((cw (nl_fl_arg args argc 0)) (mw (nl_fl_arg args argc 1)))
        (if (or (< argc 1) (> argc 2) (vw-isnt fixnum cw)
                ;; With a minimum the Lisp could not go on after a first insertion.
                (if (= mw (vw-nil)) 0 (/= mw 1))) 2
          (let* ((from (nl_fl_scan st env r out 1152921504606846975 (ptr-read-u64 out 8)))
                 (cur (vw-fixnum-sar from))
                 (to (if (< cur (vw-fixnum-sar cw)) (vw-fixnum-sar cw) cur)))
            (if (or (= from 0) (> to (+ cur 4000))) 2
              (if (= to cur) from
                (let* ((tw (nl_fl_tab_width st env out))
                       (tabs (nl_ec_val env st 16 out))
                       (n (if (= tabs (vw-nil)) 0 (- (/ to tw) (/ cur tw))))
                       (spaces (if (= n 0) (- to cur) (- to (* tw (/ to tw)))))
                       (at (+ (ptr-read-u64 out 8) 1)))
                  (if (or (= tabs 0) (/= (ptr-read-u64 r 80) (vw-nil)) (= (nl_fl_undo_ok st env out) 0)) 2
                    (if (if (= n 0) 0 (/= (nl_fl_indent_part st env b out at 9 n) (vw-t))) 2
                      (if (if (= spaces 0) 0 (/= (nl_fl_indent_part st env b out (+ at n) 32 spaces) (vw-t))) 2
                        (vw-fixnum-shl to)))))))))))
    (defun nl_fl_indent_part (st env b out at c n)
      (let* ((str (nl_fl_repeat c n)))
        (if (= str 0) (vw-nil) (nl_fl_edit st env b out at at str))))
    ;; The bytes of the internal form of the character C, 0 for a raw byte or none.
    (defun nl_fl_char_bytes (c)
      (if (< c 0) 0 (if (< c 128) 1 (if (< c 2048) 2 (if (< c 65536) 3 (if (< c 2097152) 4 0))))))
    ;; Byte I of the N byte form of C.
    (defun nl_fl_char_byte (c n i)
      (if (= n 1) c
        (if (= i 0) (logior (if (= n 2) 192 (if (= n 3) 224 240)) (shr c (* 6 (- n 1))))
          (logior 128 (logand (shr c (* 6 (- (- n 1) i))) 63)))))
    ;; editfns.c Fsubst_char_in_region.  The characters keep their place, so intervals and
    ;; markers stay; one tick for the whole change, one undo pair per character.
    (defun nl_fl_subst (st env b r out args argc)
      (let* ((s (nl_fl_pos (nl_fl_arg args argc 0))) (e (nl_fl_pos (nl_fl_arg args argc 1)))
             (fw (nl_fl_arg args argc 2)) (tw (nl_fl_arg args argc 3))
             (lo (- (if (< s e) s e) 1)) (hi (- (if (< s e) e s) 1))
             (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
             (n (if (vw-isnt fixnum fw) 0
                  (if (= uni 1) (if (< (vw-fixnum-sar fw) 256) 1 0) (nl_fl_char_bytes (vw-fixnum-sar fw))))))
        (if (or (< argc 4) (> argc 5) (< s 1) (< e 1) (< lo (ptr-read-u64 out 16))
                (> hi (ptr-read-u64 out 24)) (= n 0) (< fw 0) (vw-isnt fixnum tw) (< tw 0)
                (if (= uni 1) (> tw (vw-fixnum-literal 255)) (/= n (nl_fl_char_bytes (vw-fixnum-sar tw))))
                (= fw tw) (/= (nl_fl_arg args argc 4) (vw-nil)) (/= (ptr-read-u64 r 56) (vw-nil)))
            2
          (let* ((d (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 24)) (state (alloc-bytes 16 8)))
            (seq
             (ptr-write-u64 state 0 lo)
             (ptr-write-u64 state 8 (nl_gb_c2b r d lo))
             (if (= (nl_fl_subst_find r (vw-fixnum-sar fw) n uni hi state) 0) (vw-nil)
               (nl_fl_subst_change st env b r out (vw-fixnum-sar fw) (vw-fixnum-sar tw) n uni hi state)))))))
    ;; Advance STATE (character 0, byte 8) to the next FROM of N bytes below HI: 1, or 0.
    (defun nl_fl_subst_find (r from n uni hi state)
      (let* ((d (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 24))
             (gb (vw-fixnum-sar (ptr-read-u64 r 144)))
             (gapb (- (logand (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 0) 9223372036854775807)
                      (vw-fixnum-sar (ptr-read-u64 r 152))))
             (one (if (= uni 1) 1 (if (= (ptr-read-u64 r 152) (ptr-read-u64 r 120)) 1 0)))
             (first (nl_fl_char_byte from n 0))
             (p (ptr-read-u64 state 0)) (q (ptr-read-u64 state 8)) (hit 0))
        (seq
         (while (if (= hit 0) (< p hi) 0)
           (let* ((a (+ d (if (< q gb) q (+ q gapb)))) (x (ptr-read-u8 a 0)))
             (if (if (= x first) (if (= n 1) 1 (nl_fl_subst_same a from n)) 0) (setq hit 1)
               (seq
                (setq p (+ p 1))
                (setq q (+ q (if (= one 1) 1
                               (if (< x 128) 1 (if (< x 224) 2 (if (< x 240) 3 (if (< x 248) 4 5)))))))))))
         (ptr-write-u64 state 0 p)
         (ptr-write-u64 state 8 q)
         hit)))
    (defun nl_fl_subst_same (a from n)
      (let* ((i 1) (same 1))
        (seq
         (while (if (= same 1) (< i n) 0)
           (seq (if (= (ptr-read-u8 a i) (nl_fl_char_byte from n i)) 0 (setq same 0))
                (setq i (+ i 1))))
         same)))
    ;; STATE is at the first occurrence.
    (defun nl_fl_subst_change (st env b r out from to n uni hi state)
      (let* ((gate (nl_vector_slot_word st 0)) (first (ptr-read-u64 state 0))
             (tick (ptr-read-u64 r 96)))
        (if (or (vw-isnt fixnum tick) (= (nl_fl_undo_ok st env out) 0)) 2
          (if (= (nl_ec_quiet env gate 0 out b) 0) 2
            (if (= (nl_fl_tame st env r out first hi) 0) 2
              (let* ((undo (if (= (nl_ec_val env gate 12 out) (vw-t)) 0 1)))
                (if (if (= undo 0) 0 (= (nl_fl_undo_live env gate out b r) 0)) 2
                  (seq
                   (while (= (nl_fl_subst_find r from n uni hi state) 1)
                     (seq
                      (if (= undo 0) 0
                        (nl_fl_subst_record env gate out b (ptr-read-u64 state 0)))
                      (nl_fl_subst_put r to n (ptr-read-u64 state 8))
                      (ptr-write-u64 state 0 (+ (ptr-read-u64 state 0) 1))
                      (ptr-write-u64 state 8 (+ (ptr-read-u64 state 8) n))))
                   (wf_dirty_escape)
                   (if (or (= n 1) (= uni 1)) 0 (ptr-write-u64 r 136 (vw-t)))
                   (ptr-write-u64 r 40 (vw-t))
                   (ptr-write-u64 r 96 (+ tick (nl_gb_modiff (- hi first))))
                   (ptr-write-u64 r 128 (vw-nil))
                   (vw-nil)))))))))
    (defun nl_fl_subst_put (r to n q)
      (let* ((h (vw-addr string (ptr-read-u64 r 24)))
             (a (+ (ptr-read-u64 h 24)
                   (if (< q (vw-fixnum-sar (ptr-read-u64 r 144))) q
                     (+ q (- (logand (ptr-read-u64 h 0) 9223372036854775807) (vw-fixnum-sar (ptr-read-u64 r 152)))))))
             (i 0))
        (while (< i n)
          (seq (ptr-write-u8 a i (nl_fl_char_byte to n i)) (setq i (+ i 1))))))
    ;; The conditions under which `nl_ec_run' records undo for B, a modified buffer.
    (defun nl_fl_undo_live (env gate out b r)
      (if (= (nl_ec_cell env (nl_vector_slot_word gate 12)) 0) 0
        (if (= (nl_ec_modified env gate out b r) 0) 0
          (if (or (= (nl_ec_nil env gate 17 out) 1) (= (nl_ec_val env gate 17 out) 0)) 0
            (nl_ec_memq (nl_ec_val env gate 16 out) b)))))
    ;; undo.c record_change of the character at the 0-based P: the deletion, then the insertion.
    (defun nl_fl_subst_record (env gate out b p)
      (let* ((beg (vw-fixnum-shl (+ p 1)))
             (list (nl_ec_val env gate 12 out))
             (point (nl_ec_point env gate out b list beg))
             (tail (if (= point 0) list (nl_ec_cons point list)))
             (old (nl_gb_substring b p (+ p 1)))
             (sign (if (= (ptr-read-u64 out 8) (+ p 1)) (vw-fixnum-shl (- 0 (+ p 1))) beg)))
        (seq
         (setq tail (nl_ec_cons (nl_ec_cons old sign) tail))
         (setq tail (nl_ec_cons (nl_ec_cons beg (+ beg 4)) tail))
         (extern-call wf_bytecode_w_local_set env (nl_vector_slot_word gate 12) tail))))
    ;; textprop.c over a range of the current buffer: `set-text-properties' 14,
    ;; `put-text-property' 15, `remove-text-properties' 16, `remove-list-of-text-properties' 17,
    ;; `text-property-not-all' 18.  An empty range is no range (validate_interval_range), and a
    ;; buffer without intervals has nothing to remove or to find.
    (defun nl_fl_prop_range (id b r out args argc)
      (let* ((five (if (= id 15) 1 (if (= id 18) 1 0)))
             (s (nl_fl_pos (nl_fl_arg args argc 0))) (e (nl_fl_pos (nl_fl_arg args argc 1)))
             (props (nl_fl_arg args argc 2)) (value (nl_fl_arg args argc 3))
             (object (nl_fl_arg args argc (+ 3 five))))
        (if (or (< argc (+ 3 five)) (> argc (+ 4 five)) (< s 1) (< e 1)
                (if (= object (vw-nil)) 0 (/= object b))
                (if (= id 14) (/= props (vw-nil)) 0))
            2
          (if (= s e) (if (= (nl_fl_arg args argc 0) (nl_fl_arg args argc 1)) (vw-nil) 2)
            (if (/= (ptr-read-u64 r 80) (vw-nil)) 2
              (if (or (<= (if (< s e) s e) (ptr-read-u64 out 16))
                      (> (if (< s e) e s) (+ (ptr-read-u64 out 24) 1)))
                  2
                (if (= id 15) 2
                  (if (= id 18) (if (= value (vw-nil)) (vw-nil) (vw-fixnum-shl (if (< s e) s e))) (vw-nil)))))))))
    (defun nl_fl_props_at (b r out pos object)
      (let* ((p (nl_fl_pos pos)))
        (if (or (if (= object (vw-nil)) 0 (/= object b)) (/= (ptr-read-u64 r 80) (vw-nil))
                (<= p (ptr-read-u64 out 16)) (> p (+ (ptr-read-u64 out 24) 1)))
            2 (vw-nil))))
    ;; A name found in the plist itself; `category', aliases and defaults are left to Lisp.
    ;; The plist at KEY in the list L: the value, nil, or 2 where `category' or
    ;; an odd list makes the Lisp definition answer.
    (defun nl_fl_plist_get (st l key)
      (let* ((answer (vw-nil)))
        (seq
         (while (= (nl_ec_consp l) 1)
           (let* ((rest (nl_cons_cdr_word l)) (k (nl_word_canon (nl_cons_car_word l))))
             (if (= (nl_ec_consp rest) 0) (seq (setq l (vw-nil)) (setq answer 2))
               (if (= k key) (seq (setq answer (nl_cons_car_word rest)) (setq l (vw-nil)))
                 (seq (if (= k (nl_word_canon (nl_vector_slot_word (nl_vector_slot_word st 3) 0)))
                          (setq answer 2) 0)
                      (setq l (nl_cons_cdr_word rest)))))))
         answer)))

    ;; `get-text-property' of a string: the same interval tree as a buffer's,
    ;; held under the string in `nelisp--tp-string-properties', counted from 0.
    (defun nl_fl_string_get (st env out pos key object)
      (let* ((table (nl_ec_val env st 17 out))
             (length (logand (ptr-read-u64 (vw-addr string object) 0) 9223372036854775807)))
        (if (or (vw-isnt fixnum pos) (= table 0) (= (nl_ec_nil env st 5 out) 0)
                (= (nl_ec_nil env st 6 out) 0))
            2
          (let* ((p (vw-fixnum-sar pos)))
            (if (or (< p 0) (> p length)) 2
              (if (= table (vw-nil)) (vw-nil)
                (let* ((h (nl_ht_fast_hdr table)))
                  (if (= h 0) 2
                    (let* ((mode (- -101 (vw-fixnum-sar (ptr-read-u64 h 48))))
                           (i (nl_ht_find_index table object (nl_ht_hash object mode) mode))
                           (root (if (< i 0) (vw-nil) (nl_ht_entry_value table (+ i 1)))))
                      (if (= root (vw-nil)) (vw-nil)
                        (if (/= (nl_tp_vec_len root) 6) 2
                          (let* ((node (nl_fl_node root p out)))
                            (if (= node 0) (vw-nil)
                              (nl_fl_plist_get st (nl_tp_slot node 3) key))))))))))))))

    (defun nl_fl_get_prop (st env b r out args argc)
      (let* ((key (nl_word_canon (nl_fl_arg args argc 1)))
             (object (nl_fl_arg args argc 2)))
        (if (if (= argc 3)
                (if (vw-is string object)
                    (if (= (nl_val_tag object) 5) 1 (= (nl_val_tag object) 14))
                  0)
              0)
            (nl_fl_string_get st env out (nl_fl_arg args argc 0) key object)
          (let* ((p (nl_fl_pos (nl_fl_arg args argc 0))) (root (ptr-read-u64 r 80)))
            (if (or (< argc 2) (> argc 3) (if (vw-is nil object) 0 (/= object b))
                    (<= p (ptr-read-u64 out 16)) (> p (+ (ptr-read-u64 out 24) 1))
                    (= (nl_ec_nil env st 5 out) 0))
                2
              (if (or (= root (vw-nil)) (> p (ptr-read-u64 out 32))) (vw-nil)
                (if (= (nl_ec_nil env st 6 out) 0) 2
                  (let* ((node (nl_fl_node root (- p 1) out)))
                    (if (= node 0) 2 (nl_fl_plist_get st (nl_tp_slot node 3) key))))))))))
    ;; category.c Fchar_category_set.
    (defun nl_fl_category (st env out w)
      (if (or (vw-isnt fixnum w) (< w 0) (> w (vw-fixnum-literal 4194303))) 2
        (let* ((own (nl_ec_val env st 19 out))
               (table (if (= own (vw-nil)) (nl_ec_val env st 20 out) own)))
          (if (or (= table 0) (= table (vw-nil))) 2
            (let* ((set (nk_chars_table_ref table (vw-fixnum-sar w) env)))
              (if (or (= set 0) (= set (vw-nil))) 2 set))))))
    ;; charset.c Fcharset_after of an ASCII character: `ascii'; nil outside the text.
    (defun nl_fl_charset (st r out w)
      (let* ((p (if (= w (vw-nil)) (+ (ptr-read-u64 out 8) 1) (nl_fl_pos w))))
        (if (< p 1) 2
          (if (or (<= p (ptr-read-u64 out 16)) (> p (ptr-read-u64 out 24))) (vw-nil)
            (if (< (nl_gb_at r (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 24) (- p 1)) 128)
                (nl_vector_slot_word st 21)
              2)))))
    ;; syntax.c Fbackward_prefix_chars when the character before point is no prefix.
    (defun nl_fl_prefix_chars (st env r out)
      (if (= (nl_ec_nil env st 22 out) 0) 2
        (if (= (ptr-read-u64 out 8) (ptr-read-u64 out 16)) (vw-nil)
          (let* ((ready (nl_la_symbols 0))
                 (table (if (= ready 0) 0 (nl_rx_syntax_table env)))
                 (c (nl_gb_at r (ptr-read-u64 (vw-addr string (ptr-read-u64 r 24)) 24) (- (ptr-read-u64 out 8) 1))))
            (if (or (= table 0) (< c 0) (if (< c 128) 0 (/= (ptr-read-u64 r 32) (vw-nil)))) 2
              (let* ((entry (nk_chars_table_ref table c env)))
                (if (= entry (vw-nil)) (vw-nil)
                  (if (/= (nl_ec_consp entry) 1) 2
                    (let* ((code (nl_cons_car_word entry)))
                      (if (vw-isnt fixnum code) 2
                        (if (or (= (logand (vw-fixnum-sar code) 255) 6) (/= (logand (sar code 22) 1) 0)) 2
                          (vw-nil))))))))))))
    ;; `minibufferp' of the current buffer: its name does not start with a space.
    (defun nl_fl_minibufferp (st env r out args argc)
      (if (or (> argc 2) (/= (nl_fl_arg args argc 0) (vw-nil))
              (= (nl_ec_nil env st 23 out) 0) (= (nl_ec_nil env st 24 out) 0))
          2
        (let* ((name (ptr-read-u64 r 16)))
          (if (vw-isnt string name) 2
            (if (= (logand (ptr-read-u64 (vw-addr string name) 0) 9223372036854775807) 0) (vw-nil)
              (if (= (ptr-read-u8 (ptr-read-u64 (vw-addr string name) 24) 0) 32) 2 (vw-nil)))))))
    (defun nl_tp_attach_run (stk sp resw)
      (let* ((root (heap-read-u64 stk (* (- sp 3) 8)))
             (kw (heap-read-u64 stk (* (- sp 2) 8)))
             (m (heap-read-u64 stk (* (- sp 1) 8))))
        (if (if (vw-isnt fixnum kw) 1 (< kw 1)) -3
          (if (/= (nl_tp_vec_len m) 6) -3
            (if (if (/= (nl_tp_slot m 0) (vw-nil)) 1 (/= (nl_tp_slot m 1) (vw-nil))) -3
              (if (if (vw-isnt fixnum (nl_tp_slot m 2)) 1 (/= (nl_tp_slot m 4) (nl_tp_slot m 2))) -3
                (if (vw-isnt fixnum (nl_tp_slot m 5)) -3
                  (let* ((k (vw-fixnum-sar kw)) (mlen (vw-fixnum-sar (nl_tp_slot m 2))) (path (alloc-bytes 4096 8))
                         (n root) (base 0) (pc 0) (fs 0) (found 0) (bad 0) (newroot root))
                    (seq
                     (while (if (= found 0) (if (= bad 0) (/= n (vw-nil)) 0) 0)
                       (if (/= (nl_tp_vec_len n) 6) (setq bad 1)
                         (let* ((l (nl_tp_slot n 0)) (r (nl_tp_slot n 1)) (lenw (nl_tp_slot n 2))
                                (lt (nl_tp_left_total l)))
                           (if (if (< lt 0) 1 (if (vw-isnt fixnum lenw) 1 (> pc 250))) (setq bad 1)
                             (let* ((len (vw-fixnum-sar lenw)))
                               (if (< k (+ base lt))
                                   (seq (ptr-write-u64 path (* pc 8) n) (setq pc (+ pc 1)) (setq n l))
                                 (if (if (< k (+ (+ base lt) len)) 1 (= r (vw-nil)))
                                     (seq (setq found n) (setq fs (+ base lt)))
                                   (seq (ptr-write-u64 path (* pc 8) n) (setq pc (+ pc 1))
                                        (setq base (+ (+ base lt) len)) (setq n r))))))))
                     (if (= bad 1) -3
                       (if (= found 0) (seq (ptr-write-u64 resw 0 root) 0)
                         (let* ((flen (vw-fixnum-sar (nl_tp_slot found 2))))
                           (if (if (<= k fs) 1 (>= k (+ fs flen))) (seq (ptr-write-u64 resw 0 root) 0)
                             (if (/= mlen (- (+ fs flen) k)) -3
                               (let* ((r0 (nl_tp_slot found 1)) (cur r0) (steps 0) (ok 1))
                                 (seq
                                  ;; Check the leftmost chain of the right subtree before changing anything.
                                  (while (if (= ok 1) (/= cur (vw-nil)) 0)
                                    (if (/= (nl_tp_vec_len cur) 6) (setq ok 0)
                                      (let* ((lt2 (nl_tp_left_total (nl_tp_slot cur 0))))
                                        (if (if (< lt2 0) 1 (vw-isnt fixnum (nl_tp_slot cur 4))) (setq ok 0)
                                          (seq (setq steps (+ steps 1)) (setq cur (nl_tp_slot cur 0)))))))
                                  (if (if (= ok 0) 1 (> (+ pc steps) 500)) -3
                                    (seq
                                     (nl_tp_vset found 2 (vw-fixnum-shl (- k fs)))
                                     (ptr-write-u64 path (* pc 8) found) (setq pc (+ pc 1))
                                     (if (= r0 (vw-nil))
                                         (nl_tp_vset found 1 m)
                                       (let* ((c r0))
                                         (seq
                                          (while (/= (nl_tp_slot c 0) (vw-nil))
                                            (seq (nl_tp_vset c 4 (vw-fixnum-shl (+ (nl_tp_total c) mlen)))
                                                 (ptr-write-u64 path (* pc 8) c) (setq pc (+ pc 1))
                                                 (setq c (nl_tp_slot c 0))))
                                          (nl_tp_vset c 4 (vw-fixnum-shl (+ (nl_tp_total c) mlen)))
                                          (nl_tp_vset c 0 m)
                                          (ptr-write-u64 path (* pc 8) c) (setq pc (+ pc 1)))))
                                     (let* ((i (- pc 1)) (go 1))
                                       (seq
                                        (while (if (>= i 0) go 0)
                                          (let* ((p (heap-read-u64 path (* i 8))))
                                            (if (> (nl_tp_slot m 5) (nl_tp_slot p 5))
                                                (let* ((g (if (> i 0) (heap-read-u64 path (* (- i 1) 8)) (vw-nil))))
                                                  (seq
                                                   (if (= (nl_tp_slot p 0) m)
                                                       (seq (nl_tp_vset p 0 (nl_tp_slot m 1)) (nl_tp_vset m 1 p))
                                                     (seq (nl_tp_vset p 1 (nl_tp_slot m 0)) (nl_tp_vset m 0 p)))
                                                   (nl_tp_fix p)
                                                   (nl_tp_fix m)
                                                   (if (= g (vw-nil)) (setq newroot m)
                                                     (if (= (nl_tp_slot g 0) p) (nl_tp_vset g 0 m) (nl_tp_vset g 1 m)))
                                                   (setq i (- i 1))))
                                              (setq go 0))))
                                        (ptr-write-u64 resw 0 newroot)
                                        0)))))))))))))))))))))
    ;; One pair of PROPS (a cons cell word) added to the node N: 1 when the plist changed.
    (defun nl_tp_apply_pair (n pc)
      (let* ((vc (nl_cons_cdr_word pc)) (tail (nl_tp_slot n 3)) (found 0) (changed 0))
        (seq
         (while (if (= found 0) (= (nl_val_tag tail) 7) 0)
           (let* ((dc (nl_cons_cdr_word tail)))
             (if (= (bf_eq2 (nl_cons_car_ptr tail) (nl_cons_car_ptr pc)) 1)
                 (seq (setq found 1)
                      (if (= (nl_val_tag dc) 7)
                          (if (= (bf_eq2 (nl_cons_car_ptr dc) (nl_cons_car_ptr vc)) 1) 0
                            (seq (wf_dirty_fx_object dc) (cons-set-car dc (nl_cons_car_word vc))
                                 (setq changed 1)))
                        0))
               (setq tail (if (= (nl_val_tag dc) 7) (nl_cons_cdr_word dc) (vw-nil))))))
         (if (= found 0)
             (let* ((inner (nelisp_cons_construct_w (nl_cons_car_word vc) (nl_tp_slot n 3) 0))
                    (cell (nelisp_cons_construct_w (nl_cons_car_word pc) inner 0)))
               (seq (nl_tp_vset n 3 cell) (setq changed 1)))
           0)
         changed)))
    (defun nl_tp_apply_node (n props)
      (let* ((pc props) (changed 0))
        (seq
         (while (= (nl_val_tag pc) 7)
           (let* ((vc (nl_cons_cdr_word pc)))
             (seq (setq changed (logior changed (nl_tp_apply_pair n pc)))
                  (setq pc (nl_cons_cdr_word vc)))))
         changed)))
    ;; PROPS is a proper list of an even length of at most 64 elements.
    (defun nl_tp_plist_ok (props)
      (let* ((cur props) (cnt 0) (ok 1))
        (seq
         (while (if (= ok 1) (= (nl_val_tag cur) 7) 0)
           (let* ((vc (nl_cons_cdr_word cur)))
             (if (if (= (nl_val_tag vc) 7) (< cnt 32) 0)
                 (seq (setq cnt (+ cnt 1)) (setq cur (nl_cons_cdr_word vc)))
               (setq ok 0))))
         (if (= ok 1) (= (nl_val_tag cur) 0) 0))))
    ;; MODE 0 checks the shape, MODE 1 adds, and MODE 2 checks the
    ;; shape and looks for a missing or non-nil value for one key. In mode
    ;; 2, PROPS carries the key's view instead of a property list.
    ;; -1 means an unsound node; 1 means a change or a pending change.
    (defun nl_tp_span_rec (n base s e props mode)
      (if (/= (nl_tp_vec_len n) 6) -1
        (let* ((l (nl_tp_slot n 0)) (r (nl_tp_slot n 1)) (lenw (nl_tp_slot n 2))
               (lt (nl_tp_left_total l)))
          (if (if (< lt 0) 1 (vw-isnt fixnum lenw)) -1
            (let* ((len (vw-fixnum-sar lenw)) (st (+ base lt)) (c 0) (bad 0))
              (seq
               (if (if (/= l (vw-nil)) (< s st) 0)
                   (let* ((x (nl_tp_span_rec l base s e props mode)))
                     (if (< x 0) (setq bad 1) (setq c (logior c x))))
                 0)
               (if (if (= bad 0) (if (< st e) (> (+ st len) s) 0) 0)
                   (cond
                    ((= mode 1) (setq c (logior c (nl_tp_apply_node n props))))
                    ((and (= mode 2) (= c 0))
                     ;; The first physical key wins. Effective nil from a
                     ;; default, category or alias is not an explicit nil.
                     (let* ((tail (nl_tp_slot n 3))
                            (value-cell (vw-nil)))
                       (seq
                        (while (= (nl_val_tag tail) 7)
                          (let* ((cell (nl_cons_cdr_word tail)))
                            (if (= (bf_eq2 (nl_cons_car_ptr tail) props) 1)
                                (seq (setq value-cell cell) (setq tail (vw-nil)))
                              (setq tail (if (= (nl_val_tag cell) 7)
                                             (nl_cons_cdr_word cell) (vw-nil))))))
                        (if (and (= (nl_val_tag value-cell) 7)
                                 (= (nl_cons_car_word value-cell) (vw-nil)))
                            0 (setq c 1)))))
                    (t 0))
                 0)
               (if (if (= bad 0) (if (/= r (vw-nil)) (> e (+ st len)) 0) 0)
                   (let* ((x (nl_tp_span_rec r (+ st len) s e props mode)))
                     (if (< x 0) (setq bad 1) (setq c (logior c x))))
                 0)
               (if (= bad 1) -1 c)))))))
    (defun nl_tp_span_run (stk sp resw)
      (let* ((root (heap-read-u64 stk (* (- sp 4) 8)))
             (sw (heap-read-u64 stk (* (- sp 3) 8)))
             (ew (heap-read-u64 stk (* (- sp 2) 8)))
             (props (heap-read-u64 stk (* (- sp 1) 8))))
        (if (if (vw-isnt fixnum sw) 1 (if (vw-isnt fixnum ew) 1 (if (< sw 1) 1 (<= ew sw)))) -3
          (if (/= (nl_tp_vec_len root) 6) -3
            (let* ((values (nl_cons_cdr_word props))
                   ;; The safe cdr returns 0 for a non-cons. Two conses
                   ;; ending in nil already prove a valid one-pair plist.
                   (single (if (= values 0) 0 (= (nl_cons_cdr_word values) (vw-nil)))))
              (if (if single 0 (= (nl_tp_plist_ok props) 0)) -3
                (let* ((s (vw-fixnum-sar sw)) (e (vw-fixnum-sar ew))
                       (probe (and single (= (nl_cons_car_word values) (vw-nil))))
                       (x (if probe
                              (nl_tp_span_rec root 0 s e (nl_cons_car_ptr props) 2)
                            (nl_tp_span_rec root 0 s e props 0))))
                  (if (< x 0) -3
                    (if (and probe (= x 0))
                        (seq (ptr-write-u64 resw 0 (vw-nil)) 0)
                      (let* ((y (nl_tp_span_rec root 0 s e props 1)))
                        (seq (ptr-write-u64 resw 0 (if (> y 0) (vw-t) (vw-nil))) 0)))))))))))
    (defun nl_tp_attach_slow_w (args env)
      (let* ((buf (alloc-bytes 48 8)))
        (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126)
             (ptr-write-u64 (+ buf 8) 0 7161132925691195508)
             (ptr-write-u64 (+ buf 16) 0 7310016635638787432)
             (ptr-write-u64 (+ buf 24) 0 6644590)
             (nl_buf_delegate args env buf 27))))
    (defun nl_tp_attach_prim_w (args env)
      (let* ((stk (alloc-bytes 24 8)) (res (alloc-bytes 8 8)))
        (if (= (m5_list_len args 0) 3)
            (seq
             (ptr-write-u64 stk 0 (wf_arg_word args 0))
             (ptr-write-u64 stk 8 (wf_arg_word args 1))
             (ptr-write-u64 stk 16 (wf_arg_word args 2))
             (if (= (nl_tp_attach_run stk 3 res) 0)
                 (heap-read-u64 res 0)
               (nl_tp_attach_slow_w args env)))
          (nl_tp_attach_slow_w args env))))
    (defun nl_tp_span_slow_w (args env)
      (let* ((buf (alloc-bytes 48 8)))
        (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126)
             (ptr-write-u64 (+ buf 8) 0 3273661114741518452)
             (ptr-write-u64 (+ buf 16) 0 7164775599194924402)
             (ptr-write-u64 (+ buf 24) 0 101)
             (nl_buf_delegate args env buf 25))))
    (defun nl_tp_span_prim_w (args env)
      (let* ((stk (alloc-bytes (vw-slot) 8)) (res (alloc-bytes 8 8)))
        (if (= (m5_list_len args 0) 4)
            (seq
             (ptr-write-u64 stk 0 (wf_arg_word args 0))
             (ptr-write-u64 stk 8 (wf_arg_word args 1))
             (ptr-write-u64 stk 16 (wf_arg_word args 2))
             (ptr-write-u64 stk 24 (wf_arg_word args 3))
             (if (= (nl_tp_span_run stk 4 res) 0)
                 (heap-read-u64 res 0)
               (nl_tp_span_slow_w args env)))
          (nl_tp_span_slow_w args env))))
    ;; proptree3: `nelisp--tp-seek' (id 72, ROOT LO HI PROP VALUE DIFFERENT CATEGORY), the walk of
    ;; GNU Ftext_property_any / Ftext_property_not_all (textprop.c) over the intervals of the tree
    ;; ROOT that overlap [LO, HI), in order.  Answers the tree offset of the first interval whose PROP
    ;; is `eq' to VALUE (DIFFERENT nil) or not `eq' (DIFFERENT non-nil), clipped to LO, else nil.
    ;; CATEGORY is the symbol `category'.  Read-only: it allocates nothing on the heap, calls no
    ;; function that can reach a safepoint and writes only the result word and its own scratch path of
    ;; left-spine ancestors (at most 120 deep).  It answers -3 (the Lisp reference
    ;; `nelisp--tp-seek-reference' runs from the start) for a range that is not 0 <= LO < HI in
    ;; fixnums, a node that is not a six-slot vector with fixnum length and total, a tree deeper
    ;; than the path, a plist that is improper where the walk must read it, a plist longer than
    ;; 4000 pairs, and a `category' key before PROP, because GNU textget then reads the symbol's
    ;; plist.  The caller does not call it when `default-text-properties' or a
    ;; `char-property-alias-alist' entry for PROP can matter.  `eq' is `wf_bytecode_w_eqw', the
    ;; word compare of the `eq' opcode.
    ;; One plist: 1 when the interval matches, 0 when not, -1 to decline.
    (defun nl_tp_seek_plist (pl prop value diff cat)
      ;; PLAIN: PROP and CATEGORY are symbol objects (kind 4).  Such a key and another one are
      ;; eq only as the same word, which needs no call.
      (let* ((tail pl) (steps 0) (st 0) (actual (vw-nil))
             (plain (if (vw-is symbol prop)
                        (if (vw-is symbol cat)
                            (if (= (logand (ptr-read-u8 (vw-addr symbol prop) 0) 63) 4)
                                (if (= (logand (ptr-read-u8 (vw-addr symbol cat) 0) 63) 4) 1 0)
                              0)
                          0)
                      0)))
        (seq
         (while (if (= st 0) (= (nl_val_tag tail) 7) 0)
           (let* ((k (nl_cons_car_word tail)) (dc (nl_cons_cdr_word tail))
                  (other (if (= plain 0) 0
                           (if (= k prop) 0
                             (if (= k cat) 0
                               (if (vw-is symbol k)
                                   (if (= (logand (ptr-read-u8 (vw-addr symbol k) 0) 63) 4) 1 0)
                                 0))))))
             (if (= (if (= other 1) 0 (wf_bytecode_w_eqw k prop)) 1)
                 (seq (setq st 1)
                      (if (= (nl_val_tag dc) 7) (setq actual (nl_cons_car_word dc))
                        (if (= (nl_val_tag dc) 0) (setq actual (vw-nil)) (setq st 2))))
               (if (= (if (= other 1) 0 (wf_bytecode_w_eqw k cat)) 1) (setq st 2)
                 (if (> steps 4000) (setq st 2)
                   (if (= (nl_val_tag dc) 7)
                       (seq (setq steps (+ steps 1)) (setq tail (nl_cons_cdr_word dc)))
                     (if (= (nl_val_tag dc) 0) (setq tail (vw-nil)) (setq st 2))))))))
         (if (= st 2) -1
           (let* ((same (if (= actual value) 1 (wf_bytecode_w_eqw actual value))))
             (if (= diff 0) same (- 1 same)))))))
    (defun nl_tp_seek_run (stk sp resw)
      (let* ((root (heap-read-u64 stk (* (- sp 7) 8)))
             (low (heap-read-u64 stk (* (- sp 6) 8)))
             (how (heap-read-u64 stk (* (- sp 5) 8)))
             (prop (heap-read-u64 stk (* (- sp 4) 8)))
             (value (heap-read-u64 stk (* (- sp 3) 8)))
             (dw (heap-read-u64 stk (* (- sp 2) 8)))
             (cat (heap-read-u64 stk (* (- sp 1) 8))))
        (if (if (vw-isnt fixnum low) 1 (if (vw-isnt fixnum how) 1 (if (< low 1) 1 (<= how low)))) -3
          (if (/= (nl_tp_vec_len root) 6) -3
            (let* ((lo (vw-fixnum-sar low)) (hi (vw-fixnum-sar how)) (diff (if (= dw (vw-nil)) 0 1)) (path (alloc-bytes 1024 8))
                   (n root) (base 0) (pc 0) (node 0) (start 0) (bad 0) (hit -1))
              (seq
               ;; The interval that contains LO, with the ancestors on whose left it lies.
               (while (if (= node 0) (if (= bad 0) (/= n (vw-nil)) 0) 0)
                 (if (/= (nl_tp_vec_len n) 6) (setq bad 1)
                   (let* ((l (nl_tp_slot n 0)) (r (nl_tp_slot n 1)) (lenw (nl_tp_slot n 2))
                          (lt (nl_tp_left_total l)))
                     (if (if (< lt 0) 1 (vw-isnt fixnum lenw)) (setq bad 1)
                       (let* ((len (vw-fixnum-sar lenw)))
                         (if (< lo (+ base lt))
                             (if (>= pc 120) (setq bad 1)
                               (seq (ptr-write-u64 path (* pc 8) n) (setq pc (+ pc 1)) (setq n l)))
                           (if (if (< lo (+ (+ base lt) len)) 1 (= r (vw-nil)))
                               (seq (setq node n) (setq start (+ base lt)))
                             (seq (setq base (+ (+ base lt) len)) (setq n r)))))))))
               ;; In-order over the intervals that start before HI.
               (while (if (= bad 0) (if (/= node 0) (< start hi) 0) 0)
                 (if (/= (nl_tp_vec_len node) 6) (setq bad 1)
                   (let* ((lenw (nl_tp_slot node 2)))
                     (if (vw-isnt fixnum lenw) (setq bad 1)
                       (let* ((m (nl_tp_seek_plist (nl_tp_slot node 3) prop value diff cat)))
                         (if (< m 0) (setq bad 1)
                           (if (= m 1) (seq (setq hit (if (> start lo) start lo)) (setq node 0))
                             (let* ((next (+ start (vw-fixnum-sar lenw))))
                               (seq
                                (setq start next)
                                (if (>= next hi) (setq node 0)
                                  (let* ((r (nl_tp_slot node 1)))
                                    (if (/= r (vw-nil))
                                        (let* ((c r) (ok 1))
                                          (seq
                                           (while (if (= ok 1) (/= c (vw-nil)) 0)
                                             (if (/= (nl_tp_vec_len c) 6) (setq ok 0)
                                               (let* ((cl (nl_tp_slot c 0)))
                                                 (if (= cl (vw-nil)) (seq (setq node c) (setq c (vw-nil)))
                                                   (if (>= pc 120) (setq ok 0)
                                                     (seq (ptr-write-u64 path (* pc 8) c) (setq pc (+ pc 1))
                                                          (setq c cl)))))))
                                           (if (= ok 0) (setq bad 1) 0)))
                                      (if (= pc 0) (setq node 0)
                                        (seq (setq pc (- pc 1))
                                             (setq node (heap-read-u64 path (* pc 8)))))))))))))))))
               (if (= bad 1) -3
                 (seq (ptr-write-u64 resw 0 (if (< hit 0) (vw-nil) (vw-fixnum-shl hit))) 0))))))))
    (defun nl_tp_seek_slow_w (args env)
      (let* ((buf (alloc-bytes 48 8)))
        (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126)
             (ptr-write-u64 (+ buf 8) 0 3272821040613257332)
             (ptr-write-u64 (+ buf 16) 0 7164775599194924402)
             (ptr-write-u64 (+ buf 24) 0 101)
             (nl_buf_delegate args env buf 25))))
    (defun nl_tp_seek_prim_w (args env)
      (let* ((stk (alloc-bytes 56 8)) (res (alloc-bytes 8 8)))
        (if (= (m5_list_len args 0) 7)
            (seq
             (ptr-write-u64 stk 0 (wf_arg_word args 0))
             (ptr-write-u64 stk 8 (wf_arg_word args 1))
             (ptr-write-u64 stk 16 (wf_arg_word args 2))
             (ptr-write-u64 stk 24 (wf_arg_word args 3))
             (ptr-write-u64 stk 32 (wf_arg_word args 4))
             (ptr-write-u64 stk 40 (wf_arg_word args 5))
             (ptr-write-u64 stk 48 (wf_arg_word args 6))
             (if (= (nl_tp_seek_run stk 7 res) 0)
                 (heap-read-u64 res 0)
               (nl_tp_seek_slow_w args env)))
          (nl_tp_seek_slow_w args env))))
    (defun nl_tp_slow_w (args env)
      (let* ((buf (alloc-bytes 48 8)))
        (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126)
             (ptr-write-u64 (+ buf 8) 0 3270860628342698100)
             (ptr-write-u64 (+ buf 16) 0 7164775599194924402)
             (ptr-write-u64 (+ buf 24) 0 101)
             (nl_buf_delegate args env buf 25))))
    (defun nl_tp_prim_w (args env)
      (let* ((stk (alloc-bytes 24 8)) (res (alloc-bytes 8 8)))
        (if (= (m5_list_len args 0) 3)
            (seq
             (ptr-write-u64 stk 0 (wf_arg_word args 0))
             (ptr-write-u64 stk 8 (wf_arg_word args 1))
             (ptr-write-u64 stk 16 (wf_arg_word args 2))
             (if (= (nl_tp_find_run stk 3 res) 0)
                 (heap-read-u64 res 0)
               (nl_tp_slow_w args env)))
          (nl_tp_slow_w args env))))
    ;; textprop1: the whole text-property write (textprop.c add_text_properties_1,
    ;; set_text_properties_1, Fremove_text_properties and the modification state, undo
    ;; records included) for the common shapes.  KIND 0 `put-text-property', 1
    ;; `add-text-properties', 2 `set-text-properties', 3 `remove-text-properties', 4
    ;; `remove-list-of-text-properties', 5 `add-face-text-property'.  Everything is
    ;; checked before the first change; anything else (hooks to run, read-only or
    ;; special keys, a marker position, a first change, an object without intervals)
    ;; is declined with 0 and the Lisp reference `nelisp--tpw-*' does the whole call.
    ;; GATE is `nelisp--tp-gate': `emacs-buffer-builtins--edit-gate' and then the
    ;; symbols listed there.  Slots used by number: 1-6, 8-12, 16-20 as in the edit
    ;; gate, then 21 string table, 22 string runs, 23 inhibit-read-only, 24
    ;; char-property-alias-alist, 25 default-text-properties, 26 char tick
    ;; snapshots, 27 char-props-seen, 28 buffer-file-truename, 29 and 30 the stock
    ;; undo-auto definitions, 31 and 32 their symbols, 33 `plain', 34-38 the keys
    ;; `modification-hooks' `read-only' `category' `syntax-table' `field'.
    (defun nl_tpw_eq (a b) (if (= a b) 1 (if (= (bf_eq2 a b) 1) 1 0)))
    (defun nl_tpw_cdr (w) (if (= w 0) (vw-nil) (if (= (nl_val_tag w) 7) (nl_cons_cdr_word w) (vw-nil))))
    (defun nl_tpw_car (w) (if (= w 0) (vw-nil) (if (= (nl_val_tag w) 7) (nl_cons_car_word w) (vw-nil))))
    ;; The tail of PLIST that starts at KEY, or 0.
    (defun nl_tpw_find (plist key)
      (let* ((tail plist) (found 0))
        (seq
         (while (if (= found 0) (= (nl_val_tag tail) 7) 0)
           (if (= (nl_tpw_eq (nl_cons_car_word tail) key) 1) (setq found tail)
             (setq tail (nl_tpw_cdr (nl_cons_cdr_word tail)))))
         found)))
    ;; 1 when PLIST lacks KEY with an `eq' VAL.
    (defun nl_tpw_lacks1 (plist key val)
      (let* ((tail (nl_tpw_find plist key)))
        (if (= tail 0) 1 (if (= (nl_tpw_eq (nl_tpw_car (nl_tpw_cdr tail)) val) 1) 0 1))))
    (defun nl_tpw_lacks (plist props)
      (let* ((p props) (lacks 0))
        (seq
         (while (if (= lacks 0) (= (nl_val_tag p) 7) 0)
           (let* ((vc (nl_cons_cdr_word p)))
             (seq (setq lacks (nl_tpw_lacks1 plist (nl_cons_car_word p) (nl_tpw_car vc)))
                  (setq p (nl_tpw_cdr vc)))))
         lacks)))
    ;; 1 when KEY is one of KEYS (a plist when PLISTP, else a list).
    (defun nl_tpw_listed (key keys plistp)
      (let* ((p keys) (found 0))
        (seq
         (while (if (= found 0) (= (nl_val_tag p) 7) 0)
           (seq (setq found (nl_tpw_eq (nl_cons_car_word p) key))
                (setq p (if (= plistp 1) (nl_tpw_cdr (nl_cons_cdr_word p)) (nl_cons_cdr_word p)))))
         found)))
    (defun nl_tpw_has (plist keys plistp)
      (let* ((p keys) (found 0))
        (seq
         (while (if (= found 0) (= (nl_val_tag p) 7) 0)
           (seq (setq found (if (= (nl_tpw_find plist (nl_cons_car_word p)) 0) 0 1))
                (setq p (if (= plistp 1) (nl_tpw_cdr (nl_cons_cdr_word p)) (nl_cons_cdr_word p)))))
         found)))
    ;; 1 when a key of LIST (a plist when PLISTP) occurs twice: the Lisp
    ;; reference records such a write key by key.
    (defun nl_tpw_dups (list plistp)
      (let* ((p list) (found 0))
        (seq
         (while (if (= found 0) (= (nl_val_tag p) 7) 0)
           (let* ((key (nl_cons_car_word p)))
             (seq (setq p (if (= plistp 1) (nl_tpw_cdr (nl_cons_cdr_word p)) (nl_cons_cdr_word p)))
                  (setq found (nl_tpw_listed key p plistp)))))
         found)))
    ;; 1 when KEY is a key whose text needs Lisp in a buffer.
    (defun nl_tpw_special (gate key)
      (if (= (nl_tpw_eq key (nl_vector_slot_word gate 34)) 1) 1
        (if (= (nl_tpw_eq key (nl_vector_slot_word gate 35)) 1) 1
          (if (= (nl_tpw_eq key (nl_vector_slot_word gate 36)) 1) 1
            (if (= (nl_tpw_eq key (nl_vector_slot_word gate 37)) 1) 1
              (nl_tpw_eq key (nl_vector_slot_word gate 38)))))))
    (defun nl_tpw_special_list (gate list step2)
      (let* ((p list) (found 0))
        (seq
         (while (if (= found 0) (= (nl_val_tag p) 7) 0)
           (seq (setq found (nl_tpw_special gate (nl_cons_car_word p)))
                (setq p (if (= step2 1) (nl_tpw_cdr (nl_cons_cdr_word p)) (nl_cons_cdr_word p)))))
         found)))
    ;; 1 when LIST is nil-terminated and at most 64 long.
    (defun nl_tpw_list_ok (list)
      (let* ((p list) (n 0))
        (seq
         (while (if (= (nl_val_tag p) 7) (< n 65) 0)
           (seq (setq p (nl_cons_cdr_word p)) (setq n (+ n 1))))
         (if (= p (vw-nil)) (if (< n 65) 1 0) 0))))
    ;; Over the intervals of N (starting at BASE) that overlap [S, E): OP 0 is 1
    ;; when one is unsound (or, with A the gate, holds a special key), OP 1 when
    ;; one lacks key A with value B, OP 2 lacks some pair of the plist A, OP 3 has
    ;; some key of A (a plist when B is 1).
    (defun nl_tpw_any (n base s e op a b)
      (if (= (nl_gb_tp_node_ok n) 0) 1
        (let* ((l (nl_tp_slot n 0)) (st (+ base (nl_tp_left_total l)))
               (len (vw-fixnum-sar (nl_tp_slot n 2))) (hit 0))
          (seq
           (if (if (/= l (vw-nil)) (< s st) 0)
               (setq hit (nl_tpw_any l base s e op a b)) 0)
           (if (if (= hit 0) (if (< st e) (> (+ st len) s) 0) 0)
               (let* ((pl (nl_tp_slot n 3)))
                 (setq hit
                       (if (= op 0)
                           (if (= (nl_tp_plist_ok pl) 0) 1
                             (if (= a 0) 0 (nl_tpw_special_list a pl 1)))
                         (if (= op 1) (nl_tpw_lacks1 pl a b)
                           (if (= op 2) (nl_tpw_lacks pl a)
                             (nl_tpw_has pl a b))))))
             0)
           (if (if (= hit 0) (if (/= (nl_tp_slot n 1) (vw-nil)) (> e (+ st len)) 0) 0)
               (setq hit (nl_tpw_any (nl_tp_slot n 1) (+ st len) s e op a b)) 0)
           hit))))
    ;; The node of N that holds offset K; its start offset goes to OUT.
    (defun nl_tpw_at (n base k out)
      (let* ((node n) (b base) (res 0))
        (seq
         (while (= res 0)
           (let* ((l (nl_tp_slot node 0)) (st (+ b (nl_tp_left_total l)))
                  (end (+ st (vw-fixnum-sar (nl_tp_slot node 2)))))
             (if (< k st) (setq node l)
               (if (if (< k end) 1 (= (nl_tp_slot node 1) (vw-nil)))
                   (seq (ptr-write-u64 out 0 st) (setq res node))
                 (seq (setq b end) (setq node (nl_tp_slot node 1)))))))
         res)))
    ;; A fresh copy of the proper list LIST.
    (defun nl_tpw_copy (list)
      (if (/= (nl_val_tag list) 7) (vw-nil)
        (let* ((head (nl_ec_cons (nl_cons_car_word list) (vw-nil))) (tail head)
               (rest (nl_cons_cdr_word list)))
          (seq
           (while (= (nl_val_tag rest) 7)
             (let* ((cell (nl_ec_cons (nl_cons_car_word rest) (vw-nil))))
               (seq (wf_dirty_escape) (cons-set-cdr tail cell)
                    (setq tail cell) (setq rest (nl_cons_cdr_word rest)))))
           head))))
    ;; An interval node of LEN characters with a copy of PLIST; OUT gives the
    ;; priority a value (tree shape is not observable).
    (defun nl_tpw_node (len plist)
      (let* ((pl (nl_tpw_copy plist)) (box (nl_alloc_vector_uninit 6))
             (h1 (logand (* (logand (shr box 4) 2147483647) 2654435761) 2147483647))
             (h2 (logand (* (logxor h1 (shr h1 15)) 2246822519) 2147483647))
             (prio (logxor h2 (shr h2 13))))
        (seq (ptr-write-u64 box 8 (vw-nil))
             (ptr-write-u64 box 16 (vw-nil))
             (ptr-write-u64 box 24 (vw-fixnum-shl len))
             (ptr-write-u64 box 32 pl)
             (ptr-write-u64 box 40 (vw-fixnum-shl len))
             (ptr-write-u64 box 48 (vw-fixnum-shl prio))
             (vw-ref vectorlike box))))
    ;; Split at offset K (GNU split_interval_right and copy_properties).  The new
    ;; root, or 0.  `nl_gb_tp_attach_ok' has already checked the path.
    (defun nl_tpw_cut (root k stk)
      (let* ((out (alloc-bytes 8 8)) (n (nl_tpw_at root 0 k out))
             (fs (ptr-read-u64 out 0)) (end (+ fs (vw-fixnum-sar (nl_tp_slot n 2)))))
        (if (if (<= k fs) 1 (>= k end)) root
          (let* ((m (nl_tpw_node (- end k) (nl_tp_slot n 3))))
            (seq (ptr-write-u64 stk 0 root)
                 (ptr-write-u64 stk 8 (vw-fixnum-shl k))
                 (ptr-write-u64 stk 16 m)
                 (if (= (nl_tp_attach_run stk 3 out) 0) (ptr-read-u64 out 0) 0))))))
    ;; Add DELTA to the length of the node that holds offset K, and to the totals
    ;; on the way to it.
    (defun nl_tpw_grow (n k delta)
      (let* ((l (nl_tp_slot n 0)) (lt (nl_tp_left_total l)) (len (vw-fixnum-sar (nl_tp_slot n 2))))
        (seq
         (if (< k lt) (nl_tpw_grow l k delta)
           (if (>= k (+ lt len)) (nl_tpw_grow (nl_tp_slot n 1) (- (- k lt) len) delta)
             (nl_tp_vset n 2 (vw-fixnum-shl (+ len delta)))))
         (nl_tp_fix n))))
    (defun nl_tpw_keyword_p (w)
      (if (vw-isnt symbol w) 0
        (let* ((kind (logand (ptr-read-u64 (vw-addr symbol w) 0) 63)))
          (if (if (= kind 4) 1 (= kind 16)) (nl_sym_object_keyword_p w) 0))))
    ;; GNU add_properties with a set_type for the face value OLD and NEW; MODE 1
    ;; appends, 2 prepends.
    (defun nl_tpw_combine (old new mode)
      (if (if (= (nl_val_tag old) 7) (= (nl_tpw_keyword_p (nl_cons_car_word old)) 0) 0)
          (if (= mode 2) (nl_ec_cons new old)
            (let* ((copy (nl_tpw_copy old)) (tail copy) (last (nl_ec_cons new (vw-nil))))
              (seq (while (= (nl_val_tag (nl_cons_cdr_word tail)) 7)
                     (setq tail (nl_cons_cdr_word tail)))
                   (wf_dirty_escape)
                   (cons-set-cdr tail last)
                   copy)))
        (if (= mode 2) (nl_ec_cons new (nl_ec_cons old (vw-nil)))
          (nl_ec_cons old (nl_ec_cons new (vw-nil))))))
    ;; Set KEY to VAL on the node N, combining a different value when MODE is set.
    (defun nl_tpw_set1 (n key val mode)
      (let* ((tail (nl_tpw_find (nl_tp_slot n 3) key)))
        (if (= tail 0)
            (let* ((inner (nl_ec_cons val (nl_tp_slot n 3)))
                   (cell (nl_ec_cons key inner)))
              (nl_tp_vset n 3 cell))
          (let* ((vc (nl_cons_cdr_word tail)))
            (if (if (= (nl_val_tag vc) 7) (= (nl_tpw_eq (nl_cons_car_word vc) val) 0) 0)
                (let* ((v (if (= mode 0) val (nl_tpw_combine (nl_cons_car_word vc) val mode))))
                  (seq (wf_dirty_fx_object vc) (cons-set-car vc v)))
              0)))))
    ;; Unlink the properties named by KEYS from the plist of N.
    (defun nl_tpw_drop (n keys plistp)
      (let* ((tail (nl_tp_slot n 3)) (previous 0))
        (while (= (nl_val_tag tail) 7)
          (let* ((vc (nl_cons_cdr_word tail)) (next (nl_tpw_cdr vc)))
            (seq
             (if (= (nl_tpw_listed (nl_cons_car_word tail) keys plistp) 1)
                 (if (= previous 0) (nl_tp_vset n 3 next)
                   (seq (wf_dirty_fx_object previous) (cons-set-cdr previous next)))
               (setq previous vc))
             (setq tail next))))))
    ;; Change every node of N overlapping [S, E): OP 0 set key A to B, OP 2 add the
    ;; plist A (mode B), OP 3 drop the keys A (a plist when B is 1).
    (defun nl_tpw_apply (n base s e op a b)
      (let* ((l (nl_tp_slot n 0)) (st (+ base (nl_tp_left_total l)))
             (len (vw-fixnum-sar (nl_tp_slot n 2))))
        (seq
         (if (if (/= l (vw-nil)) (< s st) 0) (nl_tpw_apply l base s e op a b) 0)
         (if (if (< st e) (> (+ st len) s) 0)
             (if (= op 0) (nl_tpw_set1 n a b 0)
               (if (= op 3) (nl_tpw_drop n a b)
                 (let* ((p a))
                   (while (= (nl_val_tag p) 7)
                     (let* ((vc (nl_cons_cdr_word p)))
                       (seq (nl_tpw_set1 n (nl_cons_car_word p) (nl_tpw_car vc) b)
                            (setq p (nl_tpw_cdr vc))))))))
           0)
         (if (if (/= (nl_tp_slot n 1) (vw-nil)) (> e (+ st len)) 0)
             (nl_tpw_apply (nl_tp_slot n 1) (+ st len) s e op a b) 0))))
    ;; One undo record (nil KEY OLD BEG . END) in front of ACC.
    (defun nl_tpw_record (acc key old beg end)
      (nl_ec_cons (nl_ec_cons (vw-nil) (nl_ec_cons key (nl_ec_cons old (nl_ec_cons beg end)))) acc))
    ;; The records of one interval, as `emacs-buffer-builtins--native-property-undo-records'.
    ;; KIND is the public function.  A (and B for `put') is the payload.
    (defun nl_tpw_records (acc old beg end kind a b)
      (let* ((r acc))
        (seq
         (if (= kind 2)
             (let* ((tail old))
               (while (= (nl_val_tag tail) 7)
                 (let* ((key (nl_cons_car_word tail)) (vc (nl_cons_cdr_word tail))
                        (new (nl_tpw_find a key)))
                   (seq
                    (if (if (= new 0) 1
                          (= (nl_tpw_eq (nl_tpw_car vc) (nl_tpw_car (nl_tpw_cdr new))) 0))
                        (setq r (nl_tpw_record r key (nl_tpw_car vc) beg end)) 0)
                    (setq tail (nl_tpw_cdr vc))))))
           0)
         (if (= kind 0)
             (let* ((prev (nl_tpw_find old a))
                    (pv (nl_tpw_car (nl_tpw_cdr prev))))
               (if (if (= prev 0) 1 (= (nl_tpw_eq b pv) 0))
                   (setq r (nl_tpw_record r a (if (= prev 0) (vw-nil) pv) beg end)) 0))
           (let* ((tail a))
             (while (= (nl_val_tag tail) 7)
               (let* ((key (nl_cons_car_word tail)) (vc (nl_cons_cdr_word tail))
                      (prev (nl_tpw_find old key))
                      (pv (if (= prev 0) (vw-nil) (nl_tpw_car (nl_tpw_cdr prev)))))
                 (seq
                  (if (if (= kind 4) (/= prev 0)
                        (if (= kind 3) (/= prev 0)
                          (if (= kind 2) (= prev 0)
                            (if (= prev 0) 1 (= (nl_tpw_eq (nl_tpw_car vc) pv) 0)))))
                      (setq r (nl_tpw_record r key pv beg end)) 0)
                  (setq tail (if (= kind 4) vc (nl_tpw_cdr vc))))))))
         r)))
    (defun nl_tpw_runs (n base s e kind a b acc)
      (let* ((l (nl_tp_slot n 0)) (st (+ base (nl_tp_left_total l)))
             (len (vw-fixnum-sar (nl_tp_slot n 2))) (r acc))
        (seq
         (if (if (/= l (vw-nil)) (< s st) 0) (setq r (nl_tpw_runs l base s e kind a b r)) 0)
         (if (if (< st e) (> (+ st len) s) 0)
             (let* ((nx (+ st len))
                    (lo (if (> st s) st s)) (hi (if (< nx e) nx e))
                    (old (if (if (= kind 2) (if (< st s) 1 (> nx e)) 0) (vw-nil) (nl_tp_slot n 3))))
               (setq r (nl_tpw_records r old (vw-fixnum-shl (+ lo 1)) (vw-fixnum-shl (+ hi 1))
                                       kind a b)))
           0)
         (if (if (/= (nl_tp_slot n 1) (vw-nil)) (> e (+ st len)) 0)
             (setq r (nl_tpw_runs (nl_tp_slot n 1) (+ st len) s e kind a b r)) 0)
         r)))
    (defun nl_tpw_val (env gate i out) (nl_ec_val env gate i out))
    ;; The value of KEY in the hash table TABLE, nil when absent, 0 when unsure.
    (defun nl_tpw_get (table key)
      (if (vw-isnt vectorlike-only table) 0 (extern-call nl_directcall_hash_get_leaf_w key table (vw-nil))))
    (defun nl_tpw_fn (gate i) (ptr-read-u64 (vw-addr vectorlike-only (nl_vector_slot_word gate i)) 24))
    ;; The checks of a change in the current buffer B (record R): 1 when nothing has
    ;; to run Lisp.  Sets no state.
    (defun nl_tpw_buffer_ok (env gate out b r)
      (let* ((iro (nl_tpw_val env gate 23 out)))
        (if (if (/= iro (vw-nil)) (if (/= iro 0) (/= (nl_val_tag iro) 7) 0) 0) 1
          (if (= (nl_tpw_val env gate 1 out) (vw-nil)) 1 0))))
    ;; No state that a change has to update in Lisp: alias and default
    ;; properties, indirect buffers, deferred after-change and insert hooks.
    (defun nl_tpw_plain_state (env gate out)
      (if (= (nl_tpw_val env gate 3 out) (vw-nil))
          (if (= (nl_tpw_val env gate 4 out) (vw-nil))
              (if (= (nl_tpw_val env gate 5 out) (vw-nil))
                  (if (= (nl_tpw_val env gate 6 out) (vw-nil))
                      (if (= (nl_tpw_val env gate 24 out) (vw-nil))
                          (if (= (nl_tpw_val env gate 25 out) (vw-nil)) 1 0) 0) 0) 0) 0) 0))
    (defun nl_tpw_quiet (env gate out r)
      (let* ((ih (nl_tpw_val env gate 8 out)))
        (if (= ih 0) 0
          (if (/= ih (vw-nil)) 1
            (if (= (nl_tpw_val env gate 9 out) (vw-nil))
                (if (= (nl_tpw_val env gate 10 out) (vw-nil))
                    (if (= (nl_tpw_val env gate 11 out) (vw-nil))
                        (if (= (nl_tpw_val env gate 2 out) (vw-nil))
                            (if (= (ptr-read-u64 r 56) (vw-nil))
                                (if (= (nl_tpw_val env gate 28 out) (vw-nil)) 1 0) 0) 0) 0) 0) 0)))))
    ;; The undo list to prepend the records to: t when nothing is recorded, 0 to
    ;; decline.
    (defun nl_tpw_undo_list (env gate out b r)
      (let* ((list (nl_tpw_val env gate 12 out)))
        (if (if (= list (vw-t)) 1 (= list 0)) list
          (if (= (nl_ec_cell env (nl_vector_slot_word gate 12)) 0) 0
            (if (= (nl_ec_modified env gate out b r) 0) 0
              (if (= (nl_ec_memq (nl_tpw_val env gate 16 out) b) 0) 0
                (let* ((timer (nl_tpw_val env gate 17 out)))
                  (if (if (= timer 0) 1 (= timer (vw-nil))) 0
                    (if (/= (nl_tpw_fn gate 31) (nl_tpw_val env gate 29 out)) 0
                      (if (/= (nl_tpw_fn gate 32) (nl_tpw_val env gate 30 out)) 0 list))))))))))
    ;; The record of the buffer's extension, or 0; its base buffer must be nil.
    (defun nl_tpw_ext (env gate out b)
      (let* ((ext (nl_tpw_get (nl_tpw_val env gate 20 out) b)))
        (if (if (= ext 0) 1 (= ext (vw-nil))) 0
          (if (/= (nl_record_slot_word ext 6) (vw-nil)) 0
            (if (vw-isnt fixnum (nl_record_slot_word ext 4)) 0
              (if (vw-isnt fixnum (nl_record_slot_word ext 8)) 0 ext))))))
    (defun nl_tpw_snapshot (env gate out b)
      (let* ((snap (nl_tpw_get (nl_tpw_val env gate 26 out) b)))
        (if (= snap 0) 0 (if (= (nl_val_tag snap) 7) snap 0))))
    (defun nl_tpw_record_set (rec k val)
      (seq (wf_dirty_escape) (ptr-write-u64 (+ (+ (nl_word_payload rec) 16) (* k 8)) 0 val)))
    ;; emacs-buffer-builtins--note-property-commit.
    (defun nl_tpw_note (ext snap r)
      (let* ((tick (ptr-read-u64 r 96)) (delta (nl_record_slot_word ext 8)))
        (seq
         (if (= (nl_record_slot_word ext 3) (vw-nil)) 0 (nl_tpw_record_set ext 3 3))
         (nl_tpw_record_set ext 4 (+ (nl_record_slot_word ext 4) 4))
         (if (= (nl_cons_car_word snap) tick) 0
           (seq (wf_dirty_fx_object snap) (cons-set-car snap tick)
                (cons-set-cdr snap delta)))
         (nl_tpw_record_set ext 8 (+ delta 4)))))
    ;; Split at S and E, then change [S, E).  The new root, or 0 with the tree
    ;; semantically unchanged.  OP as `nl_tpw_apply' and 4 for `set'.
    (defun nl_tpw_change (root s e op a b)
      (let* ((stk (alloc-bytes 24 8)) (out (alloc-bytes 8 8))
             (first (nl_tpw_at root 0 s out)) (fs (ptr-read-u64 out 0))
             (last (nl_tpw_at root 0 (- e 1) out)) (ls (ptr-read-u64 out 0))
             (le (+ ls (vw-fixnum-sar (nl_tp_slot last 2))))
             (cut-first (if (< fs s) (if (= op 4) 1 (nl_tpw_wants first op a b)) 0))
             (cut-last (if (> le e) (if (= op 4) 1 (nl_tpw_wants last op a b)) 0))
             (nr root))
        (seq
         (if (= cut-first 1) (setq nr (nl_tpw_cut nr s stk)) 0)
         (if (if (/= nr 0) (= cut-last 1) 0)
             ;; The part before E gets the copy (GNU split_interval_left):
             ;; exchange the two lists, so that one which the caller holds
             ;; for a position from E on keeps its contents.
             (seq (setq nr (nl_tpw_cut nr e stk))
                  (if (= nr 0) 0
                    (let* ((l (nl_tpw_at nr 0 (- e 1) out))
                           (r (nl_tpw_at nr 0 e out))
                           (p (nl_tp_slot r 3)))
                      (seq (nl_tp_vset r 3 (nl_tp_slot l 3))
                           (nl_tp_vset l 3 p)))))
           0)
         (if (= nr 0) 0
           (if (= op 4) (nl_tpw_replace nr s e a)
             (seq (nl_tpw_apply nr 0 s e op a b) nr))))))
    ;; 1 when the interval N has to change.
    (defun nl_tpw_wants (n op a b)
      (let* ((pl (nl_tp_slot n 3)))
        (if (= op 0) (nl_tpw_lacks1 pl a b)
          (if (= op 2) (nl_tpw_lacks pl a) (nl_tpw_has pl a b)))))
    ;; GNU set_text_properties_1: the intervals of [S, E), split at both ends,
    ;; become one with a copy of PROPS.
    (defun nl_tpw_replace (root s e props)
      (let* ((out (alloc-bytes 8 8)) (nr root) (n (nl_tpw_at nr 0 s out))
             (len (vw-fixnum-sar (nl_tp_slot n 2))))
        (seq
         (nl_tp_vset n 3 (nl_tpw_copy props))
         (while (< len (- e s))
           (let* ((next (nl_tpw_at nr 0 (+ s len) out))
                  (cnt (vw-fixnum-sar (nl_tp_slot next 2))))
             (seq (setq nr (nl_gb_tp_del nr (+ s len) cnt))
                  (nl_tpw_grow nr s cnt)
                  (setq len (+ len cnt)))))
         nr)))
    ;; 1 when the path to the interval of offset K, which `nl_tp_attach_run' walks
    ;; and rotates, is sound.
    (defun nl_tpw_path_ok (n k depth)
      (if (= n (vw-nil)) 1
        (if (> depth 64) 0
          (if (= (nl_gb_tp_node_ok n) 0) 0
            (let* ((lt (nl_tp_left_total (nl_tp_slot n 0))) (end (+ lt (vw-fixnum-sar (nl_tp_slot n 2)))))
              (if (< k lt) (nl_tpw_path_ok (nl_tp_slot n 0) k (+ depth 1))
                (if (>= k end) (nl_tpw_path_ok (nl_tp_slot n 1) (- k end) (+ depth 1))
                  (nl_gb_tp_spine_ok (nl_tp_slot n 1) 0 depth))))))))
    ;; The write itself on the tree ROOT of TOTAL characters over [S, E), in a
    ;; buffer when BUF is the buffer word, else in the string STR0.
    (defun nl_tpw_tree (env gate out kind b r str0 root total s e a val)
      (let* ((special (if (= b 0) 0 gate))
             (op (if (= kind 0) 0 (if (= kind 1) 2 (if (= kind 2) 4 (if (= kind 5) 2 3)))))
             (mode (if (= kind 5) val 0))
             (plistp (if (= kind 4) 0 1))
             (arg-b (if (= op 0) val (if (= op 2) mode plistp))))
        (if (/= (nl_tp_vec_len root) 6) 0
          (if (/= (nl_tp_left_total root) total) 0
            (if (= (nl_tpw_any root 0 s e 0 special 0) 1) 0
              (if (= (nl_tpw_path_ok root s 0) 0) 0
                (if (= (nl_tpw_path_ok root e 0) 0) 0
                  (let* ((changes (if (= op 4) 1
                                    (nl_tpw_any root 0 s e (if (= op 0) 1 op) a arg-b))))
                    (if (= changes 0)
                        (ptr-write-u64 out 0 (vw-nil))
                      (nl_tpw_commit env gate out kind op b r str0 root s e a val arg-b))))))))))
    (defun nl_tpw_commit (env gate out kind op b r str0 root s e a val arg-b)
      (let* ((list (vw-t)) (ext 0) (snap 0) (ok 1))
        (seq
         (if (/= b 0)
             (seq
              (setq ok (if (= (nl_tpw_plain_state env gate out) 1)
                           (if (= (nl_tpw_buffer_ok env gate out b r) 1) (nl_tpw_quiet env gate out r) 0)
                         0))
              (if (= ok 1) (setq list (nl_tpw_undo_list env gate out b r)) 0)
              (if (= list 0) (setq ok 0) 0)
              (if (= ok 1)
                  (seq (setq ext (nl_tpw_ext env gate out b))
                       (setq snap (nl_tpw_snapshot env gate out b))
                       (if (if (= ext 0) 1 (if (= snap 0) 1 (/= (nl_tpw_val env gate 27 out) (vw-t))))
                           (setq ok 0) 0))
                0))
           0)
         (if (= ok 0) 0
           (let* ((records (if (if (/= b 0) (/= list (vw-t)) 0)
                               (nl_tpw_runs root 0 s e kind a val 3)
                             (vw-nil)))
                  (nr (nl_tpw_change root s e op a arg-b)))
             (if (= nr 0) 0
               (seq
                (if (= b 0)
                    (if (= nr root) 0 (extern-call nl_ht_put_public_w str0 nr (nl_tpw_val env gate 21 out)))
                  (seq
                   (nl_gb_tp_set_root r nr)
                   (nl_tpw_note ext snap r)
                   (if (= records (vw-nil)) 0
                     (let* ((tail records))
                       (seq (while (= (nl_val_tag (nl_cons_cdr_word tail)) 7)
                              (setq tail (nl_cons_cdr_word tail)))
                            (wf_dirty_escape)
                            (cons-set-cdr tail list)
                            (extern-call wf_bytecode_w_local_set env
                                         (nl_vector_slot_word gate 12) records))))))
                (ptr-write-u64 out 0 (if (= kind 0) (vw-nil) (if (= kind 5) (vw-nil) (vw-t))))
                1)))))))
    ;; The value of `nelisp--tp-gate', or 0 when it is not the vector expected.
    (defun nl_tpw_gate (env)
      (let* ((buf (alloc-bytes 24 8)) (view (alloc-bytes (vw-slot) 8)) (out (alloc-bytes 8 8)))
        (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 28556934339457140)
             (nl_alloc_symbol buf 15 view)
             (let* ((sym (nl_buf_symobj view)))
               (if (= sym 0) 0
                 (if (/= (extern-call nl_gv_fast_s env sym out) 0) 0
                   (let* ((v (ptr-read-u64 out 0)))
                     (if (/= (nl_val_tag v) 8) 0
                       (if (< (nl_vector_length v) 40) 0 v)))))))))
    ;; The write of KIND on ARGS: 1 when done (the value is in OUT), 0 declined
    ;; with nothing changed.
    (defun nl_tpw_run (kind args env out)
      (let* ((argc (m5_list_len args 0))
             (lo-argc (if (= kind 0) 4 3))
             (hi-argc (if (= kind 0) 5 (if (= kind 5) 5 4))))
        (if (if (< argc lo-argc) 1 (> argc hi-argc)) 0
          (let* ((w0 (wf_arg_word args 0)) (w1 (wf_arg_word args 1)) (w2 (wf_arg_word args 2))
                 (w3 (if (> argc 3) (wf_arg_word args 3) (vw-nil)))
                 (w4 (if (> argc 4) (wf_arg_word args 4) (vw-nil)))
                 (obj (if (= kind 0) w4 (if (= kind 5) w4 w3))))
            (if (if (vw-isnt fixnum w0) 1 (vw-isnt fixnum w1)) 0
              (let* ((gate (nl_tpw_gate env)))
                (if (= gate 0) 0
                  (nl_tpw_object kind env out gate w0 w1 w2 w3 obj))))))))
    (defun nl_tpw_object (kind env out gate w0 w1 w2 w3 obj)
      (let* ((cur (nl_buf_current env))
             (b (if (if (= obj (vw-nil)) 1 (= obj cur)) cur -1))
             (s (vw-fixnum-sar w0)) (e (vw-fixnum-sar w1)))
        (seq
         (if (> s e) (let* ((x s)) (seq (setq s e) (setq e x))) 0)
         (if (if (= kind 0) 0 (if (= kind 5) 0 (if (= kind 4) (= (nl_tpw_list_ok w2) 0)
                                                  (= (nl_tp_plist_ok w2) 0))))
             0
           (if (if (if (= kind 1) (= w2 (vw-nil)) 0) 1
                 (if (= kind 1) (nl_tpw_dups w2 1)
                   (if (= kind 3) (nl_tpw_dups w2 1) (if (= kind 4) (nl_tpw_dups w2 0) 0))))
               0
             (if (= b -1)
                 (nl_tpw_string kind env out gate s e w2 w3 obj)
               (nl_tpw_buffer kind env out gate s e w2 w3 b)))))))
    ;; `add-face-text-property' adds the plist (face FACE), appending or
    ;; prepending (mode 1 or 2) to a different face.
    (defun nl_tpw_payload (kind gate w2)
      (if (= kind 5) (nl_ec_cons (nl_vector_slot_word gate 39) (nl_ec_cons w2 (vw-nil))) w2))
    (defun nl_tpw_value (kind w3) (if (= kind 5) (if (= w3 (vw-nil)) 2 1) w3))
    (defun nl_tpw_string (kind env out gate s e w2 w3 obj)
      (let* ((w (nl_gb_strw obj)))
        (if (vw-isnt string w) 0
          (let* ((n (logand (ptr-read-u64 (vw-addr string w) 0) 9223372036854775807)))
            (if (if (< s 0) 1 (> e n)) 0
              (if (= s e) (ptr-write-u64 out 0 (vw-nil))
                (if (if (= kind 2) (if (= w2 (vw-nil)) (if (= s 0) (= e n) 0) 0) 0) 0
                  (let* ((runs (nl_tpw_val env gate 22 out))
                         (run (if (if (= runs 0) 1 (= runs (vw-nil))) (vw-nil) (nl_tpw_get runs obj)))
                         (table (nl_tpw_val env gate 21 out))
                         (root (if (= run (vw-nil)) (nl_tpw_get table obj) 0)))
                    (if (if (= root 0) 1 (= root (vw-nil))) 0
                      (nl_tpw_tree env gate out kind 0 0 obj root n s e
                                   (nl_tpw_payload kind gate w2) (nl_tpw_value kind w3)))))))))))
    (defun nl_tpw_buffer (kind env out gate s e w2 w3 b)
      (if (= b 0) 0
        (let* ((r (vw-addr vectorlike-only b))
               (len (vw-fixnum-sar (ptr-read-u64 r 120)))
               (ns (ptr-read-u64 r 64)) (ne (ptr-read-u64 r 72))
               (lo (if (vw-is nil ns) 1 (if (vw-is fixnum ns) (vw-fixnum-sar ns) -9)))
               (hi (if (vw-is nil ne) (+ len 1) (if (vw-is fixnum ne) (vw-fixnum-sar ne) -9))))
          (if (if (= kind 0) (nl_tpw_special gate w2)
                (if (= kind 5) 0 (nl_tpw_special_list gate w2 (if (= kind 4) 0 1))))
              0
            (if (= s e) (ptr-write-u64 out 0 (vw-nil))
              (if (if (< lo 1) 1 (if (< s lo) 1 (if (> hi (+ len 1)) 1 (> e hi)))) 0
                (if (if (= kind 2)
                        (let* ((tail (ptr-read-u64 r 88)))
                          (if (= tail (vw-nil)) 0 (= (nl_tpw_eq tail (nl_vector_slot_word gate 33)) 0)))
                      0)
                    0
                  (nl_tpw_tree env gate out kind b r 0 (ptr-read-u64 r 80) len (- s 1) (- e 1)
                               (nl_tpw_payload kind gate w2) (nl_tpw_value kind w3)))))))))
    (defun nl_tpw_prim_w (kind args env)
      (let* ((out (alloc-bytes 8 8)))
        (if (= (nl_tpw_run kind args env out) 1)
            (ptr-read-u64 out 0)
          (nl_tpw_slow_w kind args env))))
    ;; The Lisp reference of the public function KIND.
    (defun nl_tpw_slow_w (kind args env)
      (let* ((buf (alloc-bytes 48 8)))
        (if (= kind 0)
            (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 32780221958025332)
                 (nl_buf_delegate args env buf 15))
          (if (= kind 1)
            (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 28257866208473204)
                 (nl_buf_delegate args env buf 15))
          (if (= kind 2)
            (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 32762642656882804)
                 (nl_buf_delegate args env buf 15))
          (if (= kind 3)
            (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 30792313524940916)
                 (nl_buf_delegate args env buf 15))
          (if (= kind 4)
            (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 30519634641252468)
                 (nl_buf_delegate args env buf 15))
          (seq (ptr-write-u64 (+ buf 0) 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 27973114171715700) (nl_buf_delegate args env buf 15)))))))))
    (defun nl_buf_prim_w (id args env)
      (if (>= id 50) (nl_gb_prim_w id args env)
      (let* ((argc (m5_list_len args 0)) (stk (alloc-bytes 16 8)) (res (alloc-bytes 8 8)))
        (seq
         (if (> argc 0) (ptr-write-u64 stk 0 (wf_arg_word args 0)) 0)
         (if (> argc 1) (ptr-write-u64 stk 8 (wf_arg_word args 1)) 0)
         (if (= (nl_buf_leaf_run id stk (if (> argc 2) 0 argc) (if (> argc 2) 0 argc) res env) 0)
             (heap-read-u64 res 0)
           (nl_buf_slow_w id args env))))))
    ;; Bridged entry for native (AOT) artifacts (step D, pending batch build):
    ;; nl_native_buf_leaf(ENV ID ARGC A) runs the buffer leaf ID (40 point, 41
    ;; point-min, 42 point-max, 43 goto-char, 46 bobp, 47 eobp, 50 char-after,
    ;; 51 char-before, 52 following-char, 53 preceding-char) on ARGC (0 or 1)
    ;; argument word A through `nl_buf_leaf_run', the body the interpreter's
    ;; builtin and the VM run -- same narrowing, gap, nil-position and
    ;; goto-char `wf_dirty' behaviour.  Answers the result WORD, or 0 when the
    ;; leaf declines (marker, float, out-of-range goto-char, multibyte text,
    ;; unusual record: nothing was changed) and the caller makes the generic
    ;; call.  0 is never a value word (fixnum 4N+1, nil 3, t 7).
    ;; nl_native_buf_rec(ENV): the current buffer's record pointer (the payload
    ;; the leaves read at +64 narrow-start, +72 narrow-end, +104 pend, +112 blen,
    ;; +120 len), or 0.  Valid only until the next call: the caller reads it at
    ;; once and re-fetches after any call (compaction moves objects).
    (defun nl_native_buf_rec (env)
      (let* ((b (nl_buf_current env)))
        (if (= b 0) 0 (vw-addr vectorlike-only b))))
    (defun nl_native_buf_leaf (env id argc a)
      (let* ((stk (alloc-bytes 16 8)) (res (alloc-bytes 8 8)))
        (seq
         (ptr-write-u64 stk 0 a)
         (ptr-write-u64 stk 8 (vw-nil))
         (if (= (nl_buf_leaf_run id stk argc argc res env) 0)
             (heap-read-u64 res 0)
           0))))
    
    (defun nl_aref_flat_string_w (string index)
      ;; The header supplies both lengths.  A multibyte access can use the
      ;; shared cursor directly without materializing an argument list.
      (if (vw-isnt fixnum index) 0
        (let* ((header (vw-addr string string)) (i (vw-fixnum-sar index))
               (chars (ptr-read-u64 header 0)) (bytes (ptr-read-u64 header 8)))
          (if (if (< i 0) 1 (>= i chars)) 0
            (if (if (>= bytes 0) (/= bytes chars) 0)
                (let* ((data (ptr-read-u64 header 24))
                       (byte (nl_str_cached_byte_off string data bytes chars i)))
                  (vw-fixnum-shl (nl_u8_decode_data data byte)))
              (let* ((ch (ptr-read-u8 (ptr-read-u64 header 24) i)))
                (if (if (>= bytes 0) (>= ch 128) 0) 0 (vw-fixnum-shl ch))))))))

    ;; Primitive ID on the ARGC words ending at STK[SP-1]: 0 with the value
    ;; in RESW, -3 when it declines (a type it leaves to the full builtin).
    (defun m5_fx_primitive_run (id stk sp argc resw env scratch)
      (if (or (= id -14) (= id -15) (= id -16))
          ;; Plain arrays can use the rooted operand words directly. The
          ;; character-table bridge, other layouts and errors use APPLY.
          (if (if (= id -16) (= argc 1) (if (= id -14) (= argc 2) (= argc 3)))
              (let* ((base (+ stk (* (- sp argc) 8))) (a (heap-read-u64 base 0)))
                (if (if (= id -14) (vw-is string a) 0)
                    (let* ((word (nl_aref_flat_string_w a (heap-read-u64 base 8))))
                      (if (= word 0) -3 (seq (ptr-write-u64 resw 0 word) 0)))
                  (if (if (vw-is vectorlike a) (> a 4096) 0)
                      (let* ((data (vw-addr vectorlike a)) (header (ptr-read-u64 data 0))
                             (kind (logand header 63)) (size (sar header 8)))
                        (cond
                         ((= kind 12)
                          (if (= id -16) -3
                            (let* ((index (heap-read-u64 base 8)))
                              (if (vw-isnt fixnum index) -3
                                (let* ((i (vw-fixnum-sar index)))
                                  (if (if (< i 0) 1 (> i size)) -3
                                    (if (= id -14)
                                        (seq (ptr-write-u64 resw 0
                                                            (if (= i 0) (nl_record_type_word a)
                                                              (nl_record_slot_word a (- i 1))))
                                             0)
                                      (if (= i 0) -3
                                        (let* ((value (heap-read-u64 base 16)))
                                          (seq (wf_dirty_escape)
                                               (ptr-write-u64 data (+ 16 (* (- i 1) 8))
                                                              (nl_word_canon value))
                                               (ptr-write-u64 resw 0 value) 0))))))))))
                         ((= kind 8)
                          (if (if (< size 0) 1
                                (if (= size 7) 1
                                  (if (if (= size 8) (/= id -16) 0)
                                      (= (bf_nemacs_char_table_owned_vector_p a) 1) 0))) -3
                            (if (= id -16)
                                (seq (ptr-write-u64 resw 0 (vw-fixnum-shl size)) 0)
                              (let* ((index (heap-read-u64 base 8)))
                                (if (vw-isnt fixnum index) -3
                                  (let* ((i (vw-fixnum-sar index)))
                                    (if (if (< i 0) 1 (>= i size)) -3
                                      (if (= id -14)
                                          (seq (ptr-write-u64 resw 0 (ptr-read-u64 data (+ 8 (* i 8)))) 0)
                                        (let* ((value (heap-read-u64 base 16))
                                               (canonical (nl_word_canon value)))
                                          (seq (wf_dirty_fx_vector_header header)
                                               (vector-slot-set a i canonical)
                                               (ptr-write-u64 resw 0 value) 0))))))))))
                         (t -3)))
                    -3)))
            -3)
        (let* ((a (if (> argc 0) (heap-read-u64 (+ stk (* (- sp argc) 8)) 0) (vw-nil)))
               (b (if (> argc 1) (heap-read-u64 (+ stk (* (+ (- sp argc) 1) 8)) 0) (vw-nil)))
               (tag (nl_word_tag64 a)) (r -1))
          (if (= id 13)
              (m5_fx_primitive_funcall a stk sp (- argc 1) resw env scratch)
            (if (if (>= id 40) (if (<= id 66) 1 (if (>= id 69) (<= id 72) 0)) 0)
                ;; bufnative: the buffer read path (GNU buffer.h / editfns.c), below.
                (nl_buf_leaf_run id stk sp argc resw env)
              (seq
               (setq r
                     (cond
                      ((= id 1) (if (= tag 7) (nl_cons_car_word a) (if (= tag 0) (vw-nil) -1)))
                      ((= id 2) (if (= tag 7) (nl_cons_cdr_word a) (if (= tag 0) (vw-nil) -1)))
                      ((= id 3) (if (= (wf_bytecode_w_nilp a) 1) (vw-t) (vw-nil)))
                      ((= id 4) (if (= tag 7) (vw-t) (vw-nil)))
                      ((= id 5) (if (= tag 7) (seq (wf_dirty_fx_cdr a) (ptr-write-u64 (nl_word_payload a) 8 (nl_word_canon b)) b) -1))
                      ((= id 6) (if (= tag 7) (seq (wf_dirty_fx_object a) (ptr-write-u64 (nl_word_payload a) 0 (nl_word_canon b)) b) -1))
                      ((= id 7) (if (= (wf_bytecode_w_eqw a b) 1) (vw-t) (vw-nil)))
                      ((= id 8) (if (and (= (m5_fx_int_p a) 1) (= (m5_fx_int_p b) 1))
                                    (if (< (wf_bytecode_w_int a) (wf_bytecode_w_int b)) (vw-t) (vw-nil)) -1))
                      ((= id 9) (if (and (= (m5_fx_string_argument_p tag) 1)
                                         (= (m5_fx_string_argument_p (nl_word_tag64 b)) 1))
                                    (if (= (m5_fx_sort_string_lessp a b) 1) (vw-t) (vw-nil)) -1))
                      ((or (= id 10) (= id 11))
                       ;; A long walk may go round a cycle: APPLY's `nthcdr' detects
                       ;; that and reduces the count, so only short walks run here.
                       (if (vw-is fixnum a)
                           (if (if (< a 0) 1 (> (vw-fixnum-sar a) 65536)) -1
                             (m5_fx_primitive_nth b (vw-fixnum-sar a) (if (= id 11) 1 0)))
                         -1))
                      ;; Tagged arithmetic (native-surface clause 5), not new Lisp
                      ;; builtins. Nonfixnums and nonbinary calls keep ordinary APPLY.
                      ((= id -17)
                       (if (and (= argc 2) (vw-is fixnum a) (vw-is fixnum b) (/= b 1))
                           (let* ((x (vw-fixnum-sar a)) (y (vw-fixnum-sar b)))
                             ;; Truncating quotient matches GNU Frem, including
                             ;; negative dividends. Fixnums cannot overflow raw /.
                             (vw-fixnum-shl (- x (* (/ x y) y))))
                         -1))
                      ((= id -18)
                       (if (and (= argc 2) (vw-is fixnum a) (vw-is fixnum b))
                           (logand a b) -1))
                      ;; nc3: the builtin arms of `fboundp' (`bf_fboundp_w') and
                      ;; `nelisp--string-search-chars' on the operand words, with the
                      ;; argument pointers `wf_arg_ptr' would read from a list
                      ;; (`m5_fx_word_ptr'); no Lisp runs and nothing collects.  A
                      ;; non-symbol `fboundp' operand (the error) declines to APPLY.
                      ((= id -19)
                       (if (or (vw-is nil a) (vw-is t a)) (vw-nil)
                         (if (if (vw-is symbol a)
                                 (if (> a 4096)
                                     (or (= (logand (ptr-read-u64 (vw-addr symbol a) 0) 63) 4)
                                         (= (logand (ptr-read-u64 (vw-addr symbol a) 0) 63) 16))
                                   0)
                               0)
                             (let* ((tmp (alloc-bytes (vw-slot) 8)))
                               (if (= (nelisp_env_lookup_function (+ env 0) (+ env 64) a tmp) 0)
                                   (if (= (bf_fboundp_cell_p tmp) 0) (vw-nil) (vw-t))
                                 (vw-nil)))
                           -1)))
                      ((= id -20)
                       (if (= argc 3)
                           (let* ((r (m5_string_search_chars
                                      (m5_fx_word_ptr a) (m5_fx_word_ptr b)
                                      (m5_fx_word_ptr (heap-read-u64 (+ stk (* (+ (- sp argc) 2) 8)) 0)))))
                             (if (= r -2) (vw-t) (if (= r -1) (vw-nil) (wf_write_int_w 0 r))))
                         -1))
                      ;; callpath2: GNU data.c Fsymbol_function, XSYMBOL (sym)->u.s.function
                      ;; (Bsymbol_function in byte code): an interned or uninterned symbol
                      ;; object's cell as `bf_symbol_function_w' answers it (nil when unset,
                      ;; a Subr object's legacy list), with no argument list and no name
                      ;; dispatch.  nil and t have no function.  Any other operand (the
                      ;; error, a symbol view) declines to APPLY.
                      ((= id -21)
                       (if (or (vw-is nil a) (vw-is t a)) (vw-nil)
                         (if (if (vw-is symbol a)
                                 (if (> a 4096)
                                     (or (= (logand (ptr-read-u64 (vw-addr symbol a) 0) 63) 4)
                                         (= (logand (ptr-read-u64 (vw-addr symbol a) 0) 63) 16))
                                   0)
                               0)
                             (let* ((v (nelisp_env_lookup_function_w (+ env 0) (+ env 64) a 0)))
                               (if (= v (vw-decline)) (vw-nil)
                                 (if (= v (vw-exit)) -1
                                   (if (= (bf_fboundp_cell_p v) 0) (vw-nil) v))))
                           -1)))
                      (t -1)))
               (if (= r -1) -3 (seq (ptr-write-u64 resw 0 r) 0))))))))
    ;; corecall (W2c): the VM's call of a primitive held by the call site's symbol, with the
    ;; SUBR struct in hand (GNU bytecode.c Bcall -> funcall_subr, eval.c:3254).  CACHE is the
    ;; site operand (the compiler's [SYMBOL nil nil nil nil] vector, or the symbol).  The
    ;; symbol's function cell is read directly; when it holds a Subr object (header kind 20,
    ;; immutable, so it IS the builtin whatever the symbol is called, and a redefinition or
    ;; advice replaces the cell), the primitive id the descriptor carries runs
    ;; `m5_fx_primitive_run' on the operand words, exactly as `m5_fx_callout' does after its
    ;; lookup, cache and autoload tests.  0: done, value in RESW; -3: not handled, nothing
    ;; written (the call-out then runs unchanged).  The ids are the leaf bodies that call no
    ;; Lisp, allocate nothing and reach no safepoint; operands and RESW are slots of the
    ;; activation's rooted frame.
    (defun m5_fx_call_subr_any (env cache argv argc resw)
      (let* ((sym (if (vw-is vectorlike cache)
                      (if (< cache 4096) 0
                        (if (= (logand (ptr-read-u64 (vw-addr vectorlike cache) 0) 63) 8)
                            (ptr-read-u64 (vw-addr vectorlike cache) 8)
                          cache))
                    0))
             (cell (if (vw-is symbol sym)
                     (if (< sym 4096) 0
                       (if (= (logand (ptr-read-u64 (vw-addr symbol sym) 0) 63) 4)
                           (ptr-read-u64 (vw-addr symbol sym) 24)
                         0))
                   0))
             ;; Follow a direct alias to a Subr via its current cell. Every
             ;; other alias still goes through the evaluator's normal resolver.
             (fn (if (if (vw-is symbol cell) (>= cell 4096) 0)
                     (if (= (logand (ptr-read-u64 (vw-addr symbol cell) 0) 63) 4)
                         (ptr-read-u64 cell (vw-off symbol 24)) cell)
                   cell)))
        (if (vw-is cons fn)
            ;; A saved definition restored by Lisp can be the legacy
            ;; builtin cons. The reader validates it before direct entry.
            (m5_fx_subr_direct env sym fn argv argc argc resw)
          (m5_fx_call_subr_resolved env sym fn argv argc resw))))
    ;; Named calls and function values use the same Subr descriptor and rooted
    ;; argv as byte-code calls. Only the operator for the backtrace differs.
    ;; Declines preserve argv for the normal call path.
    (defun m5_fx_call_subr_resolved (env operator fn argv argc resw)
      (if (if (vw-is vectorlike fn)
              (if (< fn 4096) 0 (= (logand (ptr-read-u64 (vw-addr vectorlike fn) 0) 63) 20))
            0)
          (let* ((st (m5_fx_subr_direct env operator fn argv argc argc resw)))
            (if (/= st -3) st
              (let* ((pst (m5_fx_subr_prim2 env fn argv argc argc resw)))
                (if (/= pst -3) pst
                  (m5_fx_subr_argv env operator fn argv argc argc resw)))))
        -3))
    (defun m5_fx_call_subr_obj (env fn stk sp argc resw)
      (m5_fx_call_subr_resolved env fn fn (+ stk (shl (- sp argc) 3)) argc resw))
    ;; Link sets without the reader retain their local word-only subset.
    (defun m5_fx_subr_direct (env _operator fn stk sp argc resw)
      (if (vw-is vectorlike fn)
          (if (< fn 4096) -3
            (let* ((hdr (ptr-read-u64 (vw-addr vectorlike fn) 0)))
              (if (/= (logand hdr 63) 20) -3
                (let* ((desc (sar hdr 8))
                       (lo (logand desc 255))
                       (id (- lo 17)))
                  (if (if (= lo 0) 1 (> lo 128)) -3
                    (if (< argc (logand (sar desc 8) 255)) -3
                      (if (if (= (logand (sar desc 16) 255) 127) 0
                            (> argc (logand (sar desc 16) 255)))
                          -3
                        (if (if (>= id 40) (if (<= id 66) 1 (if (>= id 69) (<= id 72) 0)) 0)
                            ;; bufnative: the buffer read path, straight to its body
                            (nl_buf_leaf_run id stk sp argc resw env)
                          (if (if (= id 1) 1 (if (= id 10) 1 (if (= id -14) 1 (if (= id -15) 1 (if (= id -16) 1
                                                                                                 (if (if (>= id 3) (<= id 7) 0) 1 (if (= id 11) 1 0)))))))
                              (m5_fx_primitive_run id stk sp argc resw env 0)
                            -3)))))))))
        -3))
    ;; callpath2: the interpreter's primitive of a Subr object on the operand words;
    ;; the reader's definition is generated (`nelisp-standalone--argframe-m5-helpers'),
    ;; the link sets without `nl_eic_prim2_run' have none to run.
    (defun m5_fx_subr_prim2 (env fn stk sp argc resw) -3)
    ;; The link sets without argument-array entries have none to call (the reader's
    ;; definition is generated with them, `nelisp-standalone--argframe-m5-helpers').
    (defun m5_fx_subr_argv (env sym fn stk sp argc resw) -3)
    ;; The argument pointer `wf_arg_ptr' gives a builtin arm for the list
    ;; element WORD (`nl_cons_car_ptr'): a legacy view, a direct cons or a
    ;; symbol object as it is, anything else materialised into a fresh view.
    (defun m5_fx_word_ptr (word)
      (if (vw-is view-or-cons word) word
        (if (if (vw-is symbol word)
                (or (= (logand (ptr-read-u64 (vw-addr symbol word) 0) 63) 4)
                    (= (logand (ptr-read-u64 (vw-addr symbol word) 0) 63) 16))
              0)
            word
          (nl_sexp_clone_into word (alloc-bytes (vw-slot) 8)))))
    (defun m5_fx_primitive_named (name stk sp argc resw env scratch)
      (let* ((id (m5_fx_primitive_id name argc)))
        (if (= id 0) -3 (m5_fx_primitive_run id stk sp argc resw env scratch))))
    (defun m5_fx_string_argument_p (tag)
      (if (or (= tag 4) (= tag 16) (= tag 5) (= tag 6)
              (= tag 14) (= tag 15)) 1 0))
    ;; prim-strcmp integration changes this one expression. Both inputs and
    ;; the result stay WORD/raw values; no FUNCALL or transport box is needed.
    (defun m5_fx_sort_string_lessp (a b)
      (bf_str_lt (bf_str_or_name_w a 0) (bf_str_or_name_w b 0)))
    (defun m5_fx_primitive_nth (items index tail)
      (seq
       (while (if (> index 0)
                  (if (vw-is cons items) 1 (= (m5_fx_word_cons_p items 0) 1))
                0)
         (setq items (if (vw-is cons items)
                         (ptr-read-u64 (vw-addr cons items) 8)
                       (nl_cons_cdr_word items)))
         (setq index (- index 1)))
       (if (vw-is cons items)
           (if (= tail 1) items (ptr-read-u64 (vw-addr cons items) 0))
         (if (= (nl_word_tag64 items) 0) (vw-nil)
           (if (/= index 0) -1
             (if (= tail 1) items
               (if (= (m5_fx_word_cons_p items 0) 1) (nl_cons_car_word items) -1)))))))
    ;; GNU eval.c:3185-3215 Ffuncall -> funcall_general -> funcall_lambda: a
    ;; compiled callee runs on the already evaluated argument words, with
    ;; its activation recorded, and no argument list.  A closure the VM
    ;; covers for ARGC arguments therefore runs through `m5_fx_call_words'
    ;; directly; anything else answers -3 and keeps the generic apply.
    ;; WS: a rooted WORD slot of the caller's frame, which holds a looked-up
    ;; definition while it runs (0: no symbol lookup, the call declines).
    ;; The VM's closure call needs no scratch (`m5_fx_call_words').
    (defun m5_fx_primitive_funcall (fn stk sp argc resw env ws)
      (m5_fx_funcall_site 0 fn stk sp argc resw env ws))
    ;; GNU's function object carries its own code (Ffuncall, funcall_lambda,
    ;; exec_byte_code on the object's bytecode, eval.c:3185-3215, 3350);
    ;; a closure's VM record lives in `nelisp--fx-table' under its body, a
    ;; hash lookup per call.  A `funcall' call site keeps the last covered
    ;; closure it called and that closure's record in its cache vector's
    ;; slots 3 and 4, so a site that keeps calling one closure skips the
    ;; lookup.  A record retired from the table is marked in its slot 7
    ;; (`nelisp--fx-retire'), which the cached copy checks (its code stays:
    ;; a call already running it must go on), and the arity is checked at
    ;; every call.  CACHE 0: no site cache (a worker, or a
    ;; call with no cache vector).
    (defun m5_fx_funcall_site (cache fn stk sp argc resw env ws)
      (let* ((st (m5_fx_funcall_prepared fn stk sp argc resw env ws)))
        (if (= st -3) (m5_fx_funcall_site_slow cache fn stk sp argc resw env ws)
          st)))
    (defun m5_fx_funcall_prepared (fn stk sp argc resw env ws) -3)
    (defun m5_fx_funcall_site_slow (cache fn stk sp argc resw env ws)
      ;; A nil FN (word 3) is never a cached closure: an unfilled cache holds
      ;; nil in slot 3 and no record in slot 4, so matching it would read a
      ;; record that is not there and crash instead of signalling
      ;; void-function.
      (if (if (= cache 0) 0 (if (vw-is nil fn) 0 (= (nl_vector_slot_word cache 3) fn)))
          (let* ((rec (nl_vector_slot_word cache 4))
                 (arity (if (if (= rec (vw-nil)) 0
                              (if (>= (nl_vector_length rec) 8)
                                  (= (m5_fx_cached_rec_live_p fn rec env) 1) 0))
                            (m5_fx_arity_code rec argc) -1)))
            (if (>= arity 0)
                (m5_fx_call_words_arity rec fn (+ stk (* (- sp argc) 8)) argc
                                        env 0 resw arity)
              (m5_fx_funcall_site_slow 0 fn stk sp argc resw env ws)))
        (let* ((tag (nl_word_tag64 fn)))
          (if (or (= tag 4) (= tag 16))
              ;; applyfn2: GNU Ffuncall -> funcall_general reads the symbol's
              ;; function cell and calls a SUBR there through funcall_subr
              ;; (eval.c:3105, 3254): a Subr object in the cell runs on the
              ;; argument words as the VM's Bcall does (`m5_fx_call_subr_any'),
              ;; before the name lookup and the primitive-name compares below.
              (let* ((sst (if (= ws 0) -3
                            (m5_fx_call_subr_any env fn (+ stk (shl (- sp argc) 3)) argc resw)))
                     (def (if (/= sst -3) (vw-decline)
                            (if (= ws 0) (vw-decline)
                              (nelisp_env_lookup_function_w (+ env 0) (+ env 64) fn 0)))))
                (if (/= sst -3) sst
                (if (= def (vw-decline)) -3
                  (seq (ptr-write-u64 ws 0 def)
                       (let* ((st (m5_fx_primitive def stk sp argc resw env ws)))
                         (if (/= st -3) st
                           ;; callpath2: GNU Ffuncall -> funcall_general on the
                           ;; symbol's definition (eval.c:3185-3215): a Subr, a
                           ;; byte-code function or a covered closure runs on the
                           ;; argument words, the backtrace naming the symbol as
                           ;; record_in_backtrace names args[0].  An alias (a
                           ;; symbol again) keeps the generic apply, which follows
                           ;; the chain and detects a cycle.
                           (if (or (= (nl_word_tag64 def) 4) (= (nl_word_tag64 def) 16)) -3
                             (m5_fx_funcall_def cache fn def stk sp argc resw env))))))))
            (let* ((sst (if (= ws 0) -3 (m5_fx_call_subr_obj env fn stk sp argc resw)))
                   (st (if (/= sst -3) sst (m5_fx_primitive fn stk sp argc resw env ws))))
              (if (/= st -3) st
              ;; gnu562: a `(builtin NAME)' value (what `symbol-function'
              ;; answers for a primitive, so every captured native) runs as
              ;; the call-out runs it under a name (`m5_fx_call_list': the
              ;; argument-array entry by NAME's static id, else the list
              ;; apply), the frame naming the value; RESW + 16 is the
              ;; caller's argument-list slot, as for `m5_fx_subr_argv'.  Was:
              ;; the covered-closure lookup, then the generic apply with an
              ;; argument list (0.7 us against 0.15 us by name).
              (if (if (= ws 0) 0 (/= (m5_fx_builtin_name fn 0) 0))
                  (m5_fx_call_list fn fn stk sp argc env resw (+ resw 16) (+ resw 16))
                (let* ((rec (m5_fx_covered fn argc env 0)))
                  (if (= rec 0)
                      ;; Test the closure object as well as its cons shape.
                      ;; An interpreted-function object is neither a cons nor
                      ;; bytecode, but can hold a compiled captured body.
                      (if (= (m5_fx_closure_def_p fn) 1)
                          (m5_fx_funcall_cap fn fn stk sp argc resw env)
                        (if (if (vw-is cons fn) 1 (= (nl_val_tag fn) 7)) -3
                          (m5_fx_funcall_value fn 0 fn stk sp argc resw env)))
                    (seq (if (= cache 0) 0 (m5_fx_funcall_site_fill cache fn rec))
                         (m5_fx_call_words rec fn (+ stk (* (- sp argc) 8)) argc
                                           env 0 resw 0)))))))))))
    ;; callpath2: GNU funcall_general for a definition that is no primitive id and
    ;; no covered closure (a Subr object, a byte-code function); the reader's
    ;; definition is generated (`nelisp-standalone--argframe-m5-helpers').
    (defun m5_fx_funcall_value (opr sym def stk sp argc resw env) -3)
    ;; gnu562: 1 when DEF (a function cell's value, possibly a kind-23 closure
    ;; object) is a (closure ...) cons, else 0.  Such a definition is neither a
    ;; builtin list nor a Subr object nor a byte-code function, so
    ;; `m5_fx_funcall_value' would only run its covered record or answer -3.
    ;; The reader's definition compares the head's static symbol id
    ;; (`nelisp-standalone--callpath2-m5-defs'); other link sets answer 0 and
    ;; keep the ordinary paths.
    (defun m5_fx_cached_rec_live_p (fn rec env) (= (nl_vector_slot_word rec 7) (vw-nil)))
    (defun m5_fx_closure_def_p (def) 0)
    (defun m5_fx_funcall_cap (fn def stk sp argc resw env) -3)
    ;; gnu562: 0 when FW is a symbol object whose function cell holds no
    ;; closure, else 1.  Only a prefilter that spares the function lookup for
    ;; a byte-code function or a Subr: a 1 still goes through the
    ;; authoritative `nelisp_env_lookup_function_w', and a 0 keeps the
    ;; ordinary apply, so a disagreement only costs speed.
    (defun m5_fx_sym_cell_maybe_closure (fw)
      (if (if (vw-is symbol fw) (>= fw 4096) 0)
          (if (= (logand (ptr-read-u64 (vw-addr symbol fw) 0) 63) 4)
              (m5_fx_closure_def_p (ptr-read-u64 (vw-addr symbol fw) 24))
            1)
        1))
    ;; gnu562: `funcall' of a symbol whose definition DEF is a closure keeps
    ;; DEF's record in the site cache's slots 3 and 4 (`m5_fx_site_rec', the
    ;; direct call site's cache: keyed by the definition, so FSET, advice and
    ;; redefinition miss it; a retired record, a wrong arity, a worker and the
    ;; dynamic-binding mode fall back to `m5_fx_covered').  Was: the
    ;; `nelisp--fx-table' lookup on every call, as the cache held only closure
    ;; values passed directly.  Any other definition: `m5_fx_funcall_value'.
    (defun m5_fx_funcall_def (cache fn def stk sp argc resw env)
      (if (= (m5_fx_closure_def_p def) 0)
          (m5_fx_funcall_value fn fn def stk sp argc resw env)
        (let* ((rec (m5_fx_site_rec_neg cache def argc env)))
          (if (= rec 0) (m5_fx_funcall_cap fn def stk sp argc resw env)
            (m5_fx_call_words rec fn (+ stk (* (- sp argc) 8)) argc env 0 resw 0)))))
    ;; gnu562: `m5_fx_site_rec' plus a negative entry for a closure that can
    ;; never be covered; the reader's definition is generated
    ;; (`nelisp-standalone--callpath2-m5-defs').  Other link sets: no entry.
    (defun m5_fx_site_rec_neg (cache def argc env) (m5_fx_site_rec cache def argc env))
    (defun m5_fx_uncoverable_p (def env) 0)
    (defun m5_fx_body_refused_p (body env) 0)
    ;; callpath2: a builtin value's arity from its Subr object, for the
    ;; `nelisp--native-subr-arity' arm; 0 (none) outside the reader, whose
    ;; definition is generated (`nelisp-standalone--argframe-m5-helpers').
    (defun bf_builtin_subr_arity_w (fnw env) 0)
    ;; callpath2: `apply' on the operand words (call-out kind 14); the reader's
    ;; definition is generated (`nelisp-standalone--argframe-m5-helpers').
    (defun m5_fx_apply_run (stk sp argc resw env cache) -3)
    ;; gnu562: `apply' of a covered closure through the site cache; the reader's
    ;; definition is generated with `m5_fx_apply_run' (`nelisp-standalone--callpath2-m5-defs').
    (defun m5_fx_apply_closure (cache stk sp argc resw env) -3)
    (defun m5_fx_apply_bytecode (fn stk sp argc resw env) -3)
    (defun m5_fx_apply_copy_words (source leading last argv) 0)
    (defun m5_fx_apply_spread (base argc resw env) -3)
    (defun m5_fx_apply_no_word_subr (fw) 0)
    ;; applyfn2: GNU Fapply's spread for a builtin (reader definitions generated
    ;; with the others, `nelisp-standalone--callpath2-m5-defs').
    (defun m5_fx_apply_word_subr (fw) 0)
    (defun m5_fx_apply_list_len (w) -1)
    (defun m5_fx_apply_subr (stk sp argc resw env) -3)
    (defun m5_fx_apply_words_run (stk sp argc resw env) -3)
    ;; The record before the closure, so a reader that sees the closure
    ;; sees its record (the site kind's order, `m5_fx_site_kind').
    (defun m5_fx_funcall_site_fill (cache fn rec)
      (if (if (< (nl_vector_length cache) 5) 1 (< (nl_vector_length rec) 8)) 0
        (seq (wf_dirty_escape)
             (ptr-write-u64 (+ (nl_word_payload cache) 40) 0 rec)
             (ptr-write-u64 (+ (nl_word_payload cache) 32) 0 fn)))))
  "Direct WORD transport for resolved existing VM primitives.")

(provide 'nelisp-cc-fx-call-primitives)
;;; nelisp-cc-fx-call-primitives.el ends here
