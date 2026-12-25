;;; nelisp-gcmark-extent-test.el --- Eager extent sweep probes -*- lexical-binding: t; -*-

(require 'nelisp-gcmark-test)

(defun nelisp-gcmark-extent-test--source (&optional broken)
  "Run production indexing, mark recording and extent sweep over guarded pages."
  (let* ((heap #x38000000) (side #x39000000) (entry (+ side 4096))
         (bits (+ side 8192)) (ctx (+ side 16384)) (stats (+ side 20480))
         (first (+ heap 16)) (last (+ heap 32768)) (end (+ last 24))
         (forms
          (mapcar (lambda (name)
                    (let ((form (copy-tree (nelisp-gcmark-test--definition
                                            name nelisp-standalone--gc-source))))
                      (dolist (pair `((nl_gc_start_index . ,ctx) (nl_gc_stats . ,stats) (nl_gc_extent_state . ,(+ stats 128))))
                        (setq form (cl-subst (cdr pair) `(data-addr ,(car pair))
                                             form :test #'equal)))
                      form))
                  '(nl_gc_index_bytes nl_gc_index_count_bits nl_gc_sweep_map nl_gc_index_fill
                    nl_gc_sweep_note nl_gc_sweep_dead_count nl_gc_sweep_entry
                    nl_gc_index_contains nl_gc_top_bit
                    nl_gc_sweep_bitmap_range))))
    `(seq
      ,@forms
      (defun nl_gc_tail_cache_add (_cache _hdr _span) 0)
      (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))
      ;; The real sweep emits exactly these two free extents. A dead header
      ;; inside the guarded pages is inaccessible, including to the linker.
      (defun nl_gc_sweep_link_run (run stop limit)
        (if (and (= limit ,end)
                 (or (and (= run ,heap) (= stop ,first))
                     (and (= run ,(+ first 16)) (= stop ,last))))
            (seq (ptr-write-u64 run 0 (+ (- stop run) 2))
                 (ptr-write-u64 ,stats 0 (+ (heap-read-u64 ,stats 0) 1)) 0)
          (syscall-direct 60 40 0 0 0 0 0)))
      (defun extent_probe ()
        (seq
         (syscall-direct 9 268435456 65536 3 50 -1 0)
         (syscall-direct 9 ,heap 65536 3 50 -1 0)
         (syscall-direct 9 ,side 65536 3 50 -1 0)
         (let ((h ,heap))
           (while (< h ,last)
             (ptr-write-u64 h 0 16) (setq h (+ h 16))))
         (ptr-write-u64 ,last 0 24)
         (ptr-write-u64 ,entry 0 ,heap)
         (ptr-write-u64 ,entry 8 ,end)
         (ptr-write-u64 ,entry 16 ,bits)
         (ptr-write-u64 ,ctx 0 ,entry)
         (ptr-write-u64 ,ctx 16 1)
         (ptr-write-u64 ,ctx 24 1)
         (ptr-write-u64 ,ctx 32 ,entry)
         (if (/= (nl_gc_index_fill ,entry) 1) (syscall-direct 60 41 0 0 0 0 0) 0)
         ;; A precise live block and a conservative-only pin both survive.
         (ptr-write-u64 ,first 0 17)
         (nl_gc_sweep_note ,(+ first 8))
         (ptr-write-u64 ,last 0 28)
         ,(unless broken `(nl_gc_sweep_note ,(+ last 8)))
         (ptr-write-u64 ,ctx 16 0)
         (if (/= (syscall-direct 10 ,(+ heap 4096) 16384 0 0 0 0) 0)
             (syscall-direct 60 42 0 0 0 0 0) 0)
         (nl_gc_sweep_bitmap_range ,heap ,end)
         ;; Restore access before inspecting anything else or exiting.
         (syscall-direct 10 ,(+ heap 4096) 16384 3 0 0 0)
         (if (and (= (heap-read-u64 ,heap 0) 18)
                  (= (heap-read-u64 ,first 0) 16)
                  (= (heap-read-u64 ,(+ first 16) 0) ,(+ (- last (+ first 16)) 2))
                  (= (heap-read-u64 ,last 0) 24)
                  (= (heap-read-u64 ,stats 0) 2)
                  (= (heap-read-u64 ,stats 16) 40)
                  (= (heap-read-u64 268435640 0) 2)
                  (= (nl_gc_sweep_entry ,heap) ,entry)
                  (= (nl_gc_sweep_entry ,end) ,entry)
                  (= (nl_gc_sweep_entry ,(+ heap 65536)) 0)
                  (= (nl_gc_sweep_dead_count) 2047)
                  (= (heap-read-u64 (+ (nl_gc_sweep_map ,entry)
                                      (nl_gc_index_bytes ,heap ,end)) 0) 2049))
             0 43)))
      (exit (extent_probe)))))

(ert-deftest nelisp-gcmark-extent-skips-inaccessible-dead-headers ()
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--source)) 0)))

(ert-deftest nelisp-gcmark-extent-missing-pin-is-red ()
  (should-not (= (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--source t)) 0)))

(ert-deftest nelisp-gcmark-extent-dead-header-walk-is-red ()
  (let* ((source (nelisp-gcmark-extent-test--source))
         (old (nelisp-gcmark-test--definition 'nl_gc_sweep_bitmap_range source)))
    (setq source
          (cl-subst '(defun nl_gc_sweep_bitmap_range (start limit)
                       (let ((h start))
                         (while (< h limit)
                           (setq h (+ h (logand (heap-read-u64 h 0) 4294967288)))))
                       0)
                    old source :test #'equal))
    (should-not (equal (nelisp-gcmark-test--run source) 0))))

(defun nelisp-gcmark-extent-test--cons-source (&optional broken)
  "Check every bitmap word, including each unrolled group's final word."
  (let* ((block #x38000000) (marks nelisp-standalone--cons-marks-offset)
         (words (/ nelisp-standalone--cons-marks-bytes 8))
         (scan (nelisp-gcmark-test--definition
                'nl_cons_block_unmarked_p nelisp-standalone--gc-source)))
    (when broken
      (setq scan (cl-subst '(setq at (+ at 40)) '(setq at (+ at 32))
                           scan :test #'equal)))
    `(seq
      ,scan
      (defun cons_extent_probe ()
        (seq (syscall-direct 9 ,block 65536 3 50 -1 0)
             (let ((i 0) (ok 1))
               (while (< i ,words)
                 (if (/= (nl_cons_block_unmarked_p ,block) 1) (setq ok 0) 0)
                 (ptr-write-u64 ,block (+ ,marks (* i 8)) 1)
                 (if (/= (nl_cons_block_unmarked_p ,block) 0) (setq ok 0) 0)
                 (ptr-write-u64 ,block (+ ,marks (* i 8)) 0)
                 (setq i (+ i 1)))
               (if (= ok 1) 0 44))))
      (exit (cons_extent_probe)))))

(ert-deftest nelisp-gcmark-cons-extent-checks-all-mark-words ()
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--cons-source)) 0)))

(ert-deftest nelisp-gcmark-cons-extent-skipped-word-is-red ()
  (should-not (= (nelisp-gcmark-test--run
                 (nelisp-gcmark-extent-test--cons-source t)) 0)))

(defun nelisp-gcmark-extent-test--grown-source (&optional broken)
  "The sweep's end can grow past the frozen index and its bitmap."
  (let* ((heap #x38000000) (side #x39000000) (stats (+ side 20480))
         (end (+ heap 32792)) (new-live (+ end 1024)) (new-end (+ new-live 16))
         (source (nelisp-gcmark-extent-test--source))
         (link (nelisp-gcmark-test--definition 'nl_gc_sweep_link_run source))
         (updated (copy-tree link)))
    (setq updated (cl-subst `(= limit ,new-end) `(= limit ,end) updated :test #'equal))
    (setq updated
          (cl-subst `(or (and (= run ,heap) (= stop ,(+ heap 16)))
                         (and (= run ,(+ heap 32)) (= stop ,(+ heap 32768)))
                         (and (= run ,end) (= stop ,new-live)))
                    `(or (and (= run ,heap) (= stop ,(+ heap 16)))
                         (and (= run ,(+ heap 32)) (= stop ,(+ heap 32768))))
                    updated :test #'equal))
    (setq source (cl-subst updated link source :test #'equal))
    (setq source
          (cl-subst `(seq (ptr-write-u64 ,end 0 1024)
                          (ptr-write-u64 ,new-live 0 17)
                          (nl_gc_sweep_bitmap_range ,heap ,new-end))
                    `(nl_gc_sweep_bitmap_range ,heap ,end) source :test #'equal))
    (dolist (pair `(((= (heap-read-u64 ,stats 0) 2) . (= (heap-read-u64 ,stats 0) 3))
                    ((= (heap-read-u64 ,stats 16) 40) . (= (heap-read-u64 ,stats 16) 56))
                    ((= (heap-read-u64 268435640 0) 2) . (= (heap-read-u64 268435640 0) 3))))
      (setq source (cl-subst (cdr pair) (car pair) source :test #'equal)))
    (setq source (cl-subst 2051 2049 source))
    (setq source (cl-subst '(= (nl_gc_sweep_dead_count) 2048)
                           '(= (nl_gc_sweep_dead_count) 2047) source :test #'equal))
    (when broken
      (setq source
            (cl-subst '(g1 (sar (- limit base) 3))
                      '(g1 (sar (- (if (< limit indexed-end) limit indexed-end) base) 3))
                      source :test #'equal)))
    source))

(ert-deftest nelisp-gcmark-extent-sweep-handles-post-index-allocation ()
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--grown-source)) 0)))

(ert-deftest nelisp-gcmark-extent-reading-counter-as-marks-is-red ()
  (should-not (equal (nelisp-gcmark-test--run
                      (nelisp-gcmark-extent-test--grown-source t)) 0)))

(defun nelisp-gcmark-extent-test--cache-source (&optional broken)
  "Reuse survivors without reading them; rewalk splits and new tail."
  (let* ((heap #x38000000) (side #x39000000) (entry side)
         (reference (+ side 64)) (bits (+ side 4096)) (refbits (+ side 8192))
         (ctx (+ side 16384)) (st (+ side 20480)) (stats (+ side 24576))
         (cache (+ side 28672)) (end (+ heap 12304))
         (forms
          (mapcar (lambda (name)
                    (let ((form (copy-tree (nelisp-gcmark-test--definition
                                           name nelisp-standalone--gc-source))))
                      (dolist (pair `((nl_gc_start_index . ,ctx) (nl_gc_stats . ,stats)
                                     (nl_typed_alloc . ,st)
                                     (nl_gc_extent_state . ,(+ st 512))))
                        (setq form (cl-subst (cdr pair) `(data-addr ,(car pair))
                                             form :test #'equal)))
                      form))
                  '(nl_gc_index_bytes nl_gc_index_count_bits nl_gc_sweep_map nl_gc_index_fill
                    nl_gc_index_fill_boot_stream nl_gc_tail_cache_starts nl_gc_index_prefix_bits nl_gc_top_bit
                    nl_gc_map_copy nl_gc_map_zero nl_gc_map_zero_used nl_gc_index_clear
                    nl_gc_index_fill_extent nl_gc_index_fill_extent_slow nl_gc_index_fill_cached
                    nl_gc_tail_cache_complete
                    nl_gc_tail_cache_valid nl_gc_tail_cache_add
                    nl_gc_tail_cache_discard nl_gc_tail_cache_release))))
    (push (cl-subst st '(data-addr nl_typed_alloc)
           (cl-subst ctx '(data-addr nl_gc_start_index)
             (cl-subst (+ st 512) '(data-addr nl_gc_extent_state)
               (nelisp-gcmark-test--definition
                'nl_gc_index_fill_boot nelisp-standalone--gc-source)
               :test #'equal) :test #'equal) :test #'equal) forms)
    (when broken
      (setq forms (cl-subst '(setq got 0)
                           '(setq got (nl_gc_index_fill_extent entry hdr (+ hdr span)))
                           forms :test #'equal)))
    `(seq
      ,@forms
      (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))
      (defun nl_os_free_chunk (_p _n)
        (ptr-write-u64 ,stats 0 (+ (heap-read-u64 ,stats 0) 1)))
      (defun cache_probe ()
        (seq
         (syscall-direct 9 ,heap 65536 3 50 -1 0)
         (syscall-direct 9 ,side 65536 3 50 -1 0)
         (ptr-write-u64 ,heap 0 4096)
         ;; The former free extent has been split by one allocation.
         (ptr-write-u64 ,(+ heap 4096) 0 16)
         (ptr-write-u64 ,(+ heap 4112) 0 4082)
         (ptr-write-u64 ,(+ heap 8192) 0 4096)
         (ptr-write-u64 ,(+ heap 12288) 0 16)
         (ptr-write-u64 ,entry 0 ,heap) (ptr-write-u64 ,entry 8 ,end)
         (ptr-write-u64 ,entry 16 ,bits)
         (ptr-write-u64 ,reference 0 ,heap) (ptr-write-u64 ,reference 8 ,end)
         (ptr-write-u64 ,reference 16 ,refbits)
         (ptr-write-u64 ,ctx 32 ,(+ cache 1))
         (ptr-write-u64 ,st 208 ,heap)
         (ptr-write-u64 ,stats 24 1)
         (ptr-write-u64 ,cache 0 ,heap) (ptr-write-u64 ,cache 8 ,(+ heap 1))
         (ptr-write-u64 ,cache 16 ,(+ heap 12288))
         (ptr-write-u64 ,cache 24 4096) (ptr-write-u64 ,cache 40 1)
         (ptr-write-u64 ,cache 48 4) (ptr-write-u64 ,cache 56 2048)
         (nl_gc_tail_cache_add ,cache ,heap 4096)
         (nl_gc_tail_cache_add ,cache ,(+ heap 4096) -4096)
         (nl_gc_tail_cache_add ,cache ,(+ heap 8192) 4096)
         (nl_gc_tail_cache_complete ,cache)
         ;; The fast path must not read these survivor headers again.
         (syscall-direct 10 ,heap 4096 0 0 0 0)
         (syscall-direct 10 ,(+ heap 8192) 4096 0 0 0 0)
         (if (/= (nl_gc_index_fill_boot ,entry) 1) (syscall-direct 60 50 0 0 0 0 0) 0)
         (syscall-direct 10 ,heap 4096 3 0 0 0)
         (syscall-direct 10 ,(+ heap 8192) 4096 3 0 0 0)
         (if (/= (nl_gc_index_fill ,reference) 1) (syscall-direct 60 51 0 0 0 0 0) 0)
         (let ((i 0) (n (+ (* (nl_gc_index_bytes ,heap ,end) 2) 48)))
           (while (< i n)
             (if (/= (heap-read-u64 ,bits i) (heap-read-u64 ,refbits i))
                 (syscall-direct 60 52 0 0 0 0 0) 0)
             (setq i (+ i 8))))
         (if (/= (nl_gc_tail_cache_valid ,cache ,heap ,end ,heap) 1)
             (syscall-direct 60 53 0 0 0 0 0) 0)
         (ptr-write-u64 ,cache 8 ,heap)
         (if (/= (nl_gc_tail_cache_valid ,cache ,heap ,end ,heap) 0)
             (syscall-direct 60 58 0 0 0 0 0) 0)
         (ptr-write-u64 ,cache 8 ,(+ heap 1))
         (ptr-write-u64 ,stats 24 2)
         (if (/= (nl_gc_tail_cache_valid ,cache ,heap ,end ,heap) 0)
             (syscall-direct 60 54 0 0 0 0 0) 0)
         (ptr-write-u64 ,stats 24 1)
         (if (or (= (nl_gc_tail_cache_valid ,cache ,(+ heap 8) ,end ,heap) 1)
                 (= (nl_gc_tail_cache_valid ,cache ,heap ,(+ heap 8192) ,heap) 1)
                 (= (nl_gc_tail_cache_valid ,cache ,heap ,end ,(+ heap 8)) 1))
             (syscall-direct 60 55 0 0 0 0 0) 0)
         (ptr-write-u64 ,cache 48 1)
         (if (/= (nl_gc_tail_cache_valid ,cache ,heap ,end ,heap) 0)
             (syscall-direct 60 56 0 0 0 0 0) 0)
         (nl_gc_tail_cache_discard) (nl_gc_tail_cache_discard)
         (if (and (= (heap-read-u64 ,ctx 32) 0) (= (heap-read-u64 ,stats 0) 1)) 0 57)))
      (exit (cache_probe)))))

(ert-deftest nelisp-gcmark-tail-cache-rewalks-free-splits-and-growth ()
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--cache-source)) 0)))

(ert-deftest nelisp-gcmark-tail-cache-skipping-free-extent-is-red ()
  (should-not (equal (nelisp-gcmark-test--run
                      (nelisp-gcmark-extent-test--cache-source t)) 0)))

(defun nelisp-gcmark-extent-test--fixup-source (&optional broken)
  "Exercise multiple fixup pages, repair, abort cleanup and mapping OOM."
  (let* ((side #x39000000) (views #x38000000) (st side)
         (counts (+ side 512)) (header (+ side 32768))
         (forms (mapcar
                 (lambda (name)
                   (cl-subst st '(data-addr nl_strings_state)
                     (nelisp-gcmark-test--definition name nelisp-cc-string-blocks--source)
                     :test #'equal))
                 '(nl_string_note_fixup nl_string_finish_fixups))))
    (when broken
      (setq forms (cl-subst '(< n 511) '(< n 510)
                            forms :test #'equal)))
    `(seq
      ,@forms
      (defun nl_string_alloc_mapping (_n)
        (if (= (heap-read-u64 ,counts 24) 1) 0
          (let ((n (+ (heap-read-u64 ,counts 8) 1)))
            (seq (ptr-write-u64 ,counts 8 n) (+ ,side (* n 4096))))))
      (defun nl_os_free_chunk (_p n)
        (if (= n 4096)
            (ptr-write-u64 ,counts 16 (+ (heap-read-u64 ,counts 16) 1))
          (syscall-direct 60 60 0 0 0 0 0)))
      (defun nl_string_view_header (_sp) ,header)
      (defun fixup_probe ()
        (seq
         (syscall-direct 9 ,side 65536 3 50 -1 0)
         (syscall-direct 9 ,views 65536 3 50 -1 0)
         (ptr-write-u64 ,header 24 12345)
         (let ((i 0))
           (while (< i 1025)
             (nl_string_note_fixup (+ ,views (* i 32)) ,header)
             (setq i (+ i 1))))
         (if (/= (heap-read-u64 ,counts 8) 3) (syscall-direct 60 61 0 0 0 0 0) 0)
         (nl_string_finish_fixups 1)
         (let ((i 0))
           (while (< i 1025)
             (if (/= (heap-read-u64 (+ ,views (* i 32)) 16) 12345)
                 (syscall-direct 60 62 0 0 0 0 0) 0)
             (setq i (+ i 1))))
         (if (or (/= (heap-read-u64 ,counts 16) 3) (/= (heap-read-u64 ,st 64) 0))
             (syscall-direct 60 63 0 0 0 0 0) 0)
         ;; A discarded mark pass frees pages without rewriting a view.
         (nl_string_note_fixup ,views ,header)
         (ptr-write-u64 ,header 24 67890)
         (nl_string_finish_fixups 0)
         (if (/= (heap-read-u64 ,views 16) 12345) (syscall-direct 60 64 0 0 0 0 0) 0)
         ;; If a page cannot be obtained, pin sdata and synchronize now.
         (ptr-write-u64 ,counts 24 1)
         (nl_string_note_fixup ,views ,header)
         (if (and (= (heap-read-u64 ,st 56) 1)
                  (= (heap-read-u64 ,views 16) 67890)
                  (= (heap-read-u64 ,st 64) 0)
                  (= (heap-read-u64 ,counts 16) 4)) 0 65)))
      (exit (fixup_probe)))))

(ert-deftest nelisp-gcmark-fixups-use-private-pages-with-oom-pinning ()
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--fixup-source)) 0)))

(ert-deftest nelisp-gcmark-fixup-page-overrun-is-red ()
  (should-not (equal (nelisp-gcmark-test--run
                      (nelisp-gcmark-extent-test--fixup-source t)) 0)))

(ert-deftest nelisp-gcmark-extent-captures-next-index-spans ()
  (let* ((source (nelisp-gcmark-extent-test--source))
         (cache #x39006000)
         (stub (nelisp-gcmark-test--definition 'nl_gc_tail_cache_add source)))
    (setq source
          (cl-subst (nelisp-gcmark-test--definition
                     'nl_gc_tail_cache_add nelisp-standalone--gc-source)
                    stub source :test #'equal))
    (setq source
          (cl-subst `(seq
                       (ptr-write-u64 #x39004000 16 0)
                       (ptr-write-u64 #x39004000 32 ,(+ cache 1))
                       (ptr-write-u64 ,cache 0 #x38000000)
                       (ptr-write-u64 ,cache 8 #x38000000)
                       (ptr-write-u64 ,cache 16 #x38008018)
                       (ptr-write-u64 ,cache 24 4096)
                       (ptr-write-u64 ,cache 56 2048))
                    '(ptr-write-u64 #x39004000 16 0) source :test #'equal))
    (setq source
          (cl-subst `(and (= (heap-read-u64 ,cache 32) 2)
                          (= (heap-read-u64 ,cache 96) #x38000000)
                          (= (heap-read-u64 ,cache 104) -16)
                          (= (heap-read-u64 ,cache 112) #x38000020)
                          (= (heap-read-u64 ,cache 120) -32736)
                          (= (heap-read-u64 ,cache 48) 4)
                          (= (heap-read-u64 #x39005000 0) 2))
                    '(= (heap-read-u64 #x39005000 0) 2) source :test #'equal))
    (should (= (nelisp-gcmark-test--run source) 0))))

(ert-deftest nelisp-gcmark-tail-cache-copies-all-marks-and-falls-back-on-oom ()
  (let* ((side #x39000000) (ctx (+ side 16384)) (stats (+ side 20480))
         (st (+ stats 256)) (cache (+ side 32768))
         (source (nelisp-gcmark-extent-test--source))
         (make (nelisp-gcmark-test--definition 'nl_gc_tail_cache_make
                                             nelisp-standalone--gc-source)))
    (dolist (pair `((nl_gc_start_index . ,ctx) (nl_gc_stats . ,stats)
                   (nl_typed_alloc . ,st) (nl_gc_extent_state . ,(+ stats 128))))
      (setq make (cl-subst (cdr pair) `(data-addr ,(car pair)) make :test #'equal)))
    (setq source
          `(seq ,make
                ,(nelisp-gcmark-test--definition 'nl_gc_map_copy nelisp-standalone--gc-source)
                (defun nl_gc_chunk_end (_chunk) #x38008018)
                (defun nl_os_alloc_chunk (_bytes)
                  (if (= (heap-read-u64 ,stats 32) 1) 0 ,cache))
                (defun nl_os_commit_range (_base _old _new)
                  (if (= (heap-read-u64 ,stats 32) 2) 0 1))
                (defun nl_os_free_chunk (_base _bytes)
                  (ptr-write-u64 ,stats 40 (+ (heap-read-u64 ,stats 40) 1)))
                ,@(cdr source)))
    (setq source (cl-subst '(syscall-direct 9 #x39000000 131072 3 50 -1 0)
                            '(syscall-direct 9 #x39000000 65536 3 50 -1 0)
                            source :test #'equal))
    (setq source
          (cl-subst
           `(seq
             (ptr-write-u64 ,st 208 #x38000000)
             (ptr-write-u64 ,stats 32 1)
             (if (/= (nl_gc_tail_cache_make) 0) (syscall-direct 60 70 0 0 0 0 0) 0)
             (ptr-write-u64 ,stats 32 2)
             (if (or (/= (nl_gc_tail_cache_make) 0) (/= (heap-read-u64 ,stats 40) 1))
                 (syscall-direct 60 71 0 0 0 0 0) 0)
             (ptr-write-u64 ,stats 32 0)
             (if (/= (nl_gc_tail_cache_make) ,cache) (syscall-direct 60 72 0 0 0 0 0) 0)
             (if (or (/= (heap-read-u64 ,cache 8) #x38000003)
                     (/= (heap-read-u64 ,cache 16) #x38008018)
                     (/= (heap-read-u64 ,cache 40) 1))
                 (syscall-direct 60 73 0 0 0 0 0) 0)
             (let ((i 0) (map (nl_gc_sweep_map #x39001000))
                   (copy (+ ,cache (heap-read-u64 ,cache 56))))
               (while (< i (nl_gc_index_bytes #x38000000 #x38008018))
                 (if (/= (heap-read-u64 map i) (heap-read-u64 copy i))
                     (syscall-direct 60 74 0 0 0 0 0) 0)
                 (setq i (+ i 8))))
             (nl_gc_sweep_bitmap_range #x38000000 #x38008018))
           '(nl_gc_sweep_bitmap_range #x38000000 #x38008018) source :test #'equal))
    (should (= (nelisp-gcmark-test--run source) 0))))

(defun nelisp-gcmark-extent-test--fresh-index-source (&optional broken)
  "Check fresh zero pages, dirty-map fallback and explicit invalidation."
  (let* ((heap #x38000000) (side #x39000000) (ctx side) (st (+ side 256))
         (policy (+ side 1024)) (state (+ side 1280)) (control (+ side 1536))
         (descriptor (+ side 4096)) (mapa (+ side 65536)) (mapb (+ side 131072))
         (forms (mapcar
                 (lambda (name)
                   (let ((form (nelisp-gcmark-test--definition
                                name nelisp-standalone--gc-source)))
                     (dolist (pair `((nl_gc_start_index . ,ctx) (nl_typed_alloc . ,st)
                                    (nl_gc_policy . ,policy) (nl_gc_extent_state . ,state)))
                       (setq form (cl-subst (cdr pair) `(data-addr ,(car pair))
                                            form :test #'equal)))
                     form))
                 '(nl_gc_index_prepare nl_gc_index_clear nl_gc_index_end nl_gc_index_bytes nl_gc_index_count_bits nl_gc_map_zero nl_gc_map_zero_used
                   nl_gc_index_fill nl_gc_sweep_map nl_gc_sweep_note nl_gc_index_test
                   nl_gc_tail_cache_discard nl_gc_tail_cache_release))))
    (when (eq broken 'eager-zero)
      (setq forms (cl-subst '(seq (nl_alloc_zero_fill entry 0 need)
                                  (ptr-write-u64 ctx 24 count))
                            '(ptr-write-u64 ctx 24 count) forms :test #'equal)))
    (when (eq broken 'dirty-fallback)
      (setq forms (cl-subst '(defun nl_gc_map_zero (_to _bytes) 0)
                            (nelisp-gcmark-test--definition 'nl_gc_map_zero
                                                          nelisp-standalone--gc-source)
                            forms :test #'equal)))
    (when (eq broken 'free-old)
      (setq forms (cl-subst '(nl_os_free_chunk (heap-read-u64 ctx 0) need)
                            '(nl_os_free_chunk mapping capacity) forms :test #'equal)))
    `(seq
      ,@forms
      (defun nl_gc_clock_ns () 0)
      (defun nl_boot_build () 0)
      (defun nl_gc_index_fill_boot (_entry) 0)
      (defun nl_gc_tail_cache_valid (_cache _start _end _hi) 0)
      (defun nl_gc_chunk_end (_chunk) ,(+ heap 32))
      (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))
      (defun nl_os_alloc_chunk (_size)
        (let ((mode (heap-read-u64 ,control 0)) (n (heap-read-u64 ,control 8)))
          (seq (ptr-write-u64 ,control 8 (+ n 1))
               (if (= mode 1) 0 (if (= mode 2) ,mapb (if (= n 0) ,mapa ,mapb))))))
      (defun nl_os_commit_range (_p _old _new)
        (if (= (heap-read-u64 ,control 0) 2) 0 1))
      (defun nl_os_free_chunk (p _n)
        (seq (ptr-write-u64 ,control 16 (+ (heap-read-u64 ,control 16) 1))
             (ptr-write-u64 ,control 32 p)))
      (defun nl_alloc_zero_fill (p off size)
        (seq
         (ptr-write-u64 ,control 24 (+ (heap-read-u64 ,control 24) 1))
         ,(unless (eq broken 'dirty-fallback)
            '(let ((i off))
               (while (< i size) (ptr-write-u64 p i 0) (setq i (+ i 8)))))
         0))
      (defun fresh_index_probe ()
        (seq
         (syscall-direct 9 268435456 65536 3 50 -1 0)
         (syscall-direct 9 ,heap 65536 3 50 -1 0)
         ;; Fake allocations include their full reserved capacity and footer.
         (syscall-direct 9 ,side 524288 3 50 -1 0)
         (ptr-write-u64 ,heap 0 16) (ptr-write-u64 ,(+ heap 16) 0 16)
         (ptr-write-u64 268436160 0 ,descriptor)
         (ptr-write-u64 ,descriptor 24 ,heap)
         (if (or (/= (nl_gc_index_prepare) 1) (/= (heap-read-u64 ,ctx 0) ,mapa)
                 (/= (heap-read-u64 ,control 24) 0)
                 (/= (nl_gc_index_test ,mapa ,(+ heap 24)) 1))
             (syscall-direct 60 80 0 0 0 0 0) 0)
         (ptr-write-u64 ,ctx 32 ,mapa)
         (nl_gc_sweep_note ,(+ heap 8))
         ;; Reuse capacity without an OS allocation; obsolete interior
         ;; starts and old marks must still disappear before rebuilding.
         (ptr-write-u64 ,heap 0 32)
         (if (or (/= (nl_gc_index_prepare) 1) (/= (heap-read-u64 ,ctx 0) ,mapa)
                 (/= (heap-read-u64 ,control 8) 1)
                 (/= (nl_gc_index_test ,mapa ,(+ heap 24)) 0)
                 (/= (heap-read-u64 (nl_gc_sweep_map ,mapa) 0) 0)
                 (/= (heap-read-u64 ,control 16) 0))
             (syscall-direct 60 81 0 0 0 0 0) 0)
         (ptr-write-u64 ,ctx 32 ,mapa)
         (nl_gc_sweep_note ,(+ heap 8))
         (ptr-write-u64 ,state 0 1) (nl_gc_index_end)
         (if (/= (heap-read-u64 ,state 0) 0) (syscall-direct 60 82 0 0 0 0 0) 0)
         ;; Failed growth leaves the old mapping intact and inactive.
         (ptr-write-u64 ,control 0 1) (ptr-write-u64 ,ctx 8 0)
         (if (or (/= (nl_gc_index_prepare) 0) (/= (heap-read-u64 ,ctx 16) 0)
                 (/= (heap-read-u64 ,ctx 0) ,mapa))
             (syscall-direct 60 83 0 0 0 0 0) 0)
         (ptr-write-u64 ,control 0 2)
         (if (and (= (nl_gc_index_prepare) 0) (= (heap-read-u64 ,ctx 16) 0)
                  (= (heap-read-u64 ,ctx 0) ,mapa)
                  (= (heap-read-u64 ,control 32) ,mapb)) 0 84)))
      (exit (fresh_index_probe)))))

(ert-deftest nelisp-gcmark-index-reuses-capacity-with-oom-invalidation ()
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--fresh-index-source)) 0)))

(ert-deftest nelisp-gcmark-index-eager-zero-is-red ()
  (should-not (equal (nelisp-gcmark-test--run
                      (nelisp-gcmark-extent-test--fresh-index-source 'eager-zero)) 0)))

(ert-deftest nelisp-gcmark-index-dirty-fallback-is-red ()
  (should-not (equal (nelisp-gcmark-test--run
                      (nelisp-gcmark-extent-test--fresh-index-source 'dirty-fallback)) 0)))

(ert-deftest nelisp-gcmark-index-commit-oom-freeing-old-map-is-red ()
  (should-not (equal (nelisp-gcmark-test--run
                      (nelisp-gcmark-extent-test--fresh-index-source 'free-old)) 0)))

(ert-deftest nelisp-gcmark-tail-cache-reuses-image-holes ()
  "The complete bitmap includes mutable holes below the image watermark."
  (let* ((heap #x38000000) (side #x39000000) (st (+ side 20480))
         (cache (+ side 28672)) (end (+ heap 12304))
         (source (nelisp-gcmark-extent-test--cache-source)))
    (dolist (pair `(((ptr-write-u64 ,st 208 ,heap) . (ptr-write-u64 ,st 208 ,(+ heap 8192)))
                    ((ptr-write-u64 ,cache 8 ,(+ heap 1)) . (ptr-write-u64 ,cache 8 ,(+ heap 8193)))
                    ((ptr-write-u64 ,cache 8 ,heap) . (ptr-write-u64 ,cache 8 ,(+ heap 8192)))
                    ((nl_gc_tail_cache_valid ,cache ,heap ,end ,heap)
                     . (nl_gc_tail_cache_valid ,cache ,heap ,end ,(+ heap 8192)))))
      (setq source (cl-subst (cdr pair) (car pair) source :test #'equal)))
    (should (= 0 (nelisp-gcmark-test--run source)))))

(ert-deftest nelisp-gcmark-tail-cache-skips-unchanged-free-extents ()
  "An unchanged coalesced extent does not enter the header fill helper."
  (let* ((heap #x38000000)
         (source (nelisp-gcmark-extent-test--cache-source))
         (fill (nelisp-gcmark-test--definition 'nl_gc_index_fill_extent source)))
    (setq source (cl-subst `(ptr-write-u64 ,(+ heap 4096) 0 4098)
                           `(ptr-write-u64 ,(+ heap 4096) 0 16) source :test #'equal))
    (setq source (cl-subst `(defun nl_gc_test_fill_extent_real ,@(cddr fill)) fill source :test #'equal))
    (setq source `(seq
                  (defun nl_gc_index_fill_extent (entry hdr limit)
                    (if (= hdr ,(+ heap 4096)) (syscall-direct 60 86 0 0 0 0 0)
                      (nl_gc_test_fill_extent_real entry hdr limit)))
                  ,@(cdr source)))
    (should (= 0 (nelisp-gcmark-test--run source)))))

(ert-deftest nelisp-gcmark-tail-cache-clears-only-unreplayed-regions ()
  "Dirty old marks and appended starts cannot survive selective clearing."
  (let* ((side #x39000000) (entry side) (bits (+ side 4096))
         (cache (+ side 28672))
         (source (nelisp-gcmark-extent-test--cache-source))
         (call `(seq
                 (let ((i 0))
                   (while (< i 448)
                     (ptr-write-u64 ,bits i -1) (setq i (+ i 8))))
                 (nl_gc_index_clear ,entry ,cache ,(+ side 65536))
                 (nl_gc_index_fill_boot ,entry))))
    (setq source (cl-subst call `(nl_gc_index_fill_boot ,entry) source :test #'equal))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (let ((broken (cl-subst '(defun nl_gc_index_clear (_entry _cache _high) 0)
                           (nelisp-gcmark-test--definition 'nl_gc_index_clear source)
                           source :test #'equal)))
      (should-not (= 0 (nelisp-gcmark-test--run broken))))))

(defun nelisp-gcmark-extent-test--cons-sweep-source (&optional broken)
  "Sweep full, mixed, partial and reclaimable blocks with exact counters."
  (let* ((p #x38000000) (side #x39000000) (stats (+ side 256))
         (typed (+ side 512)) (n nelisp-standalone--cons-block-size)
         (marks nelisp-standalone--cons-marks-offset)
         (next nelisp-standalone--cons-next-offset)
         (dead nelisp-standalone--cons-dead-word)
         (forms (mapcar
                 (lambda (name)
                   (let ((f (nelisp-gcmark-test--definition name nelisp-standalone--gc-source)))
                     (dolist (pair `((nl_typed_alloc . ,side) (nl_gc_stats . ,stats)
                                    (nl_gc_typed_state . ,typed)))
                       (setq f (cl-subst (cdr pair) `(data-addr ,(car pair)) f :test #'equal)))
                     f)) '(nl_gc_top_bit nl_cons_block_unmarked_p nl_sweep_conses))))
    (when broken
      (setq forms (cl-subst '(setq dead_count 0) '(setq dead_count count) forms :test #'equal)))
    `(seq
      ,@forms
      (defun nl_ablock_free (_st block)
        (if (= block ,(+ p (* 3 32768)))
            (ptr-write-u64 ,stats 0 (+ (heap-read-u64 ,stats 0) 1))
          (syscall-direct 60 90 0 0 0 0 0)))
      (defun cons_sweep_probe ()
        (seq
         (syscall-direct 9 ,p 131072 3 50 -1 0)
         (syscall-direct 9 ,side 65536 3 50 -1 0)
         (ptr-write-u64 ,side 8 ,p) (ptr-write-u64 ,side 16 137)
         (ptr-write-u64 ,side 40 4) (ptr-write-u64 ,typed 0 1)
         (ptr-write-u64 ,p ,next ,(+ p 32768))
         (ptr-write-u64 ,(+ p 32768) ,next ,(+ p 65536))
         (ptr-write-u64 ,(+ p 65536) ,next ,(+ p 98304))
         (ptr-write-u64 ,p ,marks -1) (ptr-write-u64 ,p ,(+ marks 8) -1)
         ;; Mixed block: alternating marks in word 0, full marks afterwards,
         ;; including a final partial word. Dead blocks retain the reserve.
         (ptr-write-u64 ,(+ p 32768) ,marks 6148914691236517205)
         (let ((i 64))
           (while (< i ,n)
             (let ((wa (+ ,(+ p 32768) (+ ,marks (* (sar i 6) 8)))))
               (ptr-write-u64 wa 0 (logior (heap-read-u64 wa 0) (shl 1 (logand i 63)))))
             (setq i (+ i 1))))
         ;; A live cell must not receive a free-list link or dead marker.
         (ptr-write-u64 ,p 0 1001) (ptr-write-u64 ,p 8 2001)
         (nl_sweep_conses)
         (if (or (/= (heap-read-u64 ,side 24) ,(+ 128 (- n 32)))
                 (/= (heap-read-u64 ,side 32) ,(+ 9 32 n))
                 (/= (heap-read-u64 ,typed 32) ,(+ 128 (- n 32)))
                 (/= (heap-read-u64 ,stats 16) ,(* (+ 128 (- n 32)) 16))
                 (/= (heap-read-u64 ,side 40) 3)
                 (/= (heap-read-u64 ,stats 0) 1)
                 (/= (heap-read-u64 ,(+ p 65536) ,next) 0)
                 (/= (heap-read-u64 ,p 0) 1001) (/= (heap-read-u64 ,p 8) 2001))
             (syscall-direct 60 91 0 0 0 0 0) 0)
         (let ((c (heap-read-u64 ,side 0)) (count 0))
           (while (> c 0)
             (if (or (/= (heap-read-u64 c 0) ,dead) (> count ,(+ 9 32 n)))
                 (syscall-direct 60 92 0 0 0 0 0) 0)
             (setq c (heap-read-u64 c 8)) (setq count (+ count 1)))
           (if (/= count ,(+ 9 32 n)) (syscall-direct 60 93 0 0 0 0 0) 0))
         (let ((b ,p) (ok 1))
           (while (< b ,(+ p 98304))
             (let ((i 0))
               (while (< i ,nelisp-standalone--cons-marks-bytes)
                 (if (/= (heap-read-u64 b (+ ,marks i)) 0) (setq ok 0) 0)
                 (setq i (+ i 8))))
             (setq b (+ b 32768)))
           (if (= ok 1) 0 94))))
      (exit (cons_sweep_probe)))))

(ert-deftest nelisp-gcmark-cons-sweep-mixed-partial-and-dead-words ()
  (should (= 0 (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--cons-sweep-source)))))

(ert-deftest nelisp-gcmark-cons-sweep-lost-dead-count-is-red ()
  (should-not (= 0 (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--cons-sweep-source t)))))

(ert-deftest nelisp-gcmark-cons-sweep-contiguous-dead-runs ()
  "Bulk linking must preserve the live half of either mixed word."
  (dolist (mask '(-4294967296 4294967295))
    (let ((source (cl-subst mask 6148914691236517205
                            (nelisp-gcmark-extent-test--cons-sweep-source))))
      (should (= 0 (nelisp-gcmark-test--run source)))
      (let ((broken (cl-subst '(setq w 0)
                             '(setq w (if (= count 64) 0 (sar w count)))
                             source :test #'equal)))
        (should-not (equal source broken))
        (should-not (= 0 (nelisp-gcmark-test--run broken)))))))

(ert-deftest nelisp-gcmark-index-counts-free-bits-and-rejects-stale-marks ()
  "Bulk bitmap accounting subtracts free heads and rejects stale marks."
  (let* ((heap #x38000000) (side #x39000000) (entry side) (bits (+ side 4096))
         (extent (+ side 128))
         (forms (mapcar
                 (lambda (name)
                   (cl-subst extent '(data-addr nl_gc_extent_state)
                             (nelisp-gcmark-test--definition name nelisp-standalone--gc-source)
                             :test #'equal))
                 '(nl_gc_index_bytes nl_gc_index_count_bits nl_gc_sweep_map nl_gc_index_fill)))
         (source
          `(seq ,@forms
                (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))
                (defun accounting_probe ()
                  (seq
                   (syscall-direct 9 ,heap 65536 3 50 -1 0)
                   (syscall-direct 9 ,side 65536 3 50 -1 0)
                   (ptr-write-u64 ,entry 0 ,heap) (ptr-write-u64 ,entry 8 ,(+ heap 32))
                   (ptr-write-u64 ,entry 16 ,bits)
                   (ptr-write-u64 ,heap 0 -4294967280) (ptr-write-u64 ,heap 16 17179869202)
                   (nl_gc_index_fill ,entry)
                   (if (or (/= (heap-read-u64 ,extent 0) 0)
                           (/= (heap-read-u64 (nl_gc_sweep_map ,entry) 8) 1))
                       (syscall-direct 60 80 0 0 0 0 0) 0)
                   ,@(mapcar
                      (lambda (mark)
                        `(seq (ptr-write-u64 ,extent 0 0)
                              (ptr-write-u64 ,heap 0 ,(+ -4294967280 mark))
                              (nl_gc_index_fill ,entry)
                              (if (/= (heap-read-u64 ,extent 0) -1)
                                  (syscall-direct 60 81 0 0 0 0 0) 0)))
                      '(1 3 4 5 6 7)) 0))
                (exit (accounting_probe)))))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (let ((broken (cl-subst '(defun nl_gc_index_count_bits (_entry) 0)
                            (nelisp-gcmark-test--definition 'nl_gc_index_count_bits
                                                           nelisp-standalone--gc-source)
                            source :test #'equal)))
      (should-not (equal source broken))
      (should-not (= 0 (nelisp-gcmark-test--run broken))))))

(ert-deftest nelisp-gcmark-cons-discard-falls-back-on-kernel-rejection ()
  "The advisory reclaim operation must preserve its DONTNEED fallback."
  (let* ((side #x39000000)
         (form (nelisp-gcmark-test--definition 'nl_cons_discard_pages
                                              nelisp-standalone--arena-source))
         (form (cl-subst '(advice_probe base size)
                         '(syscall-direct 28 base size 8 0 0 0) form :test #'equal))
         (source
          `(seq ,form
                (defun advice_probe (base size)
                  (if (and (= base 4096) (= size 24576))
                      (heap-read-u64 ,side 0) -1))
                (defun nl_os_discard_free_pages (base size)
                  (if (and (= base 4096) (= size 24576))
                      (ptr-write-u64 ,side 8 (+ (heap-read-u64 ,side 8) 1))
                    (syscall-direct 60 82 0 0 0 0 0)))
                (defun advice_test ()
                  (seq
                   (syscall-direct 9 ,side 65536 3 50 -1 0)
                   (nl_cons_discard_pages 4096 24576)
                   (if (/= (heap-read-u64 ,side 8) 0) (syscall-direct 60 83 0 0 0 0 0) 0)
                   (ptr-write-u64 ,side 0 -22)
                   (nl_cons_discard_pages 4096 24576)
                   (if (= (heap-read-u64 ,side 8) 1) 0 84)))
                (exit (advice_test)))))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (let ((broken (cl-subst '(defun nl_cons_discard_pages (_base _size) 0)
                            form source :test #'equal)))
      (should-not (= 0 (nelisp-gcmark-test--run broken))))))

(ert-deftest nelisp-gcmark-dead-cons-block-does-not-touch-cell-pages ()
  "Bulk reclamation must use only bitmap/type metadata on dead blocks."
  (let* ((source (nelisp-gcmark-extent-test--cons-sweep-source))
         (source (cl-subst
                  '(seq (syscall-direct 10 #x38019000 24576 0 0 0 0)
                        (nl_sweep_conses))
                  '(nl_sweep_conses) source :test #'equal)))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (let ((broken (cl-subst '(defun nl_cons_block_unmarked_p (_block) 0)
                            (nelisp-gcmark-test--definition 'nl_cons_block_unmarked_p
                                                           nelisp-standalone--gc-source)
                            source :test #'equal)))
      (should-not (equal 0 (nelisp-gcmark-test--run broken))))))

(ert-deftest nelisp-gcmark-bitmap-counts-high-and-dense-words ()
  (let* ((side #x39000000) (bits (+ side 4096))
         (source
          `(seq
            ,(nelisp-gcmark-test--definition 'nl_gc_index_count_bits nelisp-standalone--gc-source)
            (defun nl_gc_index_bytes (_start _end) 8)
            (defun count_test ()
              (seq
               (syscall-direct 9 ,side 65536 3 50 -1 0)
               (ptr-write-u64 ,side 16 ,bits)
               ,@(mapcar
                  (lambda (pair)
                    `(seq (ptr-write-u64 ,bits 0 ,(car pair))
                          (if (/= (nl_gc_index_count_bits ,side) ,(cdr pair))
                              (syscall-direct 60 85 0 0 0 0 0) 0)))
                  '((0 . 0) (-1 . 64) (-9223372036854775808 . 1)
                    (6148914691236517205 . 32))) 0))
            (exit (count_test)))))
    (should (= 0 (nelisp-gcmark-test--run source)))))

(ert-deftest nelisp-gcmark-retyped-block-restores-zero-payload ()
  "Lazy-free cons pages must be zeroed before another cell kind can reuse them."
  (let* ((page #x38000000) (st #x38010000) (entry #x38011000)
         (allocate (nelisp-gcmark-test--definition 'nl_ablock_alloc nelisp-standalone--arena-source))
         (source
          `(seq ,allocate
                (defun nl_ablock_new_group (_st) 0)
                (defun nl_typed_registry_lookup (_group) ,entry)
                (defun nl_os_discard_free_pages (base size)
                  (if (and (= base ,(+ page 4096)) (= size 24576))
                      (syscall-direct 28 base size 4 0 0 0)
                    (syscall-direct 60 86 0 0 0 0 0)))
                (defun retype_test ()
                  (seq
                   (syscall-direct 9 ,page 131072 3 50 -1 0)
                   (ptr-write-u64 ,st 72 ,page)
                   (ptr-write-u64 ,page 4096 123456)
                   (if (or (/= (nl_ablock_alloc ,st 2) ,page)
                           (/= (heap-read-u64 ,page 4096) 0)
                           (/= (heap-read-u64 ,entry 8) 1)
                           (/= (heap-read-u64 ,page ,nelisp-standalone--gc-block-type-offset) 2))
                       87 0)))
                (exit (retype_test)))))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (let ((broken (cl-subst 0 '(nl_os_discard_free_pages (+ b 4096) 24576)
                            source :test #'equal)))
      (should-not (= 0 (nelisp-gcmark-test--run broken))))))


(defun nelisp-gcmark-extent-test--page-source (offset span &optional broken)
  "Replay a split free extent and compare its full bitmap/directory."
  (let* ((heap #x38000000) (side #x39000000) (entry side) (ref (+ side 64))
         (bits (+ side 4096)) (refbits (+ side 8192)) (flags (+ side 16384))
         (end (+ heap 16384)) (a (+ heap offset)) (b (+ a span))
         (forms
          (mapcar
           (lambda (name)
             (let ((form (cl-subst flags '(data-addr nl_gc_extent_state)
                                   (nelisp-gcmark-test--definition name nelisp-standalone--gc-source)
                                   :test #'equal)))
               form))
           '(nl_gc_index_fill_extent nl_gc_index_fill_extent_slow
             nl_gc_index_fill nl_gc_index_bytes nl_gc_index_count_bits nl_gc_sweep_map
             nl_gc_index_prefix_bits nl_gc_top_bit))))
    `(seq ,@forms
          (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))
          (defun page_test ()
            (seq
             (syscall-direct 9 ,heap 65536 3 50 -1 0)
             (syscall-direct 9 ,side 65536 3 50 -1 0)
             (ptr-write-u64 ,entry 0 ,heap) (ptr-write-u64 ,entry 8 ,end)
             (ptr-write-u64 ,entry 16 ,bits)
             (ptr-write-u64 ,ref 0 ,heap) (ptr-write-u64 ,ref 8 ,end)
             (ptr-write-u64 ,ref 16 ,refbits)
             (ptr-write-u64 ,heap 0 ,offset)
             (ptr-write-u64 ,a 0 ,(+ span 2))
             ,@(when (< b end) `((ptr-write-u64 ,b 0 ,(- end b))))
             (nl_gc_index_fill ,entry)
             (ptr-write-u64 ,a 0 16) (ptr-write-u64 ,(+ a 16) 0 ,(+ (- span 16) 2))
             (if (/= (nl_gc_index_fill_extent ,entry ,a ,b) 1)
                 (syscall-direct 60 92 0 0 0 0 0) 0)
             ,(unless broken `(nl_gc_index_prefix_bits ,entry))
             (nl_gc_index_fill ,ref)
             (let ((i 0) (bytes (+ (nl_gc_index_bytes ,heap ,end) 32)))
               (while (< i bytes)
                 (if (/= (heap-read-u64 ,bits i) (heap-read-u64 ,refbits i))
                     (syscall-direct 60 93 0 0 0 0 0) 0)
                 (setq i (+ i 8)))) 0))
          (exit (page_test)))))

(ert-deftest nelisp-gcmark-replayed-bitmap-preserves-boundary-predecessors ()
  "Build the directory from starts, including exact page-boundary starts."
  (dolist (case '((256 512) (4000 88) (4080 32) (4096 512) (12288 4096)))
    (should (= 0 (nelisp-gcmark-test--run
                  (nelisp-gcmark-extent-test--page-source (car case) (cadr case))))))
  (should-not (= 0 (nelisp-gcmark-test--run
                    (nelisp-gcmark-extent-test--page-source 4000 88 t)))))

(ert-deftest nelisp-gcmark-full-index-respects-protected-mark-map ()
  "Only the prefix completion loop needs its end-directory bound."
  (let* ((heap #x38000000) (side #x39000000) (guard (+ side 32768))
         (bits (- guard 4608)) (flags (+ side 256))
         (forms (mapcar
                 (lambda (name)
                   (cl-subst flags '(data-addr nl_gc_extent_state)
                             (nelisp-gcmark-test--definition name nelisp-standalone--gc-source)
                             :test #'equal))
                 '(nl_gc_index_fill nl_gc_index_bytes nl_gc_index_count_bits nl_gc_sweep_map)))
         (source
          `(seq ,@forms
                (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))
                (defun prefix_test ()
                  (seq
                   (syscall-direct 9 ,heap 262144 3 50 -1 0)
                   (syscall-direct 9 ,side 65536 3 50 -1 0)
                   (ptr-write-u64 ,side 0 ,heap) (ptr-write-u64 ,side 8 ,(+ heap 262144))
                   (ptr-write-u64 ,side 16 ,bits)
                   (let ((h ,heap)) (while (< h ,(+ heap 262144)) (ptr-write-u64 h 0 16) (setq h (+ h 16))))
                   (syscall-direct 10 ,guard 4096 0 0 0 0)
                   (if (and (= (nl_gc_index_fill ,side) 1)
                            (= (heap-read-u64 ,(+ guard 4096) 0) 16384)) 0 94)))
                (exit (prefix_test)))))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (let ((broken (cl-subst '(while (= ok 1)
                              (ptr-write-u64 page 0 previous) (setq page (+ page 8)))
                            '(while (and (= ok 1) (< page prefix-end))
                               (ptr-write-u64 page 0 previous) (setq page (+ page 8)))
                            source :test #'equal)))
      (should-not (equal source broken))
      (should-not (equal 0 (nelisp-gcmark-test--run broken))))))


(ert-deftest nelisp-gcmark-replay-terminates-at-malformed-header ()
  "Every header walker must reject a bad size before the next guard page."
  (let* ((heap #x38000000) (side #x39000000) (flags (+ side 1024)) (st (+ side 256))
         (first (+ heap 4080)) (end (+ heap 4096))
         (forms (mapcar
                 (lambda (name)
                   (cl-subst st '(data-addr nl_typed_alloc)
                     (cl-subst flags '(data-addr nl_gc_extent_state)
                               (nelisp-gcmark-test--definition name nelisp-standalone--gc-source)
                               :test #'equal) :test #'equal))
                 '(nl_gc_index_fill_extent nl_gc_index_fill_extent_slow nl_gc_index_fill nl_gc_index_fill_boot_stream
                   nl_gc_index_bytes nl_gc_index_count_bits nl_gc_sweep_map)))
         (source
          `(seq ,@forms
                (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))
                (defun malformed_probe ()
                  (seq
                   (syscall-direct 9 ,heap 8192 3 50 -1 0)
                   (syscall-direct 9 ,side 8192 3 50 -1 0)
                   (syscall-direct 10 ,end 4096 0 0 0 0)
                   (ptr-write-u64 ,side 0 ,first) (ptr-write-u64 ,side 8 ,end)
                   (ptr-write-u64 ,side 16 ,(+ side 4096))
                   (ptr-write-u64 ,st 208 ,first)
                   ,@(mapcar
                      (lambda (bt)
                        `(seq (ptr-write-u64 ,first 0 ,bt)
                              (if (and (= (nl_gc_index_fill_extent ,side ,first ,end) -1)
                                       (= (nl_gc_index_fill ,side) 0)
                                       (= (nl_gc_index_fill_boot_stream ,side) 0))
                                  0 (syscall-direct 60 95 0 0 0 0 0))))
                      '(0 8 24 31)) 0))
                (exit (malformed_probe)))))
    (should (= 0 (nelisp-gcmark-test--run source)))))

(defun nelisp-gcmark-extent-test--high-water-source (&optional broken)
  "Protect untouched capacity and exercise grow, shrink and regrow."
  (let* ((heap #x38000000) (side #x50000000) (ctx side) (st (+ side 256))
         (state (+ side 1024)) (policy (+ side 1280)) (control (+ side 1536))
         (chunk (+ side 4096)) (mapping (+ side 1048576)) (cache (+ side 6291456))
         (forms
          (mapcar
           (lambda (name)
             (let ((form (copy-tree (nelisp-gcmark-test--definition name nelisp-standalone--gc-source))))
               (dolist (pair `((nl_gc_start_index . ,ctx) (nl_typed_alloc . ,st)
                              (nl_gc_extent_state . ,state) (nl_gc_policy . ,policy)))
                 (setq form (cl-subst (cdr pair) `(data-addr ,(car pair)) form :test #'equal)))
               form))
           '(nl_gc_index_prepare nl_gc_index_clear nl_gc_index_end nl_gc_index_bytes
             nl_gc_sweep_map nl_gc_sweep_dead_count nl_gc_map_zero nl_gc_map_zero_used))))
    (when (eq broken 'unbounded)
      (setq forms (cl-subst '(defun nl_gc_map_zero_used (to bytes _high) (nl_gc_map_zero to bytes))
                           (nelisp-gcmark-test--definition 'nl_gc_map_zero_used forms) forms :test #'equal)))
    (when (eq broken 'forget-maximum)
      (setq forms (cl-subst 'need '(if (< used need) need used) forms :test #'equal)))
    `(seq ,@forms
          (defun nl_gc_clock_ns () 0)
          (defun nl_boot_build () 0)
          (defun nl_gc_index_fill (_entry) 1)
          (defun nl_gc_index_fill_boot (_entry) 1)
          (defun nl_gc_tail_cache_valid (_cache _start _end _hi) 0)
          (defun nl_gc_tail_cache_discard () (ptr-write-u64 ,ctx 32 0))
          (defun nl_gc_chunk_end (_chunk) (heap-read-u64 ,control 0))
          (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))
          (defun nl_os_alloc_chunk (_bytes)
            (if (/= (heap-read-u64 ,control 8) 0) (syscall-direct 60 96 0 0 0 0 0)
              (seq (ptr-write-u64 ,control 8 1) ,mapping)))
          (defun nl_os_commit_range (_p _old _new) 1)
          (defun nl_os_free_chunk (_p _bytes) (syscall-direct 60 97 0 0 0 0 0))
          (defun nl_alloc_zero_fill (_p _off _bytes) (syscall-direct 60 98 0 0 0 0 0))
          (defun high_water_snapshot ()
            (seq (ptr-write-u64 ,cache 8 ,(if (eq broken 'old-format) 1 3))
                 (ptr-write-u64 ,cache 64
                   (heap-read-u64 ,mapping (- (heap-read-u64 ,ctx 8) 8)))
                 (ptr-write-u64 ,cache 72 ,(if (eq broken 'wrong-owner) (+ mapping 65536) mapping))
                 (ptr-write-u64 ,ctx 32 ,(+ cache 1))))
          (defun high_water_probe ()
            (seq
             (syscall-direct 9 268435456 65536 3 50 -1 0)
             (syscall-direct 9 ,side 8388608 3 50 -1 0)
             (ptr-write-u64 268436160 0 ,(if (eq broken 'empty) 0 chunk))
             (ptr-write-u64 ,chunk 24 ,heap)
             (ptr-write-u64 ,control 0 ,(+ heap 262144))
             (if (/= (nl_gc_index_prepare) 1) (syscall-direct 60 90 0 0 0 0 0) 0)
             ,@(when (eq broken 'empty) '((syscall-direct 60 0 0 0 0 0 0)))
             ;; Header totals start at zero in this fixture. The footer must
             ;; not appear as a kept-object count in the real census helper.
             (if (/= (nl_gc_sweep_dead_count) 0) (syscall-direct 60 89 0 0 0 0 0) 0)
             (high_water_snapshot)
             (if (/= (heap-read-u64 ,cache 64) 65536) (syscall-direct 60 91 0 0 0 0 0) 0)
             ;; The grown index is allowed to write its new counters, but
             ;; clearing must stop before this unused interior page.
             (syscall-direct 10 ,(+ mapping 65536) 4096 0 0 0 0)
             (ptr-write-u64 ,control 0 ,(+ heap 4194304))
             (if (/= (nl_gc_index_prepare) 1) (syscall-direct 60 92 0 0 0 0 0) 0)
             (syscall-direct 10 ,(+ mapping 65536) 4096 3 0 0 0)
             (high_water_snapshot)
             (if (/= (heap-read-u64 ,cache 64) 196608) (syscall-direct 60 93 0 0 0 0 0) 0)
             (ptr-write-u64 ,mapping 68000 12345)
             (ptr-write-u64 ,control 0 ,(+ heap 131072))
             (nl_gc_index_prepare)
             (high_water_snapshot)
             (if (/= (heap-read-u64 ,cache 64) 196608) (syscall-direct 60 94 0 0 0 0 0) 0)
             (ptr-write-u64 ,control 0 ,(+ heap 2097152))
             (nl_gc_index_prepare)
             (if (and (= (heap-read-u64 ,mapping 68000) 0)
                      (= (heap-read-u64 ,control 8) 1)) 0 95)))
          (exit (high_water_probe)))))

(ert-deftest nelisp-gcmark-index-empty-chunk-list-does-not-write-a-counter ()
  (should (= 0 (nelisp-gcmark-test--run
                 (nelisp-gcmark-extent-test--high-water-source 'empty)))))

(ert-deftest nelisp-gcmark-index-clears-used-capacity-across-shrink-and-regrowth ()
  (should (= 0 (nelisp-gcmark-test--run (nelisp-gcmark-extent-test--high-water-source))))
  (dolist (broken '(unbounded forget-maximum old-format wrong-owner))
    (should-not (equal 0 (nelisp-gcmark-test--run
                      (nelisp-gcmark-extent-test--high-water-source broken))))))

(ert-deftest nelisp-gcmark-tail-cache-version-three-preserves-index-and-owner ()
  (let* ((source (nelisp-gcmark-extent-test--cache-source))
         (cache #x39007000))
    (setq source (cons 'seq (cons '(defun legacy_format_p (cache hi)
                                       (= (heap-read-u64 cache 8) (+ hi 1)))
                                  (cdr source))))
    ;; A format 3 snapshot has no legacy directory and must not overwrite
    ;; its mapping high water/owner when completion is called.
    (setq source (cl-subst '(ptr-write-u64 #x39007000 8 #x38000003)
                          '(ptr-write-u64 #x39007000 8 #x38000001) source :test #'equal))
    (setq source (cl-subst '(seq (ptr-write-u64 #x39007000 64 196608)
                                (ptr-write-u64 #x39007000 72 123456)
                                (nl_gc_tail_cache_complete #x39007000)
                                (if (and (= (heap-read-u64 #x39007000 64) 196608)
                                         (= (heap-read-u64 #x39007000 72) 123456)
                                         (= (legacy_format_p #x39007000 #x38000000) 0))
                                    0 (syscall-direct 60 99 0 0 0 0 0)))
                          '(nl_gc_tail_cache_complete #x39007000) source :test #'equal))
    (should (= 0 (nelisp-gcmark-test--run source)))))

(ert-deftest nelisp-gcmark-index-high-water-does-not-pollute-dead-count ()
  (let* ((source (nelisp-gcmark-extent-test--high-water-source))
         (footer '(ptr-write-u64 (heap-read-u64 ctx 0) (- (heap-read-u64 ctx 8) 8)
                                (if (< used need) need used)))
         (broken (cl-subst
                  `(seq ,footer
                        (ptr-write-u64 (+ (nl_gc_sweep_map (heap-read-u64 ctx 0))
                                          (nl_gc_index_bytes
                                           (heap-read-u64 (heap-read-u64 ctx 0) 0)
                                           (heap-read-u64 (heap-read-u64 ctx 0) 8)))
                                       8 need))
                  footer source :test #'equal)))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (should-not (equal source broken))
    (should (= 89 (nelisp-gcmark-test--run broken)))))

(ert-deftest nelisp-gcmark-extent-short-tail-does-not-read-the-guard-page ()
  "Reject an eight-byte remainder without reading its unmapped header."
  (let* ((heap #x38000000) (side #x39000000) (entry side)
         (forms (cl-remove-if-not
                 (lambda (f) (memq (and (consp f) (cadr f))
                              '(nl_gc_index_fill_extent nl_gc_index_fill_extent_slow)))
                 (cdr nelisp-standalone--gc-source)))
         (forms (cl-subst (+ side 1024) '(data-addr nl_gc_extent_state) forms :test #'equal))
         (source `(seq ,@forms
                       (defun short_tail_probe ()
                         (seq
                          (syscall-direct 9 ,heap 8192 3 50 -1 0)
                          (syscall-direct 10 ,(+ heap 4096) 4096 0 0 0 0)
                          (syscall-direct 9 ,side 65536 3 50 -1 0)
                          (ptr-write-u64 ,entry 0 ,heap)
                          (ptr-write-u64 ,entry 8 ,(+ heap 4104))
                          (ptr-write-u64 ,entry 16 ,(+ side 4096))
                          (ptr-write-u64 ,heap 3976 40)
                          (ptr-write-u64 ,heap 4016 40)
                          (ptr-write-u64 ,heap 4056 40)
                          (if (= (nl_gc_index_fill_extent ,entry ,(+ heap 3976) ,(+ heap 4104)) -1)
                              0 101)))
                       (exit (short_tail_probe)))))
    (should (equal 0 (nelisp-gcmark-test--run source)))
    (let ((broken (cl-subst 'entry '(if (= hdr end) entry -1) source :test #'equal)))
      (should-not (equal source broken))
      (should (= 101 (nelisp-gcmark-test--run broken))))))

(defun nelisp-gcmark-extent-test--four-source (offset count flags &optional marked broken guard)
  "Compare replay with the independent full header-chain builder."
  (let* ((heap #x38000000) (side #x39000000) (entry side) (ref (+ side 64))
         (bits (+ side 4096)) (refbits (+ side 8192)) (state (+ side 16384))
         (a (+ heap offset)) (end (+ a (* count 40)))
         (forms (mapcar
                 (lambda (name)
                   (cl-subst state '(data-addr nl_gc_extent_state)
                             (nelisp-gcmark-test--definition name nelisp-standalone--gc-source)
                             :test #'equal))
                 '(nl_gc_index_fill_extent nl_gc_index_fill_extent_slow
                   nl_gc_index_fill nl_gc_index_bytes nl_gc_index_count_bits
                   nl_gc_sweep_map nl_gc_index_prefix_bits nl_gc_top_bit))))
    (when broken
      (let ((old forms))
        (setq forms (cl-subst 1 (if (eq broken 'flags)
                                   '(= (heap-read-u32 hdr 40) 40)
                                 '(<= (+ hdr 144) limit)) forms :test #'equal))
        (should-not (equal forms old))))
    `(seq ,@forms
          (defun nl_align_up (n align) (logand (+ n (- align 1)) (- 0 align)))
          (defun four_probe ()
            (seq
             (syscall-direct 9 ,heap 8192 3 50 -1 0)
             ,@(when guard `((syscall-direct 10 ,(+ heap 4096) 4096 0 0 0 0)))
             (syscall-direct 9 ,side 65536 3 50 -1 0)
             (ptr-write-u64 ,entry 0 ,heap) (ptr-write-u64 ,entry 8 ,end)
             (ptr-write-u64 ,entry 16 ,bits)
             (ptr-write-u64 ,ref 0 ,heap) (ptr-write-u64 ,ref 8 ,end)
             (ptr-write-u64 ,ref 16 ,refbits)
             ,@(when (> offset 0) `((ptr-write-u64 ,heap 0 ,offset)))
             ,@(cl-loop for i below count collect
                        `(ptr-write-u64 ,a ,(* i 40)
                                        ,(+ -4294967296 40 (if (eql i marked) flags 0))))
             (nl_gc_index_fill ,ref)
             ;; The unchanged predecessor header already has its start bit.
             ,@(when (> offset 0) `((ptr-write-u8 ,bits 0 2)))
             (ptr-write-u64 ,state 0 0)
             (if (/= (nl_gc_index_fill_extent ,entry ,a ,end)
                     ,(- count (if (= flags 2) 1 0)))
                 (syscall-direct 60 102 0 0 0 0 0) 0)
             (if (/= (heap-read-u64 ,state 0) ,(if (memq flags '(0 2)) 0 -1))
                 (syscall-direct 60 103 0 0 0 0 0) 0)
             (nl_gc_index_prefix_bits ,entry)
             (let ((i 0) (length (+ (nl_gc_index_bytes ,heap ,end) 8)))
               (while (< i length)
                 (if (/= (heap-read-u64 ,bits i) (heap-read-u64 ,refbits i))
                     (syscall-direct 60 104 0 0 0 0 0) 0)
                 (setq i (+ i 8)))) 0))
          (exit (four_probe)))))

(ert-deftest nelisp-gcmark-extent-four-header-batch-preserves-all-starts ()
  (dolist (offset '(0 16 24 32 40 48 56 72 352))
    (should (equal 0 (nelisp-gcmark-test--run
                     (nelisp-gcmark-extent-test--four-source offset 4 0)))))
  (dolist (case '((1 1) (2 2) (3 7)))
    (should (equal 0 (nelisp-gcmark-test--run
                     (nelisp-gcmark-extent-test--four-source 16 4 (cadr case) (car case))))))
  (should (equal 0 (nelisp-gcmark-test--run
                   (nelisp-gcmark-extent-test--four-source 3976 3 0 nil nil t)))))

(ert-deftest nelisp-gcmark-extent-four-header-flags-negative-control ()
  (should (equal 0 (nelisp-gcmark-test--run
                   (nelisp-gcmark-extent-test--four-source 16 4 2 1))))
  (should-not (equal 0 (nelisp-gcmark-test--run
                       (nelisp-gcmark-extent-test--four-source 16 4 2 1 'flags)))))

(ert-deftest nelisp-gcmark-extent-four-header-bound-negative-control ()
  (should (equal 0 (nelisp-gcmark-test--run
                   (nelisp-gcmark-extent-test--four-source 3976 3 0 nil nil t))))
  (should-not (equal 0 (nelisp-gcmark-test--run
                       (nelisp-gcmark-extent-test--four-source 3976 3 0 nil 'bound t)))))

(provide 'nelisp-gcmark-extent-test)
