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
                  '(nl_gc_index_bytes nl_gc_sweep_map nl_gc_index_fill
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
                  '(nl_gc_index_bytes nl_gc_sweep_map nl_gc_index_fill
                    nl_gc_tail_cache_starts nl_gc_index_prefix_bits nl_gc_top_bit
                    nl_gc_tail_cache_valid nl_gc_tail_cache_add
                    nl_gc_tail_cache_discard nl_gc_tail_cache_release))))
    (push (cl-subst st '(data-addr nl_typed_alloc)
           (cl-subst ctx '(data-addr nl_gc_start_index)
             (cl-subst (+ st 512) '(data-addr nl_gc_extent_state)
               (nelisp-gcmark-test--definition
                'nl_gc_index_fill_boot nelisp-standalone--gc-source)
               :test #'equal) :test #'equal) :test #'equal) forms)
    (when broken
      (setq forms (cl-subst '(setq limit hdr)
                           '(setq limit (+ hdr (- 0 span)))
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
         (ptr-write-u64 ,cache 0 ,heap) (ptr-write-u64 ,cache 8 ,heap)
         (ptr-write-u64 ,cache 16 ,(+ heap 12288))
         (ptr-write-u64 ,cache 24 4096) (ptr-write-u64 ,cache 40 1)
         (ptr-write-u64 ,cache 48 4) (ptr-write-u64 ,cache 56 2048)
         (nl_gc_tail_cache_add ,cache ,heap 4096)
         (nl_gc_tail_cache_add ,cache ,(+ heap 4096) -4096)
         (nl_gc_tail_cache_add ,cache ,(+ heap 8192) 4096)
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
                       (ptr-write-u64 ,cache 8 #x38000000)
                       (ptr-write-u64 ,cache 16 #x38008018)
                       (ptr-write-u64 ,cache 24 4096)
                       (ptr-write-u64 ,cache 56 2048))
                    '(ptr-write-u64 #x39004000 16 0) source :test #'equal))
    (setq source
          (cl-subst `(and (= (heap-read-u64 ,cache 32) 2)
                          (= (heap-read-u64 ,cache 64) #x38000000)
                          (= (heap-read-u64 ,cache 72) -16)
                          (= (heap-read-u64 ,cache 80) #x38000020)
                          (= (heap-read-u64 ,cache 88) -32736)
                          (= (heap-read-u64 ,cache 48) 4)
                          (= (heap-read-u64 #x39005000 0) 2))
                    '(= (heap-read-u64 #x39005000 0) 2) source :test #'equal))
    (should (= (nelisp-gcmark-test--run source) 0))))

(ert-deftest nelisp-gcmark-tail-cache-copies-marks-and-falls-back-on-oom ()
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
             (if (or (/= (heap-read-u64 ,cache 8) #x38000000)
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
                 '(nl_gc_index_prepare nl_gc_index_end nl_gc_index_bytes
                   nl_gc_index_fill nl_gc_sweep_map nl_gc_sweep_note nl_gc_index_test
                   nl_gc_tail_cache_discard nl_gc_tail_cache_release))))
    (when (eq broken 'eager-zero)
      (setq forms (cl-subst '(seq (nl_alloc_zero_fill entry 0 need)
                                  (ptr-write-u64 ctx 24 count))
                            '(ptr-write-u64 ctx 24 count) forms :test #'equal)))
    (when (eq broken 'free-old)
      (setq forms (cl-subst '(nl_os_free_chunk (heap-read-u64 ctx 0) need)
                            '(nl_os_free_chunk mapping need) forms :test #'equal)))
    `(seq
      ,@forms
      (defun nl_gc_clock_ns () 0)
      (defun nl_boot_build () 0)
      (defun nl_gc_index_fill_boot (_entry) 0)
      (defun nl_gc_chunk_end (_chunk) ,(+ heap 32))
      (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))
      (defun nl_os_alloc_chunk (_size)
        (let ((mode (heap-read-u64 ,control 0)) (n (heap-read-u64 ,control 8)))
          (seq (ptr-write-u64 ,control 8 (+ n 1))
               (if (= mode 1) 0 (if (= mode 2) ,mapa (if (= n 0) ,mapa ,mapb))))))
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
         (syscall-direct 9 ,side 262144 3 50 -1 0)
         (ptr-write-u64 ,heap 0 16) (ptr-write-u64 ,(+ heap 16) 0 16)
         (ptr-write-u64 268436160 0 ,descriptor)
         (ptr-write-u64 ,descriptor 24 ,heap)
         (if (or (/= (nl_gc_index_prepare) 1) (/= (heap-read-u64 ,ctx 0) ,mapa)
                 (/= (heap-read-u64 ,control 24) 0)
                 (/= (nl_gc_index_test ,mapa ,(+ heap 24)) 1))
             (syscall-direct 60 80 0 0 0 0 0) 0)
         (ptr-write-u64 ,ctx 32 ,mapa)
         (nl_gc_sweep_note ,(+ heap 8))
         ;; Simulate coalescing. The obsolete interior start and old mark
         ;; must not survive the next cycle's new anonymous mapping.
         (ptr-write-u64 ,heap 0 32)
         (if (or (/= (nl_gc_index_prepare) 1) (/= (heap-read-u64 ,ctx 0) ,mapb)
                 (/= (heap-read-u64 ,control 24) 0)
                 (/= (nl_gc_index_test ,mapb ,(+ heap 24)) 0)
                 (/= (heap-read-u64 (nl_gc_sweep_map ,mapb) 0) 0)
                 (/= (heap-read-u64 ,control 16) 1))
             (syscall-direct 60 81 0 0 0 0 0) 0)
         (ptr-write-u64 ,ctx 32 ,mapb)
         (nl_gc_sweep_note ,(+ heap 8))
         (ptr-write-u64 ,state 0 1) (nl_gc_index_end)
         (if (/= (heap-read-u64 ,state 0) 0) (syscall-direct 60 82 0 0 0 0 0) 0)
         ;; mmap OOM: retain the old capacity, explicitly zero and rebuild.
         (ptr-write-u64 ,control 0 1)
         (if (or (/= (nl_gc_index_prepare) 1) (/= (heap-read-u64 ,ctx 0) ,mapb)
                 (/= (heap-read-u64 ,control 24) 1)
                 (/= (heap-read-u64 (nl_gc_sweep_map ,mapb) 0) 0))
             (syscall-direct 60 83 0 0 0 0 0) 0)
         ;; Commit OOM follows the same fallback and frees the candidate.
         (ptr-write-u64 ,control 0 2)
         (if (or (/= (nl_gc_index_prepare) 1) (/= (heap-read-u64 ,ctx 0) ,mapb)
                 (/= (heap-read-u64 ,control 24) 2)
                 (/= (heap-read-u64 ,control 32) ,mapa))
             (syscall-direct 60 84 0 0 0 0 0) 0)
         ;; Without sufficient old capacity, fail closed and leave inactive.
         (ptr-write-u64 ,control 0 1) (ptr-write-u64 ,ctx 8 0)
         (if (and (= (nl_gc_index_prepare) 0) (= (heap-read-u64 ,ctx 16) 0)
                  (= (heap-read-u64 ,ctx 0) ,mapb)) 0 85)))
      (exit (fresh_index_probe)))))

(ert-deftest nelisp-gcmark-index-uses-os-zero-pages-with-oom-fallback ()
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

(provide 'nelisp-gcmark-extent-test)
