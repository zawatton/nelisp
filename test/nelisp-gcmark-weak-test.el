;;; nelisp-gcmark-weak-test.el --- Weak GC scheduling probes -*- lexical-binding: t; -*-
(require 'nelisp-gcmark-test)

(defun nelisp-gcmark-weak-test--source (dead &optional fail)
  "Two key-weak tables; the second activates the first unless DEAD."
  (let* ((p #x38000000) (flags (+ p 256)) (counts (+ p 512))
         (head (+ p 768)) (state (+ p 1024))
         (b1 (+ p 4096)) (b2 (+ p 28672))
         (m1 (+ p 8192)) (m2 (+ p 32768))
         (forms (mapcar
                 (lambda (name)
                   (let ((form (nelisp-gcmark-test--definition
                                name nelisp-standalone--gc-source)))
                     (setq form (cl-subst head '(data-addr nl_gc_weak_head) form :test #'equal))
                     (cl-subst state '(data-addr nl_typed_alloc) form :test #'equal)))
                 '(nl_gc_map_copy nl_gc_weak_meta_slot nl_gc_weak_keep nl_gc_weak_pending_add nl_gc_weak_pending_scan nl_gc_weak_pending_remove nl_gc_weak_visit nl_gc_weak_finish_full nl_gc_weak_finish))))
    `(seq
      ,@forms
      (defun nl_os_alloc_chunk (bytes)
        (let ((n (+ (heap-read-u64 ,flags 16) 1)))
          (seq (ptr-write-u64 ,flags 16 n)
               (if (= n ,(or fail -1)) 0
                 (let ((a (syscall-direct 9 0 bytes 3 34 -1 0)))
                   (if (< a 0) 0 a))))))
      (defun nl_os_commit_range (_base _start _bytes) 1)
      (defun nl_os_free_chunk (base bytes) (syscall-direct 11 base bytes 0 0 0 0))
      (defun nl_word_payload (w) (- w 6))
      (defun vector-len (w) (sar (heap-read-u64 (- w 6) 0) 8))
      (defun nl_gc_weak_table_mode (box)
        (let ((offset (if (= box ,b1) 0 8)))
          (seq (ptr-write-u64 ,counts offset (+ (heap-read-u64 ,counts offset) 1)) 1)))
      (defun nl_gc_weak_survives (word)
        (if (= word 99) 1
          (if (= word 101) (heap-read-u64 ,flags 0)
            (if (= word 102) (heap-read-u64 ,flags 8) 0))))
      (defun nl_gc_weak_mark_endpoint (word live _lo _hi)
        (if (= live 1) 0
          (if (= word 101) (seq (ptr-write-u64 ,flags 0 1) 1)
            (if (= word 102) (seq (ptr-write-u64 ,flags 8 1) 1) 0))))
      (defun probe ()
        (seq
         (syscall-direct 9 ,p 65536 3 50 -1 0)
         ,@(cl-mapcan
            (lambda (row)
              (pcase-let ((`(,box ,meta ,key ,value ,next) row))
                (let ((index (+ meta 4096)) (pairs (+ meta 8192))
                      (hash (+ meta 12288)) (chain (+ meta 16384)))
                  `((ptr-write-u64 ,box 0 ,(+ meta 6))
                    (ptr-write-u64 ,box 8 ,(+ index 6))
                    (ptr-write-u64 ,meta 0 ,(+ (* 15 256) 8))
                    (ptr-write-u64 ,meta 16 5)
                    (ptr-write-u64 ,meta 88 ,(+ (* next 4) 1))
                    (ptr-write-u64 ,meta 96 ,(+ pairs 6))
                    (ptr-write-u64 ,meta 104 ,(+ hash 6))
                    (ptr-write-u64 ,meta 112 -3)
                    (ptr-write-u64 ,meta 120 ,(+ chain 6))
                    (ptr-write-u64 ,index 0 264)
                    (ptr-write-u64 ,index 8 1)
                    (ptr-write-u64 ,pairs 0 520)
                    (ptr-write-u64 ,pairs 8 ,key)
                    (ptr-write-u64 ,pairs 16 ,value)
                    (ptr-write-u64 ,hash 0 264)
                    (ptr-write-u64 ,hash 8 0)
                    (ptr-write-u64 ,chain 0 264)
                    (ptr-write-u64 ,chain 8 -3)))))
            `((,b1 ,m1 101 102 ,b2) (,b2 ,m2 ,(if dead 100 99) 101 0)))
         (ptr-write-u64 ,head 0 ,b1)
         (nl_gc_weak_finish)
         (if (/= (heap-read-u64 ,head 0) 0) 1
           (if (/= (heap-read-u64 ,m1 88) 1) 2
             (if (/= (heap-read-u64 ,m2 88) 1) 3
               ,(if dead
                    `(if (/= (heap-read-u64 ,m1 16) 1) 4
                       (if (/= (heap-read-u64 ,m2 16) 1) 5
                         (if (/= (heap-read-u64 ,flags 0) 0) 6 0)))
                  `(if (/= (heap-read-u64 ,flags 8) 1) 7
                     (if ,(if fail 0 `(/= (heap-read-u64 ,counts 0) 1)) 8
                       (if ,(if fail 0 `(/= (heap-read-u64 ,counts 8) 1)) 9
                         (if (/= (heap-read-u64 ,m1 16) 5) 10 0))))))))))
      (exit (probe)))))

(ert-deftest nelisp-gcmark-weak-resolved-tables-native ()
  "Pending ephemerons reach a fixed point; resolved tables run only once."
  (should (= 0 (nelisp-gcmark-test--run (nelisp-gcmark-weak-test--source nil)))))

(ert-deftest nelisp-gcmark-weak-unresolved-removal-native ()
  "A table with an unretained entry still reaches the removal pass."
  (should (= 0 (nelisp-gcmark-test--run (nelisp-gcmark-weak-test--source t)))))

(ert-deftest nelisp-gcmark-weak-pending-scan-negative-control ()
  (let* ((source (nelisp-gcmark-weak-test--source nil))
         (broken (cl-subst 0 '(nl_gc_weak_pending_scan work 0) source :test #'equal)))
    (should-not (equal source broken))
    (should-not (= 0 (nelisp-gcmark-test--run broken)))))

(ert-deftest nelisp-gcmark-weak-scratch-oom-native ()
  "State allocation and node allocation failures retain the full algorithm."
  (dolist (dead '(nil t))
    (dolist (failure '(1 2))
      (should (= 0 (nelisp-gcmark-test--run
                    (nelisp-gcmark-weak-test--source dead failure)))))))

(defun nelisp-gcmark-weak-test--replace (source old new)
  (let ((result
         (if (equal old '(exit (probe)))
             ;; Native run-time LET bindings belong inside a function.
             (progn
               (unless (equal (car (last source)) old) (error "Missing probe exit"))
               `(seq ,@(butlast (cdr source))
                     (defun probe_result () ,(cadr new)) (exit (probe_result))))
           (cl-subst new old source :test #'equal))))
    (when (equal source result) (error "Missing native fixture anchor: %S" old))
    result))

(defun nelisp-gcmark-weak-test--chain-source ()
  "Three dead adjacent entries must be unlinked from tail to head."
  (let* ((p #x38000000) (meta (+ p 8192)) (pairs (+ meta 8192))
         (hash (+ meta 12288)) (next (+ meta 16384))
         (source (nelisp-gcmark-weak-test--source t)))
    (setq source (nelisp-gcmark-weak-test--replace
                  source `(ptr-write-u64 ,meta 16 5) `(ptr-write-u64 ,meta 16 13)))
    (dolist (row `((,pairs 520 1544) (,hash 264 776) (,next 264 776)))
      (setq source (nelisp-gcmark-weak-test--replace
                    source `(ptr-write-u64 ,(nth 0 row) 0 ,(nth 1 row))
                    `(ptr-write-u64 ,(nth 0 row) 0 ,(nth 2 row)))))
    (setq source (nelisp-gcmark-weak-test--replace
                  source `(ptr-write-u64 ,next 8 -3)
                  `(seq (ptr-write-u64 ,next 8 5)
                        (ptr-write-u64 ,next 16 9) (ptr-write-u64 ,next 24 -3)
                        (ptr-write-u64 ,pairs 24 100) (ptr-write-u64 ,pairs 32 100)
                        (ptr-write-u64 ,pairs 40 102) (ptr-write-u64 ,pairs 48 99))))
    (nelisp-gcmark-weak-test--replace
     source '(exit (probe))
     `(exit (let ((answer (probe)))
              (if (/= answer 0) answer
                (if (/= (heap-read-u64 ,(+ meta 4104) 0) -3) 20
                  (if (/= (heap-read-u64 ,next 8) 5) 21
                    (if (/= (heap-read-u64 ,next 16) 9) 22
                      (if (/= (heap-read-u64 ,next 24) -3) 23
                        (if (/= (heap-read-u64 ,hash 24) -3) 24 0)))))))))))

(ert-deftest nelisp-gcmark-weak-adjacent-removal-native ()
  (should (= 0 (nelisp-gcmark-test--run (nelisp-gcmark-weak-test--chain-source)))))

(ert-deftest nelisp-gcmark-weak-forward-removal-negative-control ()
  (let* ((source (nelisp-gcmark-weak-test--chain-source))
         (broken (nelisp-gcmark-weak-test--replace
                  source '(j (- (heap-read-u64 work 16) 1)) '(j 0))))
    (setq broken (nelisp-gcmark-weak-test--replace
                  broken '(>= j 0) '(< j (heap-read-u64 work 16))))
    (setq broken (nelisp-gcmark-weak-test--replace broken '(setq j (- j 1)) '(setq j (+ j 1))))
    (should-not (= 0 (nelisp-gcmark-test--run broken)))))

(ert-deftest nelisp-gcmark-weak-node-growth-and-oom-native ()
  "Copy live pending nodes on growth; failed growth preserves the old map."
  (dolist (failure '(nil 3))
    (let* ((p #x38000000) (n (if failure 2048 2050))
           (source (nelisp-gcmark-weak-test--source nil failure))
           (old (cl-find-if (lambda (f) (and (consp f) (eq (car f) 'defun)
                                             (eq (cadr f) 'probe))) (cdr source)))
           (new `(defun probe ()
                   (seq (syscall-direct 9 ,p 65536 3 50 -1 0)
                        (let ((work (nl_os_alloc_chunk 4096)) (i 0) (answer 0))
                          (seq
                           (while (< i 2050)
                             (seq (nl_gc_weak_pending_add work ,(+ p 4096) 1 i (+ ,p (* i 8)) 101)
                                  (setq i (+ i 1))))
                           (let ((base (heap-read-u64 work 0)))
                             (setq answer
                                   (if (/= (heap-read-u64 work 16) ,n) 30
                                     (if (/= (heap-read-u64 work 24) ,(if failure -1 0)) 31
                                       (if (/= (heap-read-u64 base 0) ,(+ p 4096)) 32
                                         (if (/= (heap-read-u64 base ,(+ (* (1- n) 40) 8)) ,(1- n)) 33
                                           (if (/= (heap-read-u64 base ,(+ (* (1- n) 40) 16)) ,(+ p (* (1- n) 8))) 34 0)))))))
                           (nl_os_free_chunk (heap-read-u64 work 0) (* (heap-read-u64 work 8) 40))
                           (nl_os_free_chunk work 4096) answer))))))
      (should old)
      (should (= 0 (nelisp-gcmark-test--run
                    (nelisp-gcmark-weak-test--replace source old new)))))))

(defun nelisp-gcmark-weak-test--discovered-source ()
  "A pending endpoint can note a table without reporting a mark transition."
  (let* ((p #x38000000) (flags (+ p 256)) (head (+ p 768))
         (box (+ p 69632)) (m (+ p 73728)) (index (+ m 4096))
         (pairs (+ m 8192)) (hash (+ m 12288)) (next (+ m 16384))
         (source (nelisp-gcmark-weak-test--source nil 99))
         (mode (cl-find-if (lambda (f) (and (consp f) (eq (car f) 'defun)
                                            (eq (cadr f) 'nl_gc_weak_table_mode))) (cdr source)))
         (mark (cl-find-if (lambda (f) (and (consp f) (eq (car f) 'defun)
                                            (eq (cadr f) 'nl_gc_weak_mark_endpoint))) (cdr source))))
    (setq source (nelisp-gcmark-weak-test--replace
                  source `(syscall-direct 9 ,p 65536 3 50 -1 0)
                  `(syscall-direct 9 ,p 131072 3 50 -1 0)))
    (setq source (nelisp-gcmark-weak-test--replace
                  source mode
                  `(defun nl_gc_weak_table_mode (box)
                     (if (= box ,box) (seq (ptr-write-u64 ,flags 32 (+ (heap-read-u64 ,flags 32) 1)) 1)
                       ,(cadddr mode)))))
    (setq source (nelisp-gcmark-weak-test--replace
                  source `(ptr-write-u64 ,head 0 ,(+ p 4096))
                  `(seq (ptr-write-u64 ,box 0 ,(+ m 6))
                        (ptr-write-u64 ,box 8 ,(+ index 6))
                        (ptr-write-u64 ,m 0 3848) (ptr-write-u64 ,m 16 1)
                        (ptr-write-u64 ,m 96 ,(+ pairs 6))
                        (ptr-write-u64 ,m 104 ,(+ hash 6))
                        (ptr-write-u64 ,m 120 ,(+ next 6))
                        (ptr-write-u64 ,index 0 264) (ptr-write-u64 ,index 8 -3)
                        (ptr-write-u64 ,head 0 ,(+ p 4096)))))
    (setq source (nelisp-gcmark-weak-test--replace
                  source mark
                  `(defun nl_gc_weak_mark_endpoint (word live _lo _hi)
                     (if (= live 1) 0
                       (if (= word 101)
                           (seq (ptr-write-u64 ,flags 0 1) 0)
                         (if (= word 102)
                             (seq (ptr-write-u64 ,flags 8 1)
                                  (ptr-write-u64 ,m 88 (+ (* (heap-read-u64 ,head 0) 4) 1))
                                  (ptr-write-u64 ,head 0 ,box) 0) 0))))))
    (nelisp-gcmark-weak-test--replace
     source '(exit (probe))
     `(exit (let ((answer (probe)))
              (if (/= answer 0) answer
                (if (/= (heap-read-u64 ,flags 32) 1) 40
                  (if (/= (heap-read-u64 ,m 88) 1) 41 0))))))))

(ert-deftest nelisp-gcmark-weak-discovered-table-native ()
  (should (= 0 (nelisp-gcmark-test--run (nelisp-gcmark-weak-test--discovered-source)))))

(ert-deftest nelisp-gcmark-weak-lost-discovery-negative-control ()
  (let* ((source (nelisp-gcmark-weak-test--discovered-source))
         (broken (nelisp-gcmark-weak-test--replace
                  source `(if (/= head (heap-read-u64 ,(+ #x38000000 768) 0))
                              (setq changed 1) 0) 0)))
    ;; The source has already substituted the head address for data-addr.
    (should-not (= 0 (nelisp-gcmark-test--run broken)))))

(provide 'nelisp-gcmark-weak-test)
(ert-deftest nelisp-gcmark-weak-string-frontier-can-activate-general-endpoints ()
  "A string-key dependency still propagates its value after the general pass."
  (let* ((source (cl-subst #x3800f004 101 (nelisp-gcmark-weak-test--source nil)))
         (broken (cl-subst 0 '(nl_gc_weak_pending_scan work 1) source :test #'equal)))
    (should-not (equal source broken))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (should-not (= 0 (nelisp-gcmark-test--run broken)))))

(ert-deftest nelisp-gcmark-weak-general-frontier-can-activate-string-endpoints ()
  "A general key's value can make a pending string key survive."
  (let* ((source (cl-subst #x3800f004 102 (nelisp-gcmark-weak-test--source nil)))
         (broken (cl-subst 0 '(nl_gc_weak_pending_scan work 0) source :test #'equal)))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (should-not (= 0 (nelisp-gcmark-test--run broken)))))

(ert-deftest nelisp-gcmark-weak-registry-excludes-empty-live-tables ()
  "Keep metadata/storage for empty tables without scheduling their entries."
  (let* ((p #x38000000) (head p) (counts (+ p 256))
         (box (+ p 4096)) (meta (+ p 8192)) (index (+ p 12288))
         (note (cl-subst head '(data-addr nl_gc_weak_head)
                         (nelisp-gcmark-test--definition 'nl_gc_weak_note_table
                                                       nelisp-standalone--gc-source)
                         :test #'equal))
         (source
          `(seq
            ,note
            ,(nelisp-gcmark-test--definition 'nl_gc_weak_meta_slot nelisp-standalone--gc-source)
            (defun nl_word_payload (w) (- w 6))
            (defun nl_gc_weak_preserve_meta (_word)
              (ptr-write-u64 ,counts 0 (+ (heap-read-u64 ,counts 0) 1)))
            (defun nl_gc_mark_block (_word)
              (seq (ptr-write-u64 ,counts 8 (+ (heap-read-u64 ,counts 8) 1)) 1))
            (defun registry_probe ()
              (seq (syscall-direct 9 ,p 65536 3 50 -1 0)
                   (ptr-write-u64 ,box 0 ,(+ meta 6))
                   (ptr-write-u64 ,box 8 ,(+ index 6))
                   (ptr-write-u64 ,meta 16 1) (ptr-write-u64 ,meta 88 1)
                   (nl_gc_weak_note_table ,box)
                   (if (or (/= (heap-read-u64 ,head 0) 0)
                           (/= (heap-read-u64 ,meta 88) 1)
                           (/= (heap-read-u64 ,counts 0) 1)
                           (/= (heap-read-u64 ,counts 8) 1))
                       (syscall-direct 60 95 0 0 0 0 0) 0)
                   (ptr-write-u64 ,meta 16 5)
                   (nl_gc_weak_note_table ,box)
                   (if (and (= (heap-read-u64 ,head 0) ,box)
                            (= (heap-read-u64 ,meta 88) 1)
                            (= (heap-read-u64 ,counts 0) 2)
                            (= (heap-read-u64 ,counts 8) 2)) 0 96)))
            (exit (registry_probe)))))
    (should (= 0 (nelisp-gcmark-test--run source)))))

(ert-deftest nelisp-gcmark-weak-cold-frontier-discovers-tables-without-mark-transition ()
  "A cold endpoint can discover a new table even when marking returns zero."
  (let* ((source (cl-subst #x3800f004 101 (nelisp-gcmark-weak-test--discovered-source)))
         (broken (nelisp-gcmark-weak-test--replace
                  source `(if (/= head (heap-read-u64 ,(+ #x38000000 768) 0))
                              (setq changed 1) 0) 0)))
    (should (= 0 (nelisp-gcmark-test--run source)))
    (should-not (= 0 (nelisp-gcmark-test--run broken)))))

(ert-deftest nelisp-gcmark-weak-state-and-node-commit-oom-native ()
  "A failed commit must release its reservation and use the full algorithm."
  (dolist (dead '(nil t))
    (dolist (failure '(1 2))
      (let* ((p #x38000000) (flags (+ p 256)) (counts (+ p 512))
             (source (nelisp-gcmark-weak-test--source dead 99))
             (commit (nelisp-gcmark-test--definition 'nl_os_commit_range source)))
        (setq source (cl-subst `(defun nl_os_commit_range (_base _start _bytes)
                                 (if (= (heap-read-u64 ,flags 16) ,failure) 0 1))
                               commit source :test #'equal))
        (setq source (nelisp-gcmark-weak-test--replace
                      source '(exit (probe))
                      `(exit (let ((answer (probe)))
                               (if (/= answer 0) answer
                                 (if (> (heap-read-u64 ,counts 0) 1) 0 97))))))
        (should (= 0 (nelisp-gcmark-test--run source)))))))
