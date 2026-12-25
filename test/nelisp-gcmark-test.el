;;; nelisp-gcmark-test.el --- Native marking and sweep probes -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'nelisp-standalone-build)
(require 'nelisp-aot-test-runtime)

(defun nelisp-gcmark-test--definition (name source)
  "Extract NAME from the generated production SOURCE."
  (or (cl-find-if (lambda (form) (and (consp form) (eq (car form) 'defun)
                                     (eq (cadr form) name))) (cdr source))
      (error "Missing production definition: %S" name)))

(defun nelisp-gcmark-test--run (source)
  "Compile SOURCE as a native executable and return its exit code."
  (unless (and (eq system-type 'gnu/linux)
               (string-match-p "x86_64\\|amd64" system-configuration))
    (ert-skip "Requires an x86_64 Linux freestanding AOT executable"))
  (let ((path (make-temp-file "nelisp-gcmark-probe-")))
    (unwind-protect
        (progn (nelisp-aot-test-runtime-compile-sexp source path)
               (call-process path nil nil nil))
      (when (file-exists-p path) (delete-file path)))))

(defun nelisp-gcmark-test--cons-source (&optional range)
  "Exercise the real image-cons marker with counted dispatch boundaries."
  (let* ((page #x38000000) (image (+ page 4096))
         (marks (+ page 24576)) (state (+ page 32768))
         ;; Exercise bit 7 of a mark byte, as well as the cons bits 0/2/4/6.
         (counts (+ page 36864)) (slots (+ page 28672)) (symbol (+ image 1080))
         (vector (+ image 2048)) (foreign (+ page 16384))
         (marker (cl-subst state '(data-addr nl_typed_alloc)
                           (nelisp-gcmark-test--definition
                            'nl_gc_mark_cons nelisp-standalone--gc-source)
                           :test #'equal)))
    `(seq
      ,marker
      ,(cl-subst state '(data-addr nl_typed_alloc)
                 (nelisp-gcmark-test--definition
                  'nl_gc_mark_slots nelisp-standalone--gc-source) :test #'equal)
      (defun nl_gc_mark_vl_img (box)
        (let* ((g (sar (- box ,image) 3))
               (wa (+ ,marks (sar g 3))) (bit (shl 1 (logand g 7))))
          (seq (ptr-write-u8 wa 0 (logior (heap-read-u8 wa 0) bit))
               (ptr-write-u64 ,counts 8 (+ (heap-read-u64 ,counts 8) 1)) 0)))
      (defun nl_gc_mark_word (word)
        (seq (ptr-write-u64 ,counts 0 (+ (heap-read-u64 ,counts 0) 1))
             (if (and (>= word ,(+ image 6)) (< word ,(+ image 8192 6))
                      (= (logand word 7) 6))
                 (nl_gc_mark_vl_img (- word 6)) 0)))
      (defun nl_gc_weak_table_mode (box) (if (= box ,(+ image 48)) 1 0))
      (defun nl_gc_weak_note_table (_box)
        (ptr-write-u64 ,counts 16 (+ (heap-read-u64 ,counts 16) 1)))
      (defun nl_gc_mark_cons_view (_sp) 0)
      (defun nl_gc_mark_cdr_view (_sp) 0)
      (defun nl_gc_pin_imm_word (_sp) 0)
      (defun probe_image_bit (box)
        (let* ((g (sar (- box ,image) 3)))
          (logand (heap-read-u8 (+ ,marks (sar g 3)) 0)
                  (shl 1 (logand g 7)))))
      (defun probe_cons ()
        (seq
         (syscall-direct 9 ,page 65536 3 50 -1 0)
         (ptr-write-u64 ,state 200 ,image)
         (ptr-write-u64 ,state 208 ,(+ image 8192))
         (ptr-write-u64 ,state 216 ,marks)
         (ptr-write-u64 ,symbol 0 4)
         (ptr-write-u64 ,vector 0 8)
         (ptr-write-u64 ,foreign 0 4)
         (ptr-write-u64 ,slots 0 ,(+ symbol 6))
         (ptr-write-u64 ,slots 8 ,(+ symbol 6))
         (ptr-write-u64 ,slots 16 ,(+ foreign 6))
         (ptr-write-u64 ,slots 24 5)
         ,@(when range
             `((nl_gc_mark_slots ,slots 0 4)
               ;; Fresh/shared image values bypass WORD; foreign values
               ;; still reach it. Reset before the cons graph below.
               (if (/= (heap-read-u64 ,counts 0) 1) (syscall-direct 60 31 0 0 0 0 0) 0)
               (if (/= (heap-read-u64 ,counts 8) 1) (syscall-direct 60 32 0 0 0 0 0) 0)
               (ptr-write-u64 ,counts 0 0)
               (ptr-write-u64 ,counts 8 0)
               (ptr-write-u8 ,(+ marks 16) 0 0)))
         (ptr-write-u64 ,image 0 ,(+ symbol 6))
         (ptr-write-u64 ,image 8 ,(+ image 16 2))
         (ptr-write-u64 ,image 16 ,(+ symbol 6))
         (ptr-write-u64 ,image 24 3)
         (ptr-write-u64 ,image 32 ,(+ foreign 6))
         (ptr-write-u64 ,image 40 3)
         (ptr-write-u64 ,image 48 ,(+ vector 6))
         (ptr-write-u64 ,image 56 ,(+ image 32 2))
         (nl_gc_mark_cons ,(+ image 2))
         ;; A fresh car reaches the image marker once; a repeated car
         ;; never enters the generic WORD dispatcher.
         (if (/= (heap-read-u64 ,counts 0) 0) 11
           (if (/= (heap-read-u64 ,counts 8) 1) 12
             (seq
              (nl_gc_mark_cons ,(+ image 2))
              (nl_gc_mark_cons ,(+ image 32 2))
              (nl_gc_mark_cons ,(+ image 48 2))
              (if (/= (heap-read-u64 ,counts 0) 1) 13
                (if (/= (heap-read-u64 ,counts 8) 1) 14
                  (if (/= (heap-read-u64 ,counts 16) 1) 15
                    (if (= (probe_image_bit ,image) 0) 16
                      (if (= (probe_image_bit ,(+ image 16)) 0) 17
                        (if (= (probe_image_bit ,symbol) 0) 18
                          (if (/= (probe_image_bit ,vector) 0) 19 0))))))))))))
      (exit (probe_cons)))))

(ert-deftest nelisp-gcmark-image-car-native ()
  "Fresh/shared cars, repeated conses, foreign tails and weak tables work."
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-test--cons-source)) 0)))

(ert-deftest nelisp-gcmark-precise-range-native ()
  "Image, shared, foreign and immediate slots keep their tracing rules."
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-test--cons-source t)) 0)))

(ert-deftest nelisp-gcmark-image-car-mutation-is-red ()
  "The native graph probe rejects a missing cons mark write."
  (let* ((source (nelisp-gcmark-test--cons-source))
         (broken (cl-subst 'bits '(logior bits bit) source :test #'equal)))
    (should-not (equal source broken))
    (should-not (= (nelisp-gcmark-test--run broken) 0))))

(ert-deftest nelisp-gcmark-immediate-pin-call-boundary-native ()
  "Skip scalar pin calls while keeping the first possible raw address."
  (let ((page #x38000000))
    (should
     (= 0 (nelisp-gcmark-test--run
           `(seq
             ,(nelisp-gcmark-test--definition
               'nl_gc_pin_imm_word nelisp-standalone--gc-source)
             (defun nl_gc_pin_int_addr (address)
               (seq (ptr-write-u64 ,page 0 (+ (heap-read-u64 ,page 0) 1))
                    (ptr-write-u64 ,page 8 address) 0))
             (defun probe ()
               (seq
                (syscall-direct 9 ,page 4096 3 50 -1 0)
                (nl_gc_pin_imm_word -3)
                (nl_gc_pin_imm_word 1)
                (nl_gc_pin_imm_word 3)
                (nl_gc_pin_imm_word 7)
                (nl_gc_pin_imm_word 262141)
                (nl_gc_pin_imm_word 262147)
                (if (/= (heap-read-u64 ,page 0) 0) 1
                  (seq (nl_gc_pin_imm_word 262145)
                       (if (/= (heap-read-u64 ,page 0) 1) 2
                         (if (/= (heap-read-u64 ,page 8) 65536) 3 0))))))
             (exit (probe))))))))

(defun nelisp-gcmark-test--heap-spine-source ()
  "Trace a typed spine across blocks, with a cycle and counted classifiers."
  (let* ((page #x38000000) (other (+ page 32768))
         (state (+ page 65536)) (counts (+ state 4096))
         (a (+ page 16)) (b (+ page 32)) (c (+ page 48))
         (d (+ other 16))
         (walker (nelisp-gcmark-test--definition
                  'nl_gc_mark_cons_view nelisp-standalone--gc-source)))
    (dolist (name '(nl_typed_alloc nl_gc_typed_state nl_gc_weak_head))
      (setq walker (cl-subst state `(data-addr ,name) walker :test #'equal)))
    `(seq
      ,walker
      ,(cl-find-if (lambda (f) (eq (cadr f) 'nl_cons_mark_cell))
                    (nelisp-standalone--typed-gc-forms))
      (defun nl_gc_mark_cons_payload (box)
        (seq (ptr-write-u64 ,counts 0 (+ (heap-read-u64 ,counts 0) 1))
             (nl_cons_mark_cell box)))
      (defun nl_gc_weak_table_mode (_box) 0)
      (defun nl_gc_weak_meta_slot (_meta _i) 0)
      (defun nl_gc_weak_preserve_meta (_meta) 0)
      (defun nl_word_payload (w) (logand w -8))
      (defun nl_gc_mark_block (_box) 0)
      (defun nl_gc_mark_slot (_box) 0)
      (defun nl_gc_mark_word (_word) 0)
      (defun nl_gc_pin_imm_word (_word) 0)
      (defun nl_gc_typed_slot (_sp _tag) 0)
      (defun nl_val_tag (_sp) 7)
      (defun probe_heap_spine ()
        (seq
         (syscall-direct 9 ,page 131072 3 50 -1 0)
         ;; All four cells lie outside the image.
         (ptr-write-u64 ,state 200 ,(+ page 98304))
         (ptr-write-u64 ,state 208 ,(+ page 106496))
         (ptr-write-u64 ,a 0 3) (ptr-write-u64 ,a 8 ,(+ b 2))
         (ptr-write-u64 ,b 0 3) (ptr-write-u64 ,b 8 ,(+ c 2))
         (ptr-write-u64 ,c 0 3) (ptr-write-u64 ,c 8 ,(+ d 2))
         (ptr-write-u64 ,d 0 3) (ptr-write-u64 ,d 8 ,(+ d 2))
         (nl_gc_mark_cons_view ,(+ a 2))
         ;; One classification on entry to each block, including a marked
         ;; cycle terminator in the second block. Every live cell is marked.
         (if (/= (heap-read-u64 ,counts 0) 2) 41
           (if (/= (heap-read-u64 ,page ,nelisp-standalone--cons-marks-offset) 14) 42
             (if (/= (heap-read-u64 ,other ,nelisp-standalone--cons-marks-offset) 2) 43 0)))))
      (exit (probe_heap_spine)))))

(ert-deftest nelisp-gcmark-heap-spine-caches-block ()
  "A precise cdr spine needs one owner lookup per typed block."
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-test--heap-spine-source)) 0)))

(ert-deftest nelisp-gcmark-heap-spine-no-cache-is-red ()
  "The counted probe rejects the old per-cell classification."
  (let* ((source (nelisp-gcmark-test--heap-spine-source))
         (broken (cl-subst 0 '(= (logand box -32768) cons-block)
                           source :test #'equal)))
    (should-not (equal source broken))
    (should-not (= (nelisp-gcmark-test--run broken) 0))))

(defun nelisp-gcmark-test--ablock-source ()
  "Check that returning a block discards only its payload pages."
  (let ((page #x38000000) (st #x38010000) (entry #x38011000)
        (counts #x38012000)
        (free (nelisp-gcmark-test--definition
               'nl_ablock_free nelisp-standalone--arena-source)))
    `(seq
      ,free
      (defun nl_typed_registry_lookup (_group) ,entry)
      (defun nl_cons_discard_pages (base size)
        (nl_os_discard_free_pages base size))
      (defun nl_os_discard_free_pages (base size)
        (seq (ptr-write-u64 ,counts 0 base) (ptr-write-u64 ,counts 8 size)
             (syscall-direct 28 base size 4 0 0 0)))
      (defun probe_ablock ()
        (seq
         (syscall-direct 9 ,page 131072 3 50 -1 0)
         (ptr-write-u64 ,st 72 1234)
         (ptr-write-u64 ,entry 8 3)
         (ptr-write-u64 ,page ,nelisp-standalone--gc-block-type-offset 1)
         (nl_ablock_free ,st ,page)
         (if (/= (heap-read-u64 ,counts 0) ,(+ page 4096)) 21
           (if (/= (heap-read-u64 ,counts 8) 24576) 22
             (if (/= (heap-read-u64 ,page 0) 1234) 23
               (if (/= (heap-read-u64 ,page ,nelisp-standalone--gc-block-type-offset) 0) 24
                 (if (/= (heap-read-u64 ,st 72) ,page) 25
                   (if (/= (heap-read-u64 ,entry 8) 2) 26 0))))))))
      (exit (probe_ablock)))))

(ert-deftest nelisp-gcmark-ablock-keeps-metadata-pages ()
  "Free-list links/type survive without faulting discarded metadata pages."
  (should (= (nelisp-gcmark-test--run (nelisp-gcmark-test--ablock-source)) 0)))

(ert-deftest nelisp-gcmark-arm64-keeps-page-size-contract ()
  "The arm64 adapter preserves its original whole-block discard call."
  (let* ((nelisp-standalone--target 'linux-aarch64)
         (source (nelisp-standalone--target-arena-source))
         (free (nelisp-gcmark-test--definition 'nl_ablock_free source)))
    (should (equal (cl-subst '(nl_os_discard_free_pages b 32768)
                                 '(nl_os_discard_free_pages (+ b 4096) 24576)
                                 free :test #'equal) free))
    (should (cl-search '(nl_os_discard_free_pages b 32768)
                       (flatten-tree free)))))

(provide 'nelisp-gcmark-test)
