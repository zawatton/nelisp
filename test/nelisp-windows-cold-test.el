;;; nelisp-windows-cold-test.el --- Cold Windows boundary controls -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'ert)
(require 'nelisp-test-fresh-emacs)
(require 'cl-lib)
(defvar nelisp-windows-cold-test--file-helpers nil)
(defvar nelisp-windows-cold-test--root nil)
(let* ((root (expand-file-name ".." (file-name-directory load-file-name)))
       (source (if (getenv "COLD_TEST_BUILD_SOURCE")
                   (expand-file-name (getenv "COLD_TEST_BUILD_SOURCE"))
                 (expand-file-name "scripts/nelisp-standalone-build.el" root))))
  (let ((process-environment (cons "NELISP_STANDALONE_TARGET=windows-x86_64" process-environment)))
    (load source nil t)
    (setq nelisp-windows-cold-test--file-helpers nelisp-standalone--applyfn-fa-file-helpers))
  ;; Loading this test in a larger ERT process must not change its target's
  ;; constants. Keep the Windows file helpers privately for these controls.
  ;; The builder registers each native family once per process.
  (setq nk-registry--providers nil)
  (load source nil t)
  (setq nelisp-windows-cold-test--root root)
  (setq nelisp-standalone--repo-root root))

(defun nelisp-windows-cold-test--definition (forms name)
  (when (consp forms)
    (if (and (eq (car forms) 'defun) (eq (cadr forms) name)) forms
      (cl-some (lambda (form) (nelisp-windows-cold-test--definition form name)) forms))))

(defun nelisp-windows-cold-test--host-form (form)
  "Interpret the emitted DSL with mocked OS/memory primitives on the host."
  (if (atom form) form
    (pcase (car form)
      ('if `(if (let ((v ,(nelisp-windows-cold-test--host-form (nth 1 form))))
                   (if (numberp v) (/= v 0) v))
                ,(nelisp-windows-cold-test--host-form (nth 2 form))
              ,(nelisp-windows-cold-test--host-form (nth 3 form))))
      ('data-addr `(nelisp-windows-cold-test--address ',(cadr form)))
      ('extern-call `(nelisp-windows-cold-test--extern ',(cadr form)
                       ,@(mapcar #'nelisp-windows-cold-test--host-form (cddr form))))
      ((or 'seq 'nl_seq2) `(progn ,@(mapcar #'nelisp-windows-cold-test--host-form (cdr form))))
      ;; Doc 216 S1: storage reads go through the heap accessor layer, whose
      ;; physical lowering is the same-width `ptr-read-*' primitive.
      ((or 'heap-read-u8 'heap-read-u16 'heap-read-u32 'heap-read-u64)
       (cons (intern (replace-regexp-in-string "\\`heap-" "ptr-" (symbol-name (car form))))
             (mapcar #'nelisp-windows-cold-test--host-form (cdr form))))
      (_ (mapcar #'nelisp-windows-cold-test--host-form form)))))

(defun nelisp-windows-cold-test--function (forms name)
  (let ((definition (nelisp-windows-cold-test--definition forms name)))
    (unless definition (error "Missing emitted function %s" name))
    (eval `(lambda ,(nth 2 definition)
             ,@(mapcar #'nelisp-windows-cold-test--host-form (nthcdr 3 definition))) t)))

(defun nelisp-windows-cold-test--contains (form name)
  (and (consp form)
       (or (eq (car form) name)
           (cl-some (lambda (child) (nelisp-windows-cold-test--contains child name)) form))))

(defun nelisp-windows-cold-test--os ()
  (let ((process-environment (cons "NELISP_STANDALONE_TARGET=windows-x86_64" process-environment)))
    (append (nelisp-standalone--reader-os-source-forms)
            (nelisp-standalone--reader-cold-source-forms)
            (nelisp-boot-image-native-forms))))

(ert-deftest nelisp-windows-companion-retains-header-before-publication ()
  (let* ((nelisp-standalone--target 'windows-x86_64)
         (forms (nelisp-boot-image-native-forms))
         (reader (nelisp-windows-cold-test--function forms 'nl_boot_image_read_header))
         (memory (make-hash-table :test 'equal))
         (count 64))
    (cl-letf (((symbol-function 'nl_fa_read_all) (lambda (&rest _) count))
              ((symbol-function 'ptr-read-u64)
               (lambda (_ptr off) (pcase off (8 1024) (32 128) (_ 0))))
              ((symbol-function 'ptr-read-u8) (lambda (_ptr off) off))
              ((symbol-function 'ptr-write-u8)
               (lambda (ptr off byte) (puthash (list ptr off) byte memory)))
              ((symbol-function 'ptr-write-u64)
               (lambda (ptr off value) (puthash (list ptr off) value memory))))
      (should (= (funcall reader -1000 2000 7) 64))
      (should (= (hash-table-count memory) 64))
      (should (= (gethash (list 68712 63) memory) 63))
      (should-not (gethash (list 2000 0) memory))
      (setq count 63)
      (should (= (funcall reader -1000 2000 7) 63))
      (should (= (gethash (list 2000 0) memory) 0))
      ;; Positive explicit paths keep their previous loader behavior.
      (clrhash memory)
      (funcall reader 1000 2000 7)
      (should (= (hash-table-count memory) 0)))))

(ert-deftest nelisp-windows-companion-owner-is-executable-target ()
  (let ((nelisp-standalone--target 'windows-x86_64) calls)
    (cl-labels ((walk (form)
                  (when (consp form)
                    (when (and (eq (car form) 'extern-call) (eq (cadr form) 'CreateFileW))
                      (push form calls))
                    (mapc #'walk form))))
      (walk (nelisp-windows-cold-test--definition
             ;; The lookup body moved here when the companion gained a
             ;; runtime-dump argument (f27e1235e).
             (nelisp-boot-image-native-forms) 'nl_boot_windows_companion)))
    (setq calls (nreverse calls))
    (should (= (length calls) 2))
    ;; Follow the executable's link to compare its actual owner's SID;
    ;; open the image itself without following a terminal reparse point.
    (should (= (nth 7 (car calls)) 128))
    (should (= (nth 7 (cadr calls)) 2097280))))

(ert-deftest nelisp-windows-allocation-side-tables-fully-committed ()
  "Side tables, N4 frames and boot scratch may touch every allocated page."
  (let ((function (nelisp-windows-cold-test--function
                   (nelisp-standalone--windows-alloc-chunk-form) 'nl_os_alloc_chunk))
        (calls nil))
    (cl-letf (((symbol-function 'nelisp-windows-cold-test--extern)
               (lambda (&rest args) (push args calls) 65536)))
      (should (= (funcall function 5242912) 65536))
      (should (equal (reverse calls) '((VirtualAlloc 0 5242912 12288 4)))))))

(ert-deftest nelisp-windows-allocation-arena-remains-reserved ()
  "Only arena owners reserve space and commit the initial metadata page."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (let* ((process-environment (cons "NELISP_STANDALONE_TARGET=windows-x86_64" process-environment))
           (forms (nelisp-standalone--target-arena-source))
           (function (nelisp-windows-cold-test--function forms 'nl_os_reserve_chunk))
           (calls nil) (commit 65536))
      (dolist (name '(nl_arena_init nl_chunk_alloc_new nl_cold_grow_chunk0))
        (let ((definition (nelisp-windows-cold-test--definition forms name)))
          (should (nelisp-windows-cold-test--contains definition 'nl_os_reserve_chunk))
          (should-not (nelisp-windows-cold-test--contains definition 'nl_os_alloc_chunk))))
      (cl-letf (((symbol-function 'nelisp-windows-cold-test--extern)
                 (lambda (api &rest args)
                   (push (cons api args) calls)
                   (if (equal args '(65536 4096 4096 4)) commit 65536))))
        (should (= (funcall function 4294967296) 65536))
        (should (equal (reverse calls)
                       '((VirtualAlloc 0 4294967296 8192 4)
                         (VirtualAlloc 65536 4096 4096 4))))
        (setq calls nil commit 0)
        (should (= (funcall function 4294967296) 0))
        (should (eq (caar calls) 'VirtualFree))))))

(ert-deftest nelisp-windows-allocation-coff-emission ()
  "Both allocation contracts compile through the actual Win64 emitter."
  (let ((forms (nelisp-standalone--windows-alloc-chunk-form)))
    (dolist (name '(nl_os_alloc_chunk nl_os_reserve_chunk))
      (let ((definition (nelisp-windows-cold-test--definition forms name)))
        (should definition)
        (should (> (length (plist-get
                            (nelisp-aot-compile-to-link-unit definition :arch 'x86_64 :format 'coff)
                            :text)) 0))))))

(ert-deftest nelisp-windows-cold-compiled-stream-order ()
  "Check the real Win64 emission order, not host Elisp's operand order.
Label only the stream calls so COFF relocation offsets identify each section."
  (let ((label nil))
    (setq label
          (lambda (form)
            (if (atom form) form
              (cond
               ((eq (car form) 'nl_fa_write_all)
                (cons (intern (format "cold_test_write_%s" (nth 2 form))) (cdr form)))
               ;; `nl_dump_compact_write' replaced the plain chunk writer.
               ((memq (car form) '(nl_mc_write_chunks nl_dump_compact_write))
                (cons 'cold_test_write_chunks (cdr form)))
               (t (mapcar label form))))))
    (let* ((source (funcall label (nelisp-windows-cold-test--definition
                                  nelisp-windows-cold-test--file-helpers
                                  ;; The (rc, OUT) entry only adapts the WORD body.
                                  'bf_arena_dump_image_stream_body_w)))
           (unit (nelisp-aot-compile-to-link-unit source :arch 'x86_64 :format 'coff))
           (relocs (sort (copy-sequence (plist-get unit :relocs))
                         (lambda (a b) (< (plist-get a :offset) (plist-get b :offset)))))
           (writes (cl-loop for reloc in relocs
                            for name = (plist-get reloc :symbol)
                            when (string-prefix-p "cold_test_write_" name) collect name)))
      (should (> (length (plist-get unit :text)) 0))
      (should (equal writes '("cold_test_write_hdr" "cold_test_write_tbl"
                              "cold_test_write_chunks" "cold_test_write_ib"
                              "cold_test_write_trl"))))))

(ert-deftest nelisp-windows-cold-header-position-and-reopen ()
  "Windows synchronous handles start at zero and advance across short I/O.
Feed the header through the actual writer/read loops and both loader entries."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (let* ((forms (nelisp-windows-cold-test--os))
           (memory (make-hash-table)) (file (make-vector 80 0))
           (cursor 0) (read-starts nil) (written 0))
      (cl-labels ((read-word (p off width)
                    (let ((v 0))
                      (dotimes (i width v)
                        (setq v (logior v (ash (gethash (+ p off i) memory 0) (* 8 i)))))))
                  (write-word (p off v width)
                    (dotimes (i width)
                      (puthash (+ p off i) (logand (ash v (- (* 8 i))) 255) memory))))
        (cl-letf (((symbol-function 'ptr-read-u64) (lambda (p off) (read-word p off 8)))
                  ((symbol-function 'ptr-read-u32) (lambda (p off) (read-word p off 4)))
                  ((symbol-function 'ptr-write-u64) (lambda (p off v) (write-word p off v 8)))
                  ((symbol-function 'ptr-write-u32) (lambda (p off v) (write-word p off v 4)))
                  ((symbol-function 'ptr-write-u8) (lambda (p off v) (write-word p off v 1)))
                  ((symbol-function 'nelisp-windows-cold-test--address)
                   (lambda (name) (if (eq name 'nl_arena_base) 5000 4096)))
                  ((symbol-function 'atomic-compare-exchange)
                   (lambda (p old new)
                     (if (= (read-word p 0 8) old) (progn (write-word p 0 new 8) 1) 0)))
                  ((symbol-function 'atomic-fetch-add)
                   (lambda (p n) (write-word p 0 (+ (read-word p 0 8) n) 8)))
                  ((symbol-function 'alloc-bytes) (lambda (&rest _) 8000))
                  ((symbol-function 'nl_align_up) (lambda (v a) (* (/ (+ v a -1) a) a)))
                  ((symbol-function 'nl_chunk_size_for) #'identity)
                  ((symbol-function 'nl_cold_grow_chunk0) (lambda (_) (throw 'header-accepted t)))
                  ((symbol-function 'nl_cold_diag_bad_header) (lambda (_magic) (ert-fail "Header rejected")))
                  ((symbol-function 'nl_cold_zero) (lambda (&rest _) nil))
                  ((symbol-function 'nl_gc_tail_cache_discard) (lambda () 0))
                  ((symbol-function 'nelisp-windows-cold-test--extern)
                   (lambda (api &rest args)
                     (pcase api
                       ('MultiByteToWideChar 1)
                       ('VirtualAlloc 9000)
                       ('VirtualFree 1)
                       ('CreateFileW (setq cursor 0) 7)
                       ('CloseHandle 1)
                       ((or 'WriteFile 'ReadFile)
                        (should (= (nth 4 args) 0)) ; synchronous, no OVERLAPPED offset
                        (let* ((p (nth 1 args)) (n (min 3 (nth 2 args))))
                          (when (eq api 'ReadFile) (push cursor read-starts))
                          (dotimes (i n)
                            (if (eq api 'WriteFile)
                                (aset file (+ cursor i) (gethash (+ p i) memory 0))
                              (puthash (+ p i) (aref file (+ cursor i)) memory)))
                          (setq cursor (+ cursor n))
                          (write-word (nth 3 args) 0 n 4) 1))
                       (_ (ert-fail (format "Unexpected positioning API: %s" api)))))))
          ;; Install emitted functions dynamically; no host implementation of file I/O.
          (let ((names '(nl_os_open_write_truncate nl_os_open_read nl_os_close_handle
                                                   nl_os_write_file_handle nl_os_read_file_handle nl_fa_write_all
                                                   nl_fa_read_all nl_boot_image_open_pinned nl_boot_image_read_header
                                                   nl_cold_header_invalid_p nl_cold_load_arena
                                                   nl_cold_overwrite_globals)))
            (let ((originals (mapcar (lambda (name) (cons name (and (fboundp name) (symbol-function name)))) names)))
              (unwind-protect
                  (progn
                    (dolist (name names)
                      (fset name (nelisp-windows-cold-test--function
                                  (append forms nelisp-windows-cold-test--file-helpers) name)))
                    (cl-loop for v in '(5474374988 32 16 2 8 0 0 40000)
                             for off from 0 by 8 do (write-word 100 off v 8))
                    (write-word 200 0 8 8) (write-word 200 8 24 8)
                    (let ((fd (nl_os_open_write_truncate 1)))
                      (setq written (nl_fa_write_all fd 100 64 0))
                      (setq written (+ written (nl_fa_write_all fd 200 16 0)))
                      (nl_os_close_handle fd))
                    (should (= written 80))
                    (should (= (aref file 0) 76)) ; LULF starts at file byte zero
                    (write-word 5000 0 6000 8) (write-word 6000 832 7000 8)
                    (should (catch 'header-accepted (nl_cold_load_arena 1)))
                    (should (= cursor 64))
                    (should (= (read-word 7000 0 8) 5474374988))
                    (should (= (nl_cold_overwrite_globals 10000 1) 1))
                    (should (= cursor 64))
                    (should (= (read-word 10000 8 8) (+ 6000 1024 8)))
                    (should (= (cl-count 0 read-starts) 2)))
                (dolist (entry originals)
                  (if (cdr entry) (fset (car entry) (cdr entry)) (fmakunbound (car entry))))))))))))

(ert-deftest nelisp-windows-cold-partial-io-and-failure ()
  "Run actual emitted loops against short transfers, EOF, errors and DWORD caps."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (let* ((forms (nelisp-windows-cold-test--os))
           (memory (make-hash-table)) (limit 3) (ok 1) (calls nil) (last-error 5))
      (cl-letf (((symbol-function 'nelisp-windows-cold-test--address) (lambda (_) 4096))
                ((symbol-function 'ptr-write-u32) (lambda (p off value) (puthash (+ p off) value memory)))
                ((symbol-function 'ptr-read-u32) (lambda (p off) (gethash (+ p off) memory 0)))
                ((symbol-function 'atomic-compare-exchange)
                 (lambda (p old new) (if (= (gethash p memory 0) old) (progn (puthash p new memory) 1) 0)))
                ((symbol-function 'atomic-fetch-add)
                 (lambda (p delta) (puthash p (+ (gethash p memory 0) delta) memory)))
                ((symbol-function 'alloc-bytes) (lambda (&rest _) (error "Arena allocation during cold I/O")))
                ((symbol-function 'nelisp-windows-cold-test--extern)
                 (lambda (api &optional _h p count counter _overlap)
                   (if (eq api 'GetLastError) last-error
                     (push (list api p count) calls)
                     (puthash counter (min count limit) memory) ok)))
                ((symbol-function 'nl_os_read_file_handle)
                 (nelisp-windows-cold-test--function forms 'nl_os_read_file_handle))
                ((symbol-function 'nl_os_write_file_handle)
                 (nelisp-windows-cold-test--function forms 'nl_os_write_file_handle))
                ((symbol-function 'nl_fa_read_all)
                 (nelisp-windows-cold-test--function nelisp-windows-cold-test--file-helpers 'nl_fa_read_all))
                ((symbol-function 'nl_fa_write_all)
                 (nelisp-windows-cold-test--function nelisp-windows-cold-test--file-helpers 'nl_fa_write_all)))
        (dolist (function '(nl_fa_read_all nl_fa_write_all))
          (setq calls nil)
          (should (= (funcall function 7 100 8 0) 8))
          (should (equal (mapcar #'cadr (reverse calls)) '(100 103 106)))
          (setq limit 0)
          (should (= (funcall function 7 100 8 0) 0))
          (setq limit 3 ok 0)
          (should (= (funcall function 7 100 8 0) 0))
          (setq ok 1))
        (should (= (nl_os_read_file_handle -1 100 8) -1))
        ;; Failed reads: access denied is EACCES, a broken pipe is the end.
        (setq ok 0)
        (should (= (nl_os_read_file_handle 7 100 8) -13))
        (setq last-error 109)
        (should (= (nl_os_read_file_handle 7 100 8) 0))
        (setq ok 1)
        (nl_os_write_file_handle 7 100 4294967296)
        (should (= (nth 2 (car calls)) 2147483647))
        (should (= (gethash 4096 memory) 0))
        (should (= (gethash 4112 memory) 0))))))

(ert-deftest nelisp-windows-cold-commit-before-publish ()
  "Both reservation paths commit; failure releases only the unpublished mapping."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (let* ((process-environment (cons "NELISP_STANDALONE_TARGET=windows-x86_64" process-environment))
           (function (nelisp-windows-cold-test--function (nelisp-standalone--cold-domain-forms) 'nl_cold_grow_chunk0))
           (memory (make-hash-table)) (events nil) (commit 1) (size 65536))
      (puthash 8 1000 memory)
      (cl-letf (((symbol-function 'nelisp-windows-cold-test--address)
                 (lambda (symbol) (if (eq symbol 'nl_arena_base) 8 16)))
                ((symbol-function 'ptr-read-u64)
                 (lambda (p off) (if (= (+ p off) 1216) size (gethash (+ p off) memory 0))))
                ((symbol-function 'ptr-write-u64)
                 (lambda (p off v) (push 'write events) (puthash (+ p off) v memory)))
                ((symbol-function 'nl_os_reserve_chunk) (lambda (_) (push 'reserve events) 2000))
                ;; 982ed65ac: the grow path rounds the request with the arena's helper.
                ((symbol-function 'nl_align_up) (lambda (n a) (logand (+ n (- a 1)) (- 0 a))))
                ((symbol-function 'nl_os_commit_range) (lambda (&rest _) (push 'commit events) commit))
                ((symbol-function 'nl_os_free_chunk) (lambda (&rest _) (push 'free events) 1))
                ((symbol-function 'nl_cold_realloc_chunk0) (lambda (&rest _) (push 'metadata events) 0)))
        (should (= (funcall function 32768) 0))
        ;; 982ed65ac: a successful commit also raises the descriptor's
        ;; committed-end word (chunk base + 824) to the page-aligned request.
        (should (equal (reverse events) '(commit write)))
        (should (= (gethash 1824 memory) 32768))
        (setq events nil commit 0)
        (should (= (funcall function 32768) -1))
        (should (equal events '(commit)))
        (setq events nil)
        (should (= (funcall function 131072) -1))
        (should (equal (reverse events) '(reserve commit free)))
        (should (= (gethash 8 memory) 1000))
        (setq events nil commit 1)
        (should (= (funcall function 131072) 0))
        (should (equal (cl-subseq (reverse events) 0 3) '(reserve commit write)))
        (should (= (gethash 8 memory) 2000))))))

(ert-deftest nelisp-windows-cold-diagnostic-and-emission ()
  "All rejection paths avoid allocation and compile through the Win64 emitter."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (let ((forms (nelisp-windows-cold-test--os)))
      (dolist (name '(nl_cold_diag nl_cold_diag_bad_header nl_cold_diag_bad_reloc nl_cold_diag_bad_digest))
        (let ((definition (nelisp-windows-cold-test--definition forms name)))
          (should-not (nelisp-windows-cold-test--contains definition 'alloc-bytes))
          (should-not (nelisp-windows-cold-test--contains definition 'syscall-direct))
          (should (> (length (plist-get (nelisp-aot-compile-to-link-unit definition :arch 'x86_64 :format 'coff) :text)) 0))))
      (dolist (name '(nl_os_read_file_handle nl_os_write_file_handle nl_os_open_read nl_os_open_write_truncate nl_os_argv_init))
        (let ((definition (nelisp-windows-cold-test--definition forms name)))
          (should-not (nelisp-windows-cold-test--contains definition 'alloc-bytes))
          (should (> (length (plist-get (nelisp-aot-compile-to-link-unit definition :arch 'x86_64 :format 'coff) :text)) 0)))))))

(ert-deftest nelisp-windows-cold-dump-commit-failure ()
  "A refused scratch commit releases the mapping before any write or open."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (let ((function (nelisp-windows-cold-test--function
                     ;; The (rc, OUT) entry is a thin ABI wrapper; the commit logic
                     ;; lives in the WORD body, which reports through `wf_write_int_w'.
                     nelisp-windows-cold-test--file-helpers 'bf_arena_dump_image_stream_body_w))
          (events nil) (result nil))
      (cl-letf (((symbol-function 'wf_arg_ptr) (lambda (&rest _) 100))
                ((symbol-function 'nl_bi_make_cpath) (lambda (&rest _) 100))
                ((symbol-function 'alloc-bytes) (lambda (&rest _) 200))
                ((symbol-function 'ptr-read-u64) (lambda (&rest _) 0))
                ((symbol-function 'nl_align_up) (lambda (v _) v))
                ((symbol-function 'nl_mc_total) (lambda () 1048576))
                ((symbol-function 'nelisp-windows-cold-test--address) (lambda (_) 4096))
                ((symbol-function 'nl_mc_imgoff) (lambda (&rest _) 0))
                ((symbol-function 'nl_os_alloc_chunk) (lambda (_) (push 'reserve events) 8192))
                ((symbol-function 'nl_build_digest_stamped_p) (lambda () 1))
                ((symbol-function 'nl_os_commit_range) (lambda (&rest _) (push 'commit events) 0))
                ((symbol-function 'nl_os_free_chunk) (lambda (&rest _) (push 'free events) 1))
                ((symbol-function 'ptr-write-u64) (lambda (&rest _) (error "write before commit")))
                ((symbol-function 'nl_os_open_write_truncate) (lambda (&rest _) (error "open before commit")))
                ((symbol-function 'nl_frame_stack_export_all) (lambda (&rest _) 0))
                ((symbol-function 'nl_dump_string_slots) (lambda () 0))
                ((symbol-function 'nl_cold_fmt_dense_p) (lambda () 0))
                ((symbol-function 'wf_write_int_w) (lambda (_pad value) (setq result value))))
        (funcall function 100 0)
        (should (= result -1))
        (should (equal (reverse events) '(reserve commit free)))))))

(ert-deftest nelisp-windows-cold-environment-allowlist ()
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (let* ((process-environment '("NELISP_STANDALONE_TARGET=windows-x86_64"
                                  "SystemRoot=C:/Windows" "WINDIR=C:/Windows" "SystemDrive=C:"
                                  "ComSpec=C:/Windows/System32/cmd.exe" "TEMP=C:/Temp" "TMP=C:/Temp"
                                  "PATH=C:/User/bin" "HOME=C:/secret" "NELISP_NATIVE_CACHE=C:/secret"
                                  "EMACSLOADPATH=C:/secret"))
           (environment (nelisp-standalone--cold-build-environment)))
      (should (member "SystemRoot=C:/Windows" environment))
      (should (member "TEMP=C:/Temp" environment))
      (should (member "PATH=C:/Windows/System32;C:/Windows" environment))
      (should-not (cl-some (lambda (v) (string-match-p "secret\\|User" v)) environment)))))

(ert-deftest nelisp-windows-cold-process-reinit ()
  "Evaluate the real Windows reinit source against stale process-owned values."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (let* ((process-environment '("NELISP_STANDALONE_TARGET=windows-x86_64"))
           (root-dir nelisp-windows-cold-test--root)
           (forms (nelisp-standalone--reader-cold-reinit-forms 'src 'cursor 'result 'pool 'out 'ctx 'builtin-sym))
           (find-call nil)
           (_finder (setq find-call (lambda (form)
                                      (when (consp form)
                                        (if (eq (car form) 'sexp-write-str-lit) form
                                          (cl-some (lambda (child) (funcall find-call child)) form))))))
           (source (nth 2 (funcall find-call forms))))
      ;; The image runs as `windows-nt', whose own source sets
      ;; `user-emacs-directory' from APPDATA after the shared reinit.
      (cl-progv '(system-type nelisp--environment process-environment temporary-file-directory user-emacs-directory
                                      nelisp-native-windows-directory-handles nelisp-native-cache--addresses nelisp-native-cache--gccjit-handles)
          (list 'windows-nt
                '(("TEMP" . "C:/FreshTemp") ("APPDATA" . "C:/FreshApp"))
                '("stale=1") "stale" "stale" '(1234) '(5678) '(9012))
        ;; Doc 243: the environment reinit is a compiled prelude function; the
        ;; reinit source only calls it, so define it from the prelude here.
        (let ((prelude (expand-file-name "scripts/nelisp-stdlib-prelude.el" root-dir)))
          (with-temp-buffer
            (insert-file-contents prelude)
            (dolist (name '(nelisp--default-temporary-file-directory
                            nelisp--cold-boot-reinit-environment))
              (goto-char (point-min))
              (re-search-forward (format "^(defun %s\\_>" name))
              (goto-char (match-beginning 0))
              (eval (read (current-buffer)) t))))
        (unwind-protect
            ;; The function refreshes two prelude caches (d97bb3bc5).  The
            ;; source wraps it in a best-effort handler, so a missing helper
            ;; would only show up as stale values below.
            (cl-letf (((symbol-function 'nelisp--fx-active-p) #'ignore)
                      ((symbol-function 'nelisp--fx-trace-file) #'ignore)
                      ;; Covered by nelisp-tree-relocation-test.
                      ((symbol-function 'nelisp--relocate-tree) #'ignore)
                      ;; On a Windows host `getenv' falls back to the OS
                      ;; environment, where Emacs itself sets TMPDIR at
                      ;; startup; read only the refreshed environment.
                      ((symbol-function 'getenv)
                       (lambda (name &optional _frame)
                         (let ((prefix (concat name "=")))
                           (cl-some (lambda (entry)
                                      (and (string-prefix-p prefix entry)
                                           (substring entry (length prefix))))
                                    (symbol-value 'process-environment))))))
              (nelisp--cold-boot-reinit-environment)
              (eval (read (concat "(progn " source ")"))))
          (fmakunbound 'nelisp--default-temporary-file-directory)
          (fmakunbound 'nelisp--cold-boot-reinit-environment))
        (should (member "TEMP=C:/FreshTemp" (symbol-value 'process-environment)))
        (should (equal (symbol-value 'temporary-file-directory) "C:/FreshTemp"))
        (should (equal (symbol-value 'user-emacs-directory) "C:/FreshApp/.emacs.d/"))
        (dolist (name '(nelisp-native-windows-directory-handles nelisp-native-cache--addresses nelisp-native-cache--gccjit-handles))
          (should-not (symbol-value name)))))))

(ert-deftest nelisp-windows-cold-wine-full-recipe ()
  "The requested full image is produced by the PE with target paths and OS env."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    ;; The Wine runner recipe applies only to a POSIX build host.
    (skip-unless (not (eq system-type 'windows-nt)))
    (let* ((directory (make-temp-file "windows-cold-recipe-" t))
           (binary (expand-file-name "reader.exe" directory))
           (image (concat binary ".cold"))
           (process-environment '("NELISP_STANDALONE_TARGET=windows-x86_64"
                                  "NELISP_STANDALONE_NATIVE_COMPILER_COLD=1"
                                  "NELISP_STANDALONE_COLD_RUNNER=wine" "WINEPREFIX=/chosen-prefix"
                                  "HOME=/secret" "NELISP_NATIVE_CACHE=/secret"))
           (nelisp-standalone--native-cache-source-receipt nil)
           (native-comp-enable-subr-trampolines nil)
           (captured nil) (dump-environment nil))
      (unwind-protect
          (cl-letf (((symbol-function 'load) (lambda (&rest _) t))
                    ((symbol-function 'nelisp-standalone--target-runnable-on-host-p) (lambda (&rest _) nil))
                    ((symbol-function 'call-process)
                     (lambda (program _input _destination _display &rest args)
                       (cond ((equal program "winepath")
                              (should (equal (getenv "WINEPREFIX") "/chosen-prefix"))
                              (insert (concat "Z:" (nth 1 args) "\n")))
                             ((equal (car args) "cmd")
                              (insert "SystemRoot=C:/Windows\nWINDIR=C:/Windows\nTEMP=C:/Temp\nPATH=C:/secret\nHOME=C:/secret\n"))
                             (t
                              (should (equal program "wine"))
                              (should (equal (cadr args) "--eval"))
                              (setq captured (nth 2 args) dump-environment process-environment)
                              (with-temp-file image (insert "123"))
                              (insert "3"))) 0)))
            (nelisp-standalone--build-cold-image binary)
            ;; The compiler projection prepares the cache before owner capture.
            (should (string-match-p "Z:.*nelisp-compiler-bytecode-load" captured))
            (should (string-match-p "Z:.*nelisp-optimizer-bytecode" captured))
            (should-not (string-match-p "prepare-cold-template" captured))
            (should (string-match-p "Z:.*nelisp-template-bytecode" captured))
            (should (member "SystemRoot=C:/Windows" dump-environment))
            (should (member "PATH=C:/Windows/System32;C:/Windows" dump-environment))
            (should (member "WINEPREFIX=/chosen-prefix" dump-environment))
            (should-not (cl-some (lambda (entry) (string-match-p "secret" entry)) dump-environment))
            (should (file-exists-p image)))
        (delete-directory directory t)))))

(provide 'nelisp-windows-cold-test)
