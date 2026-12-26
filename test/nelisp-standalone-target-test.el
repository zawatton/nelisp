;;; nelisp-standalone-target-test.el --- tests for standalone target selection  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Host-side checks for standalone target/ABI selection.  These guard the
;; Windows-native path against mixing Win64 object cache entries with the
;; existing Linux/SysV standalone cache.

;;; Code:

(setq load-prefer-newer t)

(require 'ert)
(require 'nelisp-test-fresh-emacs)
(require 'cl-lib)

(let* ((this (or load-file-name buffer-file-name))
       (test-dir (and this (file-name-directory this)))
       (repo-root (and test-dir
                       (file-name-directory
                        (directory-file-name test-dir)))))
  (dolist (dir '("lisp" "src" "scripts"))
    (let ((path (and repo-root (expand-file-name dir repo-root))))
      (when (and path (file-directory-p path))
        (add-to-list 'load-path path)))))

(require 'nelisp-standalone-build)
(require 'nelisp-cc-rootstack)
(require 'nelisp-cc-evalport-combiner-apply)
(require 'nelisp-cc-sf-unwind-protect)
(require 'nelisp-cc-env-set-value)
(require 'nelisp-cc-mirror-lookup-entry)
(require 'nelisp-cc-mirror-bucket-prepend)
(require 'nelisp-cc-mirror-set-value)
(require 'nelisp-cc-mirror-set-function)
(require 'nelisp-cc-mirror-clear-value)
(require 'nelisp-cc-mirror-clear-function)
(require 'nelisp-cc-mirror-set-constant)
(require 'nelisp-cc-mirror-install-entry)
(require 'nelisp-cc-mirror-set-value-or-insert)
(require 'nelisp-cc-mirror-set-function-or-insert)
(require 'nelisp-cc-mirror-set-constant-or-insert)
(require 'nelisp-cc-mirror-install-entry-or-insert)

(defvar nelisp-standalone-target-test--driver-cache nil
  "Alist of (TARGET . FORMS) from `nelisp-standalone--reader-driver-source'.")

(defun nelisp-standalone-target-test--driver-source ()
  "Return the reader driver source for the current target, built once.
Each build composes the whole boot image (about 15 minutes, and slower
late in a long-lived Emacs).  The expensive tests below only read the
forms, so they share one build per target; otherwise the file cannot
finish within the runner's timeout."
  (let ((target (nelisp-standalone-arena-rewrite-target)))
    (or (cdr (assq target nelisp-standalone-target-test--driver-cache))
        (let ((forms (nelisp-standalone--reader-driver-source)))
          (push (cons target forms) nelisp-standalone-target-test--driver-cache)
          forms))))

(ert-deftest nelisp-standalone-target-reader-driver-uses-cache ()
  "The reader driver goes through the content-addressed unit cache."
  :tags '(:expensive-test)
  (let ((source '(reader-driver-source-sentinel))
        captured)
    (cl-letf (((symbol-function 'nelisp-standalone--reader-driver-source)
               (lambda () source))
              ((symbol-function 'nelisp-standalone--compile-to-unit)
               (lambda (&rest _args)
                 (ert-fail "reader driver bypassed cached-unit")))
              ((symbol-function 'nelisp-standalone--cached-unit)
               (lambda (name actual-source &rest dependencies)
                 (setq captured (list name actual-source dependencies))
                 'cached-reader-driver-unit)))
      (should (eq 'cached-reader-driver-unit
                  (nelisp-standalone--reader-driver-unit)))
      (should (equal (list "driver.o" source
                           (list nelisp-standalone--this-file))
                     captured)))))

(ert-deftest nelisp-standalone-target-stage3-rootstack-abi-shape ()
  "Doc 152 Stage 3 roots the audited eval/apply GAP slots by handle.
The checks here are deliberately structural: runtime poison/collection and
non-local-exit behaviour are covered by the standalone reader smoke."
  (cl-labels
      ((defun-form
        (name forms)
        (cl-find-if (lambda (form)
                      (and (consp form) (eq (car form) 'defun)
                           (eq (cadr form) name)))
                    (if (eq (car-safe forms) 'seq) (cdr forms) forms)))
       (tree-symbol-p
        (needle tree)
        (cond
         ((eq needle tree) t)
         ((consp tree)
          (or (tree-symbol-p needle (car tree))
              (tree-symbol-p needle (cdr tree))))))
       (tree-member-p
        (needle tree)
        (cond
         ((equal needle tree) t)
         ((consp tree)
          (or (tree-member-p needle (car tree))
              (tree-member-p needle (cdr tree))))))
       (tree-count
        (needle tree)
        (cond
         ((equal needle tree) 1)
         ((consp tree)
          (+ (tree-count needle (car tree))
             (tree-count needle (cdr tree))))
         (t 0))))
    ;; Stage 2's write and mark sides both exist, and the scan applies the
    ;; ordinary tagged-slot marker to every 32-byte entry in [region, top).
    (dolist (name '(nl_root_mark nl_root_reserve nl_root_reserve_checked
                    nl_root_release nl_root_pin_begin nl_root_pin_reserve
                    nl_root_pin_end nl_gc_mark_pinned_roots
                    nl_thread_registry_add nl_thread_registry_clear
                    nl_gc_mark_rootstack nl_gc_mark_thread_roots
                    nl_thread_park_request_begin
                    nl_thread_park_request_end
                    nl_thread_park_safepoint))
      (should (defun-form name nelisp-cc-rootstack--source)))
    (let ((walk (defun-form 'nl_gc_mark_rootstack_walk
                            nelisp-cc-rootstack--source)))
      (should (tree-member-p '(extern-call nl_gc_mark_slot p) walk))
      (should (tree-symbol-p 'nl_gc_mark_slot walk)))
    (let ((reserve (defun-form 'nl_root_reserve_checked
                               nelisp-cc-rootstack--source)))
      (should (tree-member-p '(nl_thread_registry_find env) reserve))
      (should (tree-member-p '(nl_root_reserve_slot slot) reserve))
      (should (tree-member-p '(nl_root_reserve_private env entry slot)
                             reserve))
      (should (tree-member-p '(+ env 1052672) reserve))
      (should (tree-member-p '(logand (- slot base) 31) reserve))
      (should-not (tree-symbol-p 'nl_root_reserve_or_scratch reserve)))
    (let ((begin (defun-form 'nl_root_pin_begin nelisp-cc-rootstack--source))
          (reserve (defun-form 'nl_root_pin_reserve nelisp-cc-rootstack--source))
          (end (defun-form 'nl_root_pin_end nelisp-cc-rootstack--source))
          (mark (defun-form 'nl_gc_mark_pinned_roots
                             nelisp-cc-rootstack--source)))
      (should (tree-member-p '(data-addr nl_root_pin_control) begin))
      (should (tree-member-p '(data-addr nl_root_pin_region) reserve))
      (should (tree-member-p '(heap-read-u64 control 8) reserve))
      (should (tree-member-p '(heap-read-u64 control 16) reserve))
      (should (tree-member-p '(atomic-compare-exchange control 1 0) end))
      (should (tree-member-p '(nl_gc_mark_rootstack_walk base top) mark)))

    ;; The public diagnostic tuple keeps the live registry count at index 16,
    ;; followed by current/last parked, missed, and successful-collect counts.
    ;; Doc 215: `bf_debug_switch' is only the rc adapter of the WORD body.
    (let ((diag (defun-form 'bf_debug_switch_w
                            nelisp-standalone--applyfn-core-helpers)))
      (should
       (tree-member-p
        '(wf_cons_int (heap-read-u64 (data-addr nl_thread_registry) 0)
                      s17 s16)
        diag))
      (should (tree-symbol-p 'atomic-fetch-add diag))
      (should (tree-member-p
               '(heap-read-u64 (data-addr nl_thread_parallel_ctx) 48)
               diag)))

    ;; Doc 199 Tier 3b: the bounded registry stores {env, published-top}
    ;; entries at +16+i*16, rejects worker 65, and reuses the ordinary 32-byte
    ;; rootstack walker for each private [env+4096, top) reserve.  Publication
    ;; is a SeqCst CAS store because the AOT DSL has no separate atomic-store
    ;; primitive; the marker's fetch-add by zero is its SeqCst atomic load.
    (let ((entry (defun-form 'nl_thread_registry_entry
                             nelisp-cc-rootstack--source))
          (add (defun-form 'nl_thread_registry_add_at
                           nelisp-cc-rootstack--source))
          (publish (defun-form 'nl_thread_registry_store_top
                               nelisp-cc-rootstack--source))
          (walk-workers (defun-form 'nl_gc_mark_thread_roots_one
                                    nelisp-cc-rootstack--source))
          (park (defun-form 'nl_thread_park_safepoint_at
                            nelisp-cc-rootstack--source))
          (wait (defun-form 'nl_thread_park_wait_bounded
                            nelisp-cc-rootstack--source))
          (request-wait (defun-form 'nl_thread_park_request_wait
                                    nelisp-cc-rootstack--source)))
      (should (tree-member-p '(>= i 64) add))
      (should (tree-member-p
               '(+ (data-addr nl_thread_registry) (+ 16 (* i 16))) entry))
      (should (tree-symbol-p 'atomic-compare-exchange publish))
      (should (tree-member-p
               '(nl_gc_mark_rootstack_walk (+ env 4096) top)
               walk-workers))
      (should (tree-member-p
               '(extern-call nl_gc_mark_recorded_env env)
               walk-workers))
      (should (tree-symbol-p 'atomic-fetch-add park))
      (should (tree-symbol-p 'while park))
      (should (tree-member-p '(nl_thread_park_request_store 0) request-wait))
      (should (tree-member-p '(nl_thread_park_missed) request-wait))
      (should (tree-member-p '(let ((status 16777216))
                               (seq
                                (while
                                    (if
                                        (<
                                         (atomic-fetch-add
                                          (+ (data-addr nl_thread_parallel_ctx)
                                             32)
                                          0)
                                         expected)
                                        (> status 0)
                                      0)
                                  (setq status (- status 1)))
                                (if
                                    (>=
                                     (atomic-fetch-add
                                      (+ (data-addr nl_thread_parallel_ctx) 32)
                                      0)
                                     expected)
                                    1
                                  0)))
                             wait)))

    ;; The two former comparator GAPs are eliminated rather than rooted:
    ;; compare symbol bytes in place, and use immediate-word predicates.
    (let ((bytes (defun-form 'nl_apply_sym_eq_bytes
                             nelisp-cc-evalport-combiner-apply--source)))
      (should bytes)
      (should-not (tree-symbol-p 'alloc-bytes bytes))
      (should-not (tree-symbol-p 'nl_alloc_symbol bytes))
      (should-not (tree-symbol-p 'nelisp_eq_symbol bytes)))
    (should (tree-symbol-p 'nl_apply_sym_eq_w
                           nelisp-cc-evalport-combiner-apply--source))))

(ert-deftest nelisp-standalone-argument-word-roots ()
  "Argument evaluation keeps worker roots through collection and returns a WORD."
  (cl-labels
      ((defun-form
        (name forms)
        (cl-find-if (lambda (form)
                      (and (consp form) (eq (car form) 'defun)
                           (eq (cadr form) name)))
                    (if (eq (car-safe forms) 'seq) (cdr forms) forms)))
       (tree-symbol-p
        (needle tree)
        (cond
         ((eq needle tree) t)
         ((consp tree)
          (or (tree-symbol-p needle (car tree))
              (tree-symbol-p needle (cdr tree))))))
       (tree-member-p
        (needle tree)
        (cond
         ((equal needle tree) t)
         ((consp tree)
          (or (tree-member-p needle (car tree))
              (tree-member-p needle (cdr tree))))))
       (tree-count
        (needle tree)
        (cond
         ((equal needle tree) 1)
         ((consp tree)
          (+ (tree-count needle (car tree))
             (tree-count needle (cdr tree))))
         (t 0))))
    ;; Since ffe720578 (S6.3 step 9) argument lists are evaluated into a
    ;; rooted WORD frame (`nl_root_frame' of n+1 slots) by the fx evaluator;
    ;; the former drive/walk host loop (`nl_eval_arg_list_drive_w') is gone.
    ;; The frame mark must be released on both the exhausted and the normal
    ;; path, the result must be a WORD, and no sexp clone or boxed eval call
    ;; may be involved.
    (let* ((arg-list (defun-form 'nl_eval_arg_list_w
                                 nelisp-standalone--arglist-source))
           (walk (defun-form 'nl_eval_arg_list_walk_w
                             nelisp-standalone--arglist-source))
           (body (cdddr arg-list)))
      (should arg-list)
      (should walk)
      (should-not (defun-form 'nl_eval_arg_list_drive_w
                              nelisp-standalone--arglist-source))
      (should (equal (caddr arg-list) '(args env _pad)))
      (should (tree-member-p '(nl_root_mark env) body))
      (should (tree-member-p '(nl_root_frame env (+ n 1)) body))
      (should (= (tree-count '(nl_root_release env mark) body) 2))
      (should (tree-symbol-p 'm5_fx_eval_forms body))
      (should (tree-symbol-p 'm5_fx_slot_list body))
      (should-not (tree-symbol-p 'nl_sexp_clone_into body))
      (should-not (tree-symbol-p 'nelisp_eval_call body))
      (should (tree-member-p '(nl_eval_arg_list_w args env 0) (cdddr walk))))))

(ert-deftest nelisp-standalone-target-thread-mirror-mutation-guard-shape ()
  "Doc 199 workers read the shared mirror but cannot mutate it."
  (cl-labels
      ((defun-form
        (name forms)
        (cl-find-if (lambda (form)
                      (and (consp form) (eq (car form) 'defun)
                           (eq (cadr form) name)))
                    (if (eq (car-safe forms) 'seq) (cdr forms) forms)))
       (tree-symbol-p
        (needle tree)
        (cond
         ((eq needle tree) t)
         ((consp tree)
          (or (tree-symbol-p needle (car tree))
              (tree-symbol-p needle (cdr tree))))))
       (tree-member-p
        (needle tree)
        (cond
         ((equal needle tree) t)
         ((consp tree)
          (or (tree-member-p needle (car tree))
              (tree-member-p needle (cdr tree)))))))
    ;; Option (a) is sound in both layouts: globals_record is env+0, frames are
    ;; env+32, and a worker registers the private region itself as its env.
    (let ((thread-forms (nelisp-standalone--thread-forms)))
      (should (tree-member-p '(nl_thread_copy_words region penv 0 4)
                             thread-forms))
      (should (tree-member-p
               '(nl_thread_private_frames_init
                 penv region type_slot backing_slot depth_slot 0)
               thread-forms))
      (should (tree-member-p '(record-make type_slot 3 (+ env 32))
                             thread-forms))
      (should (tree-member-p '(nl_thread_registry_add region) thread-forms)))

    ;; With no registered worker, the guard is exactly one count load/compare.
    ;; On a non-zero count it uses mirror-ptr directly as the registry env key.
    (let ((guard (defun-form 'nl_thread_mirror_mutation_guard
                             nelisp-cc-rootstack--source))
          (signal (defun-form 'nl_thread_mirror_mutation_signal_at
                              nelisp-cc-rootstack--source))
          (add (defun-form 'nl_thread_registry_add
                           nelisp-cc-rootstack--source)))
      (should (tree-member-p
               '(if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0)
                    0
                  (nl_thread_mirror_mutation_guard_registered
                   (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 0
                     (nl_thread_registry_find mirror-ptr))
                   name-ptr))
               guard))
      (should (tree-member-p '(nl_thread_mirror_condition_init) add))
      (should (tree-member-p
               '(extern-call nelisp_cons_construct
                             name-ptr nil-slot sig-val)
               signal))
      (should (tree-member-p '(nl_exit_signal_w sig-tag sig-val) signal))
      (should (tree-member-p '(extern-call nl_alloc_symbol
                                           tag-buf 29 sig-tag)
                             signal)))

    ;; Every public mirror mutation entry point guards before its hit/miss
    ;; implementation.  The unpublished alloc-entry constructor is excluded.
    (dolist (case
             `((nelisp_mirror_set_value
                ,nelisp-cc-mirror-set-value--source)
               (nelisp_mirror_set_function
                ,nelisp-cc-mirror-set-function--source)
               (nelisp_mirror_clear_value
                ,nelisp-cc-mirror-clear-value--source)
               (nelisp_mirror_clear_function
                ,nelisp-cc-mirror-clear-function--source)
               (nelisp_mirror_set_constant
                ,nelisp-cc-mirror-set-constant--source)
               (nelisp_mirror_install_entry
                ,nelisp-cc-mirror-install-entry--source)
               (nelisp_mirror_bucket_prepend
                ,nelisp-cc-mirror-bucket-prepend--source)
               (nelisp_mirror_set_value_or_insert
                ,nelisp-cc-mirror-set-value-or-insert--source)
               (nelisp_mirror_set_function_or_insert
                ,nelisp-cc-mirror-set-function-or-insert--source)
               (nelisp_mirror_set_constant_or_insert
                ,nelisp-cc-mirror-set-constant-or-insert--source)
               (nelisp_mirror_install_entry_or_insert
                ,nelisp-cc-mirror-install-entry-or-insert--source)))
      (let ((form (defun-form (car case) (cadr case))))
        (should form)
        (should (tree-member-p
                 '(extern-call nl_thread_mirror_mutation_guard
                               mirror-ptr sym-ptr)
                 form))
        (should (tree-member-p '(- 0 4) form))))

    ;; `_or_insert' miss paths use the already-admitted internal prepend, so
    ;; the ordinary single-thread path pays only one guard load+compare.
    (dolist (source (list nelisp-cc-mirror-set-value-or-insert--source
                          nelisp-cc-mirror-set-function-or-insert--source
                          nelisp-cc-mirror-set-constant-or-insert--source
                          nelisp-cc-mirror-install-entry-or-insert--source))
      (should (tree-symbol-p 'nelisp_mirror_bucket_prepend_unchecked source)))

    ;; setq turns the mirror's -4 refusal into evaluator rc=1.  The reader's
    ;; condition-case boundary also recovers a stashed worker signal from old
    ;; low-level wrappers that normalise the mutation return to rc=0; the outer
    ;; worker publisher likewise refuses to publish such a call as success.
    (should
     (tree-member-p
      '(if (= set-rv (- 0 4)) 1 0)
      (defun-form 'nelisp_env_setv_mirror_finish
                  nelisp-cc-env-set-value--source)))
    (should (tree-member-p '(nl_thread_registry_find env)
                           nelisp-standalone--reader-errstub-source))
    (should (tree-member-p '(heap-read-u64 268435472 0)
                           (nelisp-standalone--thread-forms)))
    ;; Variable aliases are native since 3feab7e35: the defvaralias entry
    ;; guards the alias symbol in `nelisp-cc-variable-alias-public--source'
    ;; (the old raw record-sharing body was removed from the live set).
    (should (tree-member-p
             '(= (nl_thread_mirror_mutation_guard env alias) 1)
             nelisp-cc-variable-alias-public--source))
    ;; The `intern' entry now lives in the fast-list helper set and names its
    ;; argument STRING (Doc 215 WORD bodies).
    (should (tree-member-p
             '(if (= (extern-call nl_thread_mirror_mutation_guard (+ env 0) view) 1)
                  0 (bf_intern_w view 0))
             nelisp-standalone--applyfn-fast-list-helpers))

    ;; The read entry point is source-identical in shape: no guard symbol at
    ;; all.  Only mutation sources above depend on the new guard.
    (should-not (tree-symbol-p 'nl_thread_mirror_mutation_guard
                               nelisp-cc-mirror-lookup-entry--source))))

(ert-deftest nelisp-standalone-target-defaults-to-linux-sysv ()
  "The default target remains Linux/SysV for compatibility on every host."
  (should (eq nelisp-standalone--target 'linux-x86_64))
  (should (eq (nelisp-standalone--target-abi 'linux-x86_64) 'sysv)))

(ert-deftest nelisp-standalone-target-windows-uses-win64 ()
  "The Windows-native target maps to the Microsoft x64 ABI."
  (should (eq (nelisp-standalone--target-abi 'windows-x86_64) 'win64)))

(ert-deftest nelisp-standalone-target-macos-uses-aarch64-darwin ()
  "The macOS standalone target maps to arm64/Darwin code generation."
  (should (eq (nelisp-standalone--target-abi 'macos-aarch64) 'aapcs64))
  (should (eq (nelisp-standalone--target-arch 'macos-aarch64) 'aarch64))
  (should (eq (nelisp-standalone--target-os 'macos-aarch64) 'darwin)))

(ert-deftest nelisp-standalone-target-object-name-is-platform-specific ()
  "Windows build logs/cache use .obj names; Linux keeps the historical .o."
  (should (equal (nelisp-standalone--target-object-name
                  "driver.o" 'linux-x86_64)
                 "driver.o"))
  (should (equal (nelisp-standalone--target-object-name
                  "driver.o" 'windows-x86_64)
                 "driver.obj"))
  (should (equal (nelisp-standalone--target-object-name
                  "already.obj" 'windows-x86_64)
                 "already.obj")))

(ert-deftest nelisp-standalone-target-cache-is-target-qualified ()
  "Unit cache paths include the target name to avoid ABI mixing."
  ;; Raw standalone units enable TCO by default (75de53470) and then use a
  ;; "-tco" cache directory; NELISP_TCO=0 selects the plain target name.
  (let ((base (file-name-as-directory nelisp-standalone--cache-dir))
        (nelisp-standalone--windows-arena-base #x70000000)
        (process-environment (cons "NELISP_TCO=0" process-environment)))
    (should (string-prefix-p
             base
             (nelisp-standalone--target-cache-dir 'linux-x86_64)))
    (should (string-suffix-p
             "linux-x86_64"
             (directory-file-name
              (nelisp-standalone--target-cache-dir 'linux-x86_64))))
    (should (string-suffix-p
             "windows-x86_64-arena-70000000"
             (directory-file-name
              (nelisp-standalone--target-cache-dir 'windows-x86_64))))
    (should (string-suffix-p
             "macos-aarch64"
             (directory-file-name
              (nelisp-standalone--target-cache-dir 'macos-aarch64))))))

(ert-deftest nelisp-standalone-target-cache-tco-default-is-separate ()
  "The default (TCO) unit cache is a separate directory from NELISP_TCO=0."
  (let ((nelisp-standalone--windows-arena-base #x70000000))
    (let ((process-environment (cons "NELISP_TCO=0" process-environment)))
      (should-not (string-suffix-p
                   "-tco"
                   (directory-file-name
                    (nelisp-standalone--target-cache-dir 'linux-x86_64)))))
    (let ((process-environment (cons "NELISP_TCO" process-environment)))
      (should (string-suffix-p
               "linux-x86_64-tco"
               (directory-file-name
                (nelisp-standalone--target-cache-dir 'linux-x86_64)))))))

(ert-deftest nelisp-standalone-target-cache-preserves-section-bytes ()
  "Standalone unit cache stores raw section bytes independent of host coding."
  (let* ((text (unibyte-string #x00 #x7f #x80 #x90 #xe8 #xff))
         (unit (nelisp-link-unit-make
                "probe.o"
                (list (cons 'text text))
                (list (list :name "probe" :section 'text :value 0))
                (list (list :offset 1 :type 'pc32 :symbol "ext"
                            :addend 0 :section 'text))))
         (encoded (nelisp-standalone--unit-cache-encode unit))
         (decoded (nelisp-standalone--unit-cache-decode encoded))
         (decoded-text (cdr (assq 'text (plist-get decoded :sections)))))
    (should (not (multibyte-string-p decoded-text)))
    (should (= (string-bytes decoded-text) (length text)))
    (should (equal decoded-text text))
    (should (equal (plist-get decoded :symbols) (plist-get unit :symbols)))
    (should (equal (plist-get decoded :relocs) (plist-get unit :relocs)))))

(ert-deftest nelisp-standalone-target-rejects-unknown-target ()
  "Unsupported targets fail before producing a mixed-ABI object cache."
  (should-error (nelisp-standalone--target-abi 'plan9-x86_64)
                :type 'error))

(ert-deftest nelisp-standalone-target-windows-output-uses-exe ()
  "Windows-native standalone outputs use a PE-friendly .exe path."
  (let ((nelisp-standalone--target 'windows-x86_64))
    (should (string-suffix-p ".exe" (nelisp-standalone--output-path nil)))
    (should (string-suffix-p ".exe" (nelisp-standalone--output-path t)))))

(ert-deftest nelisp-standalone-target-reader-cli-name-is-short ()
  "The user-facing standalone reader is target/nelisp(.exe)."
  (let ((nelisp-standalone--target 'linux-x86_64))
    (should (string-suffix-p "target/nelisp"
                             (nelisp-standalone--output-path t))))
  (let ((nelisp-standalone--target 'windows-x86_64))
    (should (string-suffix-p "target/nelisp.exe"
                             (nelisp-standalone--output-path t)))))

(ert-deftest nelisp-standalone-target-midform-gc-default-boot-state ()
  "Doc 152 Stage 5 arms mid-form GC only after the boot watermark is valid."
  :tags '(:expensive-test)
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (skip-unless (equal emacs-version "31.1"))
    (let* ((forms (nelisp-standalone-target-test--driver-source))
           (driver (cl-find-if (lambda (form)
                                 (and (consp form)
                                      (eq (car form) 'defun)
                                      (eq (cadr form) 'nl_prof_driver)))
                               forms))
           (entry (cl-find-if (lambda (form)
                                (and (consp form)
                                     (eq (car form) 'defun)
                                     (eq (cadr form) 'driver)))
                              forms))
           (driver-let (nth 3 driver))
           (driver-seq (nth 2 driver-let))
           (body (cdr driver-seq))
           (watermark
            '(ptr-write-u64 268435664 0
                            (+ 268435456 (heap-read-u64 268435456 0))))
           (watermark-pos (cl-position watermark body :test #'equal)))
      (should driver)
      ;; The entry point only times the body that does the boot.
      (should (equal (nth 3 entry) '(nl_prof_driver_done (nl_prof_driver sp))))
      (should (eq (car driver-let) 'let*))
      (should (eq (car driver-seq) 'seq))
      (should watermark-pos)
      ;; The debt counters and the allocation budget are reset after the
      ;; watermark and before arming mid-form collection.  These writes must
      ;; stay in this order: enabling earlier permits a while backedge to
      ;; collect boot objects before the permanent generation is frozen, while
      ;; a zero trigger would collect on every backedge.  b51fe66f4 moved the
      ;; heap reads to `heap-read-u64'; deb703a17 added the nl_gc_until budget
      ;; reset and the reserved-bytes base at loop-ctx slot 56.
      (should (equal (cl-subseq body (1+ watermark-pos) (+ watermark-pos 10))
                     ;; The first collection builds the boot start/hole metadata.
                     '((ptr-write-u64 268435624 0 0)
                       (ptr-write-u64 (data-addr nl_gc_stats) 0 0)
                       (ptr-write-u64 (data-addr nl_gc_stats) 8 0)
                       (ptr-write-u64 (data-addr nl_gc_until_base) 0 0)
                       (ptr-write-u64 (data-addr nl_gc_until) 0 0)
                       (ptr-write-u64 (data-addr nl_gc_loop_ctx) 8 1)
                       (ptr-write-u64 (data-addr nl_gc_loop_ctx) 56
                                      (heap-read-u64 268436184 0))
                       (ptr-write-u64 (data-addr nl_gc_loop_ctx) 40
                                      (+ (heap-read-u64 268436184 0) 16777216))
                       (ptr-write-u64 (data-addr nl_gc_loop_ctx) 32 0)))))))

(ert-deftest nelisp-standalone-target-reader-cli-uses-long-options ()
  "The standalone reader exposes Lisp-like no-args REPL plus long options."
  :tags '(:expensive-test)
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (skip-unless (equal emacs-version "31.1"))
    (let* ((forms (nelisp-standalone-target-test--driver-source))
           (flat (flatten-tree forms)))
      (cl-labels ((defun-source
                    (name)
                    (prin1-to-string
                     (cl-find-if
                      (lambda (form)
                        (and (consp form)
                             (eq (car form) 'defun)
                             (eq (cadr form) name)))
                      forms)))
                  (starts-with-dash-dash-p
                    (name)
                    ;; b51fe66f4 moved the byte reads to `heap-read-u8'.
                    (let ((source (defun-source name)))
                      (and (string-match-p "(heap-read-u8 ptr 0) 45" source)
                           (string-match-p "(heap-read-u8 ptr 1) 45" source)))))
        (should (starts-with-dash-dash-p 'nl_cstr_eq_eval))
        (should (starts-with-dash-dash-p 'nl_cstr_eq_load))
        (should (starts-with-dash-dash-p 'nl_cstr_eq_neln_selftest))
        (should (starts-with-dash-dash-p 'nl_cstr_eq_repl))
        (should (starts-with-dash-dash-p 'nl_cstr_eq_embedded))
        (should (memq 'nl_cstr_eq_help flat))
        (should-not (memq 'nl_cstr_eq_dash_e flat))
        (should-not (memq 'nl_cstr_eq_dash_h flat))))))

(ert-deftest nelisp-standalone-target-reader-cli-dispatches-neln-selftest ()
  "The standalone reader dispatch table includes `--neln-selftest'."
  :tags '(:expensive-test)
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (skip-unless (equal emacs-version "31.1"))
    (let ((source (prin1-to-string (nelisp-standalone-target-test--driver-source))))
      (should (string-match-p "nl_cstr_eq_neln_selftest" source))
      (should (string-match-p "(nl_neln_demo_exec ctx 41)" source)))))

(ert-deftest nelisp-standalone-target-reader-neln-demo-addresses-real-helpers ()
  "The embedded native demo points each stub at the real runtime symbol.
(The dispatchers are `nelisp_aot_funcall1'/`funcalln' since 7ed89f0a9.)

It used to route through one bridge defun per extern because `addr-of'
only resolves an intra-object label.  `data-addr' records a cross-unit
pc32 the static linker patches against the symbol's section VA, and that
works for a FUNC symbol too -- checked in both directions, the demo
returns 42 through the right symbol and takes SIGSEGV through a wrong
one.  Removing the bridges also removed the one that would have been
awkward to write: a calln forwarder has to redeclare and pass on every
stack argument."
  (let* ((nelisp-standalone--target 'linux-x86_64)
         (source (prin1-to-string
                  (nelisp-standalone--reader-neln-demo-source))))
    (should (string-match-p "(data-addr nelisp_aot_funcall1)" source))
    (should (string-match-p "(data-addr nl_alloc_symbol)" source))
    ;; No forwarders, and above all no local definition of a runtime
    ;; symbol -- that would shadow the one the reader links.
    (should-not (string-match-p "nl_neln_demo_alloc_symbol_bridge" source))
    (should-not (string-match-p "nl_neln_demo_call1_bridge" source))
    (should-not (string-match-p "(defun nelisp_aot_funcall1" source))
    (should-not (string-match-p "(defun nelisp_aot_funcalln" source))
    (should-not (string-match-p "(defun nl_alloc_symbol" source))))

(ert-deftest nelisp-standalone-target-reader-neln-demo-stubs-clear-the-text ()
  "Stub placement and page sizes follow the artifact, not a fixed offset.

The stubs used to sit at a hardcoded 256 bytes, which held only because
the demo compiled to 122.  Any longer function would have had the stub
it needs overwrite its own code."
  (let* ((nelisp-standalone--target 'linux-x86_64)
         (spec (nelisp-standalone--reader-neln-demo-spec))
         (text-length (length (plist-get spec :text-bytes)))
         (stubs (plist-get spec :stub-specs))
         (code-size (plist-get spec :code-size)))
    ;; The demo has to be big enough to have caught the old layout.
    (should (> text-length 256))
    (should stubs)
    (dolist (stub stubs)
      (should (>= (plist-get stub :offset) text-length)))
    ;; Offsets are distinct and the page holds all of them.
    (let ((offsets (mapcar (lambda (s) (plist-get s :offset)) stubs)))
      (should (equal offsets (delete-dups (copy-sequence offsets))))
      (should (<= (+ (apply #'max offsets)
                     nelisp-standalone--reader-neln-stub-bytes)
                  code-size)))
    (should (zerop (% code-size 4096)))))

(ert-deftest nelisp-standalone-target-reader-native-addr-arm-covers-the-set ()
  "The symbol-address arm indexes exactly the bridgeable symbol list.

Interpreted code asks for a runtime symbol's address by index, because
`data-addr' is a compile-time form and the chain of them is fixed when
the reader is built.  Nothing links the index a caller passes to the
order of that chain, so inserting a name in the middle of the list would
silently repoint every later index at a different function -- and a stub
aimed at the wrong function is a jump, not a diagnosable error."
  (let* ((arms (nelisp-standalone--reader-native-addr-arms))
         (arm (car arms))
         ;; The chain is the arm's last element: the integer argument of
         ;; `wf_write_int' (legacy) or `wf_write_int_w' (Doc 215 word arm).
         (chain (car (last (cdr arm))))
         (seen nil))
    (should (equal (mapcar (lambda (a) (cadr (car a))) arms)
                   '("nelisp--native-symbol-addr" "nelisp--native-env"
                     "nelisp--symbol-global-cell-p"
                     "nelisp--native-runtime-contract-word")))
    (should (equal (car arm) '(:u8 "nelisp--native-symbol-addr")))
    ;; Walk the if-chain, collecting (INDEX . SYMBOL) in emitted order.
    (while (and (consp chain) (eq (car chain) 'if))
      (let ((test (nth 1 chain))
            (then (nth 2 chain)))
        (should (eq (car test) '=))
        (should (eq (car then) 'data-addr))
        (push (cons (nth 2 test) (symbol-name (nth 1 then))) seen)
        (setq chain (nth 3 chain))))
    ;; The chain ends in 0: an out-of-range index is not an address.
    (should (equal chain 0))
    (setq seen (nreverse seen))
    (should (equal (mapcar #'car seen)
                   (number-sequence
                    0 (1- (length
                           nelisp-standalone--reader-neln-bridgeable-symbols)))))
    (should (equal (mapcar #'cdr seen)
                   nelisp-standalone--reader-neln-bridgeable-symbols))))

(ert-deftest nelisp-standalone-target-reader-native-addr-is-registered ()
  "Every loader arm is reachable: its name is installed as a builtin.
A dispatch arm nothing installs is dead code that still links."
  (dolist (arm (nelisp-standalone--reader-native-addr-arms))
    (should (member (cadr (car arm)) nelisp-standalone--reader-builtins))))

(ert-deftest nelisp-standalone-target-production-runtime-contract-words ()
  "Production readers independently expose all eight build-time ABI words."
  (cl-letf (((symbol-function 'nelisp-standalone--runtime-reload-enabled-p)
             (lambda (&optional _target) nil)))
    (let* ((arms (nelisp-standalone--reader-native-addr-arms))
           (arm (assoc '(:u8 "nelisp--native-runtime-contract-word") arms))
           (digest (nelisp-runtime-reload-contract-hash))
           ;; The accessor returns a WORD: (:word wf_write_int_w 0 CHAIN).
           (chain (nth 3 (cdr arm))))
      (should arm)
      (should (eq (car (cdr arm)) :word))
      (should (member "nelisp--native-runtime-contract-word"
                      nelisp-standalone--reader-builtins))
      (should-not (assoc '(:u8 "nelisp--native-runtime-symbol-addr") arms))
      (dotimes (index 8)
        (should (equal (car chain) 'if))
        (should (equal (nth 1 chain) `(= (wf_argval args 0) ,index)))
        (should (= (nth 2 chain)
                   (string-to-number
                    (substring digest (* index 8) (* (1+ index) 8)) 16)))
        (setq chain (nth 3 chain)))
      (should (equal chain -1)))))

(ert-deftest nelisp-standalone-target-reload-runtime-contract-words ()
  "Opt-in readers retain exactly the production contract-word accessor."
  (let ((production
         (cl-letf (((symbol-function 'nelisp-standalone--runtime-reload-enabled-p)
                    (lambda (&optional _target) nil)))
           (assoc '(:u8 "nelisp--native-runtime-contract-word")
                  (nelisp-standalone--reader-native-addr-arms)))))
    (cl-letf (((symbol-function 'nelisp-standalone--runtime-reload-enabled-p)
               (lambda (&optional _target) t)))
      (let ((arms (nelisp-standalone--reader-native-addr-arms)))
        (should production)
        (should (equal production
                       (assoc '(:u8 "nelisp--native-runtime-contract-word") arms)))
        (should (assoc '(:u8 "nelisp--native-runtime-symbol-addr") arms))
        (should (= 1 (cl-count '(:u8 "nelisp--native-runtime-contract-word")
                              arms :key #'car :test #'equal)))))))

(ert-deftest nelisp-standalone-target-reader-neln-demo-externs-are-bridgeable ()
  "Every extern the demo needs is one the loader can address."
  (let* ((nelisp-standalone--target 'linux-x86_64)
         (spec (nelisp-standalone--reader-neln-demo-spec)))
    (dolist (stub (plist-get spec :stub-specs))
      (should (member (plist-get stub :name)
                      nelisp-standalone--reader-neln-bridgeable-symbols)))))

(ert-deftest nelisp-standalone-target-macos-reader-cli-name-is-short ()
  "The macOS user-facing standalone reader is target/nelisp."
  (let ((nelisp-standalone--target 'macos-aarch64))
    (should (string-suffix-p "target/nelisp"
                             (nelisp-standalone--output-path t)))))

(ert-deftest nelisp-standalone-target-macos-start-is-main ()
  "The macOS eval start unit exports _main and calls driver."
  (let* ((nelisp-standalone--target 'macos-aarch64)
         (unit (nelisp-standalone--target-start-unit))
         (text (cdr (assq 'text (plist-get unit :sections))))
         (relocs (plist-get unit :relocs))
         (svc80 (unibyte-string #x01 #x10 #x00 #xd4))
         (svc-count 0)
         (pos 0))
    (should (equal (plist-get unit :name) "start.o"))
    (should (cl-find "_main" (plist-get unit :symbols)
                     :key (lambda (s) (plist-get s :name))
                     :test #'equal))
    (while (string-match (regexp-quote svc80) text pos)
      (setq svc-count (1+ svc-count)
            pos (match-end 0)))
    (should (> (length text) 16))
    (should (= svc-count 1))
    (should (cl-find "driver" relocs
                     :key (lambda (r) (plist-get r :symbol))
                     :test #'equal))
    (should (cl-find 'b26-pc relocs
                     :key (lambda (r) (plist-get r :type))))))

(ert-deftest nelisp-standalone-target-macos-reader-start-uses-native-stack ()
  "The macOS reader start unit switches onto an explicit native stack."
  (let* ((nelisp-standalone--target 'macos-aarch64)
         (unit (nelisp-standalone--target-start-unit t))
         (text (cdr (assq 'text (plist-get unit :sections))))
         (relocs (plist-get unit :relocs))
         (svc80 (unibyte-string #x01 #x10 #x00 #xd4))
         (svc-count 0)
         (pos 0))
    (should (equal (plist-get unit :name) "start.o"))
    (should (cl-find "_main" (plist-get unit :symbols)
                     :key (lambda (s) (plist-get s :name))
                     :test #'equal))
    (while (string-match (regexp-quote svc80) text pos)
      (setq svc-count (1+ svc-count)
            pos (match-end 0)))
    (should (> (length text) 80))
    ;; mmap, exit, and the mmap-failure block's two writes plus its exit.
    (should (= svc-count 5))
    (should (cl-find "driver" relocs
                     :key (lambda (r) (plist-get r :symbol))
                     :test #'equal))
    (should (cl-find 'b26-pc relocs
                     :key (lambda (r) (plist-get r :type))))))

(ert-deftest nelisp-standalone-target-windows-start-imports-exitprocess ()
  "The Windows start unit calls driver, then KERNEL32!ExitProcess."
  (let* ((nelisp-standalone--target 'windows-x86_64)
         (unit (nelisp-standalone--target-start-unit))
         (text (cdr (assq 'text (plist-get unit :sections))))
         (relocs (plist-get unit :relocs)))
    (should (equal (plist-get unit :name) "start.obj"))
    (should (equal (substring text 0 6)
                   (unibyte-string #x48 #x83 #xe4 #xf0 #x48 #x83)))
    (should (equal (substring text 6 10)
                   (unibyte-string #xec #x20 #x31 #xc9)))
    (should (= (aref text 10) #xe8))
    (should (= (aref text 17) #xe8))
    (should (cl-find "driver" relocs
                     :key (lambda (r) (plist-get r :symbol))
                     :test #'equal))
    (should (cl-find "ExitProcess" relocs
                     :key (lambda (r) (plist-get r :symbol))
                     :test #'equal))))

(ert-deftest nelisp-standalone-target-linux-start-checks-stack-mmap ()
  "The Linux x86_64 start unit branches away when the native-stack mmap fails.
Without the check a failed mmap became rsp = -errno + SIZE - 16 and the
`call driver' push faulted: a silent rc=139 with no output."
  (let* ((nelisp-standalone--target 'linux-x86_64)
         (unit (nelisp-standalone--target-start-unit t))
         (text (cdr (assq 'text (plist-get unit :sections))))
         (reloc (car (plist-get unit :relocs)))
         (check (unibyte-string #x0f #x05                      ; syscall
                                #x48 #x3d #x01 #xf0 #xff #xff  ; cmp rax, -4095
                                #x73))                         ; jae fail
         (pos (string-search check text)))
    (should (equal (plist-get unit :name) "start.o"))
    (should pos)
    ;; The mmap syscall is the first one; the check follows it directly.
    (should (= pos (string-search (unibyte-string #x0f #x05) text)))
    ;; The branch target lies past the normal exit syscall and starts with
    ;; `neg rax'.
    (let ((target (+ pos (length check) 1 (aref text (+ pos (length check))))))
      (should (equal (substring text target (+ target 3))
                     (unibyte-string #x48 #xf7 #xd8))))
    (should (equal (plist-get reloc :symbol) "driver"))
    (should (= (aref text (1- (plist-get reloc :offset))) #xe8))
    (should (string-search nelisp-standalone--native-stack-mmap-fail-message
                           text))))

(ert-deftest nelisp-standalone-target-linux-start-exits-whole-process ()
  "Both the driver return and stack mapping failure use SYS_exit_group."
  (let* ((nelisp-standalone--target 'linux-x86_64)
         (unit (nelisp-standalone--target-start-unit t))
         (text (cdr (assq 'text (plist-get unit :sections))))
         (exit-group (unibyte-string #xb8 #xe7 0 0 0 #x0f #x05))
         (task-exit (unibyte-string #xb8 #x3c 0 0 0 #x0f #x05))
         (pos 0) (count 0))
    (while (string-match (regexp-quote exit-group) text pos)
      (setq count (1+ count) pos (match-end 0)))
    (should (= count 2))
    (should-not (string-search task-exit text))))

(ert-deftest nelisp-standalone-target-process-exit-platform-boundaries ()
  "Process helpers terminate Linux thread groups; Windows keeps ExitProcess."
  (dolist (pair '((linux-x86_64 . 231) (linux-aarch64 . 94)))
    (let* ((nelisp-standalone--target (car pair))
           (nr (cdr pair))
           (forms (nelisp-standalone--reader-os-source-forms))
           (find (lambda (name) (cl-find name forms :key #'cadr)))
           (allocation (if (eq (car pair) 'linux-x86_64)
                           (nelisp-standalone--linux-alloc-chunk-form)
                         (nelisp-standalone--linux-aarch64-alloc-chunk-form))))
      (should (equal (funcall find 'nl_os_exit_process)
                     `(defun nl_os_exit_process (code)
                        (syscall-direct ,nr code 0 0 0 0 0))))
      (should (equal (funcall find 'nl_os_process_exit127)
                     `(defun nl_os_process_exit127 ()
                        (syscall-direct ,nr 127 0 0 0 0 0))))
      (should (equal (funcall find 'nl_os_syscall_nr_exit)
                     `(defun nl_os_syscall_nr_exit () ,nr)))
      (let ((fail (cl-find 'nl_os_alloc_fail allocation :key #'cadr)))
        (if (eq (car pair) 'linux-aarch64)
            (should (equal fail
                           `(defun nl_os_alloc_fail ()
                              (syscall-direct ,nr 88 0 0 0 0 0))))
          ;; x86-64 first reports "memory exhausted" on stderr (one write of
          ;; the 39-byte message from a fresh chunk) and then exits 88 via
          ;; the process-terminating syscall.
          (let* ((let-form (nth 3 fail))
                 (body (nth 2 let-form))
                 (msg-seq (nth 3 (nth 1 body)))
                 (bytes (cl-loop for f in msg-seq
                                 when (eq (car-safe f) 'ptr-write-u8)
                                 collect (nth 3 f))))
            (should (eq (car body) 'seq))
            (should (equal (car (last body))
                           `(syscall-direct ,nr 88 0 0 0 0 0)))
            (should (equal (car (last msg-seq))
                           '(syscall-direct 1 2 buf 39 0 0 0)))
            (should (equal (apply #'unibyte-string bytes)
                           "nelisp: memory exhausted (memory-full)\n")))))))
  (dolist (target '(windows-x86_64 windows-aarch64))
    (let ((nelisp-standalone--target target))
      (should (member '(defun nl_os_exit_process (code)
                         (extern-call ExitProcess code))
                      (nelisp-standalone--reader-os-source-forms))))))

(ert-deftest nelisp-standalone-target-thread-exit-stays-task-local ()
  "The native worker returns through SYS_exit, preserving its parent process."
  (let* ((nelisp-standalone--target 'linux-x86_64)
         (worker (cl-find 'nl_thread_worker_start
                          (nelisp-standalone--thread-forms) :key #'cadr)))
    (should worker)
    (should (equal (car (last (car (last worker))))
                   '(syscall-direct 60 0 0 0 0 0 0)))
    ;; The pthread-less run helper evaluates through the WORD entry
    ;; `nelisp_eval_call_w', retires its private frame stack, publishes the
    ;; result and still ends with SYS_exit (the form grew in the S4.2
    ;; activation-record work, fd8e91589, and the Doc 215 WORD entry).
    (should (equal (car (last (cdddr
                               (cl-find 'nl_thread_run
                                        (cdr nelisp-standalone--applyfn-bf-helpers)
                                        :key #'cadr))))
                   '(let* ((env (sar (ptr-read-u64 box 8) 2)))
                      (seq (ptr-write-u64 268435688 0 0)
                           (nelisp_eval_call_w (ptr-read-u64 box 0) env 0)
                           (nl_frame_stack_retire_env env 0)
                           (ptr-write-u64 box 0 3)
                           (atomic-fetch-add (+ box 16) 4)
                           (syscall-direct 60 0 0 0 0 0 0)))))))

(ert-deftest nelisp-standalone-target-fatal-frame-guard-exits-process ()
  "The fatal frame-capacity guard uses the same process exit boundary."
  (require 'nelisp-cc-frame-ensure-capacity)
  (let ((guard (cl-find 'nelisp_frame_stack_ensure_capacity_bad_needed
                        (cdr nelisp-cc-frame-ensure-capacity--source)
                        :key #'cadr))
        operations)
    ;; Execute the generated guard body with memory/I/O fixtures; a raw
    ;; task-local syscall is deliberately absent and would fail this test.
    (cl-letf (((symbol-function 'alloc-bytes) (lambda (&rest _) 4096))
              ((symbol-function 'nelisp_frame_stack_ensure_capacity_bad_needed_msg)
               (lambda (buf) (push (list 'message buf) operations)))
              ((symbol-function 'nl_os_write_stderr)
               (lambda (buf size) (push (list 'stderr buf size) operations)))
              ((symbol-function 'nl_os_exit_process)
               (lambda (code) (push (list 'exit-process code) operations)))
              ((symbol-function 'seq) (symbol-function 'progn)))
      (should guard)
      (eval (cons 'progn (cdddr guard)) t))
    (should (equal (nreverse operations)
                   '((message 4096) (stderr 4096 42) (exit-process 87))))))

;; Little-endian instruction word I of the arm64 TEXT.
(defun nelisp-standalone-target-test--word (text i)
  (logior (aref text (* 4 i)) (ash (aref text (+ (* 4 i) 1)) 8)
          (ash (aref text (+ (* 4 i) 2)) 16) (ash (aref text (+ (* 4 i) 3)) 24)))

(ert-deftest nelisp-standalone-target-linux-aarch64-start-checks-stack-mmap ()
  "The Linux arm64 start unit branches away when the native-stack mmap fails.
The kernel returns -errno in x0, so the check is `cmp x0, #-4095; b.hs fail'
with the failure block reporting the errno and exiting 88."
  (let* ((nelisp-standalone--target 'linux-aarch64)
         (unit (nelisp-standalone--target-start-unit t))
         (text (cdr (assq 'text (plist-get unit :sections))))
         (w (lambda (i) (nelisp-standalone-target-test--word text i)))
         (svc0 #xd4000001)
         (i 0))
    (should (equal (plist-get unit :name) "start.o"))
    (while (/= (funcall w i) svc0) (setq i (1+ i)))
    ;; mov x11, #-4095 (movz/movk chain) precedes the cmp; find the cmp.
    (let ((cmp #xeb0b001f) (j (1+ i)))
      (while (/= (funcall w j) cmp) (setq j (1+ j)))
      (should (< (- j i) 6))
      (should (= (funcall w (1+ j)) #x54000043))     ; b.lo .+8 (inverted hs)
      (should (= (logand (funcall w (+ j 2)) #xfc000000) #x14000000)) ; b fail
      (let* ((imm26 (logand (funcall w (+ j 2)) #x3ffffff))
             (target-word (+ j 2 imm26)))
        ;; The failure block starts with `sub x9, xzr, x0' (errno = -x0).
        (should (= (funcall w target-word) #xcb0003e9))
        ;; It ends with exit_group(88): svc after mov x8,#94 and mov x0,#88.
        (should (string-search nelisp-standalone--native-stack-mmap-fail-message
                               text))))
    ;; Exactly one exit-88 path plus the normal exit: x0 = 88 is loaded once.
    (should (= 1 (cl-loop for k below (/ (length text) 4)
                          count (= (funcall w k) #xd2800b00))))
    ;; Normal driver return and mmap failure both use exit_group (94).
    (should (= 2 (cl-loop for k below (/ (length text) 4)
                          count (= (funcall w k) #xd2800bc8))))
    (should-not (cl-loop for k below (/ (length text) 4)
                         thereis (= (funcall w k) #xd2800ba8)))))

(ert-deftest nelisp-standalone-target-macos-aarch64-start-checks-stack-mmap ()
  "The macOS arm64 reader start unit branches away when the mmap fails.
Darwin signals failure with the carry flag and returns errno in x0, so the
check is `b.cs fail' straight after the mmap `svc #0x80'."
  (let* ((nelisp-standalone--target 'macos-aarch64)
         (unit (nelisp-standalone--target-start-unit t))
         (text (cdr (assq 'text (plist-get unit :sections))))
         (w (lambda (i) (nelisp-standalone-target-test--word text i)))
         (svc80 #xd4001001)
         (i 0))
    (should (equal (plist-get unit :name) "start.o"))
    (while (/= (funcall w i) svc80) (setq i (1+ i)))
    ;; The mmap svc is directly followed by b.cc .+8 (inverted cs) and a B.
    (should (= (funcall w (1+ i)) #x54000043))
    (should (= (logand (funcall w (+ i 2)) #xfc000000) #x14000000))
    (let* ((imm26 (logand (funcall w (+ i 2)) #x3ffffff))
           (target-word (+ i 2 imm26)))
      ;; The failure block starts with `mov x9, x0' (errno already positive).
      (should (= (funcall w target-word) #xaa0003e9))
      ;; and its exit uses Darwin exit (x16 = 1), so it is reached only by branch.
      (should (> target-word (+ i 20))))
    (should (string-search nelisp-standalone--native-stack-mmap-fail-message
                           text))
    ;; x0 = 88 (movz x0,#88) is loaded exactly once, in the failure block.
    (should (= 1 (cl-loop for k below (/ (length text) 4)
                          count (= (funcall w k) #xd2800b00))))))

(ert-deftest nelisp-standalone-target-windows-reader-uses-wide-file-api ()
  "Windows reader opens files with CreateFileW and UTF-8/UTF-16 conversion."
  (let* ((nelisp-standalone--target 'windows-x86_64)
         (imports (cdr (assoc "KERNEL32.dll"
                              nelisp-standalone--windows-reader-imports)))
         (source-tree (flatten-tree
                       (nelisp-standalone--reader-os-source-forms))))
    (should (member "CreateFileW" imports))
    (should (member "WideCharToMultiByte" imports))
    (should (member "MultiByteToWideChar" imports))
    (should-not (member "CreateFileA" imports))
    (should (memq 'CreateFileW source-tree))
    (should (memq 'WideCharToMultiByte source-tree))
    (should (memq 'MultiByteToWideChar source-tree))
    (should-not (memq 'CreateFileA source-tree))))

(ert-deftest nelisp-standalone-target-windows-reader-ffi-uses-ucrt-imports ()
  "Windows FFI derives its UCRT imports and typed dispatch from one table."
  (let* ((nelisp-standalone--target 'windows-x86_64)
         (imports (cdr (assoc "ucrtbase.dll"
                              (nelisp-standalone--reader-pe-imports))))
         (dispatch (nelisp-standalone--applyfn-windows-extern-arms))
         (printed (prin1-to-string dispatch)))
    (should (nelisp-standalone--reader-ffi-live-p))
    (should (equal imports
                   '("toupper" "tolower" "sqrt" "pow" "sin" "cos"
                     "exp" "log" "log10" "log2" "tan" "asin" "acos" "atan"
                     "atan2" "floor" "ceil" "trunc" "rint"
                     "hypot" "ldexp")))
    (should-not (member "gnutls_global_init" imports))
    ;; The table's sqrt signature must survive into this exact Win64 path;
    ;; generic emitter-only XMM tests do not establish that wiring.
    (should (string-match-p
             "(extern-call-f64 sqrt (:f64 (bits-to-f64 fa1)))"
             printed))
    ;; toupper(EOF) returns a C int through zero-extending EAX.  Pin the
    ;; generated signed repair as well as the end-to-end smoke's result.
    (should (string-match-p
             "(if (> irv 2147483647) (- irv 4294967296) irv)"
             printed))))

(ert-deftest nelisp-standalone-target-reader-ffi-availability-is-target-aware ()
  "Windows PE FFI is unconditional; Linux dynamic FFI remains opt-in."
  (let ((old (getenv "NELISP_READER_DYNAMIC")))
    (unwind-protect
        (progn
          (setenv "NELISP_READER_DYNAMIC" nil)
          (let ((nelisp-standalone--target 'windows-x86_64))
            (should (nelisp-standalone--reader-ffi-live-p)))
          (let ((nelisp-standalone--target 'linux-x86_64))
            (should-not (nelisp-standalone--reader-ffi-live-p)))
          (setenv "NELISP_READER_DYNAMIC" "1")
          (let ((nelisp-standalone--target 'linux-x86_64))
            (should (nelisp-standalone--reader-ffi-live-p)))
          (let ((nelisp-standalone--target 'linux-aarch64))
            (should-not (nelisp-standalone--reader-ffi-live-p))))
      (setenv "NELISP_READER_DYNAMIC" old))))

(ert-deftest nelisp-standalone-target-macos-reader-uses-darwin-syscalls ()
  "macOS reader file/stdin/stdout helpers use Darwin syscall numbers."
  (let ((nelisp-standalone--target 'macos-aarch64))
    (cl-labels ((tree-member-p
                 (needle tree)
                 (cond
                  ((equal needle tree) t)
                  ((consp tree)
                   (or (tree-member-p needle (car tree))
                       (tree-member-p needle (cdr tree)))))))
      (let ((forms (nelisp-standalone--reader-os-source-forms)))
        (should (tree-member-p '(syscall-direct 5 path 0 0 0 0 0) forms))
        (should (tree-member-p '(syscall-direct 5 path 1537 420 0 0 0) forms))
        (should (tree-member-p '(syscall-direct 6 fd 0 0 0 0 0) forms))
        (should (tree-member-p '(syscall-direct 3 fd ptr len 0 0 0) forms))
        (should (tree-member-p '(syscall-direct 4 fd ptr len 0 0 0) forms))
        (should (tree-member-p '(ptr-write-u32 mib 4 49) forms))
        (should (tree-member-p '(syscall-direct 202 mib 3 buf lenp 0 0) forms))
        (should-not (tree-member-p '(syscall-direct 2 path 0 0 0 0 0) forms))
        (should-not (tree-member-p '(syscall-direct 0 fd ptr len 0 0 0) forms))
        (should-not (tree-member-p '(syscall-direct 1 fd ptr len 0 0 0) forms))))))

(ert-deftest nelisp-standalone-target-macos-procargs-env-is-bounded ()
  "Darwin procargs parsing preserves empty argv and installs child envp.

The native fixture is represented by the generated forms: the bounded NUL
walker is the parser used by both argv and environment paths, and the driver
must leave the established envp ABI slot untouched after the Darwin init
function fills it.  This catches the old skip-all-NULs/empty-environment
implementation before a cross-host binary is available."
  :tags '(:expensive-test)
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (skip-unless (equal emacs-version "31.1"))
    (let ((nelisp-standalone--target 'macos-aarch64))
      (cl-labels
          ((tree-member-p
             (needle tree)
             (cond
              ((equal needle tree) t)
              ((consp tree)
               (or (tree-member-p needle (car tree))
                   (tree-member-p needle (cdr tree))))))
           (defun-form
             (name forms)
             (cl-find-if (lambda (form)
                           (and (consp form) (eq (car form) 'defun)
                                (eq (cadr form) name)))
                         forms)))
        (let* ((forms (nelisp-standalone--reader-os-source-forms))
               (nul (defun-form 'nl_darwin_procargs_nul forms))
               (env-walk (defun-form 'nl_darwin_procargs_env_walk forms))
               (argv-end (defun-form 'nl_darwin_procargs_argv_end forms))
               (fill (defun-form 'nl_darwin_procargs_fill forms))
               (env-init (defun-form 'nl_os_environ_init forms))
               (argv-init (defun-form 'nl_os_argv_init forms))
               (driver (nelisp-standalone-target-test--driver-source)))
          (should nul)
          (should env-walk)
          (should argv-end)
          (should fill)
          (should env-init)
          (should argv-init)
          ;; Every byte access in the synthetic-buffer fixture is preceded by
          ;; its length check; both consumers use the same bounded helper.
          ;; b51fe66f4 moved these byte reads to `heap-read-u8'.
          (should (tree-member-p
                   '(while (and (= done 0) (< i limit))
                      (if (= (heap-read-u8 ptr i) 0)
                          (setq done 1)
                        (setq i (+ i 1))))
                   nul))
          (should (tree-member-p
                   '(while (and (< i limit) (= (heap-read-u8 ptr i) 0))
                      (setq i (+ i 1)))
                   (defun-form 'nl_darwin_procargs_skip_padding forms)))
          (should (tree-member-p
                   '(while (and (< i end) (< found 0))
                      (if (= (heap-read-u8 ptr i) 61)
                          (setq found i)
                        (setq i (+ i 1))))
                   (defun-form 'nl_darwin_procargs_env_eq forms)))
          (should (equal (caddr argv-end) '(ptr off limit argc i)))
          (should (equal (caddr fill) '(argc buf off limit i argv)))
          (should (tree-member-p
                   '(nl_darwin_procargs_skip_padding
                     buf (+ path-end 1) limit)
                   argv-init))
          (should (tree-member-p
                   '(nl_alloc_str (+ buf off) (- eqpos off) name_sx)
                   env-walk))
          (should (tree-member-p
                   '(ptr-write-u64 268435600 0 0)
                   env-init))
          (should (tree-member-p
                   '(ptr-write-u64 268435600 0 envp)
                   env-init))
          ;; The old Linux-shaped write would overwrite the envp generated
          ;; above with an offset into the synthetic argv vector.
          (should-not
           (tree-member-p
            '(ptr-write-u64 268435600 0
                            (if (= sp0 0)
                                0
                              (+ sp0 (* (+ argc 2) 8))))
            driver))
          ;; Truncation is an explicit fallback in both startup paths.
          (should (tree-member-p
                   '(or (< rc 0) (< limit 4) (> limit 65536))
                   argv-init))
          (should (tree-member-p '(>= argc (- limit off0)) argv-init))
          (should (tree-member-p '(>= argv-end limit) argv-init))
          (should (tree-member-p '(>= path-end limit) argv-init))
          ;; Execute the generated bounded readers against a synthetic
          ;; KERN_PROCARGS2 byte buffer as a host fixture.  This uses the actual
          ;; generated function bodies (only heap-read-u8 is adapted to a String),
          ;; so padding, an empty middle argv, valid PATH/EMPTY values, a
          ;; malformed entry, and truncation all exercise the same offsets that
          ;; the native target will use.
          (let* ((make-fn
                  (lambda (form)
                    (eval (list 'lambda (nth 2 form) (nth 3 form)))))
                 (nul-fn (funcall make-fn nul))
                 (padding-fn
                  (funcall make-fn
                           (defun-form 'nl_darwin_procargs_skip_padding forms)))
                 (argv-end-fn (funcall make-fn argv-end))
                 (eq-fn (funcall make-fn
                                 (defun-form 'nl_darwin_procargs_env_eq forms)))
                 (fixture
                  (concat "exec" "\0\0\0" "arg0" "\0" "" "\0"
                          "arg2" "\0" "PATH=/x" "\0" "EMPTY=" "\0"
                          "NOEQ" "\0" "\0"))
                 (limit (length fixture)))
            (cl-letf (((symbol-function 'heap-read-u8)
                       (lambda (ptr off) (aref ptr off)))
                      ((symbol-function 'nl_darwin_procargs_nul)
                       nul-fn)
                      ((symbol-function 'nl_darwin_procargs_argv_end)
                       argv-end-fn))
              (let* ((path-end (funcall nul-fn fixture 4 limit))
                     (argv-off (funcall padding-fn fixture (+ path-end 1)
                                        limit))
                     (env-off (funcall argv-end-fn fixture argv-off limit 3 0))
                     (path-eq (funcall eq-fn fixture env-off
                                       (funcall nul-fn fixture env-off limit))))
                (should (= path-end 4))
                (should (= argv-off 7))
                (should (equal (substring fixture argv-off (+ argv-off 4))
                               "arg0"))
                (should (= (aref fixture (+ argv-off 4)) 0))
                ;; The fifth byte is the empty middle argv element; it was
                ;; swallowed by the old skip-all-NULs implementation.
                (should (= (aref fixture (+ argv-off 5)) 0))
                (should (equal (substring fixture (+ argv-off 6)
                                          (+ argv-off 10))
                               "arg2"))
                (should (= env-off 18))
                (should (= path-eq 22))
                (should (= (funcall eq-fn fixture 26 32) 31))
                (should (= (funcall eq-fn fixture 33 37) -1))
                (should (= (funcall nul-fn fixture 0 3) 3))
                (should (= (funcall padding-fn fixture 4 5) 5))
                (should (= (funcall argv-end-fn fixture argv-off 10 3 0)
                           10))))))))))

(ert-deftest nelisp-standalone-target-macos-access-translates-portable-number ()
  "macOS maps every portable syscall number the layer above it passes.

The layer addresses syscalls by the LINUX x86_64 vocabulary number, so each
one has to be translated here or the call silently does nothing useful.
This used to pin the whole `nl_os_syscall_path_int' form, which meant it
asserted the SHAPE of a two-arm `if' rather than the mapping, and adding a
second translation to that function broke it without anything being wrong.
It now names each (portable . darwin) pair it requires, so a new arm
extends the table instead of breaking the test, while a wrong or dropped
number still fails.  Numbers are from the macOS SDK's `sys/syscall.h' and
each was exercised from C against macOS 26.6.2 arm64 on 2026-09-12."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let* ((nelisp-standalone--target 'macos-aarch64)
           (forms (nelisp-standalone--os-syscall-xlat-forms))
           (named (lambda (name)
                    (car (seq-filter
                          (lambda (f)
                            (and (consp f) (eq (car f) 'defun)
                                 (eq (nth 1 f) name)))
                          forms)))))
      ;; access 21, mkdir 83, chmod 90 -> Darwin 33, 136, 15.
      (let ((path-int (funcall named 'nl_os_syscall_path_int)))
        (should path-int)
        (dolist (pair '((21 . 33) (83 . 136) (90 . 15)))
          (should (tree-member-p (list '= 'nr (car pair)) path-int))
          (should (tree-member-p
                   (list 'syscall-direct (cdr pair) 'cpath 'iarg 0 0 0 0)
                   path-int))))
      ;; unlink 87, rmdir 84 -> Darwin 10, 137.
      (let ((path (funcall named 'nl_os_syscall_path)))
        (should path)
        (dolist (pair '((87 . 10) (84 . 137)))
          (should (tree-member-p (list '= 'nr (car pair)) path))
          (should (tree-member-p
                   (list 'syscall-direct (cdr pair) 'cpath 0 0 0 0 0)
                   path))))
      ;; rename 82, symlink 88 -> Darwin 128, 57.
      (let ((path2 (funcall named 'nl_os_syscall_path2)))
        (should path2)
        (dolist (pair '((82 . 128) (88 . 57)))
          (should (tree-member-p (list '= 'nr (car pair)) path2))
          (should (tree-member-p
                   (list 'syscall-direct (cdr pair) 'c1 'c2 0 0 0 0)
                   path2)))))))

(ert-deftest nelisp-standalone-target-macos-stat-uses-darwin-offsets ()
  "macOS rewrites Darwin `struct stat' into the layer's Linux layout.

Both structs are 144 bytes, so nothing about a buffer size catches a
layout mistake here, and Linux's st_size offset 48 is Darwin's
st_mtimespec.tv_sec -- keeping the Linux offsets makes a 365-byte file
report its size as a Unix timestamp.  Pin the reads at the Darwin offsets
(`offsetof', macOS 26.6.2 arm64 SDK) and the writes at the Linux ones."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let* ((nelisp-standalone--target 'macos-aarch64)
           (forms (nelisp-standalone--os-syscall-xlat-forms))
           (xlat (car (seq-filter
                       (lambda (f)
                         (and (consp f) (eq (car f) 'defun)
                              (eq (nth 1 f) 'nl_darwin_stat_to_linux)))
                       forms))))
      (should xlat)
      ;; Darwin reads: size@96, mtime@48, mode@4 (u16), nlink@6 (u16).
      (should (tree-member-p '(heap-read-u64 buf 96) xlat))
      (should (tree-member-p '(heap-read-u64 buf 48) xlat))
      (should (tree-member-p '(heap-read-u16 buf 4) xlat))
      (should (tree-member-p '(heap-read-u16 buf 6) xlat))
      ;; Linux writes: size@48, mtime@88, mode@24 (u32), nlink@16 (u64).
      (should (tree-member-p '(ptr-write-u64 buf 48 size) xlat))
      (should (tree-member-p '(ptr-write-u64 buf 88 mtime) xlat))
      (should (tree-member-p '(ptr-write-u32 buf 24 mode) xlat))
      (should (tree-member-p '(ptr-write-u64 buf 16 nlink) xlat))
      ;; stat64 is 338 and lstat64 is 340, not the other way round.
      (let ((stat-fn (car (seq-filter
                           (lambda (f)
                             (and (consp f) (eq (car f) 'defun)
                                  (eq (nth 1 f) 'nl_os_stat_path)))
                           forms)))
            (lstat-fn (car (seq-filter
                            (lambda (f)
                              (and (consp f) (eq (car f) 'defun)
                                   (eq (nth 1 f) 'nl_os_lstat_path)))
                            forms))))
        (should (tree-member-p '(syscall-direct 338 cpath buf 0 0 0 0) stat-fn))
        (should (tree-member-p '(syscall-direct 340 cpath buf 0 0 0 0)
                               lstat-fn))))))

(ert-deftest nelisp-standalone-target-reader-installs-process-builtin ()
  "The reader exposes the synchronous process substrate primitive."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (should (member "nelisp-process-call-process"
                    nelisp-standalone--reader-builtins))
    (should (member "nelisp-process-start"
                    nelisp-standalone--reader-builtins))
    (should (member "nelisp-process-object-p"
                    nelisp-standalone--reader-builtins))
    (should (member "nelisp-portable-syscall"
                    nelisp-standalone--reader-builtins))
    (should (member "nelisp-process-call-process"
                    nelisp-standalone--applyfn-bf-builtins))
    (should (member "nelisp-process-start"
                    nelisp-standalone--applyfn-bf-builtins))
    (should (member "nelisp-process-async-ready-p"
                    nelisp-standalone--applyfn-bf-builtins))
    (should (tree-member-p
             '((:lit "nelisp-process-call-process")
               :word nl_bi_process_call_process_w args 0)
             (nelisp-standalone--process-dispatch-arms)))
    (should (tree-member-p
             '((:lit "nelisp-process-start")
               :word nl_bi_process_start_process_w args 0)
             (nelisp-standalone--process-dispatch-arms)))
    (should (tree-member-p
             '((:lit "nelisp-portable-syscall")
               :word wf_write_int_w 0 (nl_bi_portable_syscall args))
             nelisp-standalone--applyfn-bf-arms))
    ;; Stale-literal note (2026-06-10): assert the load-bearing SHAPES of
    ;; nl_bi_process_call_process instead of the full defun literal — the
    ;; exact-form assertion went stale when 41ea76d7 added the M11
    ;; env-inherit branch and broke CI for every later commit.
    (should (tree-member-p
             '(setq envp (heap-read-u64 268435600 0))
             (nelisp-standalone--fileio-source)))
    (should (tree-member-p
             '(nl_os_process_execve path argv envp)
             (nelisp-standalone--fileio-source)))
    (should (tree-member-p
             '(wf_write_int_w 0 (nl_bi_process_wait_sync_code pid))
             (nelisp-standalone--fileio-source)))
    (should (tree-member-p
             '(seq (vector-make 6 out)
                  (nl_bi_process_set_int out 0 1886547811)
                  (nl_bi_process_set_int out 1 pid)
                  (nl_bi_process_set_int out 2 outfd)
                  (nl_bi_process_set_int out 3 0)
                  (nl_bi_process_set_int out 4 -1)
                  (nl_bi_process_set_int out 5 infd)
                  0)
             (nelisp-standalone--fileio-source)))
    ;; Doc 215: the object is built by the WORD producer; the rc adapter
    ;; only forwards to it.
    (should (tree-member-p
             '(defun nl_bi_process_make_object (pid outfd infd out)
                (nl_abi_word_to_rc
                 (nl_bi_process_make_object_w pid outfd infd 0) out))
             (nelisp-standalone--fileio-source)))
    ;; Same stale-literal note as call-process above: assert the
    ;; load-bearing shapes, not the full defun (the 41ea76d7 env-inherit
    ;; branch invalidated the old exact literal).
    (should (tree-member-p
             '(setq pipe_rc (nl_os_process_pipe pipev))
             (nelisp-standalone--fileio-source)))
    (should (tree-member-p
             '(nl_os_process_set_nonblock readfd)
             (nelisp-standalone--fileio-source)))
    (should (tree-member-p
             '(nl_bi_process_make_object_w pid readfd stdin_writefd 0)
             (nelisp-standalone--fileio-source)))))

(ert-deftest nelisp-standalone-target-windows-process-lifecycle-is-per-name ()
  "Windows x86-64 exposes its complete async-process lifecycle per name."
  (let* ((nelisp-standalone--target 'windows-x86_64)
         (arms (nelisp-standalone--process-dispatch-arms))
         (arm (lambda (name) (assoc (list :lit name) arms))))
    ;; Doc 215: converted arms are word arms (:word . WORD-FORM).
    ;; The synchronous arm forks, which Windows cannot; it must stay out.
    (should-not (equal (cdr (funcall arm "nelisp-process-call-process"))
                       '(:word nl_bi_process_call_process_w args 0)))
    (should (equal (cdr (funcall arm "nelisp-process-start"))
                   '(:word nl_bi_process_windows_start_w args 0)))
    (should (equal (cdr (funcall arm "nelisp-process-poll"))
                   '(:word nl_bi_process_windows_poll_w args 0)))
    (should (equal (cdr (funcall arm "nelisp-process-status"))
                   '(:word wf_write_int_w 0
                     (nl_bi_process_windows_status_code (wf_arg_ptr args 0)))))
    (should (equal (cdr (funcall arm "nelisp-process-write"))
                   '(:word nl_bi_process_windows_write_w args 0)))
    (should (equal (cdr (funcall arm "nelisp-process-close-stdin"))
                   '(:word nl_bi_process_windows_close_stdin_w args 0)))
    (should (equal (cdr (funcall arm "nelisp-process-delete"))
                   '(:word seq
                     (nl_bi_process_windows_delete_object (wf_arg_ptr args 0))
                     3)))
    (let ((source (nelisp-standalone--fileio-source)))
      (should (memq 'CreatePipe (flatten-tree source)))
      (should (memq 'SetHandleInformation (flatten-tree source)))
      (should (memq 'PeekNamedPipe (flatten-tree source)))
      (should (memq 'TerminateProcess (flatten-tree source)))))
  (let* ((nelisp-standalone--target 'windows-aarch64)
         (arms (nelisp-standalone--process-dispatch-arms))
         (start (assoc '(:lit "nelisp-process-start") arms)))
    (should-not (equal (cdr start) '(:word nl_bi_process_start_process_w args 0)))
    (should-not (equal (cdr start) '(:word nl_bi_process_windows_start_w args 0)))
    ;; Slice 2 remains catchably unsupported on the unfinished aarch64 arm.
    ;; Every unsupported entry in this one dispatch build shares the exact
    ;; same signal form object; compare to START rather than constructing a
    ;; fresh gensym-bearing form that cannot be `equal'.
    (dolist (name '("nelisp-process-write" "nelisp-process-close-stdin"
                    "nelisp-process-delete"))
      (should (eq (cdr (assoc (list :lit name) arms)) (cdr start))))))

(ert-deftest nelisp-standalone-target-reader-process-syscalls-are-targeted ()
  "Process helper syscall numbers stay target-specific."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let ((nelisp-standalone--target 'linux-x86_64))
      (let ((forms (nelisp-standalone--reader-os-source-forms)))
        (should (tree-member-p '(syscall-direct 57 0 0 0 0 0 0) forms))
        (should (tree-member-p '(syscall-direct 59 path argv envp 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 61 pid statusp options 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 33 oldfd newfd 0 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 22 pipev 0 0 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 72 fd 4 2048 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 62 pid sig 0 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 231 127 0 0 0 0 0)
                               forms))))
    (let ((nelisp-standalone--target 'macos-aarch64))
      (let ((forms (nelisp-standalone--reader-os-source-forms)))
        ;; Darwin fork/pipe return values are carried in x1 by the raw
        ;; syscall shim; the helpers store that secondary result before the
        ;; driver interprets it.
        (should (tree-member-p
                 '(syscall-direct-store-x1 2 0 0 0 0 0 0 childp 0)
                 forms))
        (should (tree-member-p '(syscall-direct 59 path argv envp 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 7 pid statusp options 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 90 oldfd newfd 0 0 0 0)
                               forms))
        (should (tree-member-p
                 '(syscall-direct-store-x1 42 0 0 0 0 0 0 x1buf 0)
                 forms))
        (should (tree-member-p '(ptr-write-u32 pipev 0 rc) forms))
        (should (tree-member-p '(syscall-direct 92 fd 4 4 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 37 pid sig 0 0 0 0)
                               forms))
        (should (tree-member-p '(syscall-direct 1 127 0 0 0 0 0)
                               forms))))
    (let ((nelisp-standalone--target 'windows-x86_64))
      (let ((forms (nelisp-standalone--reader-os-source-forms)))
        (should (tree-member-p '(defun nl_os_process_fork nil -1) forms))
        (should (tree-member-p '(defun nl_os_process_wait4
                                  (pid statusp options) -1)
                               forms))
        (should (tree-member-p '(defun nl_os_process_pipe (pipev) -1)
                               forms))))))

(ert-deftest nelisp-standalone-target-reader-detects-shifted-argv ()
  "The reader driver can detect and normalize macOS LC_MAIN argv+1."
  :tags '(:expensive-test)
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (skip-unless (equal emacs-version "31.1"))
    (let ((nelisp-standalone--target 'macos-aarch64))
      (cl-labels ((tree-member-p
                    (needle tree)
                    (cond
                     ((equal needle tree) t)
                     ((consp tree)
                      (or (tree-member-p needle (car tree))
                          (tree-member-p needle (cdr tree)))))))
        (let ((forms (nelisp-standalone-target-test--driver-source)))
          (should (tree-member-p
                   '(defun nl_cli_argv_shifted_p (argc slot0 slot1)
                      (if (> argc 1)
                          (if (= slot1 0)
                              1
                            (nl_cli_command_p slot0))
                        0))
                   forms))
          (should (tree-member-p
                   '(ptr-write-u64 sp0 16 slot0)
                   forms))
          (should (tree-member-p
                   '(ptr-write-u64 sp0 24 slot1)
                   forms))
          (should (tree-member-p
                   '(ptr-write-u64 sp0 32 slot2)
                   forms)))))))

(ert-deftest nelisp-standalone-target-reader-repl-prelude-avoids-stack-literal ()
  "REPL prelude is copied through the arena buffer, not a huge stack literal."
  (let* ((forms (nelisp-standalone--reader-repl-prelude-forms
                 'fbuf 'src 'cursor 'result 'pool 'out 'ctx 'builtin_sym))
         (flat (flatten-tree forms))
         (copy-def (nelisp-standalone--copy-lit-u64-defun 'probe "abcdefghi"))
         (copy-flat (flatten-tree copy-def))
         (chunk-defs (nelisp-standalone--copy-lit-u64-defuns
                      'big-probe "abcdefghijklmnopqr" 8))
         (chunk-flat (flatten-tree chunk-defs)))
    (should (memq 'nl_repl_prelude_source flat))
    (should (memq 'nl_alloc_str flat))
    (should-not (memq 'sexp-write-str-lit flat))
    (should (memq 'ptr-write-u64 copy-flat))
    (should (memq 'ptr-write-u8 copy-flat))
    ;; A long literal is no longer split into per-chunk defuns: it becomes a
    ;; rodata blob copied by a word loop plus a byte tail (16 bytes by u64,
    ;; the remaining 2 by u8), so no stack literal is materialised.
    (should (memq 'big-probe chunk-flat))
    (should (equal (car chunk-defs)
                   '(data-blob big-probe_literal_data "abcdefghijklmnopqr"
                               rodata)))
    (should (memq 'big-probe_literal_data chunk-flat))
    (should (memq 'data-addr chunk-flat))
    (should (memq 'ptr-write-u64 chunk-flat))
    (should (memq 'ptr-write-u8 chunk-flat))
    (let ((printed (prin1-to-string chunk-defs)))
      (should (string-match-p (regexp-quote "(< literal-offset 16)") printed))
      (should (string-match-p (regexp-quote "(< literal-offset 18)") printed)))))

(ert-deftest nelisp-standalone-target-reader-load-uses-direct-source-printer ()
  "`--load' evaluates raw file source and prints the resulting value."
  :tags '(:expensive-test)
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (skip-unless (equal emacs-version "31.1"))
    (cl-labels ((tree-member-p
                  (needle tree)
                  (cond
                   ((equal needle tree) t)
                   ((consp tree)
                    (or (tree-member-p needle (car tree))
                        (tree-member-p needle (cdr tree)))))))
      (let ((forms (nelisp-standalone-target-test--driver-source)))
        (should (tree-member-p
                 '(nl_alloc_str fbuf n src)
                 forms))
        (should (tree-member-p
                 '(nl_cli_write_value fbuf out)
                 forms))
        (should (tree-member-p
                 ;; b51fe66f4 (Doc 216 S1 heap accessors) renamed the reads.
                 '(defun nl_cli_value_to_buf (fbuf off out)
                    (let* ((tag (heap-sexp-tag-word out)))
                      (cond
                       ((= tag 0) (nl_cli_put_nil fbuf off))
                       ((= tag 1) (nl_cli_put_byte fbuf off 116))
                       ((= tag 2) (nl_cli_put_dec fbuf off (heap-sexp-payload out)))
                       ((or (= tag 4) (= tag 16))
                        (nl_cli_put_string_value fbuf off out 0))
                       ((= tag 5) (nl_cli_put_string_value fbuf off out 1))
                       ((= tag 6) (nl_cli_put_string_value fbuf off out 1))
                       ((= tag 14) (nl_cli_put_unibyte_string_value fbuf off out))
                       ((= tag 15) (nl_cli_put_unibyte_string_value fbuf off out))
                       ((= tag 7) (nl_cli_put_list_tail fbuf
                                                        (nl_cli_put_byte fbuf off 40)
                                                        out 1))
                       ((= tag 8) (nl_cli_put_vector_loop fbuf
                                                          (nl_cli_put_byte fbuf off 91)
                                                          out 0 (vector-len out)))
                       (t (nl_cli_put_object fbuf off)))))
                 forms))
        (should-not (tree-member-p
                     '(nl_cli_wrap_source_at fbuf (+ off n) src)
                     forms))))))

(ert-deftest nelisp-standalone-target-unwind-cleanup-errors-propagate ()
  "The generated cleanup uses words and restores only a surviving exit."
  (let* ((source (cdr nelisp-cc-sf-unwind-protect--source))
         (cleanup (assq 'nl_sf_uw_cleanup_w (mapcar #'cdr source)))
         (pending (assq 'nl_sf_uw_cleanup_pending_w (mapcar #'cdr source))))
    (cl-labels ((has-form (needle tree)
                  (or (equal needle tree)
                      (and (consp tree)
                           (or (has-form needle (car tree))
                               (has-form needle (cdr tree)))))))
      (should (has-form '(setq w (nelisp_eval_call_w form env 0)) cleanup))
      (should (has-form '(ptr-write-u64 cursor 0 cleanup) cleanup))
      (should-not (has-form 'alloc-bytes cleanup))
      (should (has-form '(saved (nl_exit_save env)) pending))
      (should (has-form '(if (= (nl_sf_uw_cleanup_w cleanup env cursor 1) 0) 0
                             (seq (nl_exit_restore saved)
                                  (ptr-write-u64 268435472 0 flag)))
                        pending)))))

(ert-deftest nelisp-standalone-target-reader-boundary-reclaim-is-conservative ()
  "Doc 140 Stage 5 reclaims only safe immediate non-mutating boundaries."
  :tags '(:expensive-test)
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (skip-unless (equal emacs-version "31.1"))
    (cl-labels ((tree-member-p
                  (needle tree)
                  (cond
                   ((equal needle tree) t)
                   ((consp tree)
                    (or (tree-member-p needle (car tree))
                        (tree-member-p needle (cdr tree)))))))
      (let ((forms (nelisp-standalone-target-test--driver-source))
            (boundary nelisp-standalone--reader-boundary-source)
            (eval-source nelisp-standalone--reader-eval-source-source))
        (should (tree-member-p
                 ;; b51fe66f4 (Doc 216 S1 heap accessors) renamed the reads.
                 '(defun nl_boundary_immediate_result_p (out)
                    (if (<= (heap-read-u64 out 0) 3) 1 0))
                 boundary))
        (should (tree-member-p
                 '(if (= (heap-read-u64 268436216 0) 1)
                      (if (= (nl_boundary_immediate_result_p out) 1)
                          (if (= (heap-read-u64 268435544 0) epoch0)
                              (if (= (heap-read-u64 268435472 0) 0)
                                  (if (= (heap-read-u64 268435464 0) 0)
                                      (nl_boundary_reclaim mark_chunk mark_cursor)
                                    0)
                                0)
                            0)
                        0)
                    0)
                 boundary))
        (should (tree-member-p
                 '(ptr-write-u64 268436216 0 0)
                 forms))
        (should (tree-member-p
                 '(ptr-write-u64 268436216 0 1)
                 forms))
        (should (tree-member-p
                 '(ptr-write-u64 268435552 0 0)
                 boundary))
        (should (tree-member-p
                 '(ptr-write-u64 268436168 0 mark_chunk)
                 boundary))
        (should (tree-member-p
                 '(nl_boundary_maybe_reclaim mark_chunk mark_cursor epoch0 out)
                 eval-source))))))

(ert-deftest nelisp-standalone-target-reader-repl-suffix-uses-runtime-base ()
  "REPL runtime wrapper must read the quit slot via the live RUNTIME arena base
on EVERY target (Doc 140 Stage 8), never a baked fixed arena-base immediate.
The runtime-PARSED suffix cannot use `data-addr', and the pre-Stage-8
windows/macos fixed bases (e.g. #x70000000 + 8) point at unmapped VA after the
rebase -> SIGSEGV in the REPL print path's quit-flag check."
  (dolist (target '(macos-aarch64 windows-x86_64 linux-x86_64))
    (let* ((nelisp-standalone--target target)
           (suffix (nelisp-standalone--reader-repl-eval-suffix)))
      ;; Reads the quit flag via the live runtime base.
      (should (string-match-p
               (regexp-quote "(ptr-read-u64 (+ (car (nelisp--arena-stats)) 8) 0)")
               suffix))
      ;; Embeds NO fixed arena-base metadata immediate for any target.
      (should-not (string-match-p
                   (number-to-string
                    (nelisp-standalone--target-arena-metadata-address 8))
                   suffix)))))

(ert-deftest nelisp-standalone-target-windows-arena-init-uses-null-virtualalloc ()
  "Windows chunk-0 init uses VirtualAlloc(NULL, ...) and stores `nl_arena_base'."
  (let ((nelisp-standalone--target 'windows-x86_64))
    (cl-labels ((tree-member-p
                 (needle tree)
                 (cond
                  ((equal needle tree) t)
                  ((consp tree)
                   (or (tree-member-p needle (car tree))
                       (tree-member-p needle (cdr tree)))))))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p
                 '(nl_os_reserve_chunk #x4000000)
                 arena))
        (should (tree-member-p
                 '(extern-call VirtualAlloc 0 size 8192 4)
                 arena))
        (should (tree-member-p
                 '(extern-call VirtualAlloc base 4096 4096 4)
                 arena))
        (should (tree-member-p
                 '(ptr-write-u64 (data-addr nl_arena_base) 0 base)
                 arena))
        (should (tree-member-p
                 '(ptr-write-u64 (+ base 704) 0 (+ base 768))
                 arena))
        (should-not (tree-member-p
                     '(extern-call VirtualAlloc #x70000000 #x4000000 12288 4)
                     arena))))))

(ert-deftest nelisp-standalone-target-windows-arena-reserves-64m ()
  "Windows chunk-0 keeps a bounded 64 MiB reservation without committing it up front."
  (let ((nelisp-standalone--target 'windows-x86_64)
        (nelisp-standalone--windows-arena-base #x70000000))
    (cl-labels ((tree-member-p
                 (needle tree)
                 (cond
                  ((equal needle tree) t)
                  ((consp tree)
                   (or (tree-member-p needle (car tree))
                       (tree-member-p needle (cdr tree)))))))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p
                 '(nl_os_reserve_chunk #x4000000)
                 arena))
        (should (tree-member-p
                 '(extern-call VirtualAlloc 0 size 8192 4)
                 arena))
        (should-not (tree-member-p
                     '(extern-call VirtualAlloc 268435456 #x10000000 12288 4)
                     arena))
        (should-not (tree-member-p
                     '(extern-call VirtualAlloc 0 #x40000000 12288 4)
                     arena))))))

(ert-deftest nelisp-standalone-target-windows-stage8-rewrites-arena-slots ()
  "Windows Stage 8 rewrites rebased arena metadata to `nl_arena_base' loads."
  (let ((nelisp-standalone--target 'windows-x86_64)
        (nelisp-standalone--windows-arena-base #x70000000))
    (should (equal
             (nelisp-standalone--chunk-arena-rewrite
              (nelisp-standalone--rebase-arena-source
               '(seq (ptr-write-u64 268435472 0 1)
                     (atomic-fetch-add 268435544 1)
                     (ptr-write-u64 4096 0 268435456))))
             '(seq
               (ptr-write-u64
                (+ (heap-read-u64 (data-addr nl_arena_base) 0) 16) 0 1)
               (atomic-fetch-add
                (+ (heap-read-u64 (data-addr nl_arena_base) 0) 88) 1)
               (ptr-write-u64
                4096 0 (+ (heap-read-u64 (data-addr nl_arena_base) 0) 0)))))))

(ert-deftest nelisp-standalone-target-linux-arena-uses-anonymous-mmap ()
  "Doc 140 Stage 8: linux reserves chunk 0 with mmap(NULL) — no fixed base.
The kernel-chosen base is stored in the driver-owned `nl_arena_base' bss slot
and reached at run time through it; there is no MAP_FIXED / MAP_FIXED_NOREPLACE
reservation at 0x10000000 left in the normal runtime path."
  (let ((nelisp-standalone--target 'linux-x86_64))
    (cl-labels ((tree-member-p
                 (needle tree)
                 (cond
                  ((equal needle tree) t)
                  ((consp tree)
                   (or (tree-member-p needle (car tree))
                       (tree-member-p needle (cdr tree)))))))
      (let ((arena (nelisp-standalone--target-arena-source)))
        ;; chunk 0 is reserved through `nl_os_alloc_first' (c552d6bbb, Doc
        ;; 241 cold image): a MAP_FIXED_NOREPLACE attempt at the cold base
        ;; that falls back to the anonymous chunk allocator.
        (should (tree-member-p '(nl_os_alloc_first 35184372088832 #x10000000)
                               arena))
        (should (tree-member-p
                 '(defun nl_os_alloc_first (addr size)
                    (let ((q (nl_os_alloc_fixed addr size)))
                      (if (= q 0) (nl_os_alloc_chunk size) q)))
                 arena))
        (should (tree-member-p
                 '(syscall-direct 9 addr size 3 #x100022 -1 0) arena))
        ;; its kernel-chosen base is stored in the driver-owned bss slot.
        (should (tree-member-p
                 '(ptr-write-u64 (data-addr nl_arena_base) 0 base) arena))
        ;; `nl_os_alloc_chunk' uses MAP_PRIVATE|MAP_ANONYMOUS mmap at NULL.
        (should (tree-member-p '(syscall-direct 9 0 size 3 34 -1 0) arena))
        ;; the OOM path still exits cleanly.
        (should (tree-member-p '(syscall-direct 231 88 0 0 0 0 0) arena))
        ;; The old fixed 0x10000000 reservation is still gone, and no
        ;; clobbering MAP_FIXED (0x32) mapping is ever issued.
        (should-not (tree-member-p
                     '(syscall-direct 9 #x10000000 #x10000000 3 #x100022 -1 0)
                     arena))
        (should-not (tree-member-p
                     '(syscall-direct 9 addr size 3 #x32 -1 0) arena))))))

(ert-deftest nelisp-standalone-target-linux-arena-size-stays-pressure-visible ()
  "Linux must not hide arena pressure by growing the fixed virtual reservation.
Doc 140 Stage 7: the fixed first chunk is 256 MiB (=#x10000000=), not the
historical 8 GiB — pressure beyond it is handled by chunk growth."
  (should (= (nelisp-standalone--target-arena-size 'linux-x86_64)
             #x10000000)))

(ert-deftest nelisp-standalone-target-arena-size-slot-is-initialized ()
  "All native standalone targets expose reservation size through arena metadata."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    ;; Doc 140 Stage 8: linux seeds the reservation-size slot relative to the
    ;; runtime mmap base (`(+ base 216)') rather than a fixed immediate.
    (let ((nelisp-standalone--target 'linux-x86_64))
      (should (tree-member-p
               '(ptr-write-u64 (+ base 216) 0 #x10000000)
               (nelisp-standalone--target-arena-source))))
    (let ((nelisp-standalone--target 'windows-x86_64)
          (nelisp-standalone--windows-arena-base #x70000000))
      (should (tree-member-p
               '(ptr-write-u64 (+ base 216) 0 #x4000000)
               (nelisp-standalone--target-arena-source))))
    (let ((nelisp-standalone--target 'macos-aarch64))
      (should (tree-member-p
               '(ptr-write-u64 (+ base 216) 0 #x20000000)
               (nelisp-standalone--target-arena-source))))))

(ert-deftest nelisp-standalone-target-arena-registers-first-chunk ()
  "Registers chunk 0's descriptor + control slots at init.
Doc 140 Stage 8 (linux): the writes are relative to the runtime mmap base
(`(+ base OFF)') instead of a fixed immediate — chunk 0 is no longer pinned at
0x10000000.  windows/macos now follow the same runtime-base scheme through the
shared `nl_arena_base' slot."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let ((nelisp-standalone--target 'linux-x86_64))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p '(ptr-write-u64 base 0 #x400) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 704) 0 (+ base 768)) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 712) 0 (+ base 768)) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 720) 0 1) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 728) 0 #x10000000) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 768) 0 base) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 776) 0 #x10000000) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 792) 0 (+ base #x400)) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 816) 0 0) arena))))
    (let ((nelisp-standalone--target 'windows-x86_64)
          (nelisp-standalone--windows-arena-base #x70000000))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p '(ptr-write-u64 (+ base 704) 0 (+ base 768)) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 720) 0 1) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 728) 0 #x4000000) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 792) 0 (+ base #x400)) arena))))
    (let ((nelisp-standalone--target 'macos-aarch64))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p '(ptr-write-u64 (+ base 704) 0 (+ base 768)) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 720) 0 1) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 728) 0 #x20000000) arena))
        (should (tree-member-p '(ptr-write-u64 (+ base 792) 0 (+ base #x400)) arena))))))

(ert-deftest nelisp-standalone-target-stage8-arena-base-slot-unit ()
  "Doc 140 Stage 8: chunked native targets export driver-owned bss globals.
Windows uses the target-correct `.obj' unit name; linux/macOS keep `.o'."
  (dolist (case '((linux-x86_64 "arena-base.o")
                  (windows-x86_64 "arena-base.obj")
                  (macos-aarch64 "arena-base.o")))
    (pcase-let ((`(,target ,name) case))
      (let* ((nelisp-standalone--target target)
             (u (nelisp-standalone--arena-base-slot-unit))
             (syms (plist-get u :symbols))
             (by-name (mapcar (lambda (sym)
                                (cons (plist-get sym :name) sym))
                              syms)))
        (should (equal name (plist-get u :name)))
        ;; Doc 152 Stage 3 enlarged the root-stack region 1 MiB -> 4 MiB
        ;; (32768 -> 131072 slots) so rooting's root-depth 3N+6 per non-tail
        ;; recursion stays clear of rec_max; every symbol after the region
        ;; shifts with it, so these are written as (+ OFFSET 4194304).
        (dolist (expected (list (cons "nl_arena_base" 0)
                                (cons "nl_rootstack_top" 8)
                                (cons "nl_rootstack_region" 16)
                                (cons "nl_gc_diag" (+ 16 4194304))
                                (cons "nl_gc_loop_ctx" (+ 80 4194304))
                                (cons "nl_fa_tbl_base" (+ 57488 4194304))
                                (cons "nl_thread_parallel_ctx" (+ 57888 4194304))
                                (cons "nl_alloc_diag" (+ 57952 4194304))
                                (cons "nl_gc_reclaim_scratch" (+ 58008 4194304))
                                (cons "nl_thread_registry" (+ 58048 4194304))
                                (cons "nl_freelist_large_bins"
                                      (- (nelisp-standalone--driver-bss-base-size) 2808))
                                (cons "nl_freelist_large_mask"
                                      (+ 57616 4194304 96 176 64 56 40 1040
                                         (if (eq target 'windows-x86_64) 8 0)
                                         64 192))
                                (cons "nl_freelist_small_mask"
                                      (+ 57616 4194304 96 176 64 56 40 1040
                                         (if (eq target 'windows-x86_64) 8 0)
                                         64 192 64 40))
                                (cons "nl_gc_conserv_state"
                                      (+ 57616 4194304 96 176 64 56 40 1040
                                         (if (eq target 'windows-x86_64) 8 0)
                                         64 192 64 40 8))
                                (cons "nl_root_pin_control"
                                      (nelisp-standalone--driver-bss-base-size))
                                (cons "nl_root_pin_region"
                                      (nelisp-standalone--root-pin-region-offset))))
          (let ((sym (cdr (assoc (car expected) by-name))))
            (should sym)
            (should (equal (cdr expected) (plist-get sym :value)))
            (should (eq 'bss (plist-get sym :section)))))
        (let ((tls-sym (cdr (assoc "nl_tls_registry" by-name))))
          (if (eq target 'windows-x86_64)
              (progn
                (should tls-sym)
                (should (equal (+ 57616 4194304 96 176 64 56 40 1040)
                               (plist-get tls-sym :value))))
            (should-not tls-sym)))
        ;; Doc 170 Stage 2: +96 bytes for the `nl_alloc_check' checked-
        ;; allocator control block appended after `nl_fvcache_*'.  Doc 180
        ;; Phase 2 item 3 (2026-08-23): +176 more bytes for `nl_bt_snapshot'
        ;; (the bounded backtrace capture buffer) appended after that.  Doc 199
        ;; Tier 3a/Tier 3b append 64 bytes of bounded section + park state. Tier 3b
        ;; appends the 1040-byte registry (16-byte header + 64*16 entries),
        ;; then the 64-byte large-free-list head array after the 192-byte
        ;; aref cache table, then 40 bytes for the collector-only start index
        ;; and an 8-byte small-bucket occupancy mask, followed by the external
        ;; conservative collector's 64-byte work queue/cache record.  The
        ;; pin control and aligned 16K-slot root region follow this legacy BSS.
        ;; 20b1ee832 appends the 256-byte `nl_strings_state' symbol after the
        ;; legacy driver BSS (`nelisp-standalone--strings-extend-bss').
        (let ((strings (cdr (assoc "nl_strings_state" by-name)))
              ;; The 16-byte `nl_gc_extent_state' was appended at the end of
              ;; the older storage, before the strings symbol.
              (extent (cdr (assoc "nl_gc_extent_state" by-name)))
              (legacy (logand (+ (nelisp-standalone--driver-bss-size) 16 7) -8)))
          (should extent)
          (should (equal (nelisp-standalone--driver-bss-size)
                         (plist-get extent :value)))
          (should (eq 'bss (plist-get extent :section)))
          (dolist (sym syms)
            (when (and (eq (plist-get sym :section) 'bss)
                       (not (member (plist-get sym :name)
                                    '("nl_strings_state" "nl_gc_extent_state"))))
              (should (< (plist-get sym :value) (plist-get extent :value)))))
          (should strings)
          (should (equal legacy (plist-get strings :value)))
          (should (eq 'bss (plist-get strings :section)))
          (should (equal (+ legacy 320)
                         (cdr (assq 'bss (plist-get u :sections))))))))))

(ert-deftest nelisp-standalone-target-stage8-build-appends-arena-base-slot-unit ()
  "Doc 140 Stage 8: the eval build links the word-ABI reader unit list, which
carries the `nl_arena_base' slot unit on every dynamic-arena-base target.
`nelisp-standalone-build' must request that list with EVAL-P and link it."
  (dolist (target '(linux-x86_64 windows-x86_64 macos-aarch64))
    (let ((nelisp-standalone--target target)
          eval-p captured)
      (cl-letf (((symbol-function 'nelisp-standalone--reader-units)
                 (lambda (&optional e)
                   (setq eval-p e)
                   (list (nelisp-link-unit-make "probe.o" nil nil nil)
                         (nelisp-link-unit-make
                          (nelisp-standalone--target-object-name "arena-base.o")
                          (list (cons 'bss 8)) nil nil))))
                ((symbol-function 'nelisp-standalone--output-path)
                 (lambda (&optional _reader-p) "/tmp/nelisp-target-test"))
                ((symbol-function 'nelisp-link-units)
                 (lambda (_out units &rest _)
                   (setq captured units)))
                ((symbol-function 'nelisp-link-units-pe32)
                 (lambda (_out units _entry _imports &optional _opts)
                   (setq captured units)))
                ((symbol-function 'nelisp-link-units-macho-exec)
                 (lambda (_out units _entry _arch)
                   (setq captured units)))
                ((symbol-function 'set-file-modes)
                 (lambda (&rest _) nil))
                ((symbol-function 'nelisp-standalone--codesign-macos-adhoc)
                 (lambda (&rest _) nil))
                ((symbol-function 'message)
                 (lambda (&rest _) nil)))
        (nelisp-standalone-build)
        (should eval-p)
        (should captured)
        (should (cl-find (nelisp-standalone--target-object-name "arena-base.o")
                         captured
                         :key (lambda (u) (plist-get u :name))
                         :test #'equal))))))

(ert-deftest nelisp-standalone-target-stage8-chunk-arena-rewrite-cross-platform ()
  "Doc 140 Stage 8: chunk-arena rewrite fires for linux, windows, and macOS.
It leaves the base-establishing `nl_arena_init' untouched while rewriting
rebased fixed metadata immediates to `nl_arena_base' loads + offsets."
  ;; linux: free-list-head (arena-base + 96) -> runtime base load + 96.
  (let ((nelisp-standalone--target 'linux-x86_64))
    (should (equal
             (nelisp-standalone--chunk-arena-rewrite
              '(defun f () (ptr-read-u64 268435552 0)))
             '(defun f ()
                (ptr-read-u64
                 (+ (heap-read-u64 (data-addr nl_arena_base) 0) 96) 0))))
    (should (equal
             (nelisp-standalone--chunk-arena-rewrite
              '(defun nl_arena_init () (nl_os_alloc_chunk 268435456)))
             '(defun nl_arena_init () (nl_os_alloc_chunk 268435456)))))
  ;; windows/macOS: rebase first, then rewrite the target-relative immediates.
  (dolist (case '((windows-x86_64 #x70000000)
                  (macos-aarch64 #x800000000)))
    (pcase-let ((`(,target ,base) case))
      (let ((nelisp-standalone--target target))
        (should (equal
                 (nelisp-standalone--chunk-arena-rewrite
                  (nelisp-standalone--rebase-arena-source
                   '(defun f ()
                      (seq (ptr-read-u64 268435552 0)
                           (ptr-read-u64 268435456 0)))))
                 '(defun f ()
                    (seq
                     (ptr-read-u64
                      (+ (heap-read-u64 (data-addr nl_arena_base) 0) 96) 0)
                     (ptr-read-u64
                      (+ (heap-read-u64 (data-addr nl_arena_base) 0) 0) 0)))))
        (should (equal
                 (nelisp-standalone--rebase-arena-source
                  '(defun f () (ptr-read-u64 268435552 0)))
                 `(defun f () (ptr-read-u64 ,(+ base 96) 0))))))))

(ert-deftest nelisp-standalone-target-stage6-generation-split ()
  "Doc 140 Stage 6: chunk 0 (boot generation) is tagged persistent and the
top-level boundary reclaimer skips persistent chunks — only temporary per-form
scratch chunks have their cursor reset."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    ;; the reclaimer gates the reset on the persistent flag bit.
    (should (tree-member-p '(logand flags 2)
                           nelisp-standalone--reader-boundary-source))
    ;; chunk-0 init writes desc.flags = (logior 1 persistent) = 3 on every
    ;; dynamic-base chunk-0 init path.
    (let ((dyn (nelisp-standalone--arena-init-metadata-forms-dynamic 'base 256)))
      (should (tree-member-p
               (list 'ptr-write-u64
                     (list '+ 'base (+ nelisp-standalone--arena-chunk0-desc-offset
                                       nelisp-standalone--arena-chunk-desc-flags-offset))
                     0 3)
               dyn)))
    (should (= 3 (logior 1 nelisp-standalone--arena-chunk-flag-persistent)))))

(ert-deftest nelisp-standalone-target-gc-conserv-scan-is-untyped ()
  "Conservative graph traversal cannot interpret a candidate as a Sexp.
Typed unibyte string handling remains part of the separate precise marker."
  (let* ((forms (cdr nelisp-standalone--gc-source))
         (conservative
          (cl-remove-if-not
           (lambda (form)
             (string-prefix-p "nl_gc_conserv_" (symbol-name (cadr form))))
           forms))
         (flat (flatten-tree conservative))
         ;; Since c94267651 the typed slot tags (including the unibyte string
         ;; tags 14/15) are handled in `nl_gc_mark_legacy_slot', reached from
         ;; the precise `nl_gc_mark_slot'.
         (precise (list (cl-find 'nl_gc_mark_slot forms :key #'cadr)
                        (cl-find 'nl_gc_mark_legacy_slot forms :key #'cadr))))
    (should (cl-every #'identity precise))
    (should conservative)
    (should-not (memq 'nl_gc_mark_slot flat))
    (should-not (memq 'sexp-tag flat))
    (should (memq 'nl_gc_conserv_resolve flat))
    (should (memq 'nl_gc_conserv_drain flat))
    (should (member 14 (flatten-tree precise)))
    (should (member 15 (flatten-tree precise)))))

(ert-deftest nelisp-standalone-target-gc-walks-chunk-descriptors ()
  "GC membership uses the current-chunk fast path and chunk-list fallback."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let ((flat (flatten-tree nelisp-standalone--gc-source)))
      (should (memq 'nl_gc_chunk_contains_any flat))
      (should (memq 'nl_gc_sweep_merge_chunks flat))
      (should (member 268436160 flat))
      ;; `nl_gc_in_arena' probes the current chunk before walking the list.
      ;; This superseded the old recursive helper-only implementation.
      (should (tree-member-p '(heap-read-u64 268436168 0)
                             nelisp-standalone--gc-source))
      (should (tree-member-p '(setq chunk (heap-read-u64 (+ chunk 48) 0))
                             nelisp-standalone--gc-source))
      ;; Doc 152 Stage 5 made tag-9 reader char tables reachable by mid-form
      ;; collection.  Pin the complete owned-edge walk: two inline Sexps,
      ;; 40-byte entry rows, the parent box, 32-byte extra slots, and the
      ;; analogous raw data buffer owned by tag-10 bool vectors.
      ;; Since c94267651 (compact vectorlike backing) char tables are
      ;; vectorlikes: the two inline Sexps are marked as words, entry rows
      ;; are 48 bytes, and the parent is marked as a vectorlike.
      (should (tree-member-p
               '(defun nl_gc_mark_char_table_box (box)
                  (nl_gc_mark_vectorlike box))
               nelisp-standalone--gc-source))
      (should (tree-member-p '(nl_gc_mark_word (heap-read-u64 box 8))
                             nelisp-standalone--gc-source))
      (should (tree-member-p '(nl_gc_mark_word (heap-read-u64 box 16))
                             nelisp-standalone--gc-source))
      (should (tree-member-p
               '(nl_gc_mark_char_table_slots entries 0 entries_len 48 8)
               nelisp-standalone--gc-source))
      (should (tree-member-p
               '(if (= parent 0) 0 (nl_gc_mark_vectorlike parent))
               nelisp-standalone--gc-source))
      (should (tree-member-p
               '(nl_gc_mark_char_table_slots extra 0 extra_len 32 0)
               nelisp-standalone--gc-source))
      (should (tree-member-p
               '(nl_gc_mark_bool_vector_box (heap-read-u64 sp 8))
               nelisp-standalone--gc-source))
      (should-not
       (tree-member-p
        '(defun nl_gc_sweep
             nil
           (let ((hdr (heap-read-u64 268435568 0))
                 (end (+ 268435456 (heap-read-u64 268435456 0))))
             (while (and (> hdr 0) (< hdr end))
               (setq hdr (nl_gc_sweep_step hdr end)))
             0))
        nelisp-standalone--gc-source)))))

(ert-deftest nelisp-standalone-target-gc-slot-walks-are-bounded-by-the-block ()
  "Sexp-slot walkers clamp LEN to what the buffer's own block can hold.

Measured 2026-08-29: an uninitialised reader parse-pool slot presented as
tag 9, so `nl_gc_mark_char_table_box' read `entries_len' out of a block
that was not a char-table box and got back 0x7fffacd2d6f0 -- a pointer.
`nl_gc_mark_char_table_slots' believed it and walked 31,478,841 slots,
1.26 GB, past the end of the arena, dying in `nl_gc_mark_slot' on an
address 0x18 beyond the last mapped byte.  The allocator block header is
the authority on how many elements a buffer holds, and a live Vec never
has len > cap, so clamping to it cannot truncate a real object."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    ;; The shared capacity helper: payload bytes / STRIDE, refusing a block
    ;; whose claimed end is not itself in the arena.
    ;; Since 58ff1015a the division is strength-reduced to shifts for the
    ;; two hot strides (8 and 32); the generic stride keeps the division.
    (should (tree-member-p
             '(defun nl_gc_block_elem_cap (ptr stride)
                (let ((bt (nl_hdr_bt (- ptr 8))))
                  (if (< bt 16) 0
                    (if (= (nl_gc_in_arena (+ ptr (- bt 9))) 0) 0
                      (if (= stride 8) (sar (- bt 8) 3)
                        (if (= stride 32) (sar (- bt 8) 5)
                          (/ (- bt 8) stride)))))))
             nelisp-standalone--gc-source))
    ;; Both slot walkers take the clamp.
    (should (tree-member-p '(cap (nl_gc_block_elem_cap base stride))
                           nelisp-standalone--gc-source))
    (should (tree-member-p '(cap (nl_gc_block_elem_cap data_ptr 8))
                           nelisp-standalone--gc-source))
    (should (tree-member-p '(n (if (< len cap) len cap))
                           nelisp-standalone--gc-source))
    ;; A char-table box is only read at char-table offsets when the block is
    ;; actually big enough to be one.  Since c94267651 the box is a
    ;; vectorlike and the guard lives in `nl_gc_mark_char_table_children'
    ;; (BLOCK_TOTAL below 88 is not a char-table).
    (should (tree-member-p '(defun nl_gc_mark_char_table_box (box)
                              (nl_gc_mark_vectorlike box))
                           nelisp-standalone--gc-source))
    (should (tree-member-p '(< (nl_hdr_bt (- box 8)) 88)
                           nelisp-standalone--gc-source))
    ;; And the unbounded shapes are gone.  These two `should-not's fail if
    ;; either walker goes back to trusting LEN.
    (should-not (tree-member-p
                 '(defun nl_gc_mark_char_table_slots (base i len stride off)
                    (if (= (nl_gc_in_arena base) 0) 0
                      (let ((k i))
                        (while (< k len)
                          (nl_seq2 (nl_gc_mark_slot (+ base (+ off (* k stride))))
                                   (setq k (+ k 1))))
                        0)))
                 nelisp-standalone--gc-source))
    (should-not (tree-member-p
                 '(defun nl_gc_mark_vec_slots (data_ptr i len)
                    (if (= (nl_gc_in_arena data_ptr) 0) 0
                      (let ((k i))
                        (while (< k len)
                          (seq (nl_gc_mark_word
                                (heap-read-u64 (+ data_ptr (* k 8)) 0))
                               (setq k (+ k 1))))
                        0)))
                 nelisp-standalone--gc-source))))

(ert-deftest nelisp-standalone-target-recorded-pool-uses-its-own-cap ()
  "A recorded frame's parse pool is walked with ITS cap, not the global word.

The cap word @268436448 names the pool of the load running now.  Nested
loads size their pools from their own source length, so an outer frame's
pool was walked with an inner load's cap: too large and the walk ran into
unrelated live blocks (`nl_fa_pool' REWRITES pointer edges through the
same shape), too small and a live pool's tail went unmarked.  The
2026-06-11 nested-cap restore fixed only the after-return face of this.
Measured 2026-08-29 over ten process layouts: 0/10 runs of anvil's
standalone MCP fast handshake completed before this change, 20/20 after."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (should (tree-member-p
             '(defun nl_gc_pool_cap_of (pool)
                (if (= pool 0) 0
                  (let ((c (nl_gc_block_elem_cap pool 32)))
                    (if (= c 0) (nl_gc_pool_cap) c))))
             nelisp-standalone--gc-source))
    ;; Cap 0 stays the form-boundary "stale slots are not roots" mode flag, and
    ;; `nl_gc_diag'+56 suppresses the slot walk for one mark pass -- the switch
    ;; `precise-root-coverage' uses to run the workload without this arm.
    (should (tree-member-p
             '(defun nl_gc_mark_recorded_pool (pool)
                (if (= pool 0) 0
                  (nl_seq2 (nl_gc_mark_block pool)
                           (if (= (heap-read-u64 (data-addr nl_gc_diag) 56) 1) 0
                             (if (= (nl_gc_pool_cap) 0) 0
                               (nl_gc_mark_pool pool (nl_gc_pool_cap_of pool)))))))
             nelisp-standalone--gc-source))
    ;; The rewriting arm takes the same per-frame cap.
    (should (tree-member-p '(nl_gc_pool_cap_of (heap-read-u64 base 24))
                           nelisp-standalone--applyfn-fa-file-helpers))
    (should-not (tree-member-p
                 '(defun nl_gc_mark_recorded_pool (pool)
                    (if (= pool 0) 0
                      (nl_seq2 (nl_gc_mark_block pool)
                               (nl_gc_mark_pool pool (nl_gc_pool_cap)))))
                 nelisp-standalone--gc-source))))

(ert-deftest nelisp-standalone-target-arena-adds-target-chunk-allocator ()
  "Doc 140 Stage 4 adds target-specific non-fixed chunk allocation."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let ((nelisp-standalone--target 'linux-x86_64))
      (should (tree-member-p
               '(syscall-direct 9 0 size 3 34 -1 0)
               (nelisp-standalone--target-arena-source))))
    (let ((nelisp-standalone--target 'windows-x86_64)
          (nelisp-standalone--windows-arena-base #x70000000))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p
                 '(extern-call VirtualAlloc 0 size 8192 4)
                 arena))
        ;; 982ed65ac: the cursor CAS is followed by one batched, monotonic
        ;; commit (`nl_windows_chunk_commit_to'), not a per-object commit range.
        (should (tree-member-p
                 '(nl_windows_chunk_commit_to chunk new)
                 arena))
        (should-not (tree-member-p
                     '(nl_os_commit_range base old new)
                     arena))))
    (let ((nelisp-standalone--target 'macos-aarch64))
      (should (tree-member-p
               '(syscall-direct 197 0 size 3 4098 -1 0)
               (nelisp-standalone--target-arena-source))))))

(ert-deftest nelisp-standalone-target-arena-adds-target-chunk-reclaimer ()
  "Growth chunk reclamation is wired on every standalone native target."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let ((nelisp-standalone--target 'linux-x86_64))
      (should (tree-member-p
               '(syscall-direct 11 base size 0 0 0 0)
               (nelisp-standalone--target-arena-source))))
    (let ((nelisp-standalone--target 'windows-x86_64)
          (nelisp-standalone--windows-arena-base #x70000000))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p
                 '(extern-call VirtualFree base 0 32768)
                 arena))
        (should-not (tree-member-p
                     '(defun nl_os_free_chunk (_base _size) 0)
                     arena))))
    (let ((nelisp-standalone--target 'macos-aarch64))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p
                 '(syscall-direct 73 base size 0 0 0 0)
                 arena))
        (should-not (tree-member-p
                     '(defun nl_os_free_chunk (_base _size) 0)
                     arena))))))

(ert-deftest nelisp-standalone-target-chunk-reclaim-invalidates-pointer-caches ()
  "Empty-chunk release invalidates both raw arena-pointer caches first."
  (cl-labels ((defun-form
               (name forms)
               (cl-find-if (lambda (form)
                             (and (consp form) (eq (car form) 'defun)
                                  (eq (cadr form) name)))
                           (if (eq (car-safe forms) 'seq) (cdr forms) forms)))
              (tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let ((ready (defun-form 'nl_gc_reclaim_empty_ready
                             nelisp-standalone--gc-source)))
      (should ready)
      (should
       (equal
        (cadddr ready)
        '(nl_seq2
          (nl_gc_freelist_purge_chunk base size)
          (nl_seq2
           (ptr-write-u64
            (data-addr nl_mxcache_epoch) 0
            (+ (heap-read-u64 (data-addr nl_mxcache_epoch) 0) 1))
           (nl_gc_reclaim_empty_unlink prev chunk next base size))))))
    ;; The macro-expansion and function-value caches reject a row on an epoch
    ;; mismatch before comparing or returning either stored arena pointer.
    (dolist (name '(nl_mxcache_lookup nl_fvcache_lookup))
      (let ((lookup (defun-form name nelisp-standalone--gc-source)))
        (should lookup)
        (should
         (tree-member-p
          '(heap-read-u64 (data-addr nl_mxcache_epoch) 0)
          lookup))))
    ;; nl_gc_loop_ctx is the other BSS owner of live arena pointers.  A full
    ;; boundary collection may run inside a nested load, so it must retain the
    ;; outer recorded driver frames just as the mid-form collector does.
    (let ((roots (defun-form 'nl_gc_mark_roots
                             nelisp-standalone--gc-source)))
      (should roots)
      (should (tree-member-p '(nl_gc_mark_recorded_contexts) roots))
      (should
       (tree-member-p
        '(nl_seq2 (nl_gc_mark_rootstack)
                  (nl_seq2 (nl_gc_mark_thread_roots)
                           (nl_gc_mark_recorded_contexts)))
        roots)))
    ;; Explicit `(garbage-collect)' uses the recorded-roots collector, so it
    ;; must cover private worker roots too, not only full boundary collection.
    (let ((recorded (defun-form 'nl_gc_collect_from_recorded_roots
                                nelisp-standalone--gc-source))
          (recorded-parked
           (defun-form 'nl_gc_collect_recorded_parked
                       nelisp-standalone--gc-source))
          (full (defun-form 'nl_gc_collect
                            nelisp-standalone--gc-source))
          (full-parked
           (defun-form 'nl_gc_collect_while_workers_parked
                       nelisp-standalone--gc-source))
          (eval-call (defun-form 'nelisp_eval_call
                                 nelisp-standalone--shim-source))
          (eval-inner (defun-form 'nelisp_eval_call_inner
                                  nelisp-standalone--shim-source))
          (eval-done (defun-form 'nelisp_eval_call_done
                                 nelisp-standalone--shim-source)))
      (should recorded)
      (should (tree-member-p '(nl_gc_collect_recorded_parked mode) recorded))
      (should (tree-member-p '(nl_thread_park_request_begin) recorded-parked))
      (should (tree-member-p '(nl_thread_park_request_end) recorded-parked))
      (should (tree-member-p '(nl_thread_park_collect_succeeded)
                             recorded-parked))
      (should (tree-member-p
               '(nl_gc_collect_while_workers_parked
                 ctx result out pool src cursor bsym)
               full))
      (should (tree-member-p '(nl_thread_park_request_begin) full-parked))
      (should (tree-member-p '(nl_thread_park_request_end) full-parked))
      ;; The lexical root-scope wrapper must still reach the evaluator's
      ;; safepoint and root initialization in its inner implementation.
      (should (tree-member-p '(nelisp_eval_call_inner form_ptr env out)
                             eval-call))
      (should (tree-member-p '(nl_thread_park_safepoint env) eval-inner))
      (should (tree-member-p '(nl_rootstack_init) eval-inner))
      (should (tree-member-p '(nl_thread_park_safepoint env) eval-done))
      ;; `nelisp_eval_call_recorded_done' was removed by 499e0f1ae: no GC
      ;; context is pushed per evaluation any more.
      (should-not (defun-form 'nelisp_eval_call_recorded_done
                              nelisp-standalone--shim-source))
      ;; Doc 201's debt policy exposes explicit diagnostic overrides so the
      ;; gate can exercise both the normal reuse path and the legacy growth /
      ;; empty-chunk reclaim path without changing production defaults.
      (let ((debt-refresh (defun-form 'nl_gc_debt_refresh_limit
                                      nelisp-standalone--gc-source))
            (switch-ext2 (defun-form 'bf_debug_switch_ext2
                                     nelisp-standalone--applyfn-core-helpers)))
        (should debt-refresh)
        (should switch-ext2)
        ;; The floor/percentage policy lives in `nl_gc_debt_limit_for'
        ;; since 9d5f4a515; the refresh entry point only applies it.
        (let ((limit-for (defun-form 'nl_gc_debt_limit_for
                                     nelisp-standalone--gc-source)))
          (should limit-for)
          (should (tree-member-p 'nl_gc_debt_floor limit-for))
          (should (tree-member-p 'nl_gc_debt_pct limit-for))
          ;; The refresh applies the Lisp policy when that is active and
          ;; the legacy debt limit otherwise, and publishes the result.
          (should (tree-member-p '(st (data-addr nl_gc_stats)) debt-refresh))
          (should (tree-member-p
                   '(limit (if (= (nl_gc_policy_active) 1)
                               (nl_gc_policy_limit (nl_gc_policy_debt))
                             (nl_gc_debt_limit_for (heap-read-u64 st 16))))
                   debt-refresh))
          (should (tree-member-p '(ptr-write-u64 st 8 limit) debt-refresh)))
        ;; A diagnostic override of either field turns the policy off, so the
        ;; override reaches the legacy limit.
        (let ((active (defun-form 'nl_gc_policy_active
                                  nelisp-standalone--gc-source)))
          (should active)
          (should (tree-member-p '(st (data-addr nl_gc_stats)) active))
          (should (tree-member-p '(= (heap-read-u64 st 40) 0) active))
          (should (tree-member-p '(= (heap-read-u64 st 48) 0) active)))
        (should (tree-member-p
                 '(ptr-write-u64 (data-addr nl_gc_stats) 40
                                 (if (< value 0) 0 value))
                 switch-ext2))
        (should (tree-member-p
                 '(ptr-write-u64 (data-addr nl_gc_stats) 48
                                 (if (< value 0) 0 value))
                 switch-ext2))
        (should (tree-member-p 'nl_gc_debt_refresh_limit switch-ext2))))))

(ert-deftest nelisp-standalone-target-pointer-cache-slots-publish-atomically ()
  "Shared pointer-cache rows use an emitted CAS claim/publish protocol.
The runtime race is scheduler-dependent, so this structural assertion is the
deterministic against-the-bug gate for both emitted cache implementations."
  (cl-labels ((defun-form
               (name forms)
               (cl-find-if (lambda (form)
                             (and (consp form) (eq (car form) 'defun)
                                  (eq (cadr form) name)))
                           (if (eq (car-safe forms) 'seq) (cdr forms) forms)))
              (tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree))))))
              (tree-symbol-p
               (needle tree)
               (cond
                ((eq needle tree) t)
                ((consp tree)
                 (or (tree-symbol-p needle (car tree))
                     (tree-symbol-p needle (cdr tree)))))))
    (dolist (spec '((nl_mxcache_lookup nl_mxcache_lookup_claim
                     nl_mxcache_lookup_release nl_mxcache_store
                     nl_mxcache_store_claim form_ptr expansion_ptr)
                    (nl_fvcache_lookup nl_fvcache_lookup_claim
                     nl_fvcache_lookup_release nl_fvcache_store
                     nl_fvcache_store_claim args_ptr filter_ptr)))
      (cl-destructuring-bind
          (lookup-name lookup-claim-name lookup-release-name store-name
                       store-claim-name key value)
          spec
        (let ((lookup (defun-form lookup-name nelisp-standalone--gc-source))
              (lookup-claim
               (defun-form lookup-claim-name nelisp-standalone--gc-source))
              (lookup-release
               (defun-form lookup-release-name nelisp-standalone--gc-source))
              (store (defun-form store-name nelisp-standalone--gc-source))
              (store-claim
               (defun-form store-claim-name nelisp-standalone--gc-source)))
          (dolist (form (list lookup lookup-claim lookup-release store
                              store-claim))
            (should form))
          ;; Readers take exclusive ownership before the payload snapshot and
          ;; restore the key only after the epoch has been revalidated.
          (should (tree-member-p
                   `(,lookup-claim-name slot ,key 0 0) lookup))
          (should (tree-member-p
                   `(atomic-compare-exchange slot ,key 1) lookup-claim))
          (should (tree-member-p
                   `(,lookup-release-name
                     (heap-read-u64 (+ slot 8) 0) slot ,key 0)
                   lookup-claim))
          (should (tree-member-p
                   `(atomic-compare-exchange slot 1 ,key) lookup-release))
          (should (tree-member-p
                   '(heap-read-u64 (data-addr nl_mxcache_epoch) 0)
                   lookup-claim))
          ;; Writers first CAS any published key to the impossible pointer 1,
          ;; fill value+epoch while owned, and atomically publish the key last.
          (should (tree-member-p
                   `(,store-claim-name
                     (heap-read-u64 slot 0) slot ,key ,value)
                   store))
          (should (tree-member-p
                   '(atomic-compare-exchange slot observed_key 1)
                   store-claim))
          ;; Since the hash-bitmap byte was added to the claimed section the
          ;; owned fill is a longer `seq'; assert its ordered tail: value, then
          ;; epoch, then the key-publishing CAS last.
          (should (tree-member-p `(ptr-write-u64 (+ slot 8) 0 ,value)
                                 store-claim))
          (should
           (tree-member-p
            `(seq
              (ptr-write-u64 (+ slot 8) 0 ,value)
              (ptr-write-u64 (+ slot 16) 0
                             (heap-read-u64
                              (data-addr nl_mxcache_epoch) 0))
              (if (= (atomic-compare-exchange slot 1 ,key) 1)
                  (seq (atomic-fetch-add 268435544 1) 0)
                0))
            (let ((claim-seq (nth 2 (nth 3 (nth 3 store-claim)))))
              (cons 'seq (nthcdr (- (length claim-seq) 3) claim-seq)))))
          ;; All across-call runtime state is carried by helper parameters.
          (dolist (form (list lookup-claim lookup-release store-claim))
            (should-not (tree-symbol-p 'let form))
            (should-not (tree-symbol-p 'let* form))))))
    (let ((evict (defun-form 'nl_mxcache_evict
                             nelisp-standalone--gc-source)))
      (should evict)
      (should (tree-member-p
               '(atomic-compare-exchange slot addr 0) evict)))))

(ert-deftest nelisp-standalone-target-intern-region-is-target-aware ()
  "Symbol-name intern region setup uses each target's allocation surface."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree))))))
              (region-size
               (tree)
               ;; The length `nl_intern_region_init' asks mmap (9) for.
               (cond
                ((atom tree) nil)
                ((and (eq (car tree) 'syscall-direct) (eq (cadr tree) 9)
                      (equal (nthcdr 4 tree) '(3 34 -1 0)))
                 (nth 3 tree))
                (t (or (region-size (car tree)) (region-size (cdr tree)))))))
    (let* ((init (cl-find-if
                  (lambda (form)
                    (eq (car-safe (cdr-safe form)) 'nl_intern_region_init))
                  (let ((nelisp-standalone--target 'linux-x86_64))
                    (cdr (nelisp-standalone--target-arena-source)))))
           (size (region-size init)))
      (should (integerp size))
      ;; The region must hold its documented layout, whose last part is one
      ;; u64 command cache word per table slot after +69 MiB + 4 KiB.
      (should (>= size (+ (* 69 1048576) 4096 (* 8 (ash 1 20)))))
    (let ((nelisp-standalone--target 'linux-x86_64))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p '(nl_intern_region_init) arena))
        (should (tree-member-p
                 `(syscall-direct 9 0 ,size 3 34 -1 0)
                 arena))))
    (let ((nelisp-standalone--target 'windows-x86_64)
          (nelisp-standalone--windows-arena-base #x70000000))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p '(nl_intern_region_init) arena))
        (should (tree-member-p
                 `(extern-call VirtualAlloc 0 ,size 12288 4)
                 arena))
        (should-not (tree-member-p
                     `(syscall-direct 9 0 ,size 3 34 -1 0)
                     arena))))
    (let ((nelisp-standalone--target 'macos-aarch64))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p '(nl_intern_region_init) arena))
        (should (tree-member-p
                 `(syscall-direct 197 0 ,size 3 4098 -1 0)
                 arena))
        (should-not (tree-member-p
                     `(syscall-direct 9 0 ,size 3 34 -1 0)
                     arena)))))))

(ert-deftest nelisp-standalone-target-arena-allocation-is-chunk-aware ()
  "Doc 140 Stage 4 routes allocation through current chunk descriptors."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let ((flat (flatten-tree (nelisp-standalone--target-arena-source))))
      (should (memq 'nl_chunk_alloc_new flat))
      (should (memq 'nl_chunk_try_alloc flat))
      (should (memq 'atomic-compare-exchange flat))
      (should (member 268436168 flat))
      (should (tree-member-p
               '(= (atomic-compare-exchange cursor_addr old new) 1)
               (nelisp-standalone--target-arena-source)))
      (should (tree-member-p
               '(defun nl_os_alloc_chunk (size)
                  (let ((p (syscall-direct 9 0 size 3 34 -1 0)))
                    (if (< p 4096) 0 p)))
               (let ((nelisp-standalone--target 'linux-x86_64))
                 (nelisp-standalone--target-arena-source)))))))

(ert-deftest nelisp-standalone-target-macos-stage8-rewrites-arena-slots ()
  "macOS Stage 8 rewrites rebased arena metadata to `nl_arena_base' loads."
  (let ((nelisp-standalone--target 'macos-aarch64))
    (should (equal
             (nelisp-standalone--chunk-arena-rewrite
              (nelisp-standalone--rebase-arena-source
               '(seq (ptr-write-u64 268435472 0 1)
                     (atomic-fetch-add 268435544 1)
                     (ptr-write-u64 4096 0 268435456))))
             '(seq
               (ptr-write-u64
                (+ (heap-read-u64 (data-addr nl_arena_base) 0) 16) 0 1)
               (atomic-fetch-add
                (+ (heap-read-u64 (data-addr nl_arena_base) 0) 88) 1)
               (ptr-write-u64
                4096 0 (+ (heap-read-u64 (data-addr nl_arena_base) 0) 0)))))))

(ert-deftest nelisp-standalone-target-macos-arena-init-uses-null-mmap ()
  "macOS chunk-0 init uses mmap(NULL, ...) and stores `nl_arena_base'."
  (let ((nelisp-standalone--target 'macos-aarch64))
    (cl-labels ((tree-member-p
                 (needle tree)
                 (cond
                  ((equal needle tree) t)
                  ((consp tree)
                   (or (tree-member-p needle (car tree))
                       (tree-member-p needle (cdr tree)))))))
      (let ((arena (nelisp-standalone--target-arena-source)))
        (should (tree-member-p
                 '(nl_os_alloc_chunk #x20000000)
                 arena))
        (should (tree-member-p
                 '(ptr-write-u64 (data-addr nl_arena_base) 0 base)
                 arena))
        (should-not (tree-member-p
                     '(syscall-direct 197 #x800000000 8589934592 3 4114 -1 0)
                     arena))
        (should-not (tree-member-p
                     '(syscall-direct 197 #x800000000 #x20000000 3 4114 -1 0)
                     arena))))))

(ert-deftest nelisp-standalone-target-windows-reserves-1g-stack ()
  "Windows standalone reserves a Linux-trampoline-sized native stack."
  (should (= nelisp-standalone--windows-stack-reserve #x40000000)))

(ert-deftest nelisp-standalone-target-windows-imports-virtualfree ()
  "Windows eval and reader link paths import VirtualFree for chunk release."
  (let ((nelisp-standalone--target 'windows-x86_64)
        captured-imports)
    (cl-letf (((symbol-function 'nelisp-standalone--reader-units)
               (lambda (&optional _eval-p)
                 (list (nelisp-link-unit-make "probe.obj" nil nil nil))))
              ((symbol-function 'nelisp-standalone--output-path)
               (lambda (&optional _reader-p) "/tmp/nelisp-target-test.exe"))
              ((symbol-function 'nelisp-link-units-pe32)
               (lambda (_out _units _entry imports &optional _opts)
                 (setq captured-imports imports)))
              ((symbol-function 'message)
               (lambda (&rest _) nil)))
      (nelisp-standalone-build)
      (should (member "VirtualFree"
                      (cdr (assoc "KERNEL32.dll" captured-imports))))))
  (should (member "VirtualFree"
                  (cdr (assoc "KERNEL32.dll"
                              (nelisp-standalone--reader-pe-imports))))))

(ert-deftest nelisp-standalone-target-macos-uses-bounded-native-stack ()
  "macOS standalone uses an explicit stack that Darwin can mmap reliably."
  (should (= nelisp-standalone--macos-native-stack-size #x20000000))
  (should (< nelisp-standalone--macos-native-stack-size
             nelisp-standalone--native-stack-size)))

;; Doc 194 S5.3/P3 exit criterion: the eight `nelisp-socket-*' names (six
;; Phase 1 primitives + `nelisp-socket-poll'/`nelisp-socket-connect-error',
;; added this phase) must carry real arms on `linux-x86_64', `linux-aarch64'
;; and `windows-x86_64'.  On the two remaining targets they must raise the
;; catchable `nelisp-unsupported-primitive' form -- not compile a real
;; (wrong-platform) call, not silently fail to link.  This is "the
;; existing target-swap harness Phase 1's own gate uses" the design doc
;; refers to: `nelisp-standalone--target' let-bound per case and the
;; GENERATED dispatch-arm forms inspected directly at the source level, no
;; cross-arch binary build/execution needed (a Windows PE or aarch64 ELF
;; built on this x86_64 Linux host could not run here anyway).  Phase 1
;; itself never had this ERT-level proof for its own six names (a
;; pre-existing gap, not this phase's own regression) -- verified before
;; this test existed: `linux-x86_64' returned real call forms while the
;; other targets wired the shared unsupported form.  The Windows socket arm
;; later made availability per name and gave `windows-x86_64' all eight real
;; implementations, so the tests below state both sides of that contract.
(ert-deftest nelisp-standalone-target-socket-dispatch-supported-targets-real ()
  "Linux and 64-bit x86 Windows have real call forms for all eight socket primitives."
  (let ((expected
         '(((:lit "nelisp-socket-listen") :word . (nl_socket_listen_impl_w args 0))
           ((:lit "nelisp-socket-accept") :word . (nl_socket_accept_impl_w args 0))
           ((:lit "nelisp-socket-connect") :word . (nl_socket_connect_impl_w args 0))
           ((:lit "nelisp-socket-send") :word . (nl_socket_send_impl_w args 0))
           ((:lit "nelisp-socket-recv") :word . (nl_socket_recv_impl_w args 0))
           ((:lit "nelisp-socket-close") :word . (nl_socket_close_impl_w args 0))
           ((:lit "nelisp-socket-poll") :word . (nl_socket_poll_impl_w args 0))
           ((:lit "nelisp-socket-connect-error") :word .
            (nl_socket_connect_error_impl_w args 0)))))
    (dolist (target '(linux-x86_64 linux-aarch64 windows-x86_64))
      (let ((nelisp-standalone--target target))
        (should (equal (nelisp-standalone--socket-dispatch-arms)
                       expected))))))

(ert-deftest nelisp-standalone-target-arm64-socket-system-calls ()
  "arm64 Linux has the socket forms of x86-64 with its own system calls."
  (let ((calls (lambda (target)
                 (let ((nelisp-standalone--target target) (found nil))
                   (cl-labels ((walk (x)
                                 (when (consp x)
                                   (when (and (eq (car x) 'syscall-direct) (integerp (cadr x)))
                                     (push (cadr x) found))
                                   (while (consp x) (walk (car x)) (setq x (cdr x))))))
                     (walk (nelisp-standalone--socket-impl-forms)))
                   (sort (delete-dups found) #'<)))))
    (should (equal (funcall calls 'linux-x86_64) '(7 41 42 48 49 50 54 55 288)))
    ;; ppoll, socket, bind, listen, connect, setsockopt, getsockopt, shutdown, accept4.
    (should (equal (funcall calls 'linux-aarch64) '(73 198 200 201 203 208 209 210 242)))))

(ert-deftest nelisp-standalone-target-socket-dispatch-unsupported-targets ()
  "Every socket primitive -- including the two P3 additions -- raises the
catchable `nelisp-unsupported-primitive' signal form on macos-aarch64 and
windows-aarch64, never a real call form.

`nelisp-standalone--applyfn-unsupported-primitive-form' is NOT a pure
function returning an `equal'-stable constant across separate calls (it
builds fresh gensym-named `let*' bindings each time, confirmed by a first
version of this test that computed the comparison value via its OWN
independent call and got a structurally-different-but-semantically-
identical form back) -- so this test instead asserts, per target, that
ALL EIGHT dispatch arms share the exact same (`eq'-identical, since
`nelisp-standalone--socket-dispatch-arms' computes `sig' exactly ONCE per
call and closes over it for every arm) signal form, and that this shared
form never mentions any of the eight real `nl_socket_*_impl' native call
targets -- the two properties that together mean \"every name maps to the
one shared unsupported-primitive signal, not to a real (or partially
real) native call\"."
  (let ((real-impls '(nl_socket_listen_impl nl_socket_accept_impl
                       nl_socket_connect_impl nl_socket_send_impl
                       nl_socket_recv_impl nl_socket_close_impl
                       nl_socket_poll_impl nl_socket_connect_error_impl))
        (expected-names '("nelisp-socket-listen" "nelisp-socket-accept"
                           "nelisp-socket-connect" "nelisp-socket-send"
                           "nelisp-socket-recv" "nelisp-socket-close"
                           "nelisp-socket-poll" "nelisp-socket-connect-error")))
    (dolist (target '(macos-aarch64 windows-aarch64))
      (let* ((nelisp-standalone--target target)
             (arms (nelisp-standalone--socket-dispatch-arms))
             (names (mapcar (lambda (a) (cadr (car a))) arms))
             (shared (cdr (car arms))))
        (should (equal names expected-names))
        (dolist (arm arms)
          (should (eq (cdr arm) shared))
          (should-not
           (cl-intersection (flatten-tree (cdr arm))
                            (append real-impls
                                    (mapcar (lambda (s) (intern (format "%s_w" s)))
                                            real-impls)))))))))

(ert-deftest nelisp-standalone-target-tls-builtins-installed ()
  "The complete TLS family is visible only in the Win64 reader."
  (let ((nelisp-standalone--target 'windows-x86_64))
    (should (equal (nelisp-standalone--tls-builtin-names)
                   '("nelisp-tls-connect" "nelisp-tls-send"
                     "nelisp-tls-recv" "nelisp-tls-close"
                     "nelisp-tls-protocol"))))
  (dolist (target '(linux-x86_64 linux-aarch64 macos-aarch64 windows-aarch64))
    (let ((nelisp-standalone--target target))
      (should-not (nelisp-standalone--tls-builtin-names)))))

(ert-deftest nelisp-standalone-target-windows-tls-slice3-shape ()
  "Win64 imports Schannel and exposes handshake, record I/O, and close."
  (let* ((nelisp-standalone--target 'windows-x86_64)
         (imports (cdr (assoc "SECUR32.dll"
                              nelisp-standalone--windows-reader-imports)))
         (forms (flatten-tree (nelisp-standalone--tls-forms)))
         (arms (nelisp-standalone--tls-dispatch-arms)))
    (dolist (name '("AcquireCredentialsHandleW" "InitializeSecurityContextW"
                    "ApplyControlToken" "CompleteAuthToken"
                    "QueryContextAttributesW"
                    "EncryptMessage" "DecryptMessage"
                    "FreeContextBuffer" "DeleteSecurityContext"
                    "FreeCredentialsHandle"))
      (should (member name imports)))
    (dolist (name '(AcquireCredentialsHandleW InitializeSecurityContextW
                    ApplyControlToken QueryContextAttributesW EncryptMessage
                    DecryptMessage nl_tls_registry_add nl_tls_registry_remove
                    nl_tls_require_live))
      (should (memq name forms)))
    (should (equal (cdr (nth 0 arms)) '(:word nl_tls_connect_impl_w args 0)))
    (should (equal (cdr (nth 1 arms)) '(:word nl_tls_send_impl_w args 0)))
    (should (equal (cdr (nth 2 arms)) '(:word nl_tls_recv_impl_w args 0)))
    (should (equal (cdr (nth 3 arms)) '(:word nl_tls_close_impl_w args 0)))
    (should (equal (cdr (nth 4 arms)) '(:word nl_tls_protocol_impl_w args 0)))))

(ert-deftest nelisp-standalone-target-tls-non-win64-is-unsupported ()
  "No non-Win64 target receives Schannel forms or dispatch changes."
  (dolist (target '(linux-x86_64 linux-aarch64 macos-aarch64 windows-aarch64))
    (let ((nelisp-standalone--target target))
      (should-not (nelisp-standalone--tls-forms))
      (should-not (nelisp-standalone--tls-dispatch-arms)))))

(ert-deftest nelisp-standalone-target-thread-builtins-installed ()
  "All Doc 199 Tier-2 names are installed for uniform `fboundp' behavior."
  (dolist (name '("nelisp-thread-shared-alloc"
                  "nelisp-thread-atomic-add"
                  "nelisp-thread-atomic-read"
                  "nelisp-thread-spawn"
                  "nelisp-thread-join"
                  "nelisp-thread-gc-inhibit"))
    (should (member name nelisp-standalone--reader-builtins))))

(ert-deftest nelisp-standalone-target-thread-linux-x86-64-shape-b-forms ()
  "Linux x86_64 keeps Tier 2 registry worker ID 1 strictly GC-free."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree))))))
              (forbidden-worker-symbol-p
               (tree)
               (cond
                ((symbolp tree)
                 (or (eq tree 'alloc-bytes)
                     (string-prefix-p "nl_alloc_" (symbol-name tree))
                     (eq tree 'nelisp_eval_call)))
                ((consp tree)
                 (or (forbidden-worker-symbol-p (car tree))
                     (forbidden-worker-symbol-p (cdr tree)))))))
    (let* ((nelisp-standalone--target 'linux-x86_64)
           (forms (nelisp-standalone--thread-forms))
           (worker-names '(nl_thread_worker_sum_range nl_thread_worker_sum))
           (worker-forms
            (cl-remove-if-not
             (lambda (form) (memq (cadr form) worker-names)) forms)))
      (should (= (length worker-forms) 2))
      (should (tree-member-p
               '(syscall-direct 56 1792 launch 0 0 0 0) forms))
      (should (tree-member-p '(syscall-direct 60 0 0 0 0 0 0) forms))
      (should (tree-member-p '(atomic-fetch-add done 1) worker-forms))
      (should-not (forbidden-worker-symbol-p worker-forms)))))

(ert-deftest nelisp-standalone-target-thread-linux-x86-64-tier3a-forms ()
  "Tier 3a emits a private env and bounded no-GC allocating worker ID 2."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (let* ((nelisp-standalone--target 'linux-x86_64)
           (forms (nelisp-standalone--thread-forms)))
      (should (tree-member-p '(nelisp_eval_call_s form env out) forms))
      (should (tree-member-p
               '(syscall-direct 9 0 1052672 3 34 (- 0 1) 0) forms))
      (should (tree-member-p '(record-make type_slot 3 (+ env 32)) forms))
      (should (tree-member-p '(nl_thread_registry_add region) forms))
      (should (tree-member-p '(nl_thread_registry_clear) forms))
      (should (tree-member-p '(nl_thread_park_safepoint env) forms))
      (should (tree-member-p
               '(defun nl_thread_join_impl_w (args env _pad)
                  (nl_thread_join_finish_w
                   (nl_thread_join_wait
                    (wf_argval args 0) (wf_argval args 1) env
                    (if (= (wf_arg_word args 2) 0)
                        0
                      (if (= (nl_word_tag64 (wf_arg_word args 2)) 2)
                          (wf_argval args 2) 0)))
                   0 0 0))
               forms))
      (should (tree-member-p
               '(defun nl_thread_join_impl (args env out)
                  (nl_abi_word_to_rc (nl_thread_join_impl_w args env 0) out))
               forms))
      (should (tree-member-p
               '(defun nl_thread_gc_inhibit_begin ()
                  (ptr-write-u64 (data-addr nl_gc_loop_ctx) 24 1))
               forms))
      (should (tree-member-p '(ptr-write-u64 268435624 0 1) forms))
      (should (tree-member-p '(atomic-fetch-add done 1) forms)))))

(ert-deftest nelisp-standalone-target-thread-dispatch-linux-x86-64-real ()
  "Linux x86_64 maps all six public names to real WORD producers."
  (let* ((nelisp-standalone--target 'linux-x86_64)
         (arms (nelisp-standalone--thread-dispatch-arms)))
    (should
     (equal (mapcar (lambda (arm) (cadr (car arm))) arms)
            '("nelisp-thread-shared-alloc" "nelisp-thread-atomic-add"
              "nelisp-thread-atomic-read" "nelisp-thread-spawn"
              "nelisp-thread-join" "nelisp-thread-gc-inhibit")))
    (should (cl-every (lambda (arm) (eq (cadr arm) :word)) arms))
    (should (equal (mapcar (lambda (arm) (caddr arm)) arms)
                   '(nl_thread_shared_alloc_impl_w nl_thread_atomic_add_impl_w
                     nl_thread_atomic_read_impl_w nl_thread_spawn_impl_w
                     nl_thread_join_impl_w nl_thread_gc_inhibit_impl_w)))))

(ert-deftest nelisp-standalone-target-thread-non-linux-unsupported ()
  "Every non-Linux target installs only unsupported-signal arms."
  (let ((real-impls '(nl_thread_shared_alloc_impl nl_thread_atomic_add_impl
                      nl_thread_atomic_read_impl nl_thread_spawn_impl
                      nl_thread_join_impl nl_thread_gc_inhibit_impl))
        (expected-names '("nelisp-thread-shared-alloc"
                          "nelisp-thread-atomic-add"
                          "nelisp-thread-atomic-read"
                          "nelisp-thread-spawn"
                          "nelisp-thread-join"
                          "nelisp-thread-gc-inhibit")))
    (dolist (target '(windows-x86_64 windows-aarch64 macos-aarch64))
      (let* ((nelisp-standalone--target target)
             (arms (nelisp-standalone--thread-dispatch-arms))
             (shared (cdr (car arms))))
        (should-not (nelisp-standalone--thread-forms))
        (should (equal (mapcar (lambda (arm) (cadr (car arm))) arms)
                       expected-names))
        (dolist (arm arms)
          (should (eq (cdr arm) shared))
          (should-not
           (cl-intersection (flatten-tree (cdr arm))
                            (append real-impls
                                    (mapcar (lambda (s) (intern (format "%s_w" s)))
                                            real-impls)))))))))

(ert-deftest nelisp-standalone-target-gc-conserv-owner-rejects-pointer-words ()
  "`nl_gc_conserv_owner\' must not take a 64-bit pointer word for a block header.

`nl_hdr_bt\' masks the header word to its low 32 bits.  A native-stack word W
that points 8 bytes past a live record\'s pointer slot therefore used to pass
the owner check: the pointer at W-8 masked to a plausible BLOCK_TOTAL, the
two-level next-header probe passed on another masked pointer, and
`nl_hdr_set_mark\' rewrote the slot as (low32 & ~7) + 4 -- a lexframe
hash-table\'s buckets word became 0x689aec / 0x21a764 / 0x72828c in three
consumer boot cores and the next lookup faulted in `nl_vector_slot_ptr\'.  A
real header never has a bit above 31 set.  The conservative owner now comes
from the validated exact-start index, and its high half is checked before
pinning; a payload neighbor is never used to establish header ownership."
  (cl-labels ((tree-member-p
               (needle tree)
               (cond
                ((equal needle tree) t)
                ((consp tree)
                 (or (tree-member-p needle (car tree))
                     (tree-member-p needle (cdr tree)))))))
    (should (tree-member-p '(= (nl_gc_object_start_p w) 0)
                           nelisp-standalone--gc-source))
    (should (tree-member-p '(= (sar (heap-read-u64 (- w 8) 0) 32) 0)
                           nelisp-standalone--gc-source))
    ;; The pin itself is still there: this guard narrows, it does not remove.
    (should (tree-member-p '(nl_hdr_set_mark hdr 4)
                           nelisp-standalone--gc-source))))

(defun nelisp-standalone-target-test--form-text (form)
  "Return a canonical printed text for FORM.
Two host reads of the same text yield structurally identical but never
`equal' objects: `#:name' gensyms are distinct uninterned symbols, and
the staged GNU Lisp in the prelude carries byte-code literals whose
constants vectors hold `#s(hash-table ...)' jump tables (hash tables are
`equal' only by identity).  Printing with `print-gensym' compares the
text, which captures symbol names, string contents and table contents."
  (let ((print-gensym t) (print-escape-newlines t)
        (print-length nil) (print-level nil))
    (prin1-to-string form)))

(defun nelisp-standalone-target-test--read-all-forms (text)
  "Read every top-level form out of TEXT via the host reader.
Mirrors `nelisp-generated-source-parse--leftover': read forms front to
back until only whitespace remains or `read-from-string' itself signals
that TEXT is not well-formed, whichever comes first."
  (let ((pos 0) (out nil) (done nil))
    (while (not done)
      (condition-case nil
          (if (or (>= pos (length text))
                  (string-match-p "\\`[ \t\n\f]*\\'" (substring text pos)))
              (setq done t)
            (let ((r (read-from-string text pos)))
              (push (nelisp-standalone-target-test--form-text (car r)) out)
              (setq pos (cdr r))))
        (error (setq done t))))
    (nreverse out)))

(ert-deftest nelisp-standalone-target-strip-comments-keeps-comment-newline ()
  "Stripping a comment drops its text but keeps the line it was on.
A comment-only line (indentation included) becomes a bare newline
rather than disappearing, so line numbers after the strip line up
1:1 with line numbers before it -- see the newline-count assertion."
  (let* ((src "(foo)   ; trailing comment\n   ;; comment-only line\n(bar)\n")
         (out (nelisp-standalone--elisp-strip-comments src)))
    (should (equal out "(foo)\n\n(bar)\n"))
    (should (= (cl-count ?\n src) (cl-count ?\n out)))))

(ert-deftest nelisp-standalone-target-strip-comments-drops-trailing-comment-at-eof ()
  "A final comment with no trailing newline is dropped cleanly."
  (should (equal (nelisp-standalone--elisp-strip-comments
                  "(foo)\n(bar) ; no newline follows this")
                 "(foo)\n(bar)")))

(ert-deftest nelisp-standalone-target-strip-comments-is-idempotent-on-clean-source ()
  "Source with no comments passes through unchanged."
  (let ((clean "(foo)\n(bar (baz 1 2))\n"))
    (should (equal (nelisp-standalone--elisp-strip-comments clean) clean))))

(ert-deftest nelisp-standalone-target-strip-comments-preserves-strings-verbatim ()
  "A `;' or an escaped quote inside a string is not comment/string syntax.
Exercises exactly what keeps a docstring untouched: docstrings are
ordinary strings to this scan, so nothing inside one is ever touched,
semicolons and embedded escaped quotes included."
  (let ((src "(defun f (x)\n  \"doc; has a semicolon and \\\"a quote\\\" in it.\"\n  (list x)) ; drop only this\n"))
    (should (equal (nelisp-standalone--elisp-strip-comments src)
                   "(defun f (x)\n  \"doc; has a semicolon and \\\"a quote\\\" in it.\"\n  (list x))\n"))))

(ert-deftest nelisp-standalone-target-strip-comments-preserves-char-literals ()
  "A bare `?;' and the backslash form `?\\;' never start a comment.
Emacs's own reader accepts (and, for the bare form, deprecates but does
not reject) both spellings of the semicolon character literal; this
strip must agree with the reader, not with a naive syntax-table scan
that only recognizes the backslash form -- `emacs-lisp-mode' itself
does not special-case the bare form, which is why this cannot simply
delegate to `syntax-ppss'."
  (let* ((src "(list ?\\; ?; \"a;b\") ; real comment\n(next-form 1)\n")
         (out (nelisp-standalone--elisp-strip-comments src)))
    (should (equal out "(list ?\\; ?; \"a;b\")\n(next-form 1)\n"))
    (should (equal (nelisp-standalone-target-test--read-all-forms src)
                   (nelisp-standalone-target-test--read-all-forms out)))))

(ert-deftest nelisp-standalone-target-strip-comments-passes-through-doc-at-sign-skip ()
  "A `#@N' byte-compiler docstring skip is copied through untouched.
Its N-byte payload (here containing a literal `;' and `\"', chosen to
prove they are not reinterpreted) must survive byte for byte, matching
the same skip shape `nelisp--rd-skip-ws' implements a few thousand
lines earlier in the very source this strips."
  (let* ((payload "abc;def\"ghi")
         (src (format "(foo)\n#@%d%s\n(bar)\n" (length payload) payload)))
    (should (equal (nelisp-standalone--elisp-strip-comments src) src))))

(defun nelisp-standalone-target-test--comment-bytes (text)
  "Return the bytes of TEXT that the host scanner reads as comments."
  (with-temp-buffer
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (insert text)
    (goto-char (point-min))
    (let ((total 0))
      (while (search-forward ";" nil t)
        (let ((start (1- (point))))
          (cond
           ;; `?;' is a character, not a comment.
           ((and (eq (char-before start) ??)
                 (memq (char-before (1- start)) '(nil ?\s ?\t ?\n ?\( ?\[ ?\')))
            nil)
           ((nth 4 (save-excursion (syntax-ppss (point))))
            (end-of-line)
            (setq total (+ total (string-bytes
                                  (buffer-substring start (point)))))))))
      total)))

(ert-deftest nelisp-standalone-target-reader-repl-prelude-strip-preserves-forms ()
  "The embedded prelude's stripped source reads identically to the original.
This is Doc-T60 recovery item #1: strip `;' comments and blank-line
prose out of `nelisp-standalone--reader-repl-prelude-source' before
`nelisp-standalone--copy-lit-u64-defuns' pays ~6x its size in compiled
`ptr-write-u64' stores for every byte of it.  The host Emacs reader is
the ground truth for \"semantics-preserving\": read the real,
concatenated prelude source (stdlib prelude + regexp matcher + the
event-loop/process-adapter upgrade, exactly as shipped) and its
stripped form, both form by form, and require the two lists of forms
to be `equal'.  Also requires every newline to survive (so a
`nl_eval_source_all' line number stays meaningful across the strip)
and a real byte reduction: at least every byte the host scanner finds in a
comment of the raw text is gone, and no comment is left.  The bound comes
from the text itself, so prelude growth cannot move it."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (skip-unless (equal emacs-version "31.1"))
    (let* ((raw (nelisp-standalone--reader-repl-prelude-source))
           (stripped (nelisp-standalone--elisp-strip-comments raw)))
      (should (= (cl-count ?\n raw) (cl-count ?\n stripped)))
      (let ((comments (nelisp-standalone-target-test--comment-bytes raw)))
        (should (> comments 0))
        (should (<= (string-bytes stripped) (- (string-bytes raw) comments)))
        (should (= (nelisp-standalone-target-test--comment-bytes stripped) 0)))
      (should (equal (nelisp-standalone-target-test--read-all-forms raw)
                     (nelisp-standalone-target-test--read-all-forms stripped))))))

(ert-deftest nelisp-standalone-target-reader-repl-prelude-forms-use-stripped-source ()
  "The embedding step actually strips before it embeds.
Guards the call site itself (not just the stripper in isolation): a
future edit that stops threading the prelude source through
`nelisp-standalone--elisp-strip-comments' before
`nelisp-standalone--copy-lit-u64-defuns' would silently pay the full,
unstripped size again."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (skip-unless (equal emacs-version "31.1"))
    (let* ((raw (nelisp-standalone--reader-repl-prelude-source))
           (chunk-defs (nelisp-standalone--copy-lit-u64-defuns
                        'nl_repl_prelude_source
                        (nelisp-standalone--elisp-strip-comments raw)))
           ;; The literal is embedded as one rodata `data-blob' (see the
           ;; stack-literal test); its payload string is exactly the bytes
           ;; that end up in the binary.
           (blobs (cl-remove-if-not
                   (lambda (f) (eq (car-safe f) 'data-blob)) chunk-defs))
           (embedded-bytes (apply #'+ (mapcar (lambda (b) (string-bytes (nth 2 b)))
                                              blobs))))
      (should (= (length blobs) 1))
      (should (= embedded-bytes (string-bytes
                                 (nelisp-standalone--elisp-strip-comments raw))))
      (should (< embedded-bytes (string-bytes raw))))))

(ert-deftest nelisp-standalone-target-artifact-runtimes-include-process-adapter ()
  "Artifact command substrates expose the same process API as the REPL.
The artifact and source-command cache builders are separate producers; a
change to the reader prelude must not silently leave either command path
without the async core and process adapter that define the standard names."
  (nelisp-test-fresh-emacs-unless (not (nelisp-test-fresh-emacs-core-records-defined-p))
    (dolist (source (list (nelisp-standalone--artifact-command-runtime-src t)
                          (nelisp-standalone--artifact-source-command-cache-src t)))
      (let ((async (string-match "nelisp-async-core-run-at-time" source))
            (adapter (string-match "(defun set-process-filter" source))
            (network (string-match "(defun make-network-process" source))
            (send (string-match "(defun process-send-string" source)))
        (should async)
        (should adapter)
        (should network)
        (should send)
        (should (< async adapter))))))

(ert-deftest nelisp-standalone-target-temp-name-smoke-reports-child-failure ()
  "The temp-name smoke preserves a child exit code and stderr diagnostic."
  (let ((nelisp-standalone--reader-out "portable-stub")
        (calls 0))
    (cl-letf (((symbol-function 'call-process)
               (lambda (_program _infile destination _display &rest _args)
                 (setq calls (1+ calls))
                 (if (consp destination)
                     (with-temp-file (cadr destination)
                       (insert "stub diagnostic\n"))
                   (insert "stub diagnostic\n"))
                 23)))
      (condition-case err
          (progn
            (nelisp-standalone--reader-temp-name-uniqueness-smoke)
            (ert-fail "expected the failing child to be reported"))
        (error
         (let ((message (error-message-string err)))
           (should (= calls 2))
           (should (string-match-p "rc=23" message))
           (should (string-match-p "stub diagnostic" message))))))))

(ert-deftest nelisp-standalone-target-temp-name-smoke-validates-both-outputs ()
  "The temp-name smoke rejects a successful child that prints no name."
  (let ((nelisp-standalone--reader-out "portable-stub")
        (calls 0))
    (cl-letf (((symbol-function 'call-process)
               (lambda (_program _infile _destination _display &rest _args)
                 (setq calls (1+ calls))
                 (when (= calls 1)
                   (insert "pfx-first\n"))
                 0)))
      (condition-case err
          (progn
            (nelisp-standalone--reader-temp-name-uniqueness-smoke)
            (ert-fail "expected the empty second output to be rejected"))
        (error
         (should (= calls 2))
         (should (string-match-p "child 2 saw no name"
                                 (error-message-string err))))))))

(ert-deftest nelisp-standalone-registration-preflight-current-targets ()
  "Current registrations, including the private bridge, remain buildable."
  (dolist (nelisp-standalone--target
           '(linux-x86_64 linux-aarch64 macos-aarch64
             windows-x86_64 windows-aarch64))
    (should (nelisp-standalone--validate-reader-registrations))))

(ert-deftest nelisp-standalone-registration-preflight-reader ()
  "A missing public name must fail before any reader compilation."
  (let ((nelisp-standalone--reader-builtins
         (remove "makunbound" nelisp-standalone--reader-builtins))
        compiled)
    (cl-letf (((symbol-function 'nelisp-standalone--reader-units)
               (lambda () (setq compiled t) (error "Compilation entered"))))
      (let ((failure (should-error (nelisp-standalone-build-reader))))
        (should (string-match-p "Unregistered reader builtin: makunbound"
                                (error-message-string failure)))
        (should-not compiled)))))

(ert-deftest nelisp-standalone-v2-pin-copy-is-installed-reader-builtin ()
  (should (member "nelisp--native-pin-copy-v2"
                  nelisp-standalone--reader-builtins))
  (should (equal (assoc "nelisp--native-pin-copy-v2"
                        (nelisp-standalone--builtin-fixed-arities))
                 '("nelisp--native-pin-copy-v2" . 4))))

(ert-deftest nelisp-standalone-registration-preflight-foundation ()
  "The foundation registration table must also contain native contracts."
  (let ((nelisp-standalone--applyfn-bf-builtins
         (remove "makunbound" nelisp-standalone--applyfn-bf-builtins))
        compiled)
    (cl-letf (((symbol-function 'nelisp-standalone--reader-units)
               (lambda () (setq compiled t) (error "Compilation entered"))))
      (let ((failure (should-error (nelisp-standalone-build-reader))))
        (should (string-match-p "Unregistered foundation builtin: makunbound"
                                (error-message-string failure)))
        (should-not compiled)))))

(ert-deftest nelisp-standalone-fixed-arities-match-host-contracts ()
  (let ((bridge-arities
         ;; Private reader bridges have no Emacs subr counterpart.  Their
         ;; accepted/rejected calls are exercised by native runtime suites.
         ;; The gap-buffer, string-interval and equality bridges were added
         ;; after this test was written.
         '(("nelisp--declare-local-special" . 1)
           ("nelisp--clear-string-bytes" . 1)
           ("nelisp--equal-leaf" . 2)
           ("nelisp--string-mark-intervals" . 2)
           ("nelisp--symbol-position-op" . 3)
           ("nelisp--native-pin-copy" . 3)
           ("nelisp--native-pin-copy-v2" . 4)
           ("nelisp--native-pin-eq-slots" . 2)
           ("nelisp--native-unbox-reference" . 3)
           ("nelisp--pow" . 2)
           ("nelisp--sha256-raw" . 1)
           ("nelisp--pbkdf2-sha256" . 4)
           ("ptr-call" . 7)
           ("nelisp--gb-char" . 2) ("nelisp--gb-move" . 2)
           ("nelisp--gb-reserve" . 2) ("nelisp--gb-insert" . 2)
           ("nelisp--gb-column" . 2) ("nelisp--gb-delete" . 3)
           ("nelisp--gb-substring" . 3) ("nelisp--gb-count-nl" . 3)
           ("nelisp--gb-overwrite" . 3) ("nelisp--gb-count-lines" . 3)
           ("nelisp--gb-find-nonascii" . 3) ("nelisp--var-probe" . 3)
           ("nelisp--maphash-step" . 3)
           ("nelisp--syntax-parse-run" . 9)
           ("nelisp--syntax-scan-run" . 4)
           ("nelisp--split-string" . 6) ("nelisp--join-strings" . 2)
           ("nelisp--gb-find-char" . 5) ("nelisp--gb-insert-file" . 5)
           ("nelisp--gb-move-column" . 5)
           ("nelisp--tp-find" . 3) ("nelisp--tp-attach" . 3) ("nelisp--tp-span" . 4) ("nelisp--tp-seek" . 7))))
    (dolist (contract (nelisp-standalone--builtin-fixed-arities))
      (if (assoc (car contract) bridge-arities)
          (should (= (cdr contract)
                     (cdr (assoc (car contract) bridge-arities))))
        ;; Unknown names still fail instead of silently dropping host coverage.
        (should (equal (func-arity (intern (car contract)))
                       (cons (cdr contract) (cdr contract))))))
    ;; Native-only entries have no GNU subr counterpart.  Compare their
    ;; expected arities with the effective standalone reader contracts so
    ;; bridge entries cannot silently remain unexercised when absent from the
    ;; shared prelude table.
    (let ((effective-arities (nelisp-standalone--builtin-arities)))
      (dolist (bridge bridge-arities)
        (let ((contract (assoc (car bridge) effective-arities)))
          (should (equal contract
                         (list (car bridge) (cdr bridge) (cdr bridge)))))))))

(ert-deftest nelisp-standalone-fixed-arity-registers-ptr-call-contract ()
  "The reader's indirect call validates address plus six native arguments."
  (should (equal (assoc "ptr-call" (nelisp-standalone--builtin-fixed-arities))
                 '("ptr-call" . 7))))

(defvar nelisp-standalone-test--arity-side-effect nil)

(ert-deftest nelisp-standalone-fixed-arities-are-nonexecuting-literals ()
  (let ((nelisp-standalone-test--arity-side-effect nil))
    (should (equal (nelisp-standalone--parse-fixed-arities
                    "(defconst nelisp--builtin-fixed-arities '((1 car) (2 cons)))")
                   '(("car" . 1) ("cons" . 2))))
    (dolist (text '("(defconst nelisp--builtin-fixed-arities (progn (setq nelisp-standalone-test--arity-side-effect t) '((1 car))))"
                    "(defconst nelisp--builtin-fixed-arities '((1 car car)))"
                    "(defconst nelisp--builtin-fixed-arities '((1 car) (2 car)))"
                    "(defconst nelisp--builtin-fixed-arities '((-1 car)))"
                    "(defconst nelisp--builtin-fixed-arities '((1 :car)))"
                    "(defconst nelisp--builtin-fixed-arities nil)"
                    "(defconst nelisp--builtin-fixed-arities '((1 car)))\n(defconst nelisp--builtin-fixed-arities '((2 cons)))"))
      (should-error (nelisp-standalone--parse-fixed-arities text)))
    (should-not nelisp-standalone-test--arity-side-effect)
    (eval '(setq nelisp-standalone-test--arity-side-effect t))
    (should nelisp-standalone-test--arity-side-effect)))

(ert-deftest nelisp-standalone-target/native-frame-fixture-isolation ()
  (load (expand-file-name "test/nelisp-native-frame-kind-build.el"
                          nelisp-standalone--repo-root) nil t)
  (let ((process-environment (copy-sequence process-environment))
        (default-directory (expand-file-name ".." nelisp-standalone--repo-root))
        (builtins nelisp-standalone--reader-builtins)
        called)
    (setenv "NELISP_FRAME_BASELINE_SOURCE" nil)
    (cl-letf (((symbol-function 'nelisp-standalone-build-reader)
               (lambda ()
                 (setq called t)
                 (should (member "frame-test-capture" nelisp-standalone--reader-builtins))
                 'fixture)))
      (dolist (output '(nil "" "target/nelisp" "target/../target/nelisp"))
        (setenv "NELISP_STANDALONE_READER_OUTPUT" output)
        (should-error (nelisp-native-frame-kind-test-build)))
      (should-not called)
      (setenv "NELISP_STANDALONE_READER_OUTPUT" "target/nelisp-native-frame-kinds")
      (should (eq (nelisp-native-frame-kind-test-build) 'fixture))
      (should (eq nelisp-standalone--reader-builtins builtins)))))

(ert-deftest nelisp-standalone-target/n5-deep-dispatch-walk ()
  (let* ((pattern '(syscall-direct (wf_argval args 0) (wf_argval args 1)
                                  (wf_argval args 2) (wf_argval args 3)
                                  (wf_argval args 4) (wf_argval args 5)
                                  (wf_argval args 6)))
         (source (make-list 1800 pattern))
         (actual (nelisp-standalone--n5-syscall-dispatch source)))
    (should (= (length actual) 1800))
    (dolist (node actual)
      (should (eq (car node) 'nl_os_interpreted_syscall))
      (should (eq (cdr node) (cdr pattern))))
    (should (eq (caar source) 'syscall-direct))
    (should (equal (nelisp-standalone--n5-syscall-dispatch
                    (cons pattern '(syscall-direct different)))
                   (cons (cons 'nl_os_interpreted_syscall (cdr pattern))
                         '(syscall-direct different))))))

(defun nelisp-standalone-target-test--syscall-numbers (compiler names)
  "Return the numbers that COMPILER's kernel headers give the calls NAMES.
A name that the headers lack gives nil."
  (with-temp-buffer
    (insert "#include <asm/unistd.h>\n")
    (dolist (name names) (insert (format "answer __NR_%s\n" name)))
    (let ((status (call-process-region nil nil compiler t t nil
                                       "-E" "-P" "-x" "c" "-"))
          (numbers nil))
      (should (equal status 0))
      (goto-char (point-min))
      (while (re-search-forward "^answer \\(.*\\)$" nil t)
        (push (and (string-match-p "\\`[0-9]+\\'" (match-string 1))
                   (string-to-number (match-string 1)))
              numbers))
      (nreverse numbers))))

(ert-deftest nelisp-standalone-target/linux-aarch64-syscall-numbers ()
  "Both number columns of the table are what the kernel headers say."
  (skip-unless (and (executable-find "gcc")
                    (executable-find "aarch64-linux-gnu-gcc")
                    (string-prefix-p "x86_64" system-configuration)))
  (let ((names '("write" "open" "close" "lseek" "mmap" "munmap" "ioctl" "pwrite64" "getpid" "clone" "clone" "fork" "exit"
                 "pivot_root" "mount" "gettid" "exit_group" "unshare")))
    (should (equal (mapcar #'car nelisp-standalone--linux-aarch64-syscall-table)
                   (nelisp-standalone-target-test--syscall-numbers "gcc" names)))
    (should (equal (mapcar (lambda (row) (nth 2 row))
                           nelisp-standalone--linux-aarch64-syscall-table)
                   ;; arm64 has no fork and no open; clone and openat do their work.
                   (nelisp-standalone-target-test--syscall-numbers
                    "aarch64-linux-gnu-gcc"
                    (cl-substitute "openat" "open"
                                   (cl-substitute "clone" "fork" names :test #'equal)
                                   :test #'equal))))))

(ert-deftest nelisp-standalone-target/linux-aarch64-syscall-walk ()
  (let* ((call '(syscall-direct 9 0 n 3 34 -1 0))
         (source `(seq (defun f (n) ,call (syscall-direct 57 fd 0 0 0 0 0)
                         (syscall-direct 57 0 0 0 0 0 0)
                         (syscall-direct 56 -100 path 0 0 0 0)
                         (syscall-direct 56 768 sp 0 0 0 0)
                         (syscall-direct 2 path 2 0 0 0 0)
                         (syscall-direct nr 9 0 0 0 0 0))
                       . ,(make-list 3000 call)))
         (copy (copy-tree source)))
    (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
               (lambda (&rest _) 'linux-aarch64)))
      (let ((actual (nelisp-standalone--linux-aarch64-syscalls source)))
        (should (equal source copy))
        (should (equal (nth 1 actual)
                       '(defun f (n) (syscall-direct 222 0 n 3 34 -1 0)
                          (syscall-direct 57 fd 0 0 0 0 0)
                          (syscall-direct 220 17 0 0 0 0 0)
                          (syscall-direct 56 -100 path 0 0 0 0)
                          (syscall-direct 220 331520 sp 0 0 0 0)
                          (syscall-direct 56 -100 path 2 0 0 0)
                          (syscall-direct nr 9 0 0 0 0 0))))
        (should (equal (car (last actual)) '(syscall-direct 222 0 n 3 34 -1 0)))
        ;; Doing it twice changes nothing more.
        (should (equal actual (nelisp-standalone--linux-aarch64-syscalls actual)))))
    (dolist (target '(linux-x86_64 macos-aarch64 windows-x86_64))
      (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
                 (lambda (&rest _) target)))
        (should (eq source (nelisp-standalone--linux-aarch64-syscalls source)))))))

(ert-deftest nelisp-standalone-target-reload-refuses-frozen-capabilities ()
  "Mutable GC dispatch cannot receive a source-frozen closure capability."
  (let ((process-environment (copy-sequence process-environment)) (called nil))
    (setenv "NELISP_RUNTIME_RELOAD" "1")
    (cl-letf (((symbol-function 'nelisp-native-rooted-startup-evidence-build)
               (lambda (&rest _) (setq called t) (error "unexpected frozen proof"))))
      (let ((source (nelisp-standalone--rooted-protocol-startup-src nil)))
        (should-not called)
        (should (string-match-p "source-frozen native capabilities unavailable" source))
        (should-not (string-match-p "(provide " source))))))

(ert-deftest nelisp-standalone-target-production-keeps-frozen-proofs ()
  "The production path still builds every existing authenticated proof."
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "NELISP_RUNTIME_RELOAD" "0")
    (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target) (lambda () 'linux-x86_64))
              ((symbol-function 'nelisp-native-rooted-startup-evidence-build) (lambda (&rest _) "rooted;"))
              ((symbol-function 'nelisp-native-compiler-startup-evidence-build) (lambda (&rest _) "compiler;"))
              ((symbol-function 'nelisp-native-funcall-startup-evidence-build) (lambda (&rest _) "funcall;"))
              ((symbol-function 'nelisp-standalone--native-startup-autoload-src) #'identity))
      (should (equal (nelisp-standalone--rooted-protocol-startup-src nil)
                     "rooted;compiler;funcall;")))))

;; Doc 223, "Scanning callee-saved registers": gc-regs.o exists on every target.
(ert-deftest nelisp-standalone-target-gc-regs-unit-shape ()
  "Every target links `nl_gc_scan_regs' and `nl_gc_regs_selftest'; Linux spills the SysV set."
  (dolist (target '(linux-x86_64 windows-x86_64 macos-aarch64 linux-aarch64 windows-aarch64))
    (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target) (lambda () target)))
      (let* ((unit (nelisp-standalone--gc-regs-unit))
             (text (cdr (assq 'text (plist-get unit :sections))))
             (names (mapcar (lambda (s) (plist-get s :name)) (plist-get unit :symbols))))
        (should (equal names '("nl_gc_scan_regs" "nl_gc_regs_selftest")))
        (should (member "nl_gc_conserv_scan"
                        (mapcar (lambda (r) (plist-get r :symbol)) (plist-get unit :relocs))))
        (when (eq target 'linux-x86_64)
          (let ((bytes (append text nil)))
            ;; rbx rbp r12 r13 r14 r15 rcx r11 pushed, then an 8-byte pad: the spilled block
            ;; is 72 bytes, the window the self-test's control scans
            (should (equal (cl-subseq bytes 0 17)
                           '(#x53 #x55 #x41 #x54 #x41 #x55 #x41 #x56 #x41 #x57 #x51 #x41 #x53
                             #x48 #x83 #xec #x08)))
            ;; the self-test loads a sentinel into each of rbx r12 r13 r14 r15
            (dolist (op '((#x48 #xbb) (#x49 #xbc) (#x49 #xbd) (#x49 #xbe) (#x49 #xbf)))
              (should (cl-search op (cl-subseq bytes 48))))
            ;; its control window is lea rsi,[rsp+72]
            (should (cl-search '(#x48 #x8d #x74 #x24 #x48) (cl-subseq bytes 48)))))))))

(ert-deftest nelisp-standalone-target-gc-regs-spill-reaches-the-scan ()
  "A collection scans from the spilled registers, and the scan has a probe mode."
  (cl-labels ((defun-form (name)
                (cl-find-if (lambda (f) (and (eq (car-safe f) 'defun) (eq (cadr f) name)))
                            (cdr nelisp-standalone--gc-source)))
              (mentions (name tree)
                (cond ((eq tree name) t)
                      ((consp tree) (or (mentions name (car tree)) (mentions name (cdr tree))))
                      (t nil))))
    (let ((maybe (defun-form 'nl_gc_conserv_maybe))
          (scan (defun-form 'nl_gc_conserv_scan)))
      (should maybe)
      (should scan)
      (should (mentions 'nl_gc_scan_regs maybe))
      (should (mentions 'nl_gc_regs_calls maybe))
      (should-not (mentions 'nl_gc_conserv_scan maybe))
      (should (mentions 'nl_gc_regs_trace scan))
      (should (mentions 'nl_gc_regs_trace_window scan)))))

;; ---- Doc 235 out-of-image reference rejection in heap-image dumps ----

(defun nelisp-standalone-target-test--build-text ()
  "Return the build script text."
  (with-temp-buffer
    (insert-file-contents (locate-library "nelisp-standalone-build.el"))
    (buffer-string)))

(defun nelisp-standalone-target-test--defun-text (text name)
  "Return TEXT from the DSL defun NAME up to the next 4-space-indented defun."
  (let* ((start (string-match (format "^    (defun %s " (regexp-quote name)) text))
         (end (and start (string-match "^    (defun " text (1+ start)))))
    (should start)
    (substring text start end)))

(ert-deftest nelisp-standalone-target-oor-diag-bss-symbol-exists ()
  "The out-of-image diagnostics BSS symbol is linked and sized."
  (let ((text (nelisp-standalone-target-test--build-text)))
    (should (string-match-p "(nelisp-link-symbol \"nl_oor_diag\"" text))
    (should (string-match-p "`nl_oor_diag' (Doc 235)" text))
    (let ((cls (nelisp-standalone-target-test--defun-text text "nl_fa_field_kind")))
      (should (string-match-p "(data-addr nl_oor_diag)" cls))
      (should (string-match-p "(< (heap-read-u64 (data-addr nl_oor_diag) 0) 8)" cls)))))

(ert-deftest nelisp-standalone-target-oor-to-file-dump-rejects-before-publish ()
  "The copy dump reads the counter before it is reused and never opens the file on failure."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (body (nelisp-standalone-target-test--defun-text
                text "bf_arena_dump_image_to_file_body_w"))
         (read (string-match "(setq oor (heap-read-u64 cout 0))" body))
         (mr (string-match "(bf_arena_mr_chunks" body))
         (zero (string-match "(ptr-write-u64 cout 0 0)" body mr))
         (open (string-match "(nl_os_open_write_truncate cpath)" body)))
    (should (and read mr zero open))
    (should (< read mr zero open))
    (should (string-match-p "(if (> oor 0) -2 (nl_os_open_write_truncate cpath))" body))
    (should (string-match-p "(nl_dump_oor_error_w oor)" body))))

(ert-deftest nelisp-standalone-target-oor-stream-dump-rejects-before-publish ()
  "The stream dump reads pass 3's counter before the final mark clear and writes nothing."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (body (nelisp-standalone-target-test--defun-text
                text "bf_arena_dump_image_stream_body_w"))
         (read (string-match "(setq oor (heap-read-u64 cout 0))" body))
         (fail (string-match "(if (> oor 0) (setq cok 0) 0)" body))
         (write (string-match "(nl_fa_write_all fd hdr 64 0)\\|(setq written (nl_fa_write_all fd hdr 64 0))" body))
         (restore (string-match "bf_arena_inplace_restore_mc" body))
         (signal (string-match "(nl_dump_oor_error_w oor)" body)))
    (should (and read fail write restore signal))
    (should (< read fail write restore signal))))

(ert-deftest nelisp-standalone-target-oor-static-image-range-accepted ()
  "Targets in [0x400000, end of driver BSS) are accepted; everything else is still counted."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (cls (nelisp-standalone-target-test--defun-text text "nl_fa_field_kind"))
         (range (cl-search "(if (< tgt 4194304) 0" cls))
         (end (cl-search "(+ (data-addr nl_empty_vector) 8)" cls))
         (diag (cl-search "(data-addr nl_oor_diag)" cls))
         (count (cl-search "(ptr-write-u64 cout 0 (+ (heap-read-u64 cout 0) 1))" cls)))
    (should (and range end diag count))
    (should (< range end diag count))
    ;; The cout increment appears exactly once and only in the else arm of
    ;; the range test (no other exclusion is added).
    (should (= 1 (with-temp-buffer
                   (insert cls) (goto-char (point-min))
                   (let ((n 0)) (while (search-forward "(ptr-write-u64 cout 0 (+ (heap-read-u64 cout 0) 1))" nil t)
                                  (cl-incf n)) n))))
    (should (cl-search "(if (< tgt ib) 0 (if (< tgt ie) 1 0))" cls))))

(ert-deftest nelisp-standalone-target-oor-counter-not-discarded-unchecked ()
  "Both dump bodies capture the counter into OOR and the helper formats the first offender."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (helper (nelisp-standalone-target-test--defun-text text "nl_dump_oor_error_w")))
    (should (= 2 (with-temp-buffer
                   (insert text) (goto-char (point-min))
                   (let ((n 0)) (while (search-forward "(setq oor (heap-read-u64 cout 0))" nil t)
                                  (cl-incf n)) n))))
    (should (string-match-p "bf_error_w" helper))
    (should (string-match-p "nl_oor_diag" helper))))

;; ---- Doc 235 startup phase clock (nelisp--monotonic-ns / nelisp--boot-phase-ns) ----

(defun nelisp-standalone-target-test--tree-flatten (tree)
  "Return the atoms of TREE in pre-order."
  (cond ((null tree) nil)
        ((consp tree) (append (nelisp-standalone-target-test--tree-flatten (car tree))
                              (nelisp-standalone-target-test--tree-flatten (cdr tree))))
        (t (list tree))))

(defun nelisp-standalone-target-test--phase-marks (tree)
  "Return the (SLOT KIND) of every `nl_boot_phase_mark' call in TREE, in pre-order."
  (let (out)
    (cl-labels ((walk (x)
                  (when (consp x)
                    (when (and (eq (car x) 'nl_boot_phase_mark) (= (length x) 3))
                      (push (list (nth 1 x) (nth 2 x)) out))
                    (while (consp x) (walk (car x)) (setq x (cdr x))))))
      (walk tree))
    (nreverse out)))

(ert-deftest nelisp-standalone-target-monotonic-ns-helper-covers-float-time-arches ()
  "`nl_os_monotonic_ns' is exported next to `nl_os_float_time' on every float-time target."
  (dolist (target '(linux-x86_64 linux-aarch64 macos-aarch64 windows-x86_64))
    (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
               (lambda (&rest _) target)))
      (let* ((unit (nelisp-standalone--float-time-unit))
             (syms (plist-get unit :symbols))
             (names (mapcar (lambda (s) (plist-get s :name)) syms))
             (mono (cl-find "nl_os_monotonic_ns" syms
                            :key (lambda (s) (plist-get s :name)) :test #'equal))
             (text (cdr (assq 'text (plist-get unit :sections)))))
        (should (member "nl_os_float_time" names))
        (should mono)
        (should (> (plist-get mono :value) 0))
        (should (= 0 (% (plist-get mono :value) 16)))
        (should (< (plist-get mono :value) (length text)))))))

(ert-deftest nelisp-standalone-target-monotonic-ns-helper-uses-clock-gettime-syscalls ()
  "The Linux bodies issue clock_gettime (228 on x86_64) and the others report unavailable."
  (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
             (lambda (&rest _) 'linux-x86_64)))
    (let ((text (nelisp-standalone--monotonic-ns-text)))
      (should (cl-search (unibyte-string #xb8 #xe4 #x00 #x00 #x00 #x0f #x05) text))
      (should (cl-search (unibyte-string #xbf #x01 #x00 #x00 #x00) text))
      (should (= (aref text (1- (length text))) #xc3))))
  (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
             (lambda (&rest _) 'linux-aarch64)))
    (let ((text (nelisp-standalone--monotonic-ns-text)))
      (should (= 0 (% (length text) 4)))
      ;; SVC #0 = 0xD4000001, little-endian.
      (should (cl-search (unibyte-string #x01 #x00 #x00 #xd4) text))))
  (dolist (target '(macos-aarch64 windows-x86_64))
    (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
               (lambda (&rest _) target)))
      (should (> (length (nelisp-standalone--monotonic-ns-text)) 0)))))

(ert-deftest nelisp-standalone-target-phase-builtins-registered ()
  "Both phase builtins have a dispatch arm, an arity row and a reader-builtin name."
  (dolist (name '("nelisp--monotonic-ns" "nelisp--boot-phase-ns"))
    (should (cl-some (lambda (arm) (and (consp arm) (equal (car-safe (car arm)) :lit)
                                        (equal (cadr (car arm)) name)))
                     nelisp-standalone--applyfn-bf-arms))
    (should (member name (nelisp-standalone-target-test--tree-flatten
                          nelisp-standalone--reader-builtins))))
  (dolist (sym '(nelisp--monotonic-ns nelisp--boot-phase-ns))
    (should (memq sym (nelisp-standalone-target-test--tree-flatten
                       nelisp-standalone--builtin-arity-ranges)))))

;; Generating the full driver source takes minutes, so the entry-order check
;; reads the build script text instead.
(ert-deftest nelisp-standalone-target-boot-phase-record-points-ordered ()
  "Entry precedes restore precedes reinit in the driver; the cold reinit path marks reinit."
  (with-temp-buffer
    (insert-file-contents (locate-library "nelisp-standalone-build.el"))
    (goto-char (point-min))
    (let* ((start (progn (re-search-forward "^    (defun driver (sp)$") (point)))
           (text (buffer-substring-no-properties start (point-max)))
           (entry (string-match "(nl_boot_phase_mark 0 0)" text))
           (arena (string-match "(arena (nl_arena_init))" text))
           (restored (string-match "(nl_boot_phase_mark 1 1)" text))
           (cold-reinit (string-match "nelisp-standalone--reader-cold-reinit-forms" text))
           (reinit (string-match "(nl_boot_phase_mark 2 0)" text)))
      (should (and entry arena restored cold-reinit reinit))
      (should (< entry arena restored cold-reinit reinit)))))

(ert-deftest nelisp-standalone-target-boot-phase-source-path-marks-after-prelude ()
  "A source boot records restored and reinit after the prelude evaluation, as kind 2."
  (let* ((forms (nelisp-standalone--reader-repl-prelude-forms
                 'fbuf 'src 'cursor 'result 'pool 'out 'ctx 'bsym))
         (flat (nelisp-standalone-target-test--tree-flatten forms))
         (marks (nelisp-standalone-target-test--phase-marks forms)))
    (should (equal marks '((1 2) (2 0))))
    (should (< (cl-position 'nl_eval_source_all flat)
               (cl-position 'nl_boot_phase_mark flat)))))

;; ---- Doc 237 no-GC ownership regions (structural) ----

(defconst nelisp-standalone-target-test--region-prims
  '("nelisp--region-open" "nelisp--region-close" "nelisp--region-move"
    "nelisp--region-live-p" "nelisp--region-size" "nelisp--region-u8-ref"
    "nelisp--region-u8-set" "nelisp--region-i64-ref" "nelisp--region-i64-set"
    "nelisp--region-stats"))

(defun nelisp-standalone-target-test--region-defun-text (name)
  "Return the source text of the DSL defun NAME in the build script."
  (with-temp-buffer
    (insert-file-contents (locate-library "nelisp-standalone-build.el"))
    (goto-char (point-min))
    (unless (re-search-forward (format "^    (defun %s " (regexp-quote name)) nil t)
      (error "defun %s not found" name))
    (let ((start (match-beginning 0)))
      (if (re-search-forward "^    \\((defun \\|;; \\)" nil t)
          (buffer-substring-no-properties start (match-beginning 0))
        (buffer-substring-no-properties start (point-max))))))

(ert-deftest nelisp-standalone-target-region-primitives-dispatched ()
  "All ten region primitives have a word arm, an arity row and a reader-builtin name."
  (dolist (name nelisp-standalone-target-test--region-prims)
    (should (cl-some (lambda (arm) (and (consp arm) (equal (car-safe (car arm)) :lit)
                                        (equal (cadr (car arm)) name)))
                     nelisp-standalone--applyfn-bf-arms))
    (should (member name (nelisp-standalone-target-test--tree-flatten
                          nelisp-standalone--reader-builtins)))
    (should (memq (intern name) (nelisp-standalone-target-test--tree-flatten
                                 nelisp-standalone--builtin-arity-ranges)))))

(ert-deftest nelisp-standalone-target-region-primitives-defined ()
  "Every region primitive has a DSL defun and the table is a BSS symbol."
  (dolist (fn '("nl_region_open_w" "nl_region_close_w" "nl_region_move_w"
                "nl_region_live_p_w" "nl_region_size_w" "nl_region_u8_ref_w"
                "nl_region_u8_set_w" "nl_region_i64_ref_w" "nl_region_i64_set_w"
                "nl_region_stats_w"))
    (should (> (length (nelisp-standalone-target-test--region-defun-text fn)) 20)))
  (with-temp-buffer
    (insert-file-contents (locate-library "nelisp-standalone-build.el"))
    (should (search-forward "(nelisp-link-symbol \"nl_region_table\"" nil t))))

(ert-deftest nelisp-standalone-target-region-handle-validation ()
  "Handle validation compares the live flag and the generation."
  (let ((v (nelisp-standalone-target-test--region-defun-text "nl_region_slot_addr")))
    (should (string-match-p "(logand hw 3) 1" v))
    (should (string-match-p "heap-read-u64 st 24) 1" v))
    (should (string-match-p "heap-read-u64 st 16) (sar h 6)" v))
    (should (string-match-p "logand h 63" v)))
  (dolist (fn '("nl_region_close_w" "nl_region_move_w" "nl_region_size_w"
                "nl_region_u8_ref_w" "nl_region_u8_set_w" "nl_region_i64_ref_w"
                "nl_region_i64_set_w"))
    (should (string-match-p "nl_region_slot_addr hw"
                            (nelisp-standalone-target-test--region-defun-text fn)))))

(ert-deftest nelisp-standalone-target-region-access-bounds-checked ()
  "Byte access is bounded by the size, word access by size/8, both against negatives."
  (let ((idx (nelisp-standalone-target-test--region-defun-text "nl_region_index")))
    (should (string-match-p "(< i 0)" idx))
    (should (string-match-p "(>= i lim)" idx))
    (should (string-match-p "bf_args_out_of_range hw iw" idx)))
  (dolist (fn '("nl_region_u8_ref_w" "nl_region_u8_set_w"))
    (should (string-match-p "nl_region_index hw st iw (heap-read-u64 st 8)"
                            (nelisp-standalone-target-test--region-defun-text fn))))
  (dolist (fn '("nl_region_i64_ref_w" "nl_region_i64_set_w"))
    (should (string-match-p "nl_region_index hw st iw (sar (heap-read-u64 st 8) 3)"
                            (nelisp-standalone-target-test--region-defun-text fn))))
  (should (string-match-p "(> v 255)"
                          (nelisp-standalone-target-test--region-defun-text "nl_region_u8_set_w"))))

(ert-deftest nelisp-standalone-target-region-budgets-checked-before-mmap ()
  "64 slots and 2^28 live bytes are checked before the mmap syscall.
The bound is written as (> (- x 1) 268435455): the DSL linker relocates
literals >= 0x10000000 as arena addresses, so a raw 268435456 operand
compared against the arena base instead of the budget."
  (let* ((open (nelisp-standalone-target-test--region-defun-text "nl_region_open_w"))
         (budget (string-match (regexp-quote "(> (- n 1) 268435455)") open))
         (slot (string-match "nl_region_free_slot" open))
         (mmap (string-match "syscall-direct 9 " open)))
    (should (and budget slot mmap))
    (should (< budget mmap))
    (should (< slot mmap))
    (should (string-match-p (regexp-quote "(> (- (+ live n) 1) 268435455)") open))
    (should-not (string-match-p "[( ]268435456)" open))
    (should (string-match-p "(< n 1)" open))
    (should (string-match-p "(< base 4096)" open)))
  (should (string-match-p "(>= i 64)"
                          (nelisp-standalone-target-test--region-defun-text "nl_region_free_slot"))))

(ert-deftest nelisp-standalone-target-region-close-unmaps-and-invalidates ()
  "Close munmaps, clears the live flag and advances the generation."
  (let ((close (nelisp-standalone-target-test--region-defun-text "nl_region_close_w")))
    (should (string-match-p "syscall-direct 11 " close))
    (should (string-match-p "ptr-write-u64 st 24 0" close))
    (should (string-match-p "ptr-write-u64 st 16 (\\+ (heap-read-u64 st 16) 1)" close))))

(ert-deftest nelisp-standalone-target-region-move-advances-generation ()
  "Move bumps the generation and answers a handle built from the new one."
  (let ((move (nelisp-standalone-target-test--region-defun-text "nl_region_move_w")))
    (should (string-match-p "ptr-write-u64 st 16 (\\+ (heap-read-u64 st 16) 1)" move))
    (should (string-match-p "(\\* (heap-read-u64 st 16) 64)" move))
    (should-not (string-match-p "syscall-direct" move))))

(ert-deftest nelisp-standalone-target-region-signals-use-gnu-conditions ()
  "Errors reuse wrong-type-argument / args-out-of-range / error helpers."
  (let ((wta (nelisp-standalone-target-test--region-defun-text "nl_region_wta_handle")))
    (should (string-match-p "bf_wrong_type_named hw" wta)))
  (should (string-match-p "bf_wrong_type_fixnump"
                          (nelisp-standalone-target-test--region-defun-text "nl_region_open_w")))
  (should (string-match-p "nl_signal_error_literal"
                          (nelisp-standalone-target-test--region-defun-text "nl_region_err2"))))

(ert-deftest nelisp-standalone-runtime-reload-gc-exports ()
  "Only replaceable GC contract entries receive generation names.
Uncontracted helpers remain exported for direct driver references, while
calls between renamed contract bodies stay within the original generation."
  (cl-letf (((symbol-function 'nelisp-standalone--runtime-reload-enabled-p)
             (lambda (&optional _target) t)))
    (let* ((forms (cdr (nelisp-standalone--target-gc-source)))
           (form-named
            (lambda (name)
              (cl-find name forms :key #'cadr :test #'eq)))
           (helper 'nl_gc_coalesce_and_rebuild_freelist)
           (helper-original
            (nelisp-standalone--runtime-reload-gc-original helper))
           (contract-original
            (nelisp-standalone--runtime-reload-gc-original
             'nl_gc_collect_form_boundary))
           (form (funcall form-named contract-original)))
      (should (funcall form-named helper))
      (should-not (funcall form-named helper-original))
      (should (funcall form-named contract-original))
      (should (memq
               (nelisp-standalone--runtime-reload-gc-original 'nl_gc_collect)
               (flatten-tree form))))))

;; --- Bignum division / integer-width / chunked conversion (structural) ---
(defun nelisp-standalone-target-test--build-text ()
  (with-temp-buffer
    (insert-file-contents (locate-library "nelisp-standalone-build.el"))
    (buffer-string)))

(defun nelisp-standalone-target-test--defun-text (text name)
  "Return the source text of DSL defun NAME in TEXT."
  (let ((start (string-match (concat "(defun " (regexp-quote name) " ") text)))
    (should start)
    (with-temp-buffer
      (insert (substring text start))
      (goto-char (point-min))
      (buffer-substring (point-min) (progn (forward-sexp) (point))))))

(ert-deftest nelisp-standalone-target-bignum-division-dispatch ()
  "Big divisors reach Knuth Algorithm D; the unsupported signal is off the valid path."
  (let ((text (nelisp-standalone-target-test--build-text)))
    (dolist (name '("nl_bignum_divstep" "nl_bignum_divrem_knuth" "nl_bignum_divrem_mag"
                    "nl_bignum_div_ints_w" "nl_bignum_div_w" "nl_bignum_div_fold_w"))
      (should (string-match-p (concat "(defun " name " ") text)))
    ;; `/', `%', `mod', floor/ceiling/truncate and the bytecode `%' dispatch to it.
    (should (string-match-p "(nl_bignum_div_fold_w args)" text))
    (should (string-match-p "(nl_bignum_div_ints_w (wf_word_view a) (wf_word_view b) 1)" text))
    (should (string-match-p "(nl_bignum_div2_w args 2)" text))
    (should (string-match-p "(nl_bignum_div2_w args 3)" text))
    (should (string-match-p "(nl_bignum_div2_w args 4)" text))
    ;; Bytecode `%' (opcode 166) and the `%' builtin share `wf_rem_w'.
    (should (string-match-p "((= opcode 166) (wf_rem_w list 0))" text))
    (should (string-match-p "((:u8 \"%\") :word \\. (wf_rem_w args 0))" text))
    (should (string-match-p
             "(nl_bignum_div_ints_w (wf_word_view a) (wf_word_view b) 1)"
             (nelisp-standalone-target-test--defun-text text "wf_rem_w")))
    ;; The condition stays defined, but no dispatch arm signals it any more.
    (should (string-match-p "(defun bf_signal_bignum_division_unsupported " text))
    (should-not (string-match-p "(nl_abi_fail (bf_signal_bignum_division_unsupported)" text))
    (should-not (string-match-p "(seq (bf_signal_bignum_division_unsupported)" text))
    (should-not (string-match-p "nl_bignum_small_divisor_p right" text))))

(ert-deftest nelisp-standalone-target-bignum-integer-width-check ()
  "Bignum result construction and ash check the 65536-bit integer-width; the reader does not (GNU reads over-wide literals)."
  (let ((text (nelisp-standalone-target-test--build-text)))
    (let ((chk (nelisp-standalone-target-test--defun-text text "nl_bignum_checked_write_w")))
      (should (string-match-p "65536" chk))
      (should (string-match-p "bf_signal_overflow_error" chk)))
    (let ((fin (nelisp-standalone-target-test--defun-text text "nl_bignum_finish_w")))
      (should (string-match-p "nl_bignum_checked_write_w" fin)))
    (let ((ash (nelisp-standalone-target-test--defun-text text "nl_bignum_ash_general_w")))
      (should (string-match-p "65536" ash))
      (should (string-match-p "bf_signal_overflow_error" ash)))
    (dolist (r '("nl_read_int_or_bignum_w" "nl_read_radix_or_bignum_w"))
      (should-not (string-match-p "nl_bignum_checked_write_w"
                                  (nelisp-standalone-target-test--defun-text text r))))))

(ert-deftest nelisp-standalone-target-bignum-round-division-mode-exists ()
  "Division mode 5 (round, half to even) exists in `nl_bignum_div_ints_w'.
Two-argument `round' is defined in the prelude and is not yet dispatched to it."
  (let ((text (nelisp-standalone-target-test--build-text)))
    (should (string-match-p "5 round (half to even) quotient" text))))

(ert-deftest nelisp-standalone-target-bignum-chunked-conversion ()
  "Printing divides by 10^9 per pass and the reader accumulates 9 digits per pass."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (pr (nelisp-standalone-target-test--defun-text text "m5_push_bignum"))
         (rd (nelisp-standalone-target-test--defun-text text "nl_read_int_or_bignum_w")))
    (should (string-match-p "nl_bignum_extract_chunks" pr))
    (should-not (string-match-p "nl_bignum_extract_digits" pr))
    (should (string-match-p "1000000000" (nelisp-standalone-target-test--defun-text text "nl_bignum_extract_chunks")))
    (should (string-match-p "(mod dcount 9)" rd))
    (should (string-match-p "mulk" rd))))

(provide 'nelisp-standalone-target-test)

;;; nelisp-standalone-target-test.el ends here

;; ---- S7.2 allocation size failures signal instead of aborting ----
(ert-deftest nelisp-standalone-target-alloc-size-helper-signals-gnu-error ()
  "The helper signals GNU's catchable (error \"Memory exhausted...\")."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (h (nelisp-standalone-target-test--defun-text text "bf_signal_alloc_exhausted")))
    (should (string-match-p "(nl_signal_error_literal buf 55)" h))
    (should-not (string-match-p "nl_os_alloc_fail" h))))

(ert-deftest nelisp-standalone-target-alloc-size-make-vector-no-abort ()
  "make-vector's size bound signals and no longer calls the aborting path."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (b (nelisp-standalone-target-test--defun-text text "bf_make_vector_w"))
         (chk (string-match "536870907 536870909" b))
         (sig (string-match "(bf_signal_alloc_exhausted)" b))
         ;; Every allocation sized by N: the uninitialised block and the
         ;; generic vector.
         (allocs (mapcar (lambda (form) (string-match (regexp-quote form) b))
                         '("(nl_alloc_vector_uninit n)" "(vector-make n out)"))))
    (should (and chk sig (cl-every #'identity allocs)))
    (should (< chk sig))
    (dolist (alloc allocs)
      (should (< sig alloc)))
    (should-not (string-match-p "nl_os_alloc_fail" b))))

(ert-deftest nelisp-standalone-target-alloc-size-make-string-checked-before-reserve ()
  "make-string compares the overflow-safe size before nl_string_new."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (b (nelisp-standalone-target-test--defun-text text "m5_make_repeated_string"))
         (ov (string-match "bf_signal_string_overflow" b))
         (ex (string-match "(> n (/ 4294967296 w))" b))
         (new (string-match "(nl_string_new 0 bytes unibyte)" b)))
    (should (and ov ex new))
    (should (< ov ex new))
    (should (string-match-p "bf_signal_alloc_exhausted" b))))

(ert-deftest nelisp-standalone-target-alloc-size-make-bool-vector-checked-before-reserve ()
  "make-bool-vector bounds the bit count before nl_alloc_bool_vector_w."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (b (nelisp-standalone-target-test--defun-text text "bf_make_bool_vector_w"))
         (ex (string-match (regexp-quote "(> (- (nl_word_payload len_ptr) 1) 34359738367)") b))
         (sig (string-match "bf_signal_alloc_exhausted" b))
         (al (string-match "(nl_alloc_bool_vector_w" b)))
    (should (and ex sig al))
    (should (< ex sig al))))

;; ---- S2.5 post-pass image verification walk ----
(ert-deftest nelisp-standalone-target-oor-verify-walk-word-check ()
  "The per-word check mirrors the walk's acceptance rules and records offenders."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (w (nelisp-standalone-target-test--defun-text text "nl_dump_verify_word")))
    (should (string-match-p "(if (= (logand w 1) 1) 0" w))
    (should (string-match-p "(if (< tg 4096) 0" w))
    (should (string-match-p "(if (< tg lim) 0" w))
    (should (string-match-p "(if (< tg 4194304) 0" w))
    (should (string-match-p (regexp-quote "(+ (data-addr nl_empty_vector) 8)") w))
    (should (string-match-p "(data-addr nl_oor_diag)" w))))

(ert-deftest nelisp-standalone-target-oor-verify-walk-block-recognizer ()
  "Only exactly-sized vector/record boxes are scanned; raw blocks are skipped."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (b (nelisp-standalone-target-test--defun-text text "nl_dump_verify_block")))
    (should (string-match-p "(= tag 8)" b))
    (should (string-match-p "(= tag 12)" b))
    (should (string-match-p "(= tag 17)" b))
    (should (string-match-p "(= tag 18)" b))
    (should (string-match-p "(> cnt (sar bt 3)) 0" b))
    (should (string-match-p "nl_dump_verify_word" b))))

(ert-deftest nelisp-standalone-target-oor-verify-walk-stream-before-publish ()
  "The stream dump verifies after pass 3 and before it writes anything."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (body (nelisp-standalone-target-test--defun-text
                text "bf_arena_dump_image_stream_body_w"))
         (read (string-match "(setq oor (heap-read-u64 cout 0))" body))
         (ver (string-match (regexp-quote "(nl_dump_verify_walk (+ ctotal isz))") body))
         (fail (string-match "(if (> oor 0) (setq cok 0) 0)" body))
         (write (string-match "(nl_fa_write_all fd hdr 64 0)\\|(setq written (nl_fa_write_all fd hdr 64 0))" body)))
    (should (and read ver fail write))
    (should (< read ver fail write))
    (let ((walk (nelisp-standalone-target-test--defun-text text "nl_dump_verify_walk")))
      (should (string-match-p "(heap-read-u64 st 304)" walk))
      (should (string-match-p "(heap-read-u64 st 448)" walk)))))

(ert-deftest nelisp-standalone-target-oor-verify-walk-to-file-before-open ()
  "The copy dump verifies the copied blocks before the file is opened."
  (let* ((text (nelisp-standalone-target-test--build-text))
         (body (nelisp-standalone-target-test--defun-text
                text "bf_arena_dump_image_to_file_body_w"))
         (read (string-match "(setq oor (heap-read-u64 cout 0))" body))
         (ver (string-match (regexp-quote "(nl_dump_verify_flat dest slen (+ slen isz))") body))
         (mr (string-match "(bf_arena_mr_chunks" body))
         (open (string-match "(nl_os_open_write_truncate cpath)" body)))
    (should (and read ver mr open))
    (should (< read ver mr open))))
