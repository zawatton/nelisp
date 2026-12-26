;;; nelisp-cold-fixed-base-test.el --- Doc 242 S2 fixed arena base + mmap cold-load  -*- lexical-binding: t; -*-

;;; Commentary:

;; Structural checks on the generator (read as text): chunk 0 and the intern
;; region are reserved at fixed bases with MAP_FIXED_NOREPLACE and a
;; kernel-chosen fallback, the writer pre-biases the image to those bases,
;; the loader maps the content without relocating when the bases match, the
;; force-relocate switch is read, and only the current Linux trailer is accepted.

;;; Code:

(require 'ert)
(require 'subr-x)
(require 'nelisp-standalone-build)

(defconst nelisp-cold-fixed-base-test--script
  (expand-file-name "../scripts/nelisp-standalone-build.el"
                    (file-name-directory
                     (or load-file-name buffer-file-name default-directory))))

(defun nelisp-cold-fixed-base-test--defun (name &optional after)
  "Return the source text of DSL defun NAME at any indentation, or nil.
When AFTER is a string, search only after its first occurrence (to skip
target-neutral stubs of the same name)."
  (with-temp-buffer
    (insert-file-contents nelisp-cold-fixed-base-test--script)
    (when after (search-forward after nil t))
    (when (re-search-forward (format "^ *(defun %s " (regexp-quote name)) nil t)
      (let ((start (match-beginning 0)))
        (goto-char (match-end 0))
        (let ((end (if (re-search-forward "^ *(defun " nil t)
                       (match-beginning 0)
                     (point-max))))
          (buffer-substring-no-properties start end))))))

(defun nelisp-cold-fixed-base-test--file ()
  (with-temp-buffer
    (insert-file-contents nelisp-cold-fixed-base-test--script)
    (buffer-string)))

(defun nelisp-cold-fixed-base-test--has (text &rest needles)
  (and text (cl-every (lambda (s) (string-search s text)) needles)))

(ert-deftest nelisp-cold-fixed-base-reserves-with-noreplace-and-fallback ()
  (let ((f (nelisp-cold-fixed-base-test--file))
        (fx (nelisp-cold-fixed-base-test--defun
             "nl_os_alloc_fixed" "(defun nelisp-standalone--linux-alloc-chunk-form"))
        (first (nelisp-cold-fixed-base-test--defun
                "nl_os_alloc_first" "(defun nelisp-standalone--linux-alloc-chunk-form"))
        (ireg (nelisp-cold-fixed-base-test--defun "nl_intern_region_init")))
    (should (nelisp-cold-fixed-base-test--has
             f "nelisp-standalone--cold-fixed-base ()" "#x2000000000 #x200000000000))"
             "nelisp-standalone--cold-fixed-ib ()" "(+ (nelisp-standalone--cold-fixed-base) #x40000000)"
             "(nl_os_alloc_first ,(nelisp-standalone--cold-fixed-base) ,size)"))
    ;; 1048610 = MAP_PRIVATE|MAP_ANONYMOUS|MAP_FIXED_NOREPLACE
    (should (nelisp-cold-fixed-base-test--has
             fx "(syscall-direct 9 addr size 3 1048610 -1 0)" "(syscall-direct 11 p size"
             "(= p addr)"))
    ;; fallback to the kernel-chosen chunk
    (should (nelisp-cold-fixed-base-test--has first "nl_os_alloc_fixed" "(nl_os_alloc_chunk size)"))
    (should (nelisp-cold-fixed-base-test--has
             ireg "(nl_os_alloc_fixed ,(nelisp-standalone--cold-fixed-ib)"
             "(syscall-direct 9 0 ,(nelisp-intern-layout :intern-bytes) 3 34 -1 0)"))))

(ert-deftest nelisp-cold-fixed-base-writer-prebiases-content-and-intern ()
  (let ((w (nelisp-cold-fixed-base-test--defun "bf_arena_dump_image_stream_body_w"))
        (b (nelisp-cold-fixed-base-test--defun "nl_cold_bias_file"))
        (sp (nelisp-cold-fixed-base-test--defun "nl_cold_sparse_write")))
    ;; Linux x86_64 open(2) is syscall 2 (5 is fstat; 5 is open only on macOS).
    (should (nelisp-cold-fixed-base-test--has b "(syscall-direct 2 cpath 2 0 0 0 0)"))
    (should (nelisp-cold-fixed-base-test--has
             w "(nl_cold_bias_file cpath tbl tlen ctotal ib"
             "(nl_cold_sparse_write fd ib isz (- ,(nelisp-standalone--cold-fixed-ib) ib))"
             "(ptr-write-u64 hdr 64 ,nelisp-standalone--cold-mapped-magic)"))
    (should (nelisp-cold-fixed-base-test--has
             b "(syscall-direct 9 0 len 3 1 fd ,(nelisp-standalone--cold-page))"
             ",(+ (nelisp-standalone--cold-fixed-base) 1024)"
             ",(nelisp-standalone--cold-fixed-ib)" "(> (+ f 8) ctotal)"))
    (should (nelisp-cold-fixed-base-test--has sp "(+ w1 bias)"))))

(ert-deftest nelisp-cold-fixed-base-loader-fast-path-maps-and-skips-relocation ()
  (let ((ld (nelisp-cold-fixed-base-test--defun "nl_cold_load_arena"))
        (rc (nelisp-cold-fixed-base-test--defun "nl_cold_read_content")))
    (should (nelisp-cold-fixed-base-test--has
             ld "(= base fixb) (= ib fixi)" "(nl_cold_read_content fd base ds slen fco fast (+ slots-off slots-len) ib)"
             "(if (= fast 1) 1" "nl_cold_reloc_rebase"
             "(if (= fast 1) 0"))
    ;; The fixed-base path checks the relocation header without reading the stream.
    (should (nelisp-cold-fixed-base-test--has ld "(nl_cold_read_mapped_relocations fd tbl tlen slots-off fast)"))
    ;; 18 = MAP_PRIVATE|MAP_FIXED over whole pages of the content
    (should (nelisp-cold-fixed-base-test--has
             rc "(syscall-direct 9 (+ base ,(nelisp-standalone--cold-page)) l 3 18 fd (+ fco head))"
             "(+ (nl_boot_application_origin) (+ fco head))"
             "(= sz image-end)" "(= sz (+ image-end 32))"
             "(nl_artifact_image_footer_p fd ib image-end)"))))

(ert-deftest nelisp-cold-fixed-base-force-relocate-switch-is-read ()
  (let ((fr (nelisp-cold-fixed-base-test--defun "nl_cold_force_reloc_p"))
        (ld (nelisp-cold-fixed-base-test--defun "nl_cold_load_arena")))
    (should (nelisp-cold-fixed-base-test--has
             fr "nelisp-standalone--cold-cstr-equal-form" "NELISP_COLD_FORCE_RELOCATE=1"))
    (should (nelisp-cold-fixed-base-test--has
             ld "(nl_cold_force_reloc_p)" "(nl_cold_move_intern)"))))

(ert-deftest nelisp-cold-fixed-base-requires-current-trailer-version ()
  (let ((tv (nelisp-cold-fixed-base-test--defun "nl_cold_trailer_valid_p"))
        (ld (nelisp-cold-fixed-base-test--defun "nl_cold_load_arena"))
        (f (nelisp-cold-fixed-base-test--file)))
    (should (nelisp-cold-fixed-base-test--has
             tv "(/= (heap-read-u64 trl 8) ,(if (nelisp-standalone--cold-mapped-p) nelisp-standalone--cold-mapped-version 4))"))
    (should (nelisp-cold-fixed-base-test--has
             ld "(/= (heap-read-u64 ib0 64) ,nelisp-standalone--cold-mapped-magic)"
             "(/= fco ,(nelisp-standalone--cold-content-off))" "(/= fixi oldib)"
             "(liveonly (if (= (heap-read-u64 trl 8) ,nelisp-standalone--cold-mapped-version) 1 0))"))
    (should (nelisp-cold-fixed-base-test--has
             f "(defun nelisp-standalone--cold-mapped-p ()" "'(linux-x86_64 linux-aarch64)"
             "not a complete version 6 packed image"))))

(ert-deftest nelisp-cold-v6-other-platforms-keep-v4-sparse-reader ()
  (dolist (target '(macos-x86_64 macos-aarch64 windows-x86_64))
    (let* ((nelisp-standalone--target target)
           (forms (nelisp-standalone--reader-cold-source-forms))
           (loader (cl-find 'nl_cold_load_arena forms :key #'cadr))
           (trailer (cl-find 'nl_cold_trailer_valid_p forms :key #'cadr)))
      (should (string-search "(nl_cold_read_intern fd ib isz oldib)" (prin1-to-string loader)))
      (should (string-search "(/= (heap-read-u64 trl 8) 4)" (prin1-to-string trailer)))
      (should-not (cl-find 'nl_cold_map_slots forms :key #'cadr))
      (should-not (cl-find 'nl_cold_write_slots forms :key #'cadr)))))

(defun nelisp-cold-fixed-base-test--header-checks (target)
  (let* ((nelisp-standalone--target target)
         (page (nelisp-standalone--cold-page))
         (forms (nelisp-standalone--reader-cold-source-forms))
         (loader (cl-find 'nl_cold_load_arena forms :key #'cadr))
         (fixed-ib (nelisp-standalone--cold-fixed-ib))
         (fixed-base (nelisp-standalone--cold-fixed-base))
         (size (nelisp-intern-layout :table-bytes))
         (magic nelisp-standalone--cold-mapped-magic)
         (fields `((ib0 . 0) (fco . ,(+ page 1024)) (slen . 4096) (slots-off . ,(* 3 page))
                   (slots-len . ,size) (oldib . ,fixed-ib)
                   (fixi . ,fixed-ib) (fixb . ,fixed-base)))
         (mutations `((nil)
                      ((fco . 4096))
                      ((oldib . 4096))
                      ((fixi . 4096) (oldib . 4096))
                      ((fixb . 4096))
                      ((slots-len . ,(- size 4096)))
                      ((slots-off . ,(1+ (* 3 page))))
                      ((slots-off . ,(if (= page 4096) 8192 page)))
                      ((slots-off . ,(ash 1 35)))))
         (guard
          (cl-labels ((find-guard (form)
                        (when (consp form)
                          (if (eq (car form) 'bad-layout) (cadr form)
                            (or (find-guard (car form)) (find-guard (cdr form)))))))
            (find-guard loader))))
    (should guard)
    (cl-letf (((symbol-function 'heap-read-u64) (lambda (&rest _) magic)))
      (should (= (eval guard fields) 0))
      ;; If a particular predicate is dropped, its own invalid header is
      ;; accepted by the remaining tests. The live-image test checks rejection.
      (cl-loop for change in mutations for index from 0 do
               (setq magic (if (= index 0) #x35425553 nelisp-standalone--cold-mapped-magic))
               (let* ((state (append change fields))
                      (predicates (cdr (cadr guard)))
                      (pruned (cl-loop for predicate in predicates for i from 0
                                       unless (= index i) collect predicate)))
                 (should (= (eval guard state) 1))
                 (should (= (eval `(if (or ,@pruned) 1 0) state) 0)))))))

(ert-deftest nelisp-cold-v6-header-checks-each-field ()
  (nelisp-cold-fixed-base-test--header-checks 'linux-x86_64))

(ert-deftest nelisp-cold-v6-header-checks-each-field-arm64 ()
  (nelisp-cold-fixed-base-test--header-checks 'linux-aarch64))

(ert-deftest nelisp-cold-page-serves-every-page-size ()
  "The mapped extents of an image are aligned for every page size of a target."
  (dolist (row '((linux-x86_64 4096) (linux-aarch64 4096 16384 65536)))
    (let ((nelisp-standalone--target (car row)))
      (dolist (page (cdr row))
        (should (= (mod (nelisp-standalone--cold-page) page) 0))
        (should (= (mod (nelisp-standalone--cold-fixed-base) page) 0))
        (should (= (mod (nelisp-standalone--cold-content-off) page) 1024))))))

(provide 'nelisp-cold-fixed-base-test)
;;; nelisp-cold-fixed-base-test.el ends here
