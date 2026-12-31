;;; nelisp-cold-reloc-pack-test.el --- Doc 241 S3.1 packed relocation section  -*- lexical-binding: t; -*-

;;; Commentary:

;; Structural checks on the cold-image generator: the stream dump writes the
;; relocation table as a sorted delta-varint stream (trailer version 4) unless
;; NELISP_COLD_IMAGE_FORMAT=dense, and the cold loader decodes and relocates in
;; one pass, bounds-checking every decoded field offset.  The generator is read
;; as text; each DSL defun is cut at the next top-level DSL defun.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)

(defconst nelisp-cold-reloc-pack-test--script
  (expand-file-name "../scripts/nelisp-standalone-build.el"
                    (file-name-directory
                     (or load-file-name buffer-file-name default-directory))))

(defun nelisp-cold-reloc-pack-test--defun (name)
  "Return the source text of DSL defun NAME, or nil when absent."
  (with-temp-buffer
    (insert-file-contents nelisp-cold-reloc-pack-test--script)
    (when (re-search-forward (format "^    (defun %s " (regexp-quote name)) nil t)
      (let ((start (match-beginning 0)))
        (goto-char (match-end 0))
        (let ((end (if (re-search-forward "^    (defun " nil t)
                       (match-beginning 0)
                     (point-max))))
          (buffer-substring-no-properties start end))))))

(defun nelisp-cold-reloc-pack-test--count (name)
  (with-temp-buffer
    (insert-file-contents nelisp-cold-reloc-pack-test--script)
    (let ((n 0))
      (while (re-search-forward (format "^ *(defun %s " (regexp-quote name)) nil t)
        (setq n (1+ n)))
      n)))

(defun nelisp-cold-reloc-pack-test--has (text &rest needles)
  (and text (cl-every (lambda (s) (string-search s text)) needles)))

(ert-deftest nelisp-cold-reloc-pack-writer-sorts-and-encodes ()
  (let ((w (nelisp-cold-reloc-pack-test--defun "nl_cold_reloc_pack_write")))
    (should (nelisp-cold-reloc-pack-test--has
             w "1380732981" "nl_os_alloc_chunk" "nl_os_free_chunk"
             "(ptr-write-u8 base (/ f 8)" "(> (+ f 8) ctotal)"
             "(logand val 127)" "(= n tlen)"
             "(* (- i prev) 8)" "(+ 1 tg)"))
    (should (equal (nelisp-cold-reloc-pack-test--count "nl_cold_reloc_pack_write") 1))))

(ert-deftest nelisp-cold-reloc-pack-dump-has-packed-and-dense-paths ()
  (let ((w (nelisp-cold-reloc-pack-test--defun "bf_arena_dump_image_stream_body_w")))
    (should (nelisp-cold-reloc-pack-test--has
             w "(nl_cold_reloc_pack_write fd tbl tlen ctotal)"
             "(nl_fa_write_all fd tbl (* tlen 8) 0)"
             "(ptr-write-u64 trl 8 (if (= dense 1) 2 ,(if (nelisp-standalone--cold-mapped-p) nelisp-standalone--cold-mapped-version 4)))"
             "(+ ,(if (nelisp-standalone--cold-mapped-p) `(if (= dense 1) 64 ,(nelisp-standalone--cold-content-off)) 64) (+ rw (+ ctotal (+ esz 48))))"))))

(ert-deftest nelisp-cold-reloc-pack-loader-decodes-with-bounds-checks ()
  (let ((u (nelisp-cold-reloc-pack-test--defun "nl_cold_reloc_unpack"))
        (r (nelisp-cold-reloc-pack-test--defun "nl_cold_reloc_read"))
        (ld (nelisp-cold-reloc-pack-test--defun "nl_cold_load_arena")))
    (should (nelisp-cold-reloc-pack-test--has
             u "(> (+ f 8) slen)" "(logand val 7)" "(shr val 3)" "(>= nb 5)" "(>= p end)" "(= p end)"
             "(if (< raw slen) (+ ds o) (+ ib (- o slen)))"))
    (should (nelisp-cold-reloc-pack-test--has
             r "1380732981" "(> rsz (* tlen 8))"))
    (should (nelisp-cold-reloc-pack-test--has
             ld "(nl_cold_reloc_read fd tbl tlen)" "(nl_cold_reloc_unpack tbl tlen ds slen ib)"
             "(nl_cold_diag_bad_reloc)" "(/= (heap-read-u64 trl 8) ,(if (nelisp-standalone--cold-mapped-p) nelisp-standalone--cold-mapped-version 4))"))
    (should (equal (nelisp-cold-reloc-pack-test--count "nl_cold_reloc_unpack") 1))))

(ert-deftest nelisp-cold-reloc-pack-loader-verifies-digest-before-relocating ()
  (let* ((ld (nelisp-cold-reloc-pack-test--defun "nl_cold_load_arena"))
         (dig (and ld (string-search "(nl_cold_trailer_valid_p trl trl_n)" ld)))
         (unp (and ld (string-search "(nl_cold_reloc_unpack tbl" ld))))
    (should (and dig unp (< dig unp)))
    (should (string-search "(trl (+ tbl (+ (* tlen 8) 16)))" ld))))


;; Exercise the generated writer, the raw validator, and both packed readers.
;; The C fixture supplies only allocation and write operations for the writer.
(ert-deftest nelisp-cold-reloc-pack-all-classes-native ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (require 'nelisp-standalone-build)
  (let* ((nelisp-standalone--target 'linux-x86_64)
         (cold (nelisp-standalone--reader-cold-source-forms))
         (writer (cl-find 'nl_cold_reloc_pack_write
                          nelisp-standalone--applyfn-fa-file-helpers :key #'cadr))
         (dir (make-temp-file "reloc-classes-" t))
         (obj (expand-file-name "reloc.o" dir))
         (exe (expand-file-name "reloc" dir))
         (fixture (expand-file-name "../test/cold-reloc-tags.c"
                                   (file-name-directory nelisp-cold-reloc-pack-test--script)))
         (nelisp-aot-compiler--object-hidden-boundary-symbols nil))
    (unwind-protect
        (progn
          (should writer)
          (nelisp-aot-compile-to-object
           `(seq
             (defun nl_align_up (n align) (* (/ (+ n (- align 1)) align) align))
             (defun nl_seq2 (a b) b)
             (defun nl_os_alloc_chunk (n) (extern-call test_alloc n))
             (defun nl_os_free_chunk (p n) (extern-call test_free p n))
             (defun nl_fa_write_all (fd p n off) (extern-call test_write fd p n off))
             ,writer
             ,@(mapcar (lambda (name) (or (cl-find name cold :key #'cadr)
                                         (error "Missing cold definition: %s" name)))
                       '(nl_cold_reloc_table_valid_p nl_cold_reloc
                         nl_cold_reloc_unpack nl_cold_reloc_rebase)))
           obj)
          (with-temp-buffer
            (let ((status (call-process "gcc" nil t nil "-O2" "-no-pie"
                                        fixture obj "-o" exe)))
              (unless (= status 0) (message "%s" (buffer-string)))
              (should (= status 0))))
          (with-temp-buffer
            (let ((status (call-process exe nil t nil)))
              (unless (= status 0) (message "%s" (buffer-string)))
              (should (= status 0)))))
      (delete-directory dir t))))

(ert-deftest nelisp-cold-reloc-pack-foreign-layout ()
  (let ((binary (getenv "NELISP_IMAGE_TEST_BIN")))
    (skip-unless (and binary (file-executable-p binary)
                      (file-readable-p (concat binary ".cold"))))
    (let ((bad (make-temp-file "foreign-layout-")))
      (unwind-protect
          (progn
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally (concat binary ".cold") nil 0 128)
              ;; Byte 4 is the low byte of the layout number, above FLAT.
              (goto-char 5)
              (let ((changed (logxor (char-after) 2)))
                (delete-char 1)
                (insert (unibyte-string changed)))
              (let ((coding-system-for-write 'no-conversion))
                (write-region (point-min) (point-max) bad nil 'silent)))
            (with-temp-buffer
              (should (= 1 (call-process "timeout" nil t nil "30s" binary
                                         "--cold-load-from" bad "--eval" "(+ 1 2)")))
              (should (string-search "cold-load rejected (value layout mismatch)"
                                     (buffer-string)))))
        (delete-file bad)))))

(ert-deftest nelisp-cold-reloc-pack-moving-word-edge ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (require 'nelisp-standalone-build)
  (let ((dir (make-temp-file "moving-word-edge-" t))
        (edge (car (read-from-string
                    (nelisp-cold-reloc-pack-test--defun
                     "nl_compact_rw_word_edge")))))
    (unwind-protect
        (dolist (profile '(v1 split-absolute))
          (let* ((nelisp-value-layout-profile profile)
                 (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
                 (obj (expand-file-name "edge.o" dir))
                 (src (expand-file-name "edge.c" dir))
                 (exe (expand-file-name "edge" dir)))
            (nelisp-aot-compile-to-object
             `(seq (defun nl_compact_fwd (base) (if (= base 65536) 131072 0))
                   ,edge) obj)
            (with-temp-file src
              (insert (format "#define SPLIT %d\n" (if (eq profile 'split-absolute) 1 0)))
              (insert "#include <stdint.h>\n#include <assert.h>\nextern uint64_t nl_compact_rw_word_edge(uint64_t *);\nint main(void) {\n  uint64_t words[] = {0, 1, 3, 7, 65536, 65537, 65538, 65539, 65540, 65541, 65542, 65543, 131078};\n  for (unsigned i = 0; i < sizeof(words)/sizeof(words[0]); ++i) {\n    uint64_t old = words[i], tag = old & 7, want = old;\n    if ((old & ~UINT64_C(7)) == 65536 && ((tag & 1) == 0 || (SPLIT && (tag == 3 || tag == 7))))\n      want = 131072 + tag;\n    assert(nl_compact_rw_word_edge(&words[i]) == old);\n    assert(words[i] == want);\n  }\n  return 0;\n}\n"))
            (with-temp-buffer
              (let ((status (call-process "gcc" nil t nil "-O2" "-no-pie"
                                          src obj "-o" exe)))
                (unless (= status 0) (message "%s" (buffer-string)))
                (should (= status 0))))
            (should (= 0 (call-process exe nil nil nil)))))
      (delete-directory dir t))))

(provide 'nelisp-cold-reloc-pack-test)
;;; nelisp-cold-reloc-pack-test.el ends here
