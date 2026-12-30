;;; nelisp-library-test.el --- Export-contract tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-library)

(ert-deftest nelisp-library/export-contract ()
  (let ((source (make-temp-file "nelisp-library-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert "(defun local-add (a b) (+ a b))\n(defun helper () 42)\n"))
          (let* ((exports '((:name c_add :function local-add :args (i16 u16) :return i64)))
                 (spec (list :name "arithmetic" :kind 'object :target 'linux-x86_64
                             :sources (list source) :exports exports :output "arithmetic.o"))
                 (plan (nelisp-library--prepare spec))
                 (unit (nelisp-library--compile (plist-get plan :forms)
                                                (plist-get plan :exports) 'elf))
                 (globals (cl-remove-if-not
                           (lambda (symbol) (eq (plist-get symbol :bind) 'global))
                           (plist-get unit :symbols))))
            (should (equal (mapcar (lambda (symbol) (plist-get symbol :name)) globals)
                           '("c_add")))
            (dolist (bad '(nil
                           ((:name absent :args () :return i64))
                           ((:name c_add :function local-add :args (i64) :return i64))
                           ((:name c_add :function local-add :args (void u16) :return i64))
                           ((:name helper :args () :return i64)
                            (:name helper :args () :return u64))))
              (should-error (nelisp-library--prepare (plist-put (copy-sequence spec) :exports bad))))))
      (delete-file source))))

;; GNU ar pads odd members and the index, and moves long names to a table.
(ert-deftest nelisp-library/archive-equals-gnu-ar ()
  (skip-unless (and (executable-find "ar") (executable-find "ld")
                    ;; The reference is GNU ar; macOS has a BSD ar without `D'.
                    (with-temp-buffer
                      (call-process "ar" nil t nil "--version")
                      (goto-char (point-min))
                      (search-forward "GNU ar" nil t))))
  (let* ((directory (file-name-as-directory (make-temp-file "nelisp-ar-" t)))
         (default-directory directory)
         (coding-system-for-write 'no-conversion)
         (members
          (mapcar
           (lambda (entry)
             (let ((unit (nelisp-aot-compile-to-link-unit
                          (cons 'seq (mapcar (lambda (name) (list 'defun name nil 1)) (cdr entry)))
                          :format 'elf)))
               (list (car entry) (nelisp-library-elf-object-bytes unit)
                     (mapcar #'symbol-name (cdr entry)))))
           '(("a.o" one three) ("a-rather-long-name.o" four) ("fifteen-chars.o" sixth)
             ("another-long-name.o" b)))))
    (unwind-protect
        (progn
          (setq members (append members (list (list "odd.txt" "odd" nil))))
          (dolist (member members) (write-region (nth 1 member) nil (car member) nil 'silent))
          (should (zerop (apply #'call-process "ar" nil nil nil "rcsD" "gnu.a"
                                (mapcar #'car members))))
          (should (equal (nelisp-ar-bytes members) (nelisp-elf-read-file-bytes "gnu.a"))))
      (delete-directory directory t))))

(ert-deftest nelisp-library/shared-symbols ()
  (let* ((unit (nelisp-aot-compile-to-link-unit
                '(seq (defun f (a) (extern-call g (h a))) (defun h (a) a)) :format 'elf))
         (file (make-temp-file "nelisp-so-"))
         (build (lambda (&rest changes)
                  (apply #'nelisp-elf-shared-bytes unit
                         (append changes '(:exports ("f") :imports (("libg.so.1" "g@G_1"))
                                           :soname "libf.so.2" :version "F_2"))))))
    (unwind-protect
        (progn
          (nelisp-library-write-bytes file (funcall build) #o644)
          (should (equal (nelisp-elf-shared-read file) '("libf.so.2" "f")))
          (should-error (funcall build :exports '("absent")))
          (should-error (funcall build :imports nil))
          (should-error (funcall build :imports '(("libg.so.1" "g" "f"))))
          (let* ((bad (copy-tree unit))
                 (reloc (car (plist-get bad :relocs))))
            (setcar (plist-get bad :relocs) (plist-put reloc :section 'rodata))
            (should-error (nelisp-elf-shared-bytes
                           bad :exports '("f") :imports '(("libg.so.1" "g@G_1"))
                           :soname "libf.so.2" :version "F_2")))
          (nelisp-library-write-bytes file "not a library" #o644)
          (should-error (nelisp-elf-shared-read file)))
      (delete-file file))))

(ert-deftest nelisp-library/import-symbols ()
  (should (equal (nelisp-library--imports '(("libc.so.6" memcpy@GLIBC_2.14 "puts")) t)
                 '(("libc.so.6" "memcpy@GLIBC_2.14" "puts"))))
  (dolist (bad '((("libc.so.6" "puts@")) (("libc.so.6" "a-b@V")) (("a" "x@V" "x@W")) (("a" x) ("a" y))))
    (should-error (nelisp-library--imports bad t)))
  (should-error (nelisp-library--imports '(("a.dll" "x@V")))))

(defconst nelisp-library-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defun nelisp-library-test--private-product (entry)
  (require 'nelisp-runtime-library)
  (nelisp-library-runtime-link-unit
   (list
    (nelisp-link-unit-make
     "entry.o" (list (cons 'text (unibyte-string #xe9 0 0 0 0)))
     (list (nelisp-link-symbol entry 0 :section 'text))
     (list (nelisp-link-reloc 1 'pc32 "increment")))
    (nelisp-link-unit-make
     "state.o"
     (list (cons 'text (unibyte-string #x48 #x8b #x05 0 0 0 0
                                       #x48 #x83 #x00 1
                                       #x48 #x8b #x00 #xc3))
           (cons 'data (make-string 8 0)) (cons 'bss 8))
     (list (nelisp-link-symbol "increment" 0 :section 'text)
           (nelisp-link-symbol "state" 0 :section 'bss :type 'object)
           (nelisp-link-symbol "state_pointer" 0 :section 'data :type 'object))
     (list (nelisp-link-reloc 3 'pc32 "state_pointer")
           (plist-put (nelisp-link-reloc 0 'abs64 "state") :section 'data))))
   (list entry)))

(ert-deftest nelisp-library/runtime-private-link ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-prefix-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (let* ((directory (make-temp-file "nl-private-" t))
         (default-directory (file-name-as-directory directory))
         (host (expand-file-name "host" directory))
         (source (expand-file-name "runtime-library-private-link.c"
                                   nelisp-library-test--directory)))
    (unwind-protect
        (progn
          (dolist (product '("product_a" "product_b"))
            (let ((unit (nelisp-library-test--private-product product)))
              (nelisp-library-write-bytes
               (concat product ".h") (nelisp-library-runtime-header product) #o644)
              (should (equal (cl-loop for sym in (plist-get unit :symbols)
                                      when (eq (plist-get sym :bind) 'global)
                                      collect (plist-get sym :name))
                             (list product)))
              (nelisp-library-write-bytes
               (concat "lib" product ".a")
               (nelisp-library-elf-archive-bytes product unit) #o644)
              (nelisp-library-write-bytes
               (concat "lib" product ".so")
               (nelisp-elf-shared-bytes
                unit :exports (list product) :soname (concat "lib" product ".so")
                :version "PRODUCT_1" :nodelete t) #o755)))
          (dolist (libraries '(("./libproduct_a.a" "./libproduct_b.a")
                               ("-DTEST_SHARED" "-ldl")))
            (with-temp-buffer
              (should (zerop (apply #'call-process "gcc" nil t nil
                                    "-Wall" "-Werror" "-I" directory source "-o" host
                                    "-Wl,-rpath,$ORIGIN" libraries)))
              (should (zerop (call-process host nil t nil))))))
      (delete-directory directory t))))

(ert-deftest nelisp-library/runtime-linux-package ()
  (require 'nelisp-runtime-library)
  (let* ((directory (make-temp-file "nl-runtime-package-" t))
         (entries (mapcar (lambda (field) (cons field "fixture_unavailable"))
                          '(call make_integer make_float make_string get_integer
                            get_float get_string release last_error)))
         (abi (nelisp-library-runtime-abi-unit
               "sample" (append '((create . "fixture_create")
                                  (destroy . "fixture_destroy")) entries)))
         (stubs (nelisp-link-unit-from-aot
                 "fixture.o"
                 (nelisp-aot-compile-to-link-unit
                  '(seq (defun fixture_create (_options out)
                          (seq (ptr-write-u64 out 0 0) 8))
                        (defun fixture_destroy (_runtime) 6)
                        (defun fixture_unavailable () 6))
                  :format 'elf)))
         (units (list abi stubs)))
    (unwind-protect
        (let ((shared (nelisp-library-runtime-write-linux "sample" "1.2" units directory)))
          (should (equal (nelisp-elf-shared-read shared)
                         '("libsample.so.1" "sample_runtime")))
          (should (equal (file-symlink-p (expand-file-name "libsample.so" directory))
                         "libsample.so.1"))
          (dolist (name '("libsample.a" "sample.h" "sample.pc"))
            (should (file-exists-p (expand-file-name name directory))))
          (with-temp-buffer
            (insert-file-contents (expand-file-name "sample.pc" directory))
            (should (search-forward "Libs: -L${libdir} -lsample" nil t)))
          (when (and (eq system-type 'gnu/linux)
                     (string-prefix-p "x86_64" system-configuration)
                     (executable-find "gcc"))
            (let ((default-directory (file-name-as-directory directory))
                  (source (expand-file-name "runtime-library-abi.c"
                                            nelisp-library-test--directory)))
              (dolist (link '(("./libsample.a") ("-L." "-lsample")))
                (with-temp-buffer
                  (should (zerop (apply #'call-process "gcc" nil t nil
                                        "-Wall" "-Werror" "-I." source "-o" "host"
                                        "-Wl,-rpath,$ORIGIN" link)))
                  (should (equal (list (call-process (expand-file-name "host") nil t nil)
                                       (buffer-string)) '(0 "")))))))
          (should-error (nelisp-library-runtime-write-linux "bad-name" "1.2" units directory))
          (let ((imported-units
                 (list (nelisp-link-unit-make
                        "accessor.o" (list (cons 'text (unibyte-string #xe9 0 0 0 0)))
                        (list (nelisp-link-symbol "sample_runtime" 0 :section 'text))
                        (list (nelisp-link-reloc 1 'plt32 "getpid"))))))
            (should (equal
                     (nelisp-elf-shared-read
                      (nelisp-library-runtime-write-linux
                       "sample" "1.2" imported-units directory '(("libc.so.6" "getpid"))))
                     '("libsample.so.1" "sample_runtime")))))
      (delete-directory directory t))))

(ert-deftest nelisp-library/runtime-static-targets ()
  (require 'nelisp-runtime-library)
  (let ((symbols '((#x401000 . "static_data")
                   (#x402000 . "static_code")))
        (units (list (list :symbols
                           (list (list :name "static_data" :size 16)
                                 (list :name "static_code" :size 32))))))
    (should
     (equal (nelisp-library-runtime--resolve-map
             (list '(40 #x402004 0) '(8 #x401000 6) '(40 #x402004 0)
                   '(16 #x401008 6) '(24 #x401000 6)) symbols units)
            '((8 static_data 6)
              (16 static_data 14)
              (24 static_data 6)
              (40 static_code 4))))
    (let ((condition (should-error
                      (nelisp-library-runtime--resolve-map
                       (list '(8 #x401010 0)) symbols units))))
      (should (string-match-p "0x401010" (error-message-string condition))))))

(ert-deftest nelisp-library/runtime-image-digest ()
  (require 'nelisp-runtime-library)
  (let* ((digest (make-string 32 #x5a))
         (image (concat "test"
                        (unibyte-string #x4e #x42 #x44 #x47 0 0 0 0
                                        6 0 0 0 0 0 0 0)
                        digest)))
    (should (= (nelisp-library-runtime--image-trailer-offset image digest) 4))
    (should-error
     (nelisp-library-runtime--image-trailer-offset image (make-string 32 #x5b)))))

(provide 'nelisp-library-test)
;;; nelisp-library-test.el ends here
