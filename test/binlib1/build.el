;;; build.el --- Build the C test fixtures -*- lexical-binding: t; -*-

(require 'nelisp-library)

(defconst binlib1-exports
  '((:name binlib_sum :function sum :args (i64 i64) :return i64)
    (:name signed8 :args (i8) :return i64)
    (:name unsigned8 :args (u8) :return u64)
    (:name signed16 :args (i16) :return i64)
    (:name unsigned16 :args (u16) :return u64)
    (:name signed32 :args (i32) :return i64)
    (:name unsigned32 :args (u32) :return u64)
    (:name unsigned64 :args (u64) :return u64)
    (:name identity_pointer :function identity-pointer :args (pointer) :return pointer)
    (:name discard :args () :return void)
    (:name scale :args (double double) :return double)
    (:name word_value :function word-value :args () :return i64)
    (:name call_host :function call-host :args (i64) :return i64)))

(defun binlib1-build-relocatable (target kind output)
  (nelisp-library-build
   (list :name "arith" :target target :kind kind :output output
         :sources (list (expand-file-name "arith.el" (getenv "BINLIB1_FIXTURES")))
         :exports binlib1-exports :version "1.2.3")))

(defun binlib1-build-shared (target source imports output)
  (nelisp-library-build
   (list :name "arith" :target target :kind 'shared :output output :sources (list source)
         :imports imports :version "1.2.3"
         :exports '((:name evaluate :args (i64) :return i64)))))

(defun binlib1-build-dll (output)
  (nelisp-library-build
   (list :name "arith" :target 'windows-x86_64 :kind 'shared :output output
         :sources (list (expand-file-name "windows-shared.el" (getenv "BINLIB1_FIXTURES")))
         :imports '(("KERNEL32.dll" GetCurrentProcessId))
         :exports '((:name evaluate :args (i64) :return i64)
                    (:name fault :args (pointer) :return u64)
                    (:name answer :args () :return i64)))))

(defun binlib1-build-executable (subsystem output &rest options)
  "Build the test program for SUBSYSTEM as OUTPUT, with an icon made here."
  (let ((icon (make-temp-file "binlib1-" nil ".ico"))
        (coding-system-for-write 'no-conversion))
    (unwind-protect
        (progn
          ;; One 16x16 32-bit image: directory, BITMAPINFOHEADER, pixels, mask.
          (write-region
           (concat (unibyte-string 0 0 1 0 1 0 16 16 0 0 1 0 32 0 #x68 4 0 0 22 0 0 0
                                   40 0 0 0 16 0 0 0 32 0 0 0 1 0 32 0)
                   (make-string 24 0)
                   (apply #'concat (make-list 256 (unibyte-string 32 96 200 255)))
                   (make-string 64 0))
           nil icon nil 'silent)
          (nelisp-library-build
           (append options
                   (list :name "program" :target 'windows-x86_64 :kind 'executable :entry 'main
                         :subsystem subsystem :icon icon :output output :version "1.2.3"
                         :sources (list (expand-file-name "program.el" (getenv "BINLIB1_FIXTURES")))
                         :imports '(("KERNEL32.dll" FindResourceW))))))
      (delete-file icon))))
