;;; nelisp-mach-o-image-test.el --- Mach-O images against LLVM's tools  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; No test here runs on macOS.  The expected values come from LLVM: the
;; same input goes through llvm-mc or ld64.lld, and the results are
;; compared, either as bytes or by running both under
;; test/fixtures/macho-emulate.py, a small stand-in for dyld that needs the
;; Python module `unicorn'.  Debian and Ubuntu have the tools in the
;; packages llvm and lld, Unicorn comes from pip.  Tests skip without them,
;; unless NELISP_REQUIRE_MACHO_TOOLS is set.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nelisp-aot-compiler)
(require 'nelisp-static-linker)
(require 'nelisp-mach-o-image)

(defconst nelisp-mach-o-image-test--emulator
  (expand-file-name "fixtures/macho-emulate.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The program that loads and runs images.")

(defun nelisp-mach-o-image-test--need (found what)
  "Return FOUND; skip, or fail under NELISP_REQUIRE_MACHO_TOOLS, if nil.
WHAT names it."
  (cond (found)
        ((getenv "NELISP_REQUIRE_MACHO_TOOLS") (ert-fail (concat "no " what)))
        (t (ert-skip (concat "no " what)))))

(defun nelisp-mach-o-image-test--tool (name)
  "Return the LLVM program NAME, with or without a version suffix."
  (nelisp-mach-o-image-test--need
   (or (executable-find name)
       (cl-some (lambda (v) (executable-find (format "%s-%d" name v)))
                (number-sequence 25 16 -1)))
   name))

(defun nelisp-mach-o-image-test--call (program &rest args)
  "Run PROGRAM with ARGS and return its output; fail when it fails."
  (with-temp-buffer
    (let ((status (apply #'call-process program nil t nil args)))
      (unless (eql status 0)
        (ert-fail (list program args status (buffer-string))))
      (buffer-string))))

(defun nelisp-mach-o-image-test--emulate (&rest args)
  "Run the emulator with ARGS and return its output."
  (let ((python (nelisp-mach-o-image-test--need (executable-find "python3")
                                                "python3")))
    (when (equal (car args) "run")
      (nelisp-mach-o-image-test--need
       (eql 0 (call-process python nil nil nil "-c" "import unicorn"))
       "Python module unicorn"))
    (apply #'nelisp-mach-o-image-test--call python
           nelisp-mach-o-image-test--emulator args)))

(defun nelisp-mach-o-image-test--read (file)
  "Return the bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun nelisp-mach-o-image-test--write (file text)
  "Write the bytes TEXT to FILE and return FILE."
  (let ((coding-system-for-write 'no-conversion))
    (write-region text nil file nil 'silent))
  file)

(defmacro nelisp-mach-o-image-test--in-directory (&rest body)
  "Run BODY in a fresh `default-directory' that holds a libSystem stub."
  (declare (indent 0) (debug t))
  `(let ((default-directory
          (file-name-as-directory (make-temp-file "nelisp-macho-" t))))
     (unwind-protect
         (progn
           (nelisp-mach-o-image-test--write
            "libSystem.tbd"
            (concat "--- !tapi-tbd\ntbd-version: 4\n"
                    "targets: [ arm64-macos ]\n"
                    "install-name: '/usr/lib/libSystem.B.dylib'\n"
                    "current-version: 1\n"
                    "exports:\n  - targets: [ arm64-macos ]\n"
                    "    symbols: [ _abs, _labs, _environ ]\n...\n"))
           ,@body)
       (delete-directory default-directory t))))

(defun nelisp-mach-o-image-test--lld (output &rest args)
  "Link OUTPUT with ld64.lld and ARGS, with chained fixups."
  (apply #'nelisp-mach-o-image-test--call
         (nelisp-mach-o-image-test--tool "ld64.lld")
         "-arch" "arm64" "-platform_version" "macos" "12.0" "12.0"
         "-fixup_chains" "-o" output args)
  output)

(defun nelisp-mach-o-image-test--assemble (output source)
  "Assemble SOURCE for arm64 macOS into the object OUTPUT with llvm-mc."
  (nelisp-mach-o-image-test--write "source.s" source)
  (nelisp-mach-o-image-test--call
   (nelisp-mach-o-image-test--tool "llvm-mc")
   "-triple" "arm64-apple-macos11" "-filetype=obj" "source.s" "-o" output)
  output)

(defconst nelisp-mach-o-image-test--program
  '(seq (defun add (a b) (+ a b))
        (defun twice (x) (extern-call labs (add x x)))
        (defun main () (twice -21)))
  "A program with a local and an imported call.")

(defun nelisp-mach-o-image-test--unit (name sexp)
  "Compile SEXP for macOS into the linker unit NAME."
  (let ((nelisp-aot-compiler--os 'darwin))
    (nelisp-link-unit-from-aot
     name (nelisp-aot-compile-to-link-unit sexp :arch 'aarch64))))

(defun nelisp-mach-o-image-test--object (file sexp)
  "Compile SEXP for macOS into the object FILE."
  (let ((nelisp-aot-compiler--os 'darwin))
    (nelisp-aot-compile-to-object sexp file :arch 'aarch64 :format 'mach-o))
  file)

(defun nelisp-mach-o-image-test--code (&rest words)
  "Return the instruction WORDS as bytes."
  (mapconcat (lambda (w) (nelisp-mach-o-codesign--le-string w 4)) words ""))

(defun nelisp-mach-o-image-test--pointer-unit ()
  "Return a unit with 5000 pointers over three pages, one of them empty.
`get' returns the pointer at a given index of `table'."
  (let ((relocs nil))
    (dotimes (i 5000)
      ;; Leave indexes 2048 to 4095, the second page, without pointers.
      (unless (= 1 (/ i 2048))
        (push (list :section 'data :offset (* 8 i) :type 'abs64
                    :symbol (if (= 0 (% i 7)) "labs" "text0")
                    :addend (if (= 0 (% i 7)) (% i 200) i))
              relocs)))
    (nelisp-link-unit-make
     "pointers"
     (list (cons 'text
                 ;; adrp x1, table; add x1, x1, :lo12:table
                 ;; ldr x0, [x1, x0, lsl #3]; ret
                 (nelisp-mach-o-image-test--code
                  #x90000001 #x91000021 #xF8607820 #xD65F03C0))
           (cons 'data (make-string (* 8 5000) 0)))
     (list (nelisp-link-symbol "get" 0)
           (nelisp-link-symbol "text0" 0)
           (nelisp-link-symbol "table" 0 :section 'data :type 'object))
     (append (list (nelisp-link-reloc 0 'adr-prel-pg-hi21 "table")
                   (nelisp-link-reloc 4 'add-abs-lo12-nc "table"))
             relocs))))

;;;; Code signature

(ert-deftest nelisp-mach-o-codesign-equals-lld ()
  "Signing what ld64.lld linked gives the bytes ld64.lld wrote."
  (nelisp-mach-o-image-test--in-directory
    (nelisp-mach-o-image-test--object "a.o" nelisp-mach-o-image-test--program)
    (dolist (args '(("program" "a.o" "libSystem.tbd")
                    ("a-rather-longer-name.dylib" "-dylib" "a.o"
                     "libSystem.tbd")))
      (apply #'nelisp-mach-o-image-test--lld args)
      (let ((theirs (nelisp-mach-o-image-test--read (car args))))
        (should (equal theirs
                       (nelisp-mach-o-codesign-bytes theirs (car args))))
        (should-not (equal theirs
                           (nelisp-mach-o-codesign-bytes theirs "x")))
        ;; Without an old signature a load command has to be added.
        (apply #'nelisp-mach-o-image-test--lld
               (append args '("-no_adhoc_codesign")))
        (let* ((mine (nelisp-mach-o-codesign-bytes
                      (nelisp-mach-o-image-test--read (car args)) (car args)))
               (again (nelisp-mach-o-codesign-bytes mine (car args))))
          (should (equal mine again))
          (nelisp-mach-o-image-test--write (car args) mine)
          (should (string-prefix-p
                   (car args) (nelisp-mach-o-image-test--emulate
                               "verify" (car args)))))))))

(ert-deftest nelisp-mach-o-codesign-signs-the-fixed-executable ()
  "The older executable writer leaves room for a signature."
  (nelisp-mach-o-image-test--in-directory
    (nelisp-mach-o-write-executable
     "plain" (list :text (nelisp-mach-o-image-test--code #xD2800540 #xD65F03C0)
                   :data (make-string 20 1) :bss-size 9 :machine 'aarch64))
    (nelisp-mach-o-codesign-file "plain")
    ;; Windows keeps no execute bit: `file-modes' answers #o666 there.
    (unless (eq system-type 'windows-nt)
      (should (= #o755 (file-modes "plain"))))
    (should (string-prefix-p "plain" (nelisp-mach-o-image-test--emulate
                                      "verify" "plain")))
    (should (equal "42\n" (nelisp-mach-o-image-test--emulate
                           "run" "-" "plain")))
    ;; The checker is not vacuous: one changed byte is found.
    (let ((bytes (nelisp-mach-o-image-test--read "plain")))
      (nelisp-mach-o-image-test--write
       "plain" (concat (substring bytes 0 9000)
                       (unibyte-string (logxor 1 (aref bytes 9000)))
                       (substring bytes 9001)))
      (should-error (nelisp-mach-o-image-test--emulate "verify" "plain")
                    :type 'ert-test-failed))))

(ert-deftest nelisp-mach-o-codesign-refuses ()
  "Files that can not be signed correctly are refused."
  (let ((image (nelisp-mach-o--build-executable
                (list :text (nelisp-mach-o-image-test--code #xD65F03C0)))))
    (should-error (nelisp-mach-o-codesign-bytes "not Mach-O" "x"))
    (should-error (nelisp-mach-o-codesign-bytes (concat image "tail") "x"))
    (should-error
     (nelisp-mach-o-codesign-bytes
      (nelisp-mach-o--build-bytes
       (list :text (nelisp-mach-o-image-test--code #xD65F03C0)
             :symbols '((:name "f" :section text :bind global))
             :machine 'aarch64))
      "x"))
    ;; Load commands that reach the first section leave no room.
    (should-error
     (nelisp-mach-o-codesign-bytes
      (nelisp-mach-o-codesign--patch
       image (+ 32 72 72 48) (nelisp-mach-o-codesign--le-string 690 4))
      "x"))))

;;;; Object files

(defun nelisp-mach-o-image-test--dump-object (file)
  "Return what llvm-objdump says about the object FILE, as sorted lines.
File offsets are left out, and so are the `ltmp' labels, local symbols
that llvm-mc adds to every section, with the numbers that count them."
  (with-temp-buffer
    (insert (nelisp-mach-o-image-test--call
             (nelisp-mach-o-image-test--tool "llvm-objdump")
             "--macho" "--private-headers" "--syms" "--reloc" file))
    (goto-char (point-min))
    (let ((lines nil))
      (while (re-search-forward
              (rx bol (* " ")
                  (group (or "cmd " "minos " "platform " "ilocalsym "
                             "nextdefsym " "nundefsym "
                             "sectname " "segname " "nreloc "
                             (= 8 hex)
                             "MH_MAGIC_64")
                         (* nonl))
                  eol)
              nil t)
        (let ((line (replace-regexp-in-string
                     "[ \t]+" " " (match-string 1))))
          (unless (string-match-p " ltmp[0-9]+\\'" line)
            (push line lines))))
      (sort lines #'string<))))

(ert-deftest nelisp-mach-o-object-equals-llvm-mc ()
  "An object has the symbols and relocations llvm-mc gives the same source."
  (nelisp-mach-o-image-test--in-directory
    (nelisp-mach-o-image-test--assemble
     "theirs.o"
     (concat
      ".globl _f\n_f:\n bl _labs\n bl _labs+8\n adrp x0, _k@PAGE+16\n"
      " add x0, x0, _k@PAGEOFF+16\n adrp x1, _environ@GOTPAGE\n"
      " ldr x1, [x1, _environ@GOTPAGEOFF]\n ret\n _inner: ret\n"
      ".globl _w\n.weak_definition _w\n_w: ret\n"
      ".section __TEXT,__const\n.p2align 3\n_k: .quad 1, 2, 3\n"
      ".data\n.p2align 3\n.globl _d\n_d: .quad _f+4\n .quad _labs\n"))
    (nelisp-mach-o-write-binary
     "mine.o"
     (list :machine 'aarch64
           :text (nelisp-mach-o-image-test--code
                  #x94000000 #x94000000 #x90000000 #x91000000 #x90000001
                  #xF9400021 #xD65F03C0 #xD65F03C0 #xD65F03C0)
           :rodata (concat (unibyte-string 1) (make-string 7 0)
                           (unibyte-string 2) (make-string 7 0)
                           (unibyte-string 3) (make-string 7 0))
           :data (make-string 16 0)
           ;; The locals are not first here; the writer has to sort.
           :symbols '((:name "d" :section data :value 0 :bind global)
                      (:name "environ" :section undef :bind global)
                      (:name "inner" :section text :value 28 :bind local)
                      (:name "f" :section text :value 0 :bind global)
                      (:name "k" :section rodata :value 0 :bind local)
                      (:name "labs" :section undef :bind global)
                      (:name "w" :section text :value 32 :bind weak))
           :relocs '((:offset 0 :type b26-pc :symbol "labs")
                     (:offset 4 :type b26-pc :symbol "labs" :addend 8)
                     (:offset 8 :type adr-prel-pg-hi21 :symbol "k" :addend 16)
                     (:offset 12 :type add-abs-lo12-nc :symbol "k" :addend 16)
                     (:offset 16 :type adr-got-page :symbol "environ")
                     (:offset 20 :type ld64-got-lo12-nc :symbol "environ")
                     (:section data :offset 0 :type abs64 :symbol "f"
                               :addend 4)
                     (:section data :offset 8 :type abs64 :symbol "labs"))))
    (should (equal (nelisp-mach-o-image-test--dump-object "theirs.o")
                   (nelisp-mach-o-image-test--dump-object "mine.o")))
    ;; The contents of the sections, inline addends included.
    (dolist (section '("__TEXT,__text" "__TEXT,__const" "__DATA,__data"))
      (let ((dump (lambda (file)
                    (cdr (split-string
                          (nelisp-mach-o-image-test--call
                           (nelisp-mach-o-image-test--tool "llvm-objdump")
                           "--macho" (concat "--section=" section) file)
                          "\n")))))
        (should (equal (funcall dump "theirs.o") (funcall dump "mine.o")))))))

(ert-deftest nelisp-mach-o-object-refuses-bad-addends ()
  "An addend that has no encoding is an error, not a wrong number."
  (let ((write (lambda (type addend)
                 (nelisp-mach-o--build-bytes
                  (list :machine 'aarch64 :text (make-string 4 0)
                        :symbols '((:name "x" :section undef :bind global))
                        :relocs (list (list :offset 0 :type type :symbol "x"
                                            :addend addend)))))))
    (should (funcall write 'b26-pc (1- (ash 1 23))))
    (should-error (funcall write 'b26-pc (ash 1 23)))
    (should (funcall write 'b26-pc (- (ash 1 23))))
    (should-error (funcall write 'b26-pc (1- (- (ash 1 23)))))
    (should-error (funcall write 'adr-got-page 8))))

;;;; Images

(ert-deftest nelisp-mach-o-image-link-runs-like-lld ()
  "A program and a dylib do what the ones linked by ld64.lld do."
  (nelisp-mach-o-image-test--in-directory
    (let ((unit (nelisp-mach-o-image-test--unit
                 "a" nelisp-mach-o-image-test--program)))
      (nelisp-mach-o-image-test--object "a.o" nelisp-mach-o-image-test--program)
      (nelisp-mach-o-image-test--lld "theirs" "a.o" "libSystem.tbd")
      (nelisp-mach-o-image-link "mine" (list unit) :entry "main"
                          :imports '((:name "labs")))
      (should (equal (nelisp-mach-o-image-test--emulate "run" "-" "theirs")
                     (nelisp-mach-o-image-test--emulate "run" "-" "mine")))
      (nelisp-mach-o-image-test--lld "theirs.dylib" "-dylib" "a.o"
                                     "libSystem.tbd")
      (nelisp-mach-o-image-link "mine.dylib" (list unit) :filetype 'dylib
                          :install-name "@rpath/mine.dylib"
                          :exports '("add" "twice")
                          :imports '((:name "labs")))
      (dolist (x '("0" "-30" "123456789012"))
        (should (equal (nelisp-mach-o-image-test--emulate
                        "run" "_twice" "theirs.dylib" "--" x)
                       (nelisp-mach-o-image-test--emulate
                        "run" "_twice" "mine.dylib" "--" x)))))))

(ert-deftest nelisp-mach-o-dylib-is-a-linker-input ()
  "ld64.lld links against a dylib; the program reaches code and data in it."
  (nelisp-mach-o-image-test--in-directory
    (let ((sexp '(defun main () (extern-call twice 21))))
      (nelisp-mach-o-image-link
       "mine.dylib"
       (list (nelisp-mach-o-image-test--unit
              "a" nelisp-mach-o-image-test--program))
       :filetype 'dylib :install-name "@rpath/mine.dylib"
       :current-version "3.2.1" :compatibility-version "2.0"
       :exports '("twice") :imports '((:name "labs")))
      (nelisp-mach-o-image-test--object "m.o" sexp)
      (nelisp-mach-o-image-test--lld "theirs" "m.o" "mine.dylib"
                                     "libSystem.tbd")
      ;; The linker copied the name and the versions from LC_ID_DYLIB.
      (should (string-match-p
               (regexp-quote "@rpath/mine.dylib (compatibility version 2.0.0, \
current version 3.2.1)")
               (nelisp-mach-o-image-test--call
                (nelisp-mach-o-image-test--tool "llvm-objdump")
                "--macho" "--dylibs-used" "theirs")))
      ;; The same program, linked here against the same dylib.
      (nelisp-mach-o-image-link
       "mine" (list (nelisp-mach-o-image-test--unit "m" sexp)) :entry "main"
       :dylibs '("/usr/lib/libSystem.B.dylib"
                 (:path "@rpath/mine.dylib" :current "3.2.1"
                        :compatibility "2.0"))
       :rpaths '("@executable_path")
       :imports '((:name "twice" :dylib "@rpath/mine.dylib")))
      (should (equal
               (nelisp-mach-o-image-test--emulate
                "run" "-" "theirs" "mine.dylib")
               (nelisp-mach-o-image-test--emulate
                "run" "-" "mine" "mine.dylib")))
      ;; A symbol that is not exported stays invisible.
      (nelisp-mach-o-image-test--object
       "n.o" '(defun main () (extern-call add 1 2)))
      (should-error (nelisp-mach-o-image-test--lld
                     "none" "n.o" "mine.dylib" "libSystem.tbd")
                    :type 'ert-test-failed))))

(ert-deftest nelisp-mach-o-fixup-chains-equal-lld ()
  "Pointers over several pages get the values ld64.lld's chains give."
  (nelisp-mach-o-image-test--in-directory
    (let ((source (list ".globl _get\n.p2align 4\n_get: _text0:\n"
                        " adrp x1, _table@PAGE\n"
                        " add x1, x1, _table@PAGEOFF\n"
                        " ldr x0, [x1, x0, lsl #3]\n ret\n"
                        ".data\n.p2align 3\n_table:\n"))
          ;; Not llvm-objdump: version 18 crashes on the image of ld64.lld.
          (dump (lambda (file)
                  (split-string (nelisp-mach-o-image-test--emulate
                                 "fixups" file "__DATA")
                                "\n" t)))
          (unit (nelisp-mach-o-image-test--pointer-unit)))
      (dotimes (i 5000)
        (push (cond ((= 1 (/ i 2048)) " .quad 0\n")
                    ((= 0 (% i 7)) (format " .quad _labs+%d\n" (% i 200)))
                    (t (format " .quad _text0+%d\n" i)))
              source))
      ;; `source' was pushed in reverse behind the five header lines.
      (let ((header (last source 5)))
        (nelisp-mach-o-image-test--assemble
         "p.o" (apply #'concat (append header
                                       (nreverse (butlast source 5))))))
      (nelisp-mach-o-image-test--lld "theirs.dylib" "-dylib" "p.o"
                                     "libSystem.tbd")
      (nelisp-mach-o-image-link "mine.dylib" (list unit) :filetype 'dylib
                          :install-name "mine.dylib" :exports '("get")
                          :imports '((:name "labs")))
      (let ((mine (funcall dump "mine.dylib")))
        (should (= (length mine) (- 5000 2048)))
        (should (equal mine (funcall dump "theirs.dylib"))))
      ;; Slid and bound by the loader: entry 4999 minus entry 1 is 4998 in
      ;; both images although they load at different addresses.
      (dolist (image '("mine.dylib" "theirs.dylib"))
        (let ((at (lambda (i)
                    (string-to-number
                     (nelisp-mach-o-image-test--emulate
                      "run" "_get" image "--" (number-to-string i))))))
          (should (= 4998 (- (funcall at 4999) (funcall at 1))))
          (should (= 0 (funcall at 3000))))))))

(ert-deftest nelisp-mach-o-exports-trie-equals-lld ()
  "llvm-objdump reads the same names and offsets out of both tries."
  (nelisp-mach-o-image-test--in-directory
    (let* ((names (append '("a" "ab" "abc" "abd" "b" "_c" "main_loop" "main")
                          (cl-loop for i below 300
                                   collect (format "sym%d_%d" (* i i) i))))
           (code (nelisp-mach-o-image-test--code #xD65F03C0))
           (symbols (cl-loop for name in names for i from 0
                             collect (nelisp-link-symbol name (* 4 i))))
           (dump (lambda (file)
                   (let* ((lines (cl-loop
                                  for line in
                                  (split-string
                                   (nelisp-mach-o-image-test--call
                                    (nelisp-mach-o-image-test--tool
                                     "llvm-objdump")
                                    "--macho" "--exports-trie" file)
                                   "\n")
                                  when (string-match
                                        "\\`0x\\([0-9A-F]+\\) +\\(.*\\)" line)
                                  collect
                                  (cons (match-string 2 line)
                                        (string-to-number
                                         (match-string 1 line) 16))))
                          (low (apply #'min (mapcar #'cdr lines))))
                     (sort (mapcar (lambda (l) (cons (car l) (- (cdr l) low)))
                                   lines)
                           (lambda (a b) (string< (car a) (car b))))))))
      (nelisp-mach-o-image-test--assemble
       "e.o" (concat ".p2align 4\n"
                     (mapconcat
                      (lambda (name)
                        (let ((mangled (if (string-prefix-p "_" name) name
                                         (concat "_" name))))
                          (format ".globl %s\n%s: ret\n" mangled mangled)))
                      names "")))
      (nelisp-mach-o-image-test--lld "theirs.dylib" "-dylib" "e.o")
      (nelisp-mach-o-image-link
       "mine.dylib"
       (list (nelisp-link-unit-make
              "e" (list (cons 'text (apply #'concat
                                           (make-list (length names) code))))
              symbols nil))
       :filetype 'dylib :install-name "mine.dylib" :exports names)
      (let ((mine (funcall dump "mine.dylib")))
        (should (= (length names) (length mine)))
        (should (equal mine (funcall dump "theirs.dylib")))))))

(ert-deftest nelisp-mach-o-image-moves-constants-with-pointers ()
  "Constants with pointers leave __TEXT; plain ones stay."
  (nelisp-mach-o-image-test--in-directory
    (let* ((make (lambda (relocs)
                   (nelisp-link-unit-make
                    "r" (list (cons 'text (nelisp-mach-o-image-test--code
                                           #xD65F03C0))
                              (cons 'rodata (make-string 8 0)))
                    (list (nelisp-link-symbol "f" 0)) relocs)))
           (segment (lambda (relocs)
                      (nelisp-mach-o-image-link
                       "r.dylib" (list (funcall make relocs)) :filetype 'dylib
                       :install-name "r.dylib" :exports '("f"))
                      (nelisp-mach-o-image-test--emulate "verify" "r.dylib")
                      (with-temp-buffer
                        (insert (nelisp-mach-o-image-test--call
                                 (nelisp-mach-o-image-test--tool
                                  "llvm-objdump")
                                 "--macho" "--private-headers" "r.dylib"))
                        (goto-char (point-min))
                        (re-search-forward
                         "sectname __const\n +segname \\(.*\\)")
                        (match-string 1)))))
      (should (equal "__TEXT" (funcall segment nil)))
      (should (equal "__DATA_CONST"
                     (funcall segment
                              '((:section rodata :offset 0 :type abs64
                                          :symbol "f"))))))))

(ert-deftest nelisp-mach-o-image-refuses ()
  "What would load wrongly is an error."
  (let* ((ret (nelisp-mach-o-image-test--code #xD65F03C0))
         (spec (lambda (&rest more)
                 (append more
                         (list :filetype 'dylib :install-name "x" :text ret
                               :data (make-string 16 0)))))
         (build (lambda (&rest more)
                  (nelisp-mach-o-image-build (apply spec more)))))
    (should (funcall build))
    (should-error (funcall build :filetype 'core))
    (should-error (funcall build :install-name nil))
    (should-error (funcall build :filetype 'execute))
    (should-error (funcall build :machine 'x86_64))
    (should-error (funcall build :exports '((:name "f") (:name "_f"))))
    (should-error (funcall build :imports '((:name "f" :dylib "/other"))))
    (should-error (funcall build :current-version "1.2.3.4"))
    (should-error (funcall build :current-version "1.256"))
    (dolist (pointer '((:section text :offset 0 :address 0)
                       (:section data :offset 4 :address 0)
                       (:section data :offset 16 :address 0)
                       (:section data :offset 0 :address -1)
                       (:section data :offset 0 :import "nothing")))
      (should-error (funcall build :pointers (list pointer))))
    (should-error (funcall build :imports '((:name "f"))
                           :pointers '((:section data :offset 0 :import "f"
                                                 :addend 256))))
    ;; An absolute address in code would need a writable code page.
    (should-error
     (nelisp-mach-o-image-link
      "/nonexistent/x"
      (list (nelisp-link-unit-make
             "t" (list (cons 'text (make-string 16 0)))
             (list (nelisp-link-symbol "main" 0))
             (list (nelisp-link-reloc 8 'abs64 "main"))))
      :entry "main")
     :type 'nelisp-link-error)))

(ert-deftest nelisp-mach-o-variadic-calls-match-clang ()
  "Variable arguments go where a C callee for Apple arm64 looks for them.
The callees are compiled by clang; every number of fixed arguments from 1 to 9
is combined with 0 to 5 variable ones."
  (nelisp-mach-o-image-test--in-directory
    (let ((c "") (defuns nil) (cases nil))
      (cl-loop
       for fixed from 1 to 9 do
       (let ((names (cl-loop for i below fixed collect (format "f%d" i))))
         (setq c (concat
                  c (format "long c%d(%s, ...) {\n long s = 0, i;"
                            fixed (mapconcat (lambda (n) (concat "long " n))
                                             names ", "))
                  (mapconcat (lambda (n) (format " s = s * 3 + %s;" n)) names "")
                  (format " __builtin_va_list v; __builtin_va_start(v, f%d);"
                          (1- fixed))
                  " for (i = 0; i < f0; i++) s = s * 7 + __builtin_va_arg(v, long);"
                  " __builtin_va_end(v); return s; }\n"))
         (cl-loop
          for more from 0 to 5 do
          (push `(defun ,(intern (format "l%d_%d" fixed more)) (seed)
                   (+ 1 (extern-call ,(intern (format "c%d" fixed))
                                     ,more
                                     ,@(cl-loop for i from 1 below fixed
                                                collect `(+ seed ,(* i i)))
                                     (:varargs
                                      ,@(cl-loop for i below more
                                                 collect `(- ,(* 11 i) seed))))))
                defuns)
          (let ((sum 0))
            (dotimes (i fixed)
              (setq sum (+ (* sum 3) (if (= i 0) more (+ 5 (* i i))))))
            (dotimes (i more) (setq sum (+ (* sum 7) (- (* 11 i) 5))))
            (push (cons (format "_l%d_%d" fixed more) (1+ sum)) cases)))))
      (nelisp-mach-o-image-test--write "c.c" c)
      (nelisp-mach-o-image-test--call
       (nelisp-mach-o-image-test--tool "clang") "-target" "arm64-apple-macos12"
       "-O1" "-ffreestanding" "-c" "c.c" "-o" "c.o")
      (nelisp-mach-o-image-test--object "l.o" `(seq ,@(nreverse defuns)))
      (nelisp-mach-o-image-test--lld "v.dylib" "-dylib" "c.o" "l.o")
      (dolist (case cases)
        (should (equal (cons (car case)
                             (string-to-number
                              (nelisp-mach-o-image-test--emulate
                               "run" (car case) "v.dylib" "--" "5")))
                       case))))))

(ert-deftest nelisp-mach-o-calls-through-a-pointer-match-clang ()
  "`extern-call-ptr' reaches clang's callees: 0 to 10 arguments, and variadic."
  (nelisp-mach-o-image-test--in-directory
    (let ((c "") (defuns nil) (cases nil))
      (dotimes (n 11)
        (let ((names (cl-loop for i below n collect (format "a%d" i))))
          (setq c (concat
                   c (format "static long t%d(%s) { return 0%s; }\nvoid *p%d(void) { return t%d; }\n"
                             n (if names (mapconcat (lambda (a) (concat "long " a))
                                                    names ",")
                                 "void")
                             (let ((i 0))
                               (mapconcat (lambda (a) (setq i (1+ i))
                                            (format "+%d*%s" (* i i) a))
                                          names ""))
                             n n)))
          (push `(defun ,(intern (format "l%d" n)) (seed)
                   (let ((p (extern-call ,(intern (format "p%d" n)))))
                     (+ 1 (extern-call-ptr
                           p ,@(cl-loop for i below n collect `(+ seed ,i))))))
                defuns)
          (push (cons (format "_l%d" n)
                      (1+ (cl-loop for i below n
                                   sum (* (1+ i) (1+ i) (+ 5 i)))))
                cases)))
      (setq c (concat c "static long tv(long n, ...) { __builtin_va_list v; long s = n;"
                      " __builtin_va_start(v, n);"
                      " while (n--) s = s * 7 + __builtin_va_arg(v, long);"
                      " return s; }\nvoid *pv(void) { return tv; }\n"))
      (push '(defun lv (seed)
               (let ((p (extern-call pv)))
                 (extern-call-ptr p 2 (:varargs seed (* seed 2)))))
            defuns)
      (push '("_lv" . 143) cases)       ; ((2 * 7) + 5) * 7 + 10
      (nelisp-mach-o-image-test--write "c.c" c)
      (nelisp-mach-o-image-test--call
       (nelisp-mach-o-image-test--tool "clang") "-target" "arm64-apple-macos12"
       "-O1" "-ffreestanding" "-c" "c.c" "-o" "c.o")
      (nelisp-mach-o-image-test--object "l.o" `(seq ,@(nreverse defuns)))
      (nelisp-mach-o-image-test--lld "v.dylib" "-dylib" "c.o" "l.o")
      (dolist (case cases)
        (should (equal (cons (car case)
                             (string-to-number
                              (nelisp-mach-o-image-test--emulate
                               "run" (car case) "v.dylib" "--" "5")))
                       case))))))

(provide 'nelisp-mach-o-image-test)

;;; nelisp-mach-o-image-test.el ends here
